// ===========================================================================
// Flush — memtableをL0のSSTableへ書き出し、MANIFESTとWALを進める。
// 依存: BloomFilter / FileMetaData / Manifest / Memtable / SstEntry / VersionEdit / Wal
//
// 順序: SSTableを書く -> MANIFESTへ追記する -> WALを同期して次へ切り替える。
// MANIFESTを先に書かないと、クラッシュ時に「MANIFESTは新しいがSSTableは無い」 = データ損失になる。
// WALの切り替えに失敗しても、MANIFEST反映済みのVersionは残す。
// `StorageEngine` はここが返す `Outcome` からengineを組み立てる。
// ===========================================================================

namespace RykDb.Core

module internal Flush =
    /// flushの結果。
    [<RequireQualifiedAccess>]
    type internal Outcome =
        /// memtableが空。何もしない。
        | Nothing
        /// flush済み。Version・MANIFEST番号・新しいWALを返す。
        | Flushed of version: Version * manifestNumber: ManifestNumber * wal: WalState
        /// MANIFESTへ反映していない。出力SSTは削除済み。
        /// Versionは採番を進めたもの（次のflushで同じ番号を再利用しない）。
        | NotFlushed of version: Version * error: DbError
        /// MANIFESTへの反映が不明。出力SSTは残す。
        | Uncertain of version: Version * error: DbError
        /// MANIFESTへ反映済みだがWALの切り替えに失敗。
        /// VersionとMANIFEST番号は反映済み、WALは旧状態のまま。
        | FlushedWithRotateError of version: Version * manifestNumber: ManifestNumber * error: DbError

    /// memtableをL0のSSTableとして書き出す。
    let writeMemtableSstable
        (dir: string)
        (fileNumber: FileNumber)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        (mem: Memtable)
        =
        Memtable.rangeScan [||] 0 mem
        |> Seq.map (fun e -> SstEntry.make e.Key e.SeqNo e.Value)
        |> FileMetaData.writeSstableWithOptions
            dir
            fileNumber
            0
            BloomFilter.DefaultFalsePositiveRate
            (Memtable.count mem)
            compression
            sync
            cache

    /// WALを同期して次のWALへ切り替える。
    /// 旧WALは削除しない（新しいWALやSSTableの名前が失われたときの復旧元として残す）。
    let private rotateWal (dir: string) (wal: WalState) (sync: IStorageSync) =
        result {
            do! Wal.syncWithBackend dir wal sync
            let next = Wal.rotate wal
            let! created = Wal.createWithBackend dir next.FileNumber sync
            return created
        }

    /// 次のflush用にファイル番号を進めたVersion。
    let private bumpNextFileNumber (fileNumber: FileNumber) (version: Version) =
        { version with
            NextFileNumber = max version.NextFileNumber (fileNumber + 1L)
        }

    /// MANIFEST反映後にWAL切り替えが失敗したときのVersion。
    /// 新しいWALの番号を次のSSTableが再利用しないよう、旧WALの次まで進める。
    let private appliedVersionOnRotateError (oldWal: WalState) (version: Version) =
        { version with
            NextFileNumber = max version.NextFileNumber (oldWal.FileNumber + 1L)
        }

    /// memtableをSSTableにしてMANIFESTへ反映し、WALを切り替える。
    /// <remarks>
    /// 失敗時は「次に採番するファイル番号を進めたVersion」とエラーを返す。
    /// MANIFESTの反映結果が不明な場合でも、同じファイル番号を再利用して
    /// MANIFESTが参照するSSTableを上書きしないため。
    /// </remarks>
    let flushWithOptions
        (dir: string)
        (manifestNumber: ManifestNumber)
        (version: Version)
        (mem: Memtable)
        (wal: WalState)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        =
        if Memtable.isEmpty mem then
            Outcome.Nothing
        else
            let fileNumber = version.NextFileNumber
            let bumped = bumpNextFileNumber fileNumber version

            match writeMemtableSstable dir fileNumber compression sync cache mem with
            | Ok meta ->
                match Manifest.logAndApplyWithSync dir manifestNumber version (VersionEdit.addFile meta) sync with
                | ManifestApplyResult.NotApplied e ->
                    FileMetaData.deleteObsolete dir [ meta ] |> ignore
                    Outcome.NotFlushed(bumped, e)
                | ManifestApplyResult.Unknown e -> Outcome.Uncertain(bumped, e)
                | ManifestApplyResult.Applied(appliedVersion, appliedManifestNumber) ->
                    match rotateWal dir wal sync with
                    | Ok newWal ->
                        Outcome.Flushed(
                            { appliedVersion with
                                NextFileNumber = appliedVersion.NextFileNumber + 1L
                            },
                            appliedManifestNumber,
                            newWal
                        )
                    | Error e ->
                        Outcome.FlushedWithRotateError(
                            appliedVersionOnRotateError wal appliedVersion,
                            appliedManifestNumber,
                            e
                        )
            | Error e -> Outcome.NotFlushed(bumped, e)
