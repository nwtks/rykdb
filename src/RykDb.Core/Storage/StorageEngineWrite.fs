// ===========================================================================
// StorageEngineWrite — StorageEngineの書き込み経路。
// 依存: Compaction / CompactionInstall / FileMetaData / Flush / Manifest / ManifestOpen / Memtable / SstReader / Version / Wal
//
// writeBatch、flush、freeze、compactionの適用を扱う。
// ===========================================================================

namespace RykDb.Core

module internal StorageEngineWrite =
    /// writeBatch / maybeFlush / closeをDB単位で直列化する（同じWAL / memtableの競合防止）。
    let withRuntimeGate (engine: StorageEngine) (f: unit -> 'T) =
        engine.Runtime.Gate.Wait()

        try
            f ()
        finally
            engine.Runtime.Gate.Release() |> ignore

    /// WALへ書く1バッチのレコード。
    let private walRecordsOf (txnId: TxnId) (entries: Entry array) =
        [
            WalRecord.Begin txnId
            WalRecord.Batch(txnId, entries)
            WalRecord.Commit txnId
        ]

    /// WALとmemtableの反映結果を新しいengineにまとめる。
    let private applyBatch (wal: WalState) (txnId: TxnId) (entries: Entry array) (engine: StorageEngine) =
        let mem = Memtable.apply entries engine.Mem
        let nextTxnId = txnId + 1UL<txnId>

        { engine with
            Wal = wal
            Mem = mem
            NextTxnId = nextTxnId
        }

    /// 書き込みバッチ。
    /// まずWAL（Begin/Batch/Commitを1回の書き込みで）へ、
    /// それからmemtableへ反映する。
    let private writeBatchCore (sync: bool) (entries: Entry array) (engine: StorageEngine) =
        withRuntimeGate engine (fun () ->
            result {
                let txnId = engine.NextTxnId
                let records = walRecordsOf txnId entries

                let! wal =
                    if sync then
                        Wal.append engine.Dir records engine.Wal
                    else
                        Wal.appendDeferred engine.Dir records engine.Wal

                return applyBatch wal txnId entries engine
            })

    /// バッチをWALへ追記してfsyncまで行う。
    let writeBatch = writeBatchCore true

    /// WALへの追記だけ行い、fsyncはSessionのグループコミットに任せる。
    let writeBatchDeferred = writeBatchCore false

    /// flushの結果をengineへ反映する。
    let private applyFlushOutcome (engine: StorageEngine) (outcome: Flush.Outcome) =
        match outcome with
        | Flush.Outcome.Nothing -> Ok engine
        | Flush.Outcome.Flushed(version, manifestNumber, wal) ->
            Ok
                { engine with
                    Version = version
                    ManifestNumber = manifestNumber
                    Wal = wal
                    Mem = Memtable.Empty
                }
        | Flush.Outcome.NotFlushed(version, e) -> Error({ engine with Version = version }, e)
        | Flush.Outcome.Uncertain(version, e) -> Error({ engine with Version = version }, e)
        | Flush.Outcome.FlushedWithRotateError(version, manifestNumber, e) ->
            Error(
                { engine with
                    Version = version
                    ManifestNumber = manifestNumber
                },
                e
            )

    /// memtableをL0のSSTableにして書き出す。
    /// memtableが空なら何もしない（WALも切り替えない）。
    /// 失敗時は「次に採番するファイル番号を進めたengine」とエラーを返す。
    let private flushCore (engine: StorageEngine) =
        Flush.flushWithOptions
            engine.Dir
            engine.ManifestNumber
            engine.Version
            engine.Mem
            engine.Wal
            engine.Compression
            engine.Sync
            (Some engine.Runtime.Cache)
        |> applyFlushOutcome engine

    /// flushを実行し、失敗をDBの診断欄へ残す。
    let private flush (engine: StorageEngine) =
        let outcome = flushCore engine

        engine.Runtime.LastFlushError <-
            match outcome with
            | Ok _ -> None
            | Error(_, e) -> Some e

        outcome

    /// memtableがflush上限に達しているか。
    let private shouldFlush (engine: StorageEngine) =
        not (Memtable.isEmpty engine.Mem)
        && Memtable.approxBytes engine.Mem >= engine.MemLimitBytes

    /// 採番したファイル番号をVersionへ反映する（後退させない）。
    let private engineWithFileNumber (fileNumber: FileNumber) (engine: StorageEngine) =
        { engine with
            Version =
                { engine.Version with
                    NextFileNumber = max engine.Version.NextFileNumber fileNumber
                }
        }

    /// memtableが上限に達していればflushする
    /// （compactionはしない。background compactionはworkerが行う）。
    /// 上限に達していなければ何もしない。
    /// flush / WAL rotateは同じkeyspaceのwriteBatch / closeと競合させないため、
    /// ディレクトリ単位のGateの内側で行う。
    /// flush自体の失敗は `LastFlushError` に記録し、ResultはOk（未flush）として返す。
    /// WALへの書き込みが成功した時点でcommitは成立しているため、
    /// 呼び出し側の `RowStore` は失敗前のmemtableを保持して次のwriteで再試行する。
    /// background compactionの有効時はRowStoreがこちらを呼び、MANIFEST反映後にworkerを起こす。
    /// 戻り値のboolは「実際にflushしたか」。
    let flushIfNeededWith (allocateFileNumber: unit -> FileNumber) (engine: StorageEngine) =
        withRuntimeGate engine (fun () ->
            if shouldFlush engine then
                let engine = engineWithFileNumber (allocateFileNumber ()) engine

                flush engine
                |> function
                    | Ok flushed -> ret (flushed, true)
                    | Error(bumped, _) -> ret (bumped, false)
            else
                ret (engine, false))

    /// 凍結memtableとactive memtableを古い順にflushする。
    /// `allocateFileNumber` は現在のengineを受けて次のファイル番号を返す。
    [<TailCall>]
    let rec flushAllStep (allocateFileNumber: StorageEngine -> FileNumber) (current: StorageEngine) =
        match current.Frozen with
        | batch :: rest ->
            let numbered =
                engineWithFileNumber (max current.Version.NextFileNumber (allocateFileNumber current)) current

            let target =
                { numbered with
                    Mem = batch.Mem
                    Frozen = rest
                }

            match flush target with
            | Ok flushed -> flushAllStep allocateFileNumber { flushed with Frozen = rest }
            | Error(bumped, e) -> ret (bumped, Some e)
        | [] ->
            if Memtable.isEmpty current.Mem then
                ret (current, None)
            else
                let numbered =
                    engineWithFileNumber (max current.Version.NextFileNumber (allocateFileNumber current)) current

                match flush numbered with
                | Ok flushed -> ret (flushed, None)
                | Error(bumped, e) -> ret (bumped, Some e)

    /// memtableが空でなければ、上限に関係なくflushする（明示flush用）。
    /// 失敗しても採番して進めたengineを返し、エラーは別に返す。
    let flushNowWith (allocateFileNumber: unit -> FileNumber) (engine: StorageEngine) =
        withRuntimeGate engine (fun () -> flushAllStep (fun _ -> allocateFileNumber ()) engine)

    /// memtableが上限に達していればactive memtableを凍結し、background flush待ちへ移す。
    let freezeIfNeeded (engine: StorageEngine) =
        withRuntimeGate engine (fun () ->
            if not engine.BackgroundFlush || not (shouldFlush engine) then
                ret (engine, None)
            else
                let batch =
                    {
                        Id = int64 engine.NextSeqNo
                        Mem = engine.Mem
                    }

                let next =
                    { engine with
                        Mem = Memtable.Empty
                        Frozen = engine.Frozen @ [ batch ]
                    }

                ret (next, Some batch))

    /// compaction用にファイルの部分読みスキャンを開く（キャッシュは使わない）。
    let private scanOfFile (engine: StorageEngine) (f: FileMetaData) =
        FileMetaData.readInfo engine.Dir f
        >>= fun info -> ret (SstRange.rangeScanPartialRaw [||] 0 info)

    /// 追加されたファイルの最大番号の次を返す。
    let private nextFileNumberAfter (version: Version) (result: CompactionResult) =
        match result.Added with
        | [] -> version.NextFileNumber
        | first :: rest ->
            let maxFileNumber =
                rest |> List.fold (fun acc f -> max acc f.FileNumber) first.FileNumber

            max version.NextFileNumber (maxFileNumber + 1L)

    /// compaction結果を反映したengineを組み立てる。
    let private buildCompacted
        (version: Version)
        (manifestNumber: ManifestNumber)
        (result: CompactionResult)
        (engine: StorageEngine)
        =
        { engine with
            Version =
                { version with
                    NextFileNumber = nextFileNumberAfter version result
                }
            ManifestNumber = manifestNumber
        }

    /// 入力ファイルの削除を設定に従って行う。
    let private deleteInputsOf (engine: StorageEngine) (compacted: StorageEngine) (result: CompactionResult) =
        if engine.DeferDeletes then
            Ok compacted
        else
            match FileMetaData.deleteObsolete engine.Dir result.Removed with
            | Ok() -> Ok compacted
            | Error e -> Error(compacted, e)

    /// MANIFEST未反映時の差し戻しengine。
    let private fallbackEngineOf (engine: StorageEngine) (result: CompactionResult) =
        { engine with
            Version =
                { engine.Version with
                    NextFileNumber = nextFileNumberAfter engine.Version result
                }
        }

    /// コンパクション結果をMANIFESTへ記録し、入力ファイルを後始末する。
    /// MANIFEST反映の順序とUnknownの再オープン判定は `CompactionInstall` に集約する。
    let private applyCompactionResult (engine: StorageEngine) (compactionResult: CompactionResult) =
        let outcome =
            CompactionInstall.apply
                (fun manifestNumber version edit ->
                    Manifest.logAndApplyWithSync engine.Dir manifestNumber version edit engine.Sync)
                (fun () -> ManifestOpen.openVerifiedWithSync engine.Dir engine.Sync)
                (fun files -> FileMetaData.deleteObsolete engine.Dir files |> ignore)
                engine.ManifestNumber
                engine.Version
                compactionResult

        match outcome with
        | CompactionInstall.Outcome.Installed(version, manifestNumber) ->
            let compacted = buildCompacted version manifestNumber compactionResult engine
            deleteInputsOf engine compacted compactionResult
        | CompactionInstall.Outcome.NotInstalled e -> Error(fallbackEngineOf engine compactionResult, e)
        | CompactionInstall.Outcome.Unknown(e, Some manifestNumber) ->
            let fallback =
                { fallbackEngineOf engine compactionResult with
                    ManifestNumber = manifestNumber
                }

            Error(fallback, e)
        | CompactionInstall.Outcome.Unknown(e, None) -> Error(fallbackEngineOf engine compactionResult, e)

    /// 1回のLeveled compactionを行う。
    /// 手順:
    ///   1. 対象レベルExceededしているファイルを選ぶ
    ///   2. 入力をストリーミングでマージし、GCで不要な版を落とす
    ///   3. 出力をファイルに書き、MANIFESTに記録する（先にMANIFEST）
    ///   4. 入力ファイルを削除する（MANIFESTの後に）
    /// 3と4の順序が重要: MANIFESTを先に書かないと、
    /// クラッシュ時に「MANIFESTは新しいがファイルは古い」= データ損失になる。
    /// 入力はファイル全体を読まず、ブロック単位で読む（部分読みリーダー）。
    let private compactOnce (engine: StorageEngine) =
        match
            Compaction.compactSyncWithConfig
                engine.Dir
                engine.Version
                engine.Compaction
                engine.ActiveSnapshot
                engine.Version.NextFileNumber
                (scanOfFile engine)
                engine.Compression
                engine.Sync
                (Some engine.Runtime.Cache)
        with
        | Ok compactionResult ->
            if List.isEmpty compactionResult.Added && List.isEmpty compactionResult.Removed then
                Ok engine
            else
                applyCompactionResult engine compactionResult
        | Error e -> Error(engine, e)

    /// flushして続けてcompactionする（同期版）。
    let private flushAndCompact (engine: StorageEngine) =
        match flush engine with
        | Error(bumped, e) -> ret (bumped, Some e)
        | Ok flushed ->
            match compactOnce flushed with
            | Ok compacted -> ret (compacted, None)
            | Error(bumped, e) -> ret (bumped, Some e)

    /// テスト用: memtableが上限に達していればflushし、続けてcompactionする（同期版）。
    /// compactionの失敗はflush後のengineと一緒に返す。
    let internal maybeFlush (engine: StorageEngine) =
        withRuntimeGate engine (fun () ->
            if shouldFlush engine then
                flushAndCompact engine
            else
                ret (engine, None))
