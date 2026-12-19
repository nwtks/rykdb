// ===========================================================================
// CoordinatorStorage — VersionCoordinatorが使うストレージ操作の契約。
// 依存: Compaction / FileMetaData / Manifest / StorageEngine
// ===========================================================================

namespace RykDb.Core

/// VersionCoordinatorが使うストレージ操作。
/// VersionCoordinatorはファイルシステム・MANIFEST・SSTableを直接触らない。
type internal CoordinatorStorage =
    {
        /// MANIFESTへ編集を追記し、適用結果を返す。
        ApplyManifest: ManifestNumber -> Version -> VersionEdit -> ManifestApplyResult
        /// MANIFESTを検証付きで開き直し、現在のVersionと番号を返す。
        OpenManifest: unit -> Result<Version * ManifestNumber, DbError>
        /// compactionを1回実行する（MANIFEST反映・ファイル削除は行わない）。
        Compact: Version -> uint64 -> (unit -> FileNumber) -> (unit -> bool) -> Result<CompactionResult, DbError>
        /// 予約済み入力を除いてcompactionを1回実行する（並列compaction用）。
        /// 入力の予約に成功したときだけ実行する。
        CompactReserved:
            Version
                -> uint64
                -> (unit -> FileNumber)
                -> (unit -> bool)
                -> (FileNumber -> bool)
                -> (FileMetaData list -> bool)
                -> (FileMetaData list -> unit)
                -> Result<CompactionResult, DbError>
        /// 採用しなかった出力ファイルを削除する（失敗は無視する）。
        DeleteOutputs: FileMetaData list -> unit
        /// 不要になった入力ファイルを1つ削除する。削除できたらtrue。
        DeleteFile: FileNumber -> bool
    }

/// background compaction用のストレージ操作を作る関数。
type internal CoordinatorStorageFactory = StorageEngine -> CoordinatorStorage

[<RequireQualifiedAccess>]
module internal CoordinatorStorage =
    /// ディスクLSM用の実装。
    /// [manifestApplyHook] はテスト用で、Some を返したら通常のMANIFEST追記を行わない。
    let disk
        (engine: StorageEngine)
        (scanHook: (FileMetaData -> unit) option)
        (manifestApplyHook: (VersionEdit -> ManifestApplyResult option) option)
        =
        let dir = engine.Dir

        let applyManifest manifestNumber version edit =
            match manifestApplyHook |> Option.bind (fun hook -> hook edit) with
            | Some result -> result
            | None -> Manifest.logAndApplyWithSync dir manifestNumber version edit engine.Sync

        let openManifest () =
            Manifest.openVerifiedWithSync dir engine.Sync

        let openScanWithHook (f: FileMetaData) =
            Option.iter (fun hook -> hook f) scanHook
            StorageEngine.openScan dir f

        let compact version activeSnapshot allocateFileNumber shouldStop =
            Compaction.compactWithConfig
                dir
                version
                engine.Compaction
                activeSnapshot
                openScanWithHook
                allocateFileNumber
                shouldStop
                engine.Compression
                engine.Sync
                (Some engine.Runtime.Cache)
            |> Result.map fst

        let compactReserved version activeSnapshot allocateFileNumber shouldStop isReserved tryReserve releaseReserved =
            Compaction.compactJobWithConfig
                dir
                engine.Compaction
                activeSnapshot
                openScanWithHook
                allocateFileNumber
                shouldStop
                engine.Compression
                engine.Sync
                (Some engine.Runtime.Cache)
                version
                isReserved
                tryReserve
                releaseReserved

        let deleteOutputs files =
            FileMetaData.deleteObsolete dir files |> ignore

        let deleteFile fileNumber =
            if engine.DeferDeletes then
                true
            else
                match
                    protect (fun () ->
                        let path = FileMetaData.path dir fileNumber

                        if System.IO.File.Exists path then
                            System.IO.File.Delete path)
                with
                | Ok() -> true
                | Error _ -> false

        {
            ApplyManifest = applyManifest
            OpenManifest = openManifest
            Compact = compact
            CompactReserved = compactReserved
            DeleteOutputs = deleteOutputs
            DeleteFile = deleteFile
        }
