// ===========================================================================
// CoordinatorStorage — VersionCoordinatorが使うストレージ操作の契約。
// 依存: Compaction / CompactionJobs / FileMetaData / Manifest / ManifestOpen / StorageEngine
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
        /// 閾値に関係なく強制compactionを1回実行する（VACUUM用）。
        /// 入力を予約できたときだけ実行する。
        /// 引数の述語はレベルとファイル番号を受け取り、選んではいけないファイルを表す。
        CompactForce:
            Version
                -> uint64
                -> (unit -> FileNumber)
                -> (unit -> bool)
                -> (int -> FileNumber -> bool)
                -> (FileMetaData list -> bool)
                -> (FileMetaData list -> unit)
                -> Result<CompactionResult, DbError>
        /// 強制compactionの対象ファイルがあるか（VACUUM用。予約は見ない）。
        HasForceJob: Version -> (int -> FileNumber -> bool) -> bool
        /// 採用しなかった出力ファイルを削除する（失敗は無視する）。
        DeleteOutputs: FileMetaData list -> unit
        /// 不要になった入力ファイルを1つ削除する。削除できたらtrue。
        DeleteFile: FileNumber -> bool
    }

/// background compaction用のストレージ操作を作る関数。
type internal CoordinatorStorageFactory = StorageEngine -> CoordinatorStorage

[<RequireQualifiedAccess>]
module internal CoordinatorStorage =
    /// MANIFESTへ編集を追記し、適用結果を返す（テスト用フック付き）。
    let private applyManifest
        (dir: string)
        (engine: StorageEngine)
        (manifestApplyHook: (VersionEdit -> ManifestApplyResult option) option)
        (manifestNumber: ManifestNumber)
        (version: Version)
        (edit: VersionEdit)
        =
        manifestApplyHook
        |> Option.bind (fun hook -> hook edit)
        |> Option.defaultWith (fun () -> Manifest.logAndApplyWithSync dir manifestNumber version edit engine.Sync)

    /// MANIFESTを検証付きで開き直す。
    let private openManifest (dir: string) (engine: StorageEngine) =
        ManifestOpen.openVerifiedWithSync dir engine.Sync

    /// SSTableのスキャンを開く（テスト用フック付き）。
    let private openScanWithHook (dir: string) (scanHook: (FileMetaData -> unit) option) (f: FileMetaData) =
        Option.iter (fun hook -> hook f) scanHook
        StorageEngineRead.openScan dir f

    /// compactionを1回実行する（MANIFEST反映・ファイル削除は行わない）。
    let private compact
        (dir: string)
        (engine: StorageEngine)
        (openScan: FileMetaData -> _)
        (version: Version)
        (activeSnapshot: uint64)
        (allocateFileNumber: unit -> FileNumber)
        (shouldStop: unit -> bool)
        =
        Compaction.compactWithConfig
            dir
            version
            engine.Compaction
            activeSnapshot
            openScan
            allocateFileNumber
            shouldStop
            engine.Compression
            engine.Sync
            (Some engine.Runtime.Cache)

    /// 予約済み入力を除いてcompactionを1回実行する（並列compaction用）。
    let private compactReserved
        (dir: string)
        (engine: StorageEngine)
        (openScan: FileMetaData -> _)
        (version: Version)
        (activeSnapshot: uint64)
        (allocateFileNumber: unit -> FileNumber)
        (shouldStop: unit -> bool)
        (isReserved: FileNumber -> bool)
        (tryReserve: FileMetaData list -> bool)
        (releaseReserved: FileMetaData list -> unit)
        =
        CompactionJobs.compactJobWithConfig
            dir
            engine.Compaction
            activeSnapshot
            openScan
            allocateFileNumber
            shouldStop
            engine.Compression
            engine.Sync
            (Some engine.Runtime.Cache)
            version
            isReserved
            tryReserve
            releaseReserved

    /// 予約済み入力を除いてcompactionを1回実行する（VACUUM用・強制）。
    /// `isReserved` はレベルとファイル番号を受け取る。
    let private compactForce
        (dir: string)
        (engine: StorageEngine)
        (openScan: FileMetaData -> _)
        (version: Version)
        (activeSnapshot: uint64)
        (allocateFileNumber: unit -> FileNumber)
        (shouldStop: unit -> bool)
        (isReserved: int -> FileNumber -> bool)
        (tryReserve: FileMetaData list -> bool)
        (releaseReserved: FileMetaData list -> unit)
        =
        CompactionJobs.compactForcedJobWithConfig
            dir
            engine.Compaction
            activeSnapshot
            openScan
            allocateFileNumber
            shouldStop
            engine.Compression
            engine.Sync
            (Some engine.Runtime.Cache)
            version
            isReserved
            tryReserve
            releaseReserved

    /// 採用しなかった出力ファイルを削除する（失敗は無視する）。
    let private deleteOutputs (dir: string) (files: FileMetaData list) =
        FileMetaData.deleteObsolete dir files |> ignore

    /// 不要になった入力ファイルを1つ削除する。削除できたらtrue。
    let private deleteFile (dir: string) (engine: StorageEngine) (fileNumber: FileNumber) =
        if engine.DeferDeletes then
            true
        else
            protect (fun () ->
                let path = FileMetaData.path dir fileNumber

                if System.IO.File.Exists path then
                    System.IO.File.Delete path)
            |> Result.isOk

    /// ディスクLSM用の実装。
    /// [manifestApplyHook] はテスト用で、Some を返したら通常のMANIFEST追記を行わない。
    let disk
        (engine: StorageEngine)
        (scanHook: (FileMetaData -> unit) option)
        (manifestApplyHook: (VersionEdit -> ManifestApplyResult option) option)
        =
        let dir = engine.Dir
        let openScan = openScanWithHook dir scanHook

        {
            ApplyManifest = applyManifest dir engine manifestApplyHook
            OpenManifest = fun () -> openManifest dir engine
            Compact = compact dir engine openScan
            CompactReserved = compactReserved dir engine openScan
            CompactForce = compactForce dir engine openScan
            HasForceJob = CompactionPolicy.hasForceJob
            DeleteOutputs = deleteOutputs dir
            DeleteFile = deleteFile dir engine
        }
