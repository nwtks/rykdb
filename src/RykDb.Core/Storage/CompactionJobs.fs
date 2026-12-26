// ===========================================================================
// CompactionJobs — 予約済み入力を除いたcompactionジョブの選択と実行。
// 依存: Compaction / CompactionPolicy / FileMetaData / SstScan
// ===========================================================================

namespace RykDb.Core

module internal CompactionJobs =
    /// 選んだジョブをcompactionし、入力を予約できたときだけ実行する。
    /// 予約できなければ空を返す。
    /// `isReserved` はレベルとファイル番号を受け取り、選んではいけないファイルを表す。
    let private compactJobBy
        (choose: Version -> (int -> FileNumber -> bool) -> CompactionJob option)
        (dir: string)
        (options: CompactionOptions)
        (activeSnapshot: uint64)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (allocateFileNumber: unit -> FileNumber)
        (shouldStop: unit -> bool)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        (version: Version)
        (isReserved: int -> FileNumber -> bool)
        (tryReserve: FileMetaData list -> bool)
        (releaseReserved: FileMetaData list -> unit)
        =
        match choose version isReserved with
        | Some job ->
            if tryReserve job.Inputs then
                let plan =
                    {
                        Level = job.Level
                        OutputLevel = job.OutputLevel
                    }

                match
                    Compaction.runJobInputs
                        dir
                        options
                        activeSnapshot
                        openScan
                        allocateFileNumber
                        shouldStop
                        compression
                        sync
                        cache
                        plan
                        job.Inputs
                with
                | Ok compacted -> ret compacted
                | Error e ->
                    releaseReserved job.Inputs
                    err e
            else
                ret Compaction.EmptyResult
        | None -> ret Compaction.EmptyResult

    /// 予約済み入力を除いてcompactionを1回実行する（並列compaction用）。
    /// 入力を予約できたときだけ実行し、予約できなければ空を返す。
    let compactJobWithConfig
        (dir: string)
        (options: CompactionOptions)
        (activeSnapshot: uint64)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (allocateFileNumber: unit -> FileNumber)
        (shouldStop: unit -> bool)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        (version: Version)
        (isReserved: FileNumber -> bool)
        (tryReserve: FileMetaData list -> bool)
        (releaseReserved: FileMetaData list -> unit)
        =
        compactJobBy
            (fun version reserved -> CompactionPolicy.chooseJob options version (reserved 0))
            dir
            options
            activeSnapshot
            openScan
            allocateFileNumber
            shouldStop
            compression
            sync
            cache
            version
            (fun _ n -> isReserved n)
            tryReserve
            releaseReserved

    /// 閾値に関係なく強制compactionを1回実行する（VACUUM用）。
    /// 予約済み入力を除き、入力を予約できたときだけ実行する。
    let compactForcedJobWithConfig
        (dir: string)
        (options: CompactionOptions)
        (activeSnapshot: uint64)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (allocateFileNumber: unit -> FileNumber)
        (shouldStop: unit -> bool)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        (version: Version)
        (isReserved: int -> FileNumber -> bool)
        (tryReserve: FileMetaData list -> bool)
        (releaseReserved: FileMetaData list -> unit)
        =
        compactJobBy
            (CompactionPolicy.chooseForceJob options)
            dir
            options
            activeSnapshot
            openScan
            allocateFileNumber
            shouldStop
            compression
            sync
            cache
            version
            isReserved
            tryReserve
            releaseReserved
