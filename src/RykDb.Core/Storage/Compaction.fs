// ===========================================================================
// Compaction — Leveled compactionと不要バージョンの回収（GC）。
// 依存: Bytes / CompactionPolicy / FileMetaData / SstEntry / SstMerge / SstScan
//
// L0はキー域が重なる複数ファイル、L1以降は「1ファイル = 1キー域」。
// 1回のcompaction: 入力選択 →
// 入力をブロック単位でストリーミングmerge（`SstMerge`）→
// gc（同一キーはactive snapshotより新しい版と、そのsnapshotから見える最新1版を残し、それより古い版を捨てる）→
// 出力を次レベル（最下位L6では同じL6）に書き、MANIFESTに記録してから入力を削除する。
// 入力全体はメモリに載せない（ファイルごとの現在ブロック + 出力ファイル1本分だけ）。
// ===========================================================================

namespace RykDb.Core

/// compaction 1回の結果。
type internal CompactionResult =
    {
        /// 新しく作ったファイル
        Added: FileMetaData list
        /// 入力として使った（= もう不要になった）ファイル
        Removed: FileMetaData list
        /// GCで捨てたエントリ数
        DroppedVersions: int
        /// GCで捨てたtombstone数
        DroppedTombstones: int
    }

module internal Compaction =
    /// 何も追加・削除しなかったときの結果。
    let private EmptyCompactResult =
        {
            Added = []
            Removed = []
            DroppedVersions = 0
            DroppedTombstones = 0
        },
        { FileMetaData.Zero with
            FileNumber = -1L
        }

    /// 作成済みの出力ファイルを削除する。
    let private deleteCompactOutputs (dir: string) (files: FileMetaData list) =
        FileMetaData.deleteObsolete dir files |> ignore

    /// 古い版1つをGCの判定に沿って取り込む。
    /// 状態は (残す版の逆順, 捨てた数, SeqNo <= snapshotの版を残したか)。
    /// `newest` がsnapshotより新しいときだけ、境界の1版を残す。
    let private gcStep
        (activeSnapshot: uint64)
        (newest: SstEntry)
        struct (kept: SstEntry list, dropped: int, keptVisible: bool)
        (item: SstEntry)
        =
        if activeSnapshot = 0UL || SstEntry.seqNo item > activeSnapshot then
            struct (item :: kept, dropped, keptVisible)
        elif SstEntry.seqNo newest > activeSnapshot && not keptVisible then
            struct (item :: kept, dropped, true)
        else
            struct (kept, dropped + 1, keptVisible)

    /// 最新版を残すか（tombstoneを落とす条件を満たすときだけ捨てる）。
    let private keepNewestOf (dropTombstones: bool) (keptOlder: SstEntry list) (newest: SstEntry) =
        not (SstEntry.isDelete newest && dropTombstones && List.isEmpty keptOlder)

    /// 最新版を足した残す版と、捨てたtombstone数。
    let private keptGroupOf (dropTombstones: bool) (keptOlder: SstEntry list) (newest: SstEntry) =
        if keepNewestOf dropTombstones keptOlder newest then
            newest :: keptOlder, 0
        else
            keptOlder, 1

    /// 同一キーの版グループをGCする（純粋関数）。
    /// `older` は `newest` より古い版（SeqNo降順）。
    /// 戻り値は (残す版, 捨てた版数, 捨てたtombstone数)。
    /// `activeSnapshot = 0` は「制限なし」を表す。
    let internal gcGroup (activeSnapshot: uint64) (dropTombstones: bool) (older: SstEntry list) (newest: SstEntry) =
        let struct (keptRev, dropped, _) =
            older |> List.fold (gcStep activeSnapshot newest) struct ([], 0, false)

        let keptOlder = List.rev keptRev
        let kept, droppedTombstones = keptGroupOf dropTombstones keptOlder newest
        kept, dropped, droppedTombstones

    type private GatherResult =
        | GatherStopped
        | Gathered of SstMerge * SstEntry list * int

    /// GC状態から集計結果を作る。
    let private gatheredOf (m: SstMerge) (state: struct (SstEntry list * int * bool)) =
        let struct (kept, dropped, _) = state
        Gathered(m, List.rev kept, dropped)

    /// 同じキーの版を集めながらGCする（停止要求時は中断）。
    /// 保持するのは残す版だけで、捨てる版は数だけを数える
    /// （ホットキーで版が多くてもメモリが版数に比例しない）。
    [<TailCall>]
    let rec private gatherGroup
        (shouldStop: unit -> bool)
        (activeSnapshot: uint64)
        (newest: SstEntry)
        (m: SstMerge)
        (state: struct (SstEntry list * int * bool))
        =
        if shouldStop () then
            ret GatherStopped
        else
            match SstMerge.top m with
            | Some e when Bytes.compare (SstEntry.key e) (SstEntry.key newest) = 0 ->
                if shouldStop () then
                    ret GatherStopped
                else
                    match SstMerge.next m with
                    | SstStepDone -> ret (gatheredOf m state)
                    | SstStepEntry(nxt, rest) ->
                        gatherGroup shouldStop activeSnapshot newest rest (gcStep activeSnapshot newest state nxt)
                    | SstStepError e -> err e
            | _ -> ret (gatheredOf m state)

    type private NextGroup =
        | NextGroupDone
        | NextGroupStopped
        | NextGroup of SstEntry list * int * int * SstMerge

    /// GCを適用した次のグループを取り出す。
    let private nextGroup (activeSnapshot: uint64) (shouldStop: unit -> bool) (dropTombstones: bool) (merge: SstMerge) =
        if shouldStop () then
            ret NextGroupStopped
        else
            match SstMerge.next merge with
            | SstStepDone -> ret NextGroupDone
            | SstStepEntry(newest, afterNewest) ->
                match gatherGroup shouldStop activeSnapshot newest afterNewest struct ([], 0, false) with
                | Ok GatherStopped -> ret NextGroupStopped
                | Ok(Gathered(rest, keptOlder, dropped)) ->
                    let kept, droppedTombstones = keptGroupOf dropTombstones keptOlder newest
                    ret (NextGroup(kept, dropped, droppedTombstones, rest))
                | Error e -> err e
            | SstStepError e -> err e

    /// 出力ファイル番号の供給方法。
    /// 同期compactionは決まった開始番号から純粋に進め、
    /// バックグラウンドcompactionはホストが持つallocatorから取得する。
    type private FileNumberSupply =
        | Sequence of FileNumber
        | Allocator of (unit -> FileNumber)

    /// ファイル番号を採番して供給状態を進める。
    let private takeFileNumber =
        function
        | Sequence current -> current, Sequence(current + 1L)
        | Allocator allocate as supply -> allocate (), supply

    /// compaction出力の書き出し設定。
    type private WriteOptions =
        {
            Compression: BlockCompression
            Sync: IStorageSync
            Cache: BlockCache option
        }

    /// 溜めたチャンクを1ファイルとして書き出す。
    let private flushChunk
        (dir: string)
        (options: CompactionOptions)
        (write: WriteOptions)
        (plan: CompactionPlan)
        (fileNumber: FileNumber)
        =
        function
        | [] -> ret None
        | chunk ->
            FileMetaData.writeSstableWithOptions
                dir
                fileNumber
                plan.OutputLevel
                options.BloomFalsePositiveRate
                (List.length chunk)
                write.Compression
                write.Sync
                write.Cache
                (List.rev chunk)
            |> Result.map Some

    /// compactionの結果レコードを組み立てる。
    let private finish
        (plan: CompactionPlan)
        (allInputs: FileMetaData list)
        (added: FileMetaData list)
        (droppedVersions: int)
        (droppedTombstones: int)
        =
        {
            Added = List.rev added
            Removed = allInputs
            DroppedVersions = droppedVersions
            DroppedTombstones = droppedTombstones
        },
        { FileMetaData.Zero with
            Level = plan.OutputLevel
        }

    /// 作成済み出力を捨てて空結果を返す。
    let private abortPump (dir: string) (added: FileMetaData list) =
        deleteCompactOutputs dir added
        ret EmptyCompactResult

    /// 書き出したファイルを追加済みリストへ入れる。
    let private appendMeta (added: FileMetaData list) =
        function
        | Some m -> m :: added
        | None -> added

    /// 残す版の概算バイト数。
    let private keptBytesOf = List.sumBy (SstEntry.approximateBytes >> int64)

    /// 残す版をチャンクの先頭へ積む。
    let private prependKept = List.fold (fun acc item -> item :: acc)

    /// チャンクを切り替えるか。
    let private shouldSplitChunkOf
        (options: CompactionOptions)
        (chunk: SstEntry list)
        (chunkBytes: int64)
        (keptBytes: int64)
        =
        not (List.isEmpty chunk)
        && chunkBytes + keptBytes > options.OutputFileTargetBytes

    /// チャンクを書き出して追加済みリストを更新する（失敗時は出力を削除）。
    let private flushAndAdd
        (dir: string)
        (options: CompactionOptions)
        (write: WriteOptions)
        (plan: CompactionPlan)
        (fileNumber: FileNumber)
        (chunk: SstEntry list)
        (added: FileMetaData list)
        =
        match flushChunk dir options write plan fileNumber chunk with
        | Ok meta -> ret (appendMeta added meta)
        | Error e ->
            deleteCompactOutputs dir added
            err e

    /// グループを出力ファイルへ書き出す（末尾再帰）。
    [<TailCall>]
    let rec private pump
        (dir: string)
        (options: CompactionOptions)
        (write: WriteOptions)
        (plan: CompactionPlan)
        (activeSnapshot: uint64)
        (supply: FileNumberSupply)
        (shouldStop: unit -> bool)
        (allInputs: FileMetaData list)
        (dropTombstones: bool)
        (merge: SstMerge)
        (chunk: SstEntry list)
        (chunkBytes: int64)
        (added: FileMetaData list)
        (droppedVersions: int)
        (droppedTombstones: int)
        =
        if shouldStop () then
            abortPump dir added
        else
            match nextGroup activeSnapshot shouldStop dropTombstones merge with
            | Error e ->
                deleteCompactOutputs dir added
                err e
            | Ok NextGroupStopped -> abortPump dir added
            | Ok NextGroupDone ->
                let fileNumber, _ = takeFileNumber supply

                match flushAndAdd dir options write plan fileNumber chunk added with
                | Error e -> err e
                | Ok added' -> ret (finish plan allInputs added' droppedVersions droppedTombstones)
            | Ok(NextGroup(kept, dropped, tombstones, rest)) ->
                let keptBytes = keptBytesOf kept
                let chunk' = prependKept chunk kept

                if shouldSplitChunkOf options chunk chunkBytes keptBytes then
                    let fileNumber, supply = takeFileNumber supply

                    match flushAndAdd dir options write plan fileNumber chunk added with
                    | Error e -> err e
                    | Ok added' ->
                        pump
                            dir
                            options
                            write
                            plan
                            activeSnapshot
                            supply
                            shouldStop
                            allInputs
                            dropTombstones
                            rest
                            (List.rev kept)
                            keptBytes
                            added'
                            (droppedVersions + dropped)
                            (droppedTombstones + tombstones)
                else
                    pump
                        dir
                        options
                        write
                        plan
                        activeSnapshot
                        supply
                        shouldStop
                        allInputs
                        dropTombstones
                        rest
                        chunk'
                        (chunkBytes + keptBytes)
                        added
                        (droppedVersions + dropped)
                        (droppedTombstones + tombstones)

    /// 出力を書き切ってmergeを解放する。
    let private runPump
        (dir: string)
        (options: CompactionOptions)
        (write: WriteOptions)
        (plan: CompactionPlan)
        (activeSnapshot: uint64)
        (supply: FileNumberSupply)
        (shouldStop: unit -> bool)
        (allInputs: FileMetaData list)
        (merge: SstMerge)
        =
        let dropTombstones = plan.OutputLevel >= options.DropTombstonesBelowLevel

        try
            pump dir options write plan activeSnapshot supply shouldStop allInputs dropTombstones merge [] 0L [] 0 0
        finally
            SstMerge.dispose merge

    /// 開いた走査をすべて閉じる。
    let private disposeScans = List.iter SstScan.dispose

    /// 走査リストを配列へ戻す。
    let private scansToArray = List.rev >> List.toArray

    /// 入力ファイルを走査として開く（停止要求時は閉じてNone）。
    [<TailCall>]
    let rec private openInputs
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (shouldStop: unit -> bool)
        (scans: SstScan list)
        (files: FileMetaData list)
        =
        if shouldStop () then
            disposeScans scans
            ret None
        else
            match files with
            | [] -> ret (Some(scansToArray scans))
            | f :: rest ->
                match openScan f with
                | Error e ->
                    disposeScans scans
                    err e
                | Ok scan -> openInputs openScan shouldStop (scan :: scans) rest

    /// 開いた走査からマージを組み立てる（失敗時は全走査を閉じる）。
    let private openMerge (scans: SstScan array) =
        match SstMerge.ofScans scans with
        | Ok merge -> ret merge
        | Error e ->
            scans |> Array.iter SstScan.dispose
            err e

    /// 開いた走査からマージを作って出力を書き切る。
    let private runOpenedScans
        (dir: string)
        (options: CompactionOptions)
        (write: WriteOptions)
        (plan: CompactionPlan)
        (activeSnapshot: uint64)
        (supply: FileNumberSupply)
        (shouldStop: unit -> bool)
        (allInputs: FileMetaData list)
        =
        function
        | Some scans ->
            result {
                let! merge = openMerge scans
                return! runPump dir options write plan activeSnapshot supply shouldStop allInputs merge
            }
        | None -> ret EmptyCompactResult

    /// 選択したレベルのcompactionを実行する。
    let private compactPlan
        (dir: string)
        (version: Version)
        (options: CompactionOptions)
        (write: WriteOptions)
        (plan: CompactionPlan)
        (activeSnapshot: uint64)
        (supply: FileNumberSupply)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (shouldStop: unit -> bool)
        =
        result {
            let! inputs, nextFiles =
                CompactionPolicy.selectInputs version plan.Level options.MaxInputFiles

            let! opened = openInputs openScan shouldStop [] (inputs @ nextFiles)
            return! runOpenedScans dir options write plan activeSnapshot supply shouldStop (inputs @ nextFiles) opened
        }

    /// 1回のLeveled compactionを行う（ストリーミング）。
    /// <remarks>
    /// 入力は全読みしない。各ファイルを `SstScan` で開き、`SstMerge` で1件ずつマージしながら
    /// キー単位でGCし、出力ファイル1本分（`OutputFileTargetBytes` 相当）だけをメモリに持つ。
    /// 出力ファイルはキーの切れ目で切り替えるので、1つのキーの版が複数ファイルに跨らない。
    /// `openScan` はファイルの先頭から読むスキャンを返す（部分読みリーダーを使えばブロック単位で読む）。
    /// MANIFESTの更新と実ファイルの削除は呼び出し側が行う。
    /// </remarks>
    let private runCompact
        (dir: string)
        (version: Version)
        (options: CompactionOptions)
        (write: WriteOptions)
        (activeSnapshot: uint64)
        (supply: FileNumberSupply)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (shouldStop: unit -> bool)
        =
        match CompactionPolicy.pickCompaction options version with
        | Some plan -> compactPlan dir version options write plan activeSnapshot supply openScan shouldStop
        | None -> ret EmptyCompactResult

    /// バックグラウンドcompaction（書き出し設定を指定する）。
    /// ファイル番号は [allocateFileNumber] から取得する。
    /// `shouldStop` がtrueを返したら、作成済みの出力を削除し、
    /// 入力の走査を閉じて空の結果を返す（MANIFESTには何も書かない）。
    let compactWithConfig
        (dir: string)
        (version: Version)
        (options: CompactionOptions)
        (activeSnapshot: uint64)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (allocateFileNumber: unit -> FileNumber)
        (shouldStop: unit -> bool)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        =
        let write =
            {
                Compression = compression
                Sync = sync
                Cache = cache
            }

        runCompact dir version options write activeSnapshot (Allocator allocateFileNumber) openScan shouldStop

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
        let write =
            {
                Compression = compression
                Sync = sync
                Cache = cache
            }

        match choose version isReserved with
        | Some job ->
            if tryReserve job.Inputs then
                let plan =
                    {
                        Level = job.Level
                        OutputLevel = job.OutputLevel
                    }

                let outcome =
                    result {
                        let! opened = openInputs openScan shouldStop [] job.Inputs

                        let! compacted, _ =
                            runOpenedScans
                                dir
                                options
                                write
                                plan
                                activeSnapshot
                                (Allocator allocateFileNumber)
                                shouldStop
                                job.Inputs
                                opened

                        return compacted
                    }

                match outcome with
                | Ok compacted -> ret compacted
                | Error e ->
                    releaseReserved job.Inputs
                    err e
            else
                ret (fst EmptyCompactResult)
        | None -> ret (fst EmptyCompactResult)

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

    /// 同期compaction（書き出し設定を指定する）。
    /// ファイル番号は [nextFileNumber] から1ずつ採番する。
    let internal compactSyncWithConfig
        (dir: string)
        (version: Version)
        (options: CompactionOptions)
        (activeSnapshot: uint64)
        (nextFileNumber: FileNumber)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        =
        let write =
            {
                Compression = compression
                Sync = sync
                Cache = cache
            }

        runCompact dir version options write activeSnapshot (Sequence nextFileNumber) openScan (fun () -> false)
