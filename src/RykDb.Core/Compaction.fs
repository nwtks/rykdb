// ===========================================================================
// Compaction — Leveled compactionと不要バージョンの回収（GC）。
//
// L0はキー域が重なる複数ファイル、L1以降は「1ファイル = 1キー域」。
// 1回のcompaction: 入力選択 →
// 入力をブロック単位でストリーミングmerge（`SstMerge`）→
// gc（同一キーはactive snapshotより新しい版と、そのsnapshotから見える最新1版を残し、それより古い版を捨てる）→
// 出力を次レベル（最下位L6では同じL6）に書き、MANIFESTに記録してから入力を削除する。
// 入力全体はメモリに載せない（ファイルごとの現在ブロック + 出力ファイル1本分だけ）。
// ===========================================================================

namespace RykDb.Core

/// レベルごとの容量上限（バイト）。
type internal CompactionOptions =
    {
        /// 各レベルの上限。L1からL6まで10倍ずつ。
        MaxLevelBytes: int64 array
        /// L0のファイル数がこの数以上になったらL0 → L1のcompactionを行う
        L0CompactionTrigger: int
        /// 1回のcompactionでseedとするファイル数の目安（重なり閉包により超えうる）
        MaxInputFiles: int
        /// 出力SSTableファイルの目標バイト数（概算値で近似するため厳密ではない）
        OutputFileTargetBytes: int64
        /// このレベル以下（最下位側）へ降ろすcompactionでtombstoneを消すか（既定値 = 最下位）
        /// <remarks>
        /// 最下位以外を指定すると、上位レベルに残る旧版を確認せずにtombstoneを落としてデータが復活し得る
        /// （LevelDBのIsBaseLevelForKey相当の検査がないため）。
        /// 変更する場合は入力選択に上位レベルの重なり検査を追加すること。
        /// </remarks>
        DropTombstonesBelowLevel: int
        /// Bloom filterの誤検出率
        BloomFalsePositiveRate: float
    }

module internal CompactionOptions =
    /// L0からL1へcompactionするファイル数の既定値。
    [<Literal>]
    let private DefaultL0CompactionTrigger = 4

    /// 1回のcompactionでseedとするファイル数の既定値。
    [<Literal>]
    let private DefaultMaxInputFiles = 32

    /// 既定値。
    /// L0はファイル数がL0CompactionTriggerに達したらL1へcompactionする。
    let Defaults =
        let mib = 1024L * 1024L

        let limits =
            [|
                0L
                10L * mib
                100L * mib
                1024L * mib
                10240L * mib
                102400L * mib
                1048576L * mib
            |]

        {
            MaxLevelBytes = limits
            L0CompactionTrigger = DefaultL0CompactionTrigger
            MaxInputFiles = DefaultMaxInputFiles
            OutputFileTargetBytes = 4L * mib
            DropTombstonesBelowLevel = Levels.Max
            BloomFalsePositiveRate = BloomFilter.DefaultFalsePositiveRate
        }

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

/// 並列compaction用の1ジョブ。
type internal CompactionJob =
    {
        Level: int
        OutputLevel: int
        Inputs: FileMetaData list
    }

module internal Compaction =
    /// L0の超過度（ファイル数）。
    let private l0ExcessRatio (options: CompactionOptions) (count: int) =
        let trigger = options.L0CompactionTrigger

        if trigger <= 0 then
            if count = 0 then 0.0 else System.Double.PositiveInfinity
        else
            float count / float trigger

    /// L1以降の超過度（バイト数）。
    let private levelExcessRatio (options: CompactionOptions) (level: int) (files: FileMetaData array) =
        let limit = options.MaxLevelBytes.[level]

        if limit <= 0L then
            if Array.isEmpty files then
                0.0
            else
                System.Double.PositiveInfinity
        else
            float (files |> Array.sumBy _.Size) / float limit

    /// レベルごとの超過度（1未満なら未超過）。
    /// L0はファイル数、L1以降はバイト数で測る。単位が違うので比で比較する。
    let private excessRatio (options: CompactionOptions) (v: Version) (level: int) =
        if level = 0 then
            l0ExcessRatio options v.Files.[0].Length
        else
            levelExcessRatio options level v.Files.[level]

    /// 現在の最良候補より超過していれば更新する。
    let private betterLevelOf (options: CompactionOptions) (v: Version) best level =
        let ratio = excessRatio options v level

        if ratio < 1.0 then
            best
        else
            match best with
            | Some(_, prevRatio) when prevRatio >= ratio -> best
            | _ -> Some(level, ratio)

    /// 最も超過しているレベルを選ぶ（同点なら小さいレベルを優先）。
    /// 最小レベル固定だとL0が常に閾値超えのときL1以降が飢餓する。
    let private findCompactionLevel (options: CompactionOptions) (v: Version) =
        [ 0 .. Levels.Max ]
        |> List.fold (betterLevelOf options v) None
        |> Option.map fst

    /// コンパクションの候補。
    type private CompactionPlan =
        {
            /// 入力となるレベル
            Level: int
            /// 出力を置くレベル
            OutputLevel: int
        }

    /// 次にcompactionするレベルを選ぶ。
    let private pickCompaction (options: CompactionOptions) (v: Version) =
        match findCompactionLevel options v with
        | None -> None
        | Some level ->
            Some
                {
                    Level = level
                    OutputLevel = min (level + 1) Levels.Max
                }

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
                    | Ok None -> ret (gatheredOf m state)
                    | Ok(Some(nxt, rest)) ->
                        gatherGroup shouldStop activeSnapshot newest rest (gcStep activeSnapshot newest state nxt)
                    | Error e -> err e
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
            | Ok None -> ret NextGroupDone
            | Ok(Some(newest, afterNewest)) ->
                match gatherGroup shouldStop activeSnapshot newest afterNewest struct ([], 0, false) with
                | Ok GatherStopped -> ret NextGroupStopped
                | Ok(Gathered(rest, keptOlder, dropped)) ->
                    let kept, droppedTombstones = keptGroupOf dropTombstones keptOlder newest
                    ret (NextGroup(kept, dropped, droppedTombstones, rest))
                | Error e -> err e
            | Error e -> err e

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
        | Error e ->
            deleteCompactOutputs dir added
            err e
        | Ok meta -> Ok(appendMeta added meta)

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

    /// ファイルがキー範囲と重なるか。
    let private inRange (minKey: byte array) (maxKey: byte array) (f: FileMetaData) =
        Bytes.compare f.Largest minKey >= 0 && Bytes.compare f.Smallest maxKey <= 0

    /// ファイルのキー範囲を現在の境界へ広げる。
    let private widen (mn: byte array, mx: byte array) (f: FileMetaData) =
        let mn' = if Bytes.compare f.Smallest mn <= 0 then f.Smallest else mn
        let mx' = if Bytes.compare f.Largest mx >= 0 then f.Largest else mx
        mn', mx'

    /// ファイル列のキー範囲を求める（空ならCorruptionError）。
    let private boundsOf (files: FileMetaData array) =
        match Array.tryHead files with
        | None -> err (DbError.corruption "compactionの入力ファイルが空です（MANIFESTのキー範囲が不正）")
        | Some first -> ret (files |> Array.fold widen (first.Smallest, first.Largest))

    /// キー範囲と重なるファイルだけを残す。
    let private filesInRange (minKey: byte array) (maxKey: byte array) (files: FileMetaData array) =
        files |> Array.filter (inRange minKey maxKey)

    /// 境界が動かなければ打ち切り。
    let private boundsUnchanged
        (minBound: byte array)
        (maxBound: byte array)
        (minKey: byte array)
        (maxKey: byte array)
        =
        Bytes.compare minKey minBound = 0 && Bytes.compare maxKey maxBound = 0

    /// 境界が動かなくなるまで入力ファイルを広げる。
    [<TailCall>]
    let rec private expand
        (current: FileMetaData array)
        (next: FileMetaData array)
        (minBound: byte array)
        (maxBound: byte array)
        =
        let inputs = filesInRange minBound maxBound current
        let nextFiles = filesInRange minBound maxBound next
        let found = Array.append inputs nextFiles

        match boundsOf found with
        | Ok(minKey', maxKey') ->
            if boundsUnchanged minBound maxBound minKey' maxKey' then
                ret (inputs |> Array.toList, nextFiles |> Array.toList)
            else
                expand current next minKey' maxKey'
        | Error e -> err e

    /// 出力先レベルのファイルを返す（最下位なら空）。
    let private nextLevelFilesOf (version: Version) (level: int) =
        let nextLevel = level + 1

        if nextLevel > Levels.Max then
            [||]
        else
            Version.filesAt nextLevel version

    /// 指定レベルのcompaction入力を選ぶ。
    let private selectInputs (version: Version) (level: int) (maxFiles: int) =
        let current = Version.filesAt level version
        let seed = current |> Array.toList |> List.truncate maxFiles

        match seed with
        | [] -> ret ([], [])
        | _ ->
            Array.ofList seed
            |> boundsOf
            >>= fun (minBound, maxBound) -> expand current (nextLevelFilesOf version level) minBound maxBound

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
        | None -> ret EmptyCompactResult
        | Some scans ->
            result {
                let! merge = openMerge scans
                return! runPump dir options write plan activeSnapshot supply shouldStop allInputs merge
            }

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
            let! inputs, nextFiles = selectInputs version plan.Level options.MaxInputFiles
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
        match pickCompaction options version with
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

    /// 空のcompaction結果（公開用）。
    let emptyResult = fst EmptyCompactResult

    /// 予約済みファイルを除いたVersionから次のジョブを選ぶ（無ければNone）。
    /// 予約済みファイルを除くことで、並列workerが同じ入力や同じキー範囲を選ばないようにする。
    let chooseJob (options: CompactionOptions) (version: Version) (isReserved: FileNumber -> bool) =
        let available =
            { version with
                Files =
                    version.Files
                    |> Array.map (fun files -> files |> Array.filter (fun f -> not (isReserved f.FileNumber)))
            }

        match pickCompaction options available with
        | None -> None
        | Some plan ->
            match selectInputs available plan.Level options.MaxInputFiles with
            | Ok(inputs, nextFiles) ->
                Some
                    {
                        Level = plan.Level
                        OutputLevel = plan.OutputLevel
                        Inputs = inputs @ nextFiles
                    }
            | Error _ -> None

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
        let write =
            {
                Compression = compression
                Sync = sync
                Cache = cache
            }

        match chooseJob options version isReserved with
        | None -> ret emptyResult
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
                ret emptyResult

    /// 同期compaction（書き出し設定を指定する）。
    /// ファイル番号は [nextFileNumber] から1ずつ採番する。
    let compactSyncWithConfig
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
