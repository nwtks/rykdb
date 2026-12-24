// ===========================================================================
// CompactionPolicy — レベル選択・入力選択・ジョブ選択。
// 依存: BloomFilter / Bytes / DbError / Levels / Version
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

/// 並列compaction用の1ジョブ。
type internal CompactionJob =
    {
        Level: int
        OutputLevel: int
        Inputs: FileMetaData list
    }

/// コンパクションの候補。
type internal CompactionPlan =
    {
        /// 入力となるレベル
        Level: int
        /// 出力を置くレベル
        OutputLevel: int
    }

module internal CompactionPolicy =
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

    /// 次にcompactionするレベルを選ぶ。
    let pickCompaction (options: CompactionOptions) (v: Version) =
        findCompactionLevel options v
        |> Option.map (fun level ->
            {
                Level = level
                OutputLevel = min (level + 1) Levels.Max
            })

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
        | Some first -> ret (files |> Array.fold widen (first.Smallest, first.Largest))
        | None -> DbError.corruption "compactionの入力ファイルが空です（MANIFESTのキー範囲が不正）" |> err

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
    let selectInputs (version: Version) (level: int) (maxFiles: int) =
        let current = Version.filesAt level version
        let seed = current |> Array.toList |> List.truncate maxFiles

        match seed with
        | [] -> ret ([], [])
        | _ ->
            Array.ofList seed
            |> boundsOf
            >>= fun (minBound, maxBound) -> expand current (nextLevelFilesOf version level) minBound maxBound

    /// 予約済みファイルを除いたVersionから次のジョブを選ぶ（無ければNone）。
    /// 予約済みファイルを除くことで、並列workerが同じ入力や同じキー範囲を選ばないようにする。
    let chooseJob (options: CompactionOptions) (version: Version) (isReserved: FileNumber -> bool) =
        let available =
            { version with
                Files =
                    version.Files
                    |> Array.map (fun files -> files |> Array.filter (fun f -> not (isReserved f.FileNumber)))
            }

        pickCompaction options available
        |> Option.bind (fun plan ->
            selectInputs available plan.Level options.MaxInputFiles
            |> Result.toOption
            |> Option.map (fun (inputs, nextFiles) ->
                {
                    Level = plan.Level
                    OutputLevel = plan.OutputLevel
                    Inputs = inputs @ nextFiles
                }))

    /// 強制compactionの候補を選ぶ（VACUUM用）。
    /// 閾値に関係なく、選べるファイルがある最も上のレベルを選ぶ。
    /// 最下位（L6）しか残っていない場合はL6を自己compactionし、
    /// 古い版とtombstoneを回収する。
    /// `isReserved` はレベルとファイル番号を受け取り、選んではいけないファイルを表す
    /// （VACUUMは同じ実行で作った最下位の出力を飛ばす）。
    let chooseForceJob (options: CompactionOptions) (version: Version) (isReserved: int -> FileNumber -> bool) =
        let available =
            { version with
                Files =
                    version.Files
                    |> Array.mapi (fun level files ->
                        files |> Array.filter (fun f -> not (isReserved level f.FileNumber)))
            }

        [ 0 .. Levels.Max ]
        |> List.tryFind (fun level -> not (Array.isEmpty available.Files.[level]))
        |> Option.bind (fun level ->
            selectInputs available level options.MaxInputFiles
            |> Result.toOption
            |> Option.map (fun (inputs, nextFiles) ->
                {
                    Level = level
                    OutputLevel = min (level + 1) Levels.Max
                    Inputs = inputs @ nextFiles
                }))

    /// 強制compactionの対象ファイルがあるか（VACUUM用）。
    /// 予約済みかどうかは見ない（worker実行中に即終わらないため）。
    /// `skip` は同じVACUUM実行で作った最下位の出力を除くための判定である。
    let hasForceJob (version: Version) (skip: int -> FileNumber -> bool) =
        [ 0 .. Levels.Max ]
        |> List.exists (fun level -> version.Files.[level] |> Array.exists (fun f -> not (skip level f.FileNumber)))
