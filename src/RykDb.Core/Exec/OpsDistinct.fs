// ===========================================================================
// OpsDistinct — DISTINCT。
// 依存: Bytes / DbError / DbResult / ExtSort / KeyBuilder / MemoryBudget / Op / SpillGroup / SpillRun / SqlValue / SqlValueCompare / ValueCodec
// ===========================================================================

namespace RykDb.Core

module internal OpsDistinct =
    /// パーティション状態（キー + 畳んだ行）の辞書エントリ1件あたりの上乗せ。
    [<Literal>]
    let private PartitionStateOverheadBytes = 64L

    /// DISTINCTの符号化キー。
    let private distinctEncode (row: Row) =
        match KeyBuilder.ofValues (Array.map SqlValueCompare.keyNormalize row) with
        | Ok key -> DbOk key
        | Error e -> DbErr e

    /// 退避済みキーのマーカー行を作る。
    let private distinctMarkerRowOf (k: byte array) =
        [| SqlValue.Blob k; SqlValue.Int System.Int64.MinValue |]

    /// 退避済みキーのマーカー行を1つ書き出す。
    let private distinctMarker (writer: PartitionWriter) (k: byte array) =
        writer.Write(SpillPartition.partitionOfKey 0UL k, distinctMarkerRowOf k)

    /// 退避済みキーのマーカーをすべて書き出す。
    let private distinctWriteMarkers (writer: PartitionWriter) (seen: System.Collections.Generic.HashSet<byte array>) =
        (ret (), seen)
        ||> Seq.fold (fun acc k -> acc >>= fun () -> distinctMarker writer k)

    /// DISTINCTの退避行に連番を付ける。
    let private distinctFrame (s: int64) (r: Row) = Array.append [| SqlValue.Int s |] r

    /// 現在行と残りをパーティションへ書き出す。
    let private distinctWriteExternal
        (writer: PartitionWriter)
        (seen: System.Collections.Generic.HashSet<byte array>)
        (seq: int64)
        (row: Row)
        (key: byte array)
        (rest: Op)
        =
        distinctWriteMarkers writer seen
        >>= fun () -> writer.Write(SpillPartition.partitionOfKey 0UL key, distinctFrame seq row)
        >>= fun () ->
            SpillPartition.fillPartitions writer (distinctEncode >> DbResult.toResult) distinctFrame (seq + 1L) rest

    /// 書き込み失敗時に退避ライターを破棄する。
    let private distinctAbandon (writer: PartitionWriter) (e: DbError) =
        writer.Abandon()
        err e

    /// 退避ライターを閉じる（失敗時は破棄）。
    let private distinctCloseWriter (writer: PartitionWriter) =
        match writer.Close() with
        | Ok() -> ret ()
        | Error e -> distinctAbandon writer e

    /// DISTINCTの退避行から本体の行を取り出す。
    let private distinctRowOfFrame (f: Row) = Array.sub f 1 (f.Length - 1)

    /// DISTINCTの退避行からキーを取り出す。
    let private distinctKeyOfFrame (f: Row) =
        match f.[0] with
        | SqlValue.Blob b -> ret b
        | SqlValue.Int _ -> distinctRowOfFrame f |> distinctEncode |> DbResult.toResult
        | _ -> DbError.internalError "DISTINCTの退避行が不正です" |> err

    /// DISTINCTのパーティション状態の初期値。
    let private distinctSeed () =
        struct (System.Int64.MaxValue, Array.empty<SqlValue>)

    /// 退避済みキーのマーカーを畳み込む。
    let private distinctAddMarker () =
        ret struct (System.Int64.MinValue, [||])

    /// 連番付きの行を畳み込み、最小連番だけを残す。
    let private distinctAddFrame struct (best: int64, bestRow: Row) (s: int64) (r: Row) =
        if s < best then
            ret struct (s, r)
        else
            ret struct (best, bestRow)

    /// DISTINCTのパーティション状態に1行を畳み込む。
    let private distinctAddOne struct (best: int64, bestRow: Row) (f: Row) =
        match f.[0] with
        | SqlValue.Blob _ -> distinctAddMarker ()
        | SqlValue.Int s -> distinctAddFrame struct (best, bestRow) s (distinctRowOfFrame f)
        | _ -> DbError.internalError "DISTINCTの退避行が不正です" |> err

    /// DISTINCTのパーティション状態のバイト数。
    let private distinctStateBytes struct (_, r: Row) =
        int64 (ValueCodec.managedRowBytes r) + PartitionStateOverheadBytes

    /// DISTINCTのパーティション状態を出力行へ変換する。
    let private distinctEmitOne struct (best: int64, r: Row) =
        if best = System.Int64.MinValue then
            ret None
        else
            ret (Some(distinctFrame best r))

    /// DISTINCTの退避行を連番で比較する。
    let private compareDistinctSeq (a: Row) (b: Row) =
        match a.[0], b.[0] with
        | SqlValue.Int x, SqlValue.Int y -> compare x y
        | _ -> 0

    /// 退避パーティションをキーごとに畳み込む。
    let private distinctGroupExternal (budget: MemoryBudget) (stamp: string) (writer: PartitionWriter) =
        SpillGroup.groupPartitions
            budget
            stamp
            distinctKeyOfFrame
            distinctSeed
            distinctAddOne
            distinctStateBytes
            distinctEmitOne
            []
            (writer.Paths |> Array.toList)

    /// 畳み込んだ退避行を連番順へ並べ、連番列を落とす。
    let private distinctSortFrames (budget: MemoryBudget) (rows: Op) =
        ExtSort.sortRowsWithLimit budget () (fun () _ -> DbOk()) compareDistinctSeq None rows
        |> Result.map (Op.map (fun f -> DbOk(distinctRowOfFrame f)))

    /// メモリ上限を超えた分をパーティションへ退避してグループ化する。
    let private distinctExternalize
        (budget: MemoryBudget)
        (seen: System.Collections.Generic.HashSet<byte array>)
        (seq: int64)
        (row: Row)
        (key: byte array)
        (rest: Op)
        =
        let stamp = System.Guid.NewGuid().ToString "N"

        SpillPartition.openPartitions budget.Directory stamp 0 SpillPartition.Partitions
        >>= fun writer ->
            match distinctWriteExternal writer seen seq row key rest with
            | Ok _ ->
                match distinctCloseWriter writer with
                | Ok() -> distinctGroupExternal budget stamp writer >>= distinctSortFrames budget
                | Error e -> err e
            | Error e -> distinctAbandon writer e

    /// 行の概算バイト数。
    let private distinctRowSizeOf (row: Row) =
        int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

    /// 使用バイト数が上限を超えるか。
    let private distinctExceeded (budget: MemoryBudget) (used: int64) (size: int64) =
        MemoryBudget.exceeded (budget.Work, used + size)

    /// 新規キーを登録して使用量と連番を進める。
    let private distinctAdvance
        (seen: System.Collections.Generic.HashSet<byte array>)
        (key: byte array)
        (used: int64)
        (seq: int64)
        (size: int64)
        =
        seen.Add key |> ignore
        used + size, seq + 1L

    /// DISTINCTのプローブ設定（呼び出し中は不変）。
    type private DistinctProbeConfig =
        {
            Budget: MemoryBudget
            Seen: System.Collections.Generic.HashSet<byte array>
        }

    /// DISTINCTのプローブ状態。
    type private DistinctProbeState = { Used: int64; Seq: int64; Cur: Op }

    /// DISTINCTのプローブ1ステップ（`Op.ofState` 用）。
    /// <remarks>
    /// 継続として自分自身を `Op.ofState` に渡すため `[<TailCall>]` は付けられない。
    /// 重複行の読み飛ばしは末尾再帰で行う。
    /// </remarks>
    let rec private distinctProbeStep (configObj: obj) (stateObj: obj) =
        let config = unbox<DistinctProbeConfig> configObj
        let state = unbox<DistinctProbeState> stateObj
        let budget = config.Budget
        let seen = config.Seen

        match Op.next state.Cur with
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpRow(row, nxt) ->
            match distinctEncode row with
            | DbOk key ->
                if seen.Contains key then
                    distinctProbeStep configObj (box { state with Cur = nxt })
                else
                    let size = distinctRowSizeOf row

                    if distinctExceeded budget state.Used size then
                        match distinctExternalize budget seen state.Seq row key nxt with
                        | Ok op -> Op.next op
                        | Error e -> OpStep.OpError e
                    else
                        let used', seq' = distinctAdvance seen key state.Used state.Seq size

                        OpStep.OpRow(
                            row,
                            Op.ofState configObj (box { Used = used'; Seq = seq'; Cur = nxt }) distinctProbeStep
                        )
            | DbErr e -> OpStep.OpError e

    /// 呼び出しごとの新規キー集合を作る。
    let private distinctNewSeen () =
        System.Collections.Generic.HashSet<byte array> HashIdentity.Structural

    /// 重複除去。
    /// 最初に現れた順序を保つ（SQLのDISTINCT）。
    /// <remarks>
    /// 上限内は符号化キーの `HashSet` でストリーミングし、
    /// 超えたら (連番, 行) をパーティションへ退避し、
    /// キーごとに最小連番の行だけを残して連番順に並べ直す（出現順を保つ）。
    /// 既に出した行はマーカー（`Blob` キー + `Int64.MinValue`）で伝える。
    /// `seen` は呼び出しごとに作る（クエリ間で共有すると後続クエリの行まで重複扱いになる）。
    /// 状態は `Op.ofState` の共有ステップで1行ずつ進む。
    /// </remarks>
    let distinct (budget: MemoryBudget) (src: Op) =
        let config =
            {
                Budget = budget
                Seen = distinctNewSeen ()
            }

        Op.ofState (box config) (box { Used = 0L; Seq = 0L; Cur = src }) distinctProbeStep

    /// 順序付き入力の状態。
    type private DistinctOrderedState =
        { Previous: byte array option; Cur: Op }

    /// 順序付き入力の1ステップ（`Op.ofState` 用）。
    /// <remarks>
    /// 継続として自分自身を `Op.ofState` に渡すため `[<TailCall>]` は付けられない。
    /// 重複行の読み飛ばしは末尾再帰で行う。
    /// </remarks>
    let rec private distinctOrderedStep (_: obj) (stateObj: obj) =
        let state = unbox<DistinctOrderedState> stateObj

        match Op.next state.Cur with
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpRow(row, nxt) ->
            match distinctEncode row with
            | DbOk key ->
                let nextState = { Previous = Some key; Cur = nxt }

                match state.Previous with
                | Some p when Bytes.compare p key = 0 -> distinctOrderedStep (box ()) (box nextState)
                | _ -> OpStep.OpRow(row, Op.ofState (box ()) (box nextState) distinctOrderedStep)
            | DbErr e -> OpStep.OpError e

    /// 順序付き入力の重複除去。
    let distinctOrdered (src: Op) =
        Op.ofState (box ()) (box { Previous = None; Cur = src }) distinctOrderedStep
