// ===========================================================================
// OpsJoinMergeSpool — マージ結合の入力状態・等値キーグループの取得と退避。
// 依存: DbError / JoinKeyCodec / MemoryBudget / Op / Schema / SpillSpool / SpillRun / SqlValueCompare / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// マージ結合の共通引数。
type internal MergeJoinContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        Residual: Expr option
    }

/// マージ結合の実行中にモジュール内で回す値。
type internal MergeJoinRun =
    {
        IsLeft: bool
        Context: MergeJoinContext
        RightWidth: int
        Resolve: Prepared
    }

module internal OpsJoinMergeSpool =
    /// マージ結合の入力側の状態。
    /// `MergeStart` はまだ1行も取り出していない入力、`MergeAt` は現在行と続き。
    type internal MergeSide =
        | MergeStart of Op
        | MergeAt of Row * Op
        | MergeDone

    /// Opから次の1行を先読みする。
    let private mergeSideFromOp (op: Op) =
        match Op.next op with
        | OpStep.OpError e -> DbErr e
        | OpStep.OpDone -> DbOk MergeDone
        | OpStep.OpRow(row, rest) -> DbOk(MergeAt(row, rest))

    /// 次の1行を先読みした状態にする。
    let private pullMergeSide =
        function
        | MergeStart op
        | MergeAt(_, op) -> mergeSideFromOp op
        | MergeDone -> DbOk MergeDone

    /// 左側を1行進める固定設定。
    type private AdvanceMergeLeftConfig =
        {
            IsLeft: bool
            Padded: Row -> Row
            Loop: MergeSide -> MergeSide -> Op
            LSide: MergeSide
            RSide: MergeSide
        }

    /// 左側を1行進めるステップ（`Op.ofState` 用）。
    let private advanceMergeLeftStep (configObj: obj) (lrowObj: obj) =
        let config = unbox<AdvanceMergeLeftConfig> configObj
        let lrow = unbox<Row> lrowObj

        match pullMergeSide config.LSide with
        | DbOk lnext ->
            if config.IsLeft then
                OpStep.OpRow(config.Padded lrow, config.Loop lnext config.RSide)
            else
                Op.next (config.Loop lnext config.RSide)
        | DbErr e -> OpStep.OpError e

    /// 左側を1行進める（LEFT JOINなら現在行をNULL拡張して出す）。
    let advanceMergeLeft
        (isLeft: bool)
        (padded: Row -> Row)
        (loop: MergeSide -> MergeSide -> Op)
        (lside: MergeSide)
        (rside: MergeSide)
        (lrow: Row)
        =
        let config =
            {
                IsLeft = isLeft
                Padded = padded
                Loop = loop
                LSide = lside
                RSide = rside
            }

        Op.ofState (box config) (box lrow) advanceMergeLeftStep

    /// 右側を1行進める固定設定。
    type private AdvanceMergeRightConfig =
        {
            Loop: MergeSide -> MergeSide -> Op
            LSide: MergeSide
        }

    /// 右側を1行進めるステップ（`Op.ofState` 用）。
    let private advanceMergeRightStep (configObj: obj) (rsideObj: obj) =
        let config = unbox<AdvanceMergeRightConfig> configObj
        let rside = unbox<MergeSide> rsideObj

        match pullMergeSide rside with
        | DbOk rnext -> Op.next (config.Loop config.LSide rnext)
        | DbErr e -> OpStep.OpError e

    /// 右側を1行進める。
    let private advanceMergeRight (loop: MergeSide -> MergeSide -> Op) (lside: MergeSide) (rside: MergeSide) =
        let config = { Loop = loop; LSide = lside }
        Op.ofState (box config) (box rside) advanceMergeRightStep

    /// 先頭行の概算バイト数。
    let private firstRowBytesOf (first: Row) =
        int64 (ValueCodec.managedRowBytes first) + ValueCodec.RowOverheadBytes

    /// 結合キーの比較（NULLは呼び出し側で除く）。
    /// キー配列を作らずに、行とキー列位置から直接比較する。
    [<TailCall>]
    let rec private compareKeyVectors (i: int) (leftKeys: int array) (left: Row) (rightKeys: int array) (right: Row) =
        if i >= leftKeys.Length then
            DbOk 0
        else
            match SqlValueCompare.compareValuesV left.[leftKeys.[i]] right.[rightKeys.[i]] with
            | DbOk 0 -> compareKeyVectors (i + 1) leftKeys left rightKeys right
            | DbOk c -> DbOk c
            | DbErr e -> DbErr e

    /// 先頭行と同じ結合キーかどうかを比較する。
    let private mergeSameKey (keys: int array) (first: Row) (row: Row) =
        match compareKeyVectors 0 keys first keys row with
        | DbOk 0 -> ret true
        | DbOk _ -> ret false
        | DbErr e -> err e

    /// メモリ内に同じキーの行を集める。
    [<TailCall>]
    let rec private mergeFill
        (run: MergeJoinRun)
        (keys: int array)
        (first: Row)
        (buf: Row list)
        (bufBytes: int64)
        (current: MergeSide)
        =
        match pullMergeSide current with
        | DbOk MergeDone -> ret (List.rev buf, None, MergeDone)
        | DbOk(MergeStart _) -> DbError.internalError "merge join: 入力状態が不正です" |> err
        | DbOk(MergeAt(row, _) as next) ->
            match mergeSameKey keys first row with
            | Ok true ->
                let size = int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

                if MemoryBudget.exceeded (run.Context.Budget.Work, bufBytes + size) then
                    ret (List.rev buf, Some row, next)
                else
                    mergeFill run keys first (row :: buf) (bufBytes + size) next
            | Ok false -> ret (List.rev buf, None, next)
            | Error e -> err e
        | DbErr e -> err e

    /// 退避先のrun path。
    let private spillPathOf (run: MergeJoinRun) =
        SpillRun.runPath run.Context.Budget.Directory (System.Guid.NewGuid().ToString "N") 0

    /// 退避ファイルへ行をすべて書き出す。
    [<TailCall>]
    let rec private mergeWriteAll (sink: Sink) (rest: Row list) =
        match rest with
        | [] -> ret ()
        | r :: tail ->
            match SpillRun.writeRow r sink with
            | Ok() -> mergeWriteAll sink tail
            | x -> x

    /// バッファと残りを退避ファイルへ流し、書き込んだ行数を返す。
    let private writeSpilledGroupOf (sink: Sink) (path: string) (rows: Row list) =
        match mergeWriteAll sink rows with
        | Ok() -> ret rows.Length
        | Error e ->
            SpillRun.closeSink sink
            SpillRun.unlink path
            err e

    /// 残りの同じキー行を退避ファイルへ流す。
    [<TailCall>]
    let rec private mergeDrain (keys: int array) (sink: Sink) (first: Row) (count: int) (current: MergeSide) =
        match pullMergeSide current with
        | DbOk MergeDone -> ret (count, MergeDone)
        | DbOk(MergeStart _) -> DbError.internalError "merge join: 入力状態が不正です" |> err
        | DbOk(MergeAt(row, _) as next) ->
            match mergeSameKey keys first row with
            | Ok true ->
                match SpillRun.writeRow row sink with
                | Ok() -> mergeDrain keys sink first (count + 1) next
                | Error e -> err e
            | Ok false -> ret (count, next)
            | Error e -> err e
        | DbErr e -> err e

    /// 残りの同じキー行を退避し、Sinkを閉じてDisk spoolを登録する。
    let private finishSpilledGroupOf
        (run: MergeJoinRun)
        (keys: int array)
        (sink: Sink)
        (path: string)
        (first: Row)
        (bufferedCount: int)
        (next: MergeSide)
        =
        match mergeDrain keys sink first bufferedCount next with
        | Ok(count, next') ->
            match SpillRun.closeSinkResult sink with
            | Ok() ->
                let spool = RowSpool.Disk([ path ], count, -1L)
                SpillSpool.registerSpool run.Context.Budget.Scope spool
                ret (spool, next')
            | Error e ->
                SpillRun.unlink path
                err e
        | Error e ->
            SpillRun.closeSink sink
            SpillRun.unlink path
            err e

    /// 等値キーの行をまとめて取り出す（入力はキー昇順）。
    /// 返り値は (グループの行, グループの次の行を含む状態)。
    /// グループも上限つきで退避する（`RowSpool`）。
    let private takeMergeGroup (run: MergeJoinRun) (keys: int array) =
        function
        | MergeStart _
        | MergeDone as side -> ret (RowSpool.Memory [||], side)
        | MergeAt(first, _) as side ->
            mergeFill run keys first [ first ] (firstRowBytesOf first) side
            >>= fun (rows, pendingOpt, next) ->
                match pendingOpt with
                | Some pending ->
                    let path = spillPathOf run

                    SpillRun.openSink path
                    >>= fun sink ->
                        let buffered = rows @ [ pending ]

                        writeSpilledGroupOf sink path buffered
                        >>= fun written -> finishSpilledGroupOf run keys sink path first written next
                | None -> ret (RowSpool.Memory(List.toArray rows), next)

    /// キーが等しい行のグループを両側から取り出して交叉結合へ渡す。
    let private emitMergeGroup
        (run: MergeJoinRun)
        (emitGroup: RowSpool -> RowSpool -> MergeSide -> MergeSide -> Op)
        (lside: MergeSide)
        (rside: MergeSide)
        =
        match takeMergeGroup run run.Context.LeftKeys lside with
        | Ok(lgroup, lnext) ->
            match takeMergeGroup run run.Context.RightKeys rside with
            | Ok(rgroup, rnext) -> emitGroup lgroup rgroup lnext rnext
            | Error e -> Op.error e
        | Error e -> Op.error e

    /// 両側に現在行があるときの1ステップ（NULLキー・大小・等値を振り分ける）。
    let stepMerge
        (run: MergeJoinRun)
        (padded: Row -> Row)
        (emitGroup: RowSpool -> RowSpool -> MergeSide -> MergeSide -> Op)
        (loop: MergeSide -> MergeSide -> Op)
        (lside: MergeSide)
        (rside: MergeSide)
        (lrow: Row)
        (rrow: Row)
        =
        if JoinKeyCodec.hasNullKey lrow run.Context.LeftKeys then
            advanceMergeLeft run.IsLeft padded loop lside rside lrow
        elif JoinKeyCodec.hasNullKey rrow run.Context.RightKeys then
            advanceMergeRight loop lside rside
        else
            match compareKeyVectors 0 run.Context.LeftKeys lrow run.Context.RightKeys rrow with
            | DbOk c when c < 0 -> advanceMergeLeft run.IsLeft padded loop lside rside lrow
            | DbOk c when c > 0 -> advanceMergeRight loop lside rside
            | DbOk _ -> emitMergeGroup run emitGroup lside rside
            | DbErr e -> Op.error e

    /// まだ1行も取り出していなければ、先頭行を先読みする。
    let private ensureMergeSide (side: MergeSide) =
        match side with
        | MergeStart _ -> pullMergeSide side
        | _ -> DbOk side

    /// 開始状態の側を1行先読みする固定設定。
    type private AdvanceMergeSideConfig = { Next: MergeSide -> Op }

    /// 開始状態の側を1行先読みして次へ進むステップ（`Op.ofState` 用）。
    let private advanceMergeSideStep (configObj: obj) (sideObj: obj) =
        let config = unbox<AdvanceMergeSideConfig> configObj
        let side = unbox<MergeSide> sideObj

        match ensureMergeSide side with
        | DbOk advanced -> Op.next (config.Next advanced)
        | DbErr e -> OpStep.OpError e

    /// 開始状態の側を1行先読みして次へ進む。
    let advanceMergeSide (next: MergeSide -> Op) (side: MergeSide) =
        Op.ofState (box { Next = next }) (box side) advanceMergeSideStep

    /// マージ結合で残った入力を捨てるOp。
    let mergeDrainOp =
        function
        | MergeStart op
        | MergeAt(_, op) -> Op.filter (fun _ -> DbOk false) op
        | MergeDone -> Op.Empty

    /// 両側のspoolを台帳から外して削除する。
    let forgetSpoolsOf (run: MergeJoinRun) (lspool: RowSpool) (rspool: RowSpool) =
        SpillSpool.forgetSpool run.Context.Budget.Scope lspool
        SpillSpool.deleteSpool lspool
        SpillSpool.forgetSpool run.Context.Budget.Scope rspool
        SpillSpool.deleteSpool rspool

    /// 1組の左右行を残差述語で照合し、一致なら結合行を作る。
    let mergeJoinPairOf (run: MergeJoinRun) (lrow: Row) (rrow: Row) =
        match JoinKeyCodec.residualMatches run.Resolve lrow rrow run.Context.Residual with
        | DbOk true -> DbOk(Some(Array.append lrow rrow))
        | DbOk false -> DbOk None
        | DbErr e -> DbErr e

    /// LEFT JOINで一致しなかった左行を右幅までNULL拡張する。
    let mergeJoinPaddedOf (run: MergeJoinRun) (lrow: Row) =
        JoinKeyCodec.padWithNulls lrow run.RightWidth
