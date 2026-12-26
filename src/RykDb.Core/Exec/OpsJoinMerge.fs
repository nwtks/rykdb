// ===========================================================================
// OpsJoinMerge — マージ結合。
// 依存: DbError / EvalPrepare / JoinKeyCodec / MemoryBudget / Op / Schema / SpillSpool / SpillRun / SqlValueCompare / ValueCodec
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
type private MergeJoinRun =
    {
        IsLeft: bool
        Context: MergeJoinContext
        RightWidth: int
        Resolve: Prepared
    }

module internal OpsJoinMerge =
    /// マージ結合の入力側の状態。
    /// `MergeStart` はまだ1行も取り出していない入力、`MergeAt` は現在行と続き。
    type private MergeSide =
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

    /// 左側を1行進める（LEFT JOINなら現在行をNULL拡張して出す）。
    let private advanceMergeLeft
        (isLeft: bool)
        (padded: Row -> Row)
        (loop: MergeSide -> MergeSide -> Op)
        (lside: MergeSide)
        (rside: MergeSide)
        (lrow: Row)
        =
        Op.compute (fun () ->
            match pullMergeSide lside with
            | DbErr e -> OpStep.OpError e
            | DbOk lnext ->
                if isLeft then
                    OpStep.OpRow(padded lrow, loop lnext rside)
                else
                    Op.next (loop lnext rside))

    /// 右側を1行進める。
    let private advanceMergeRight (loop: MergeSide -> MergeSide -> Op) (lside: MergeSide) (rside: MergeSide) =
        Op.compute (fun () ->
            match pullMergeSide rside with
            | DbErr e -> OpStep.OpError e
            | DbOk rnext -> Op.next (loop lside rnext))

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
            | DbErr e -> DbErr e
            | DbOk 0 -> compareKeyVectors (i + 1) leftKeys left rightKeys right
            | DbOk c -> DbOk c

    /// 先頭行と同じ結合キーかどうかを比較する。
    let private mergeSameKey (keys: int array) (first: Row) (row: Row) =
        match compareKeyVectors 0 keys first keys row with
        | DbErr e -> err e
        | DbOk 0 -> ret true
        | DbOk _ -> ret false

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
        | DbErr e -> err e
        | DbOk MergeDone -> ret (List.rev buf, None, MergeDone)
        | DbOk(MergeStart _) -> err (DbError.internalError "merge join: 入力状態が不正です")
        | DbOk(MergeAt(row, _) as next) ->
            match mergeSameKey keys first row with
            | Ok false -> ret (List.rev buf, None, next)
            | Ok true ->
                let size = int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

                if MemoryBudget.exceeded (run.Context.Budget.Work, bufBytes + size) then
                    ret (List.rev buf, Some row, next)
                else
                    mergeFill run keys first (row :: buf) (bufBytes + size) next
            | Error e -> err e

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

    /// バッファと残りを退避ファイルへ流す。
    let private writeSpilledGroupOf (sink: Sink) (path: string) (rows: Row list) =
        match mergeWriteAll sink rows with
        | Error e ->
            SpillRun.closeSink sink
            SpillRun.unlink path
            err e
        | Ok() -> ret ()

    /// 残りの同じキー行を退避ファイルへ流す。
    [<TailCall>]
    let rec private mergeDrain (keys: int array) (sink: Sink) (first: Row) (count: int) (current: MergeSide) =
        match pullMergeSide current with
        | DbErr e -> err e
        | DbOk MergeDone -> ret (count, MergeDone)
        | DbOk(MergeStart _) -> err (DbError.internalError "merge join: 入力状態が不正です")
        | DbOk(MergeAt(row, _) as next) ->
            match mergeSameKey keys first row with
            | Ok false -> ret (count, next)
            | Ok true ->
                match SpillRun.writeRow row sink with
                | Ok() -> mergeDrain keys sink first (count + 1) next
                | Error e -> err e
            | Error e -> err e

    /// 退避spoolを走査台帳へ登録する。
    let private registerSpoolOf (run: MergeJoinRun) (spool: RowSpool) =
        SpillSpool.registerSpool run.Context.Budget.Scope spool
        ret spool

    /// 等値キーの行をまとめて取り出す（入力はキー昇順）。
    /// 返り値は (グループの行, グループの次の行を含む状態)。
    /// グループも上限つきで退避する（`RowSpool`）。
    let private takeMergeGroup (run: MergeJoinRun) (keys: int array) =
        function
        | MergeStart _
        | MergeDone as side -> ret (RowSpool.Memory [||], side)
        | MergeAt(first, _) as side ->
            match mergeFill run keys first [ first ] (firstRowBytesOf first) side with
            | Ok(rows, None, next) -> ret (RowSpool.Memory(List.toArray rows), next)
            | Ok(rows, Some pending, next) ->
                let path = spillPathOf run

                SpillRun.openSink path
                >>= fun sink ->
                    let buffered = rows @ [ pending ]

                    writeSpilledGroupOf sink path buffered
                    >>= fun () ->
                        match mergeDrain keys sink first buffered.Length next with
                        | Error e ->
                            SpillRun.closeSink sink
                            SpillRun.unlink path
                            err e
                        | Ok(count, next') ->
                            match SpillRun.closeSinkResult sink with
                            | Error e ->
                                SpillRun.unlink path
                                err e
                            | Ok() ->
                                RowSpool.Disk([ path ], count, -1L)
                                |> registerSpoolOf run
                                |> Result.map (fun spool -> spool, next')
            | Error e -> err e

    /// エラーをOpStepとして返す。
    let private errorOpOf (e: DbError) = Op.compute (fun () -> OpStep.OpError e)

    /// キーが等しい行のグループを両側から取り出して交叉結合へ渡す。
    let private emitMergeGroup
        (run: MergeJoinRun)
        (emitGroup: RowSpool -> RowSpool -> MergeSide -> MergeSide -> Op)
        (lside: MergeSide)
        (rside: MergeSide)
        =
        match takeMergeGroup run run.Context.LeftKeys lside with
        | Error e -> errorOpOf e
        | Ok(lgroup, lnext) ->
            match takeMergeGroup run run.Context.RightKeys rside with
            | Error e -> errorOpOf e
            | Ok(rgroup, rnext) -> emitGroup lgroup rgroup lnext rnext

    /// 両側に現在行があるときの1ステップ（NULLキー・大小・等値を振り分ける）。
    let private stepMerge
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
            | DbErr e -> Op.compute (fun () -> OpStep.OpError e)
            | DbOk c when c < 0 -> advanceMergeLeft run.IsLeft padded loop lside rside lrow
            | DbOk c when c > 0 -> advanceMergeRight loop lside rside
            | DbOk _ -> emitMergeGroup run emitGroup lside rside

    /// まだ1行も取り出していなければ、先頭行を先読みする。
    let private ensureMergeSide (side: MergeSide) =
        match side with
        | MergeStart _ -> pullMergeSide side
        | _ -> DbOk side

    /// 開始状態の側を1行先読みして次へ進む。
    let private advanceMergeSide (next: MergeSide -> Op) (side: MergeSide) =
        Op.compute (fun () ->
            match ensureMergeSide side with
            | DbErr e -> OpStep.OpError e
            | DbOk advanced -> Op.next (next advanced))

    /// マージ結合で左行を右幅までNULLで埋める。
    let private mergePadded (rightWidth: int) (lrow: Row) =
        JoinKeyCodec.padWithNulls lrow rightWidth

    /// マージ結合で残った入力を捨てるOp。
    let private mergeDrainOp =
        function
        | MergeStart op
        | MergeAt(_, op) -> Op.filter (fun _ -> DbOk false) op
        | MergeDone -> Op.Empty

    /// 両側のspoolを台帳から外して削除する。
    let private forgetSpoolsOf (run: MergeJoinRun) (lspool: RowSpool) (rspool: RowSpool) =
        SpillSpool.forgetSpool run.Context.Budget.Scope lspool
        SpillSpool.deleteSpool lspool
        SpillSpool.forgetSpool run.Context.Budget.Scope rspool
        SpillSpool.deleteSpool rspool

    /// マージ結合のメインループ。
    let rec private mergeJoinLoop (run: MergeJoinRun) (lside: MergeSide) (rside: MergeSide) =
        match lside, rside with
        | MergeStart _, _ -> advanceMergeSide (fun lnext -> mergeJoinLoop run lnext rside) lside
        | _, MergeStart _ -> advanceMergeSide (fun rnext -> mergeJoinLoop run lside rnext) rside
        | MergeDone, _ -> mergeDrainOp rside
        | _, MergeDone ->
            if not run.IsLeft then
                mergeDrainOp lside
            else
                match lside with
                | MergeAt(lrow, _) ->
                    Op.compute (fun () ->
                        match pullMergeSide lside with
                        | DbErr e -> OpStep.OpError e
                        | DbOk lnext ->
                            OpStep.OpRow(mergePadded run.RightWidth lrow, mergeJoinLoop run lnext MergeDone))
                | _ -> Op.Empty
        | MergeAt(lrow, _), MergeAt(rrow, _) ->
            stepMerge
                run
                (mergePadded run.RightWidth)
                (mergeJoinEmitGroup run)
                (mergeJoinLoop run)
                lside
                rside
                lrow
                rrow

    /// マージ結合で一致したグループを出力する。
    and private mergeJoinEmitGroup
        (run: MergeJoinRun)
        (lspool: RowSpool)
        (rspool: RowSpool)
        (lnext: MergeSide)
        (rnext: MergeSide)
        =
        match lspool, rspool with
        | RowSpool.Memory leftRows, RowSpool.Disk _ ->
            match SpillSpool.reopenKeep run.Context.Budget.Scope rspool with
            | Error e -> errorOpOf e
            | Ok rrows ->
                let matched =
                    if run.IsLeft then
                        Array.create leftRows.Length false
                    else
                        [||]

                mergeJoinRightOuter run leftRows matched lnext rnext lspool rspool rrows
        | _ ->
            match SpillSpool.reopenKeep run.Context.Budget.Scope lspool with
            | Error e -> errorOpOf e
            | Ok lrows -> mergeJoinNextLeft run lspool rspool lnext rnext lrows

    /// メモリ上の左グループを内側にして、退避した右グループを外側に流す。
    /// `LEFT` では一致しなかった左行を最後にNULL拡張する。
    and private mergeJoinRightOuter
        (run: MergeJoinRun)
        (leftRows: Row array)
        (matched: bool array)
        (lnext: MergeSide)
        (rnext: MergeSide)
        (lspool: RowSpool)
        (rspool: RowSpool)
        (rrows: Op)
        =
        Op.compute (fun () ->
            match Op.next rrows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                forgetSpoolsOf run lspool rspool

                if run.IsLeft then
                    Op.next (mergeJoinUnmatchedLeft run leftRows matched 0 lnext rnext)
                else
                    Op.next (mergeJoinLoop run lnext rnext)
            | OpStep.OpRow(rrow, rrest) ->
                Op.next (
                    mergeJoinRightRow
                        run
                        leftRows
                        matched
                        0
                        rrow
                        (mergeJoinRightOuter run leftRows matched lnext rnext lspool rspool rrest)
                ))

    /// 1右行とメモリ上の全左行を突き合わせる。
    and private mergeJoinRightRow
        (run: MergeJoinRun)
        (leftRows: Row array)
        (matched: bool array)
        (rowIndex: int)
        (rrow: Row)
        (rest: Op)
        =
        if rowIndex >= leftRows.Length then
            rest
        else
            Op.compute (fun () ->
                let lrow = leftRows.[rowIndex]

                match JoinKeyCodec.residualMatches run.Resolve lrow rrow run.Context.Residual with
                | DbErr e -> OpStep.OpError e
                | DbOk false -> Op.next (mergeJoinRightRow run leftRows matched (rowIndex + 1) rrow rest)
                | DbOk true ->
                    if run.IsLeft then
                        matched.[rowIndex] <- true

                    OpStep.OpRow(
                        Array.append lrow rrow,
                        mergeJoinRightRow run leftRows matched (rowIndex + 1) rrow rest
                    ))

    /// 右グループを流し終えたあと、`LEFT` で一致しなかった左行をNULL拡張して出す。
    and private mergeJoinUnmatchedLeft
        (run: MergeJoinRun)
        (leftRows: Row array)
        (matched: bool array)
        (rowIndex: int)
        (lnext: MergeSide)
        (rnext: MergeSide)
        =
        if rowIndex >= leftRows.Length then
            mergeJoinLoop run lnext rnext
        else
            Op.compute (fun () ->
                if matched.[rowIndex] then
                    Op.next (mergeJoinUnmatchedLeft run leftRows matched (rowIndex + 1) lnext rnext)
                else
                    OpStep.OpRow(
                        mergePadded run.RightWidth leftRows.[rowIndex],
                        mergeJoinUnmatchedLeft run leftRows matched (rowIndex + 1) lnext rnext
                    ))

    /// 一致グループの左行を順に出力する。
    and private mergeJoinNextLeft
        (run: MergeJoinRun)
        (lspool: RowSpool)
        (rspool: RowSpool)
        (lnext: MergeSide)
        (rnext: MergeSide)
        (lrows: Op)
        =
        Op.compute (fun () ->
            match Op.next lrows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                forgetSpoolsOf run lspool rspool
                Op.next (mergeJoinLoop run lnext rnext)
            | OpStep.OpRow(lrow, lrest) ->
                match SpillSpool.reopenKeep run.Context.Budget.Scope rspool with
                | Error e -> OpStep.OpError e
                | Ok rrows -> Op.next (mergeJoinNextRight run lspool rspool lnext rnext lrow lrest rrows false))

    /// 一致グループの右行を評価する。
    and private mergeJoinNextRight
        (run: MergeJoinRun)
        (lspool: RowSpool)
        (rspool: RowSpool)
        (lnext: MergeSide)
        (rnext: MergeSide)
        (lrow: Row)
        (lrest: Op)
        (rrows: Op)
        (matched: bool)
        =
        Op.compute (fun () ->
            match Op.next rrows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                if run.IsLeft && not matched then
                    OpStep.OpRow(
                        mergePadded run.RightWidth lrow,
                        mergeJoinNextLeft run lspool rspool lnext rnext lrest
                    )
                else
                    Op.next (mergeJoinNextLeft run lspool rspool lnext rnext lrest)
            | OpStep.OpRow(rrow, rrest) ->
                match JoinKeyCodec.residualMatches run.Resolve lrow rrow run.Context.Residual with
                | DbErr e -> OpStep.OpError e
                | DbOk false -> Op.next (mergeJoinNextRight run lspool rspool lnext rnext lrow lrest rrest matched)
                | DbOk true ->
                    OpStep.OpRow(
                        Array.append lrow rrow,
                        mergeJoinNextRight run lspool rspool lnext rnext lrow lrest rrest true
                    ))

    /// 残差述語を評価するための準備を作る。
    let private resolveOf (leftSchema: Schema) (rightSchema: Schema) (residual: Expr option) =
        EvalPrepare.prepare (Schema.concat leftSchema rightSchema) (JoinKeyCodec.residualExprs residual)

    /// マージ結合。両入力は結合キーで昇順に並んでいる必要がある
    /// （`JoinStrategy.chooseJoinAlgorithmWith` が走査の並び順を確認して選ぶ）。
    /// 右側をmaterializeせず、両側を1行ずつ流す。
    /// <remarks>
    /// `Op.compute` の継続内で `loop` / `emitGroup` を呼ぶので、1行ごとに1段だけ進む。
    /// </remarks>
    let mergeJoinWith (isLeft: bool) (ctx: MergeJoinContext) =
        let run =
            {
                IsLeft = isLeft
                Context = ctx
                RightWidth = ctx.RightSchema.Columns.Length
                Resolve = resolveOf ctx.LeftSchema ctx.RightSchema ctx.Residual
            }

        mergeJoinLoop run (MergeStart ctx.Left) (MergeStart ctx.Right)

    /// 残差を検査してマージ結合を組み立てる。
    let private checkedMergeJoinWithOf (isLeft: bool) (ctx: MergeJoinContext) =
        match JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual with
        | Error e -> err e
        | Ok() -> ret (mergeJoinWith isLeft ctx)

    /// INNER JOIN（マージ結合）。両入力は結合キーで昇順であること。
    let innerJoinMerge = checkedMergeJoinWithOf false

    /// LEFT JOIN（マージ結合）。両入力は結合キーで昇順であること。
    let leftJoinMerge = checkedMergeJoinWithOf true
