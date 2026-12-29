// ===========================================================================
// OpsJoinHashFallback — 深さ上限時のマージ結合・入れ子ループへのフォールバック。
// 依存: DbError / DbResult / EvalPrepare / ExtSort / JoinKeyCodec / MemoryBudget / Op / OpsJoinHashTypes / OpsJoinMerge / Schema / SpillSpool / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinHashFallback =
    /// 結合キーでの行の比較（外部ソート用）。
    /// NULLは最小として並べる（NULLキーは結合しないので順序は任意）。
    /// 比較できない値（Unloaded・型不一致）は0を返して並びを保つ。
    /// エラー自体はマージ結合の `compareKeyVectors` が返す。
    /// 結合キーを位置から順に比較する本体。
    [<TailCall>]
    let rec private compareKeyRowsAt (i: int) (keys: int array) (a: Row) (b: Row) =
        if i >= keys.Length then
            0
        else
            match a.[keys.[i]], b.[keys.[i]] with
            | SqlValue.Null, SqlValue.Null -> compareKeyRowsAt (i + 1) keys a b
            | SqlValue.Null, _ -> -1
            | _, SqlValue.Null -> 1
            | x, y ->
                match SqlValueCompare.compareValuesV x y with
                | DbOk 0 -> compareKeyRowsAt (i + 1) keys a b
                | DbOk c -> c
                | DbErr _ -> 0

    /// 結合キー列だけで2行を比較する。
    let private compareKeyRows = compareKeyRowsAt 0

    /// 代表値へ1行の結合キーを追加する。
    let private checkOneJoinKeyOf (row: Row) (acc: Result<(int * SqlValue) list, DbError>) (i: int) =
        acc
        >>= fun rs ->
            match SqlValueCompare.checkComparabilityRep rs row.[i] with
            | DbOk rs' -> ret rs'
            | DbErr e -> err e

    /// 結合キーの代表値で比較可能性を検査する（マージフォールバック用）。
    let private checkJoinKey (keys: int array) (reps: (int * SqlValue) list) (row: Row) =
        keys |> Array.fold (checkOneJoinKeyOf row) (Ok reps) |> DbResult.ofResult

    /// 外部ソート用のメモリ上限（作業メモリを超えないようにする）。
    let private sortBudgetOf (budget: MemoryBudget) =
        { budget with
            Sort =
                if budget.Work < 0L then budget.Sort
                elif budget.Sort < 0L then budget.Work
                else min budget.Sort budget.Work
        }

    /// マージ結合フォールバック用に、パーティションのrunをキー順に外部ソートする。
    /// 退避に使うメモリは作業メモリを超えないようにする。
    /// 比較可能性は型クラスごとの代表値で事前検査し、比較関数の `DbErr` が出ないようにする。
    let private sortByJoinKey (budget: MemoryBudget) (keys: int array) (src: Op) =
        ExtSort.sortRowsWithLimit (sortBudgetOf budget) [] (checkJoinKey keys) (compareKeyRows keys) None src

    /// 左行に対する右の一致行を集めるループ本体。
    [<TailCall>]
    let rec private matchingRowsLoop
        (i: int)
        (acc: ResizeArray<Row>)
        (resolve: Prepared)
        (on: Expr)
        (lrow: Row)
        (rightRows: Row array)
        =
        if i >= rightRows.Length then
            Ok acc
        else
            match Eval.matchesJoinedV resolve lrow rightRows.[i] on with
            | DbOk true ->
                acc.Add(Array.append lrow rightRows.[i])
                matchingRowsLoop (i + 1) acc resolve on lrow rightRows
            | DbOk false -> matchingRowsLoop (i + 1) acc resolve on lrow rightRows
            | DbErr e -> Error e

    /// 左行に対する右の一致行を集める（フォールバックの入れ子ループ用）。
    let private matchingRowsOf resolve on lrow rightRows =
        matchingRowsLoop 0 (ResizeArray<Row>()) resolve on lrow rightRows

    /// 入れ子ループのフォールバックの固定設定。
    type private NestedFallbackConfig =
        {
            IsLeft: bool
            Resolve: Prepared
            On: Expr
            RightRows: Row array
            RightWidth: int
        }

    /// 入れ子ループのフォールバックの状態。
    type private NestedFallbackState =
        /// 次の左行を読む。
        | ReadLeft of Op
        /// 左1行の一致行を順に返す（残りの左Opも持つ）。
        | EmitMatches of ResizeArray<Row> * int * Op

    /// 入れ子ループのフォールバックの1ステップ（`Op.ofState` 用）。
    /// <remarks>
    /// 継続として自分自身を `Op.ofState` に渡すため `[<TailCall>]` は付けられない。
    /// 左行の読み飛ばしと一致行の切り替えは末尾再帰で行う。
    /// </remarks>
    let rec private nestedFallbackStep (configObj: obj) (stateObj: obj) =
        let config = unbox<NestedFallbackConfig> configObj
        let state = unbox<NestedFallbackState> stateObj

        match state with
        | ReadLeft cur ->
            match Op.next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(lrow, lnext) ->
                match matchingRowsOf config.Resolve config.On lrow config.RightRows with
                | Ok matches ->
                    if matches.Count = 0 then
                        if config.IsLeft then
                            let padded = JoinKeyCodec.padWithNulls lrow config.RightWidth

                            OpStep.OpRow(padded, Op.ofState configObj (box (ReadLeft lnext)) nestedFallbackStep)
                        else
                            nestedFallbackStep configObj (box (ReadLeft lnext))
                    else
                        nestedFallbackStep configObj (box (EmitMatches(matches, 0, lnext)))
                | Error e -> OpStep.OpError e
        | EmitMatches(matches, i, lnext) ->
            let nextState =
                if i + 1 >= matches.Count then
                    ReadLeft lnext
                else
                    EmitMatches(matches, i + 1, lnext)

            OpStep.OpRow(matches.[i], Op.ofState configObj (box nextState) nestedFallbackStep)

    /// 入れ子ループのフォールバックで左行を1つずつ進める。
    let private nestedFallbackRows
        (run: HashJoinRun)
        (resolve: Prepared)
        (on: Expr)
        (rightRows: Row array)
        (rightWidth: int)
        (cur: Op)
        =
        let config =
            {
                IsLeft = run.IsLeft
                Resolve = resolve
                On = on
                RightRows = rightRows
                RightWidth = rightWidth
            }

        Op.ofState (box config) (box (ReadLeft cur)) nestedFallbackStep

    /// 深さ上限で入れ子ループへフォールバックする（式キー用。residualはON全体）。
    let private nestedFallbackOf (run: HashJoinRun) (lspool: RowSpool) (rspool: RowSpool) =
        match run.Context.Residual with
        | Some on ->
            let resolve =
                EvalPrepare.prepare (Schema.concat run.Context.LeftSchema run.Context.RightSchema) [ on ]

            let rightWidth = run.Context.RightSchema.Columns.Length

            SpillSpool.reopen run.Context.Budget.Scope rspool
            >>= fun rightOp ->
                Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue rightOp
                >>= fun rightRows ->
                    SpillSpool.reopen run.Context.Budget.Scope lspool
                    >>= fun leftOp ->
                        nestedFallbackRows run resolve on rightRows rightWidth leftOp
                        |> HashJoinNestedFallback
                        |> ret
        | None -> DbError.internalError "式キーのフォールバックにON句がありません" |> err

    /// 深さ上限でマージ結合へフォールバックする。
    /// 式キーは列位置の比較でソートできないため入れ子ループへ落とす。
    let mergeFallbackOf (run: HashJoinRun) (lspool: RowSpool) (rspool: RowSpool) =
        if run.LeftKey.HasExpressions || run.RightKey.HasExpressions then
            nestedFallbackOf run lspool rspool
        else
            SpillSpool.reopen run.Context.Budget.Scope lspool
            >>= fun l ->
                sortByJoinKey run.Context.Budget run.Context.LeftKeys l
                >>= fun sortedLeft ->
                    SpillSpool.reopen run.Context.Budget.Scope rspool
                    >>= fun r ->
                        sortByJoinKey run.Context.Budget run.Context.RightKeys r
                        >>= fun sortedRight ->
                            OpsJoinMerge.mergeJoinWith
                                run.IsLeft
                                {
                                    Budget = run.Context.Budget
                                    LeftSchema = run.Context.LeftSchema
                                    Left = sortedLeft
                                    LeftKeys = run.Context.LeftKeys
                                    RightSchema = run.Context.RightSchema
                                    Right = sortedRight
                                    RightKeys = run.Context.RightKeys
                                    Residual = run.Context.Residual
                                }
                            |> HashJoinMergeFallback
                            |> ret
