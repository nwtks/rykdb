// ===========================================================================
// EngineExplain — EXPLAIN と EXPLAIN ANALYZE の実行。
// 依存: Catalog / EngineSelect / LoadedRow / Op / Plan / PlanExec / PlanExplain / SqlValue / StatementResult
// ===========================================================================

namespace RykDb.Core

module internal EngineExplain =
    /// 論理木の結合項目数を明示的な待ち行列で数える。
    /// 派生テーブルは外側の結合項目1つとして数える（内側は別の計画）。
    [<TailCall>]
    let rec private countJoinTablesLoop (count: int) =
        function
        | [] -> count
        | node :: rest ->
            match node with
            | Logical.Join(_, _, _, left, right)
            | Logical.SemiJoin(_, left, right)
            | Logical.AntiJoin(_, left, right)
            | Logical.MarkJoin(_, _, _, _, left, right) -> countJoinTablesLoop count (left :: right :: rest)
            | Logical.Filter(_, inner)
            | Logical.Project(_, inner)
            | Logical.Distinct inner
            | Logical.Sort(_, inner)
            | Logical.Limit(_, _, inner)
            | Logical.Aggregate(_, _, inner)
            | Logical.Having(_, _, _, inner) -> countJoinTablesLoop count (inner :: rest)
            | Logical.Scan _ -> countJoinTablesLoop (count + 1) rest
            | Logical.Derived _ -> countJoinTablesLoop (count + 1) rest
            | _ -> countJoinTablesLoop count rest

    /// 結合順がDPを使わず貪欲法へ落ちたときの注記（無ければNone）。
    /// EXPLAINの末尾に出す。
    let private joinOrderNote (strategy: JoinOrderStrategy) (tree: Logical) =
        let tableCount = countJoinTablesLoop 0 [ tree ]

        if strategy = JoinOrderStrategy.Dp && tableCount > JoinOrder.SelingerMaxTables then
            Some(sprintf "Join order: %d tables, greedy fallback (DP limit %d)" tableCount JoinOrder.SelingerMaxTables)
        else
            None

    /// 推定の元になった統計が古いときの1行（無ければNone）。
    /// `ANALYZE` 以降にコミットされたDMLの行数を出す。
    let private staleStatsLine (state: ExecState) =
        let stale =
            state.Catalog.Stats
            |> List.filter (fun s -> s.Changes > 0L)
            |> List.sortBy _.Table.ToLowerInvariant()
            |> List.map (fun s -> sprintf "%s(+%d)" s.Table s.Changes)

        match stale with
        | [] -> None
        | _ -> Some(sprintf "Stats stale: %s" (String.concat ", " stale))

    /// 行の文字列をEXPLAINの結果にする。
    let private planResult (lines: string list) (state: ExecState) =
        result {
            let! loaded =
                lines |> List.map (fun line -> LoadedRow.create [| SqlValue.Text line |]) |> all

            return state, StatementResult.create loaded.Length [| "plan" |] (List.toArray loaded)
        }

    let private runExplainWithContext (stmt: SelectStatement) (state: ExecState) (ctx: ExecContext) =
        try
            result {
                let! plan = Plan.explainSelect stmt ctx
                let lines = PlanExplain.explain plan.Tree plan.Input plan.Context

                let notes =
                    [ joinOrderNote plan.Context.JoinOrder plan.Tree; staleStatsLine state ]
                    |> List.choose id

                return! planResult (lines @ notes) state
            }
        finally
            ctx.Scope.DisposeAll()

    /// EXPLAIN: 実行計画を組み立て、木を1行1ノードの文字列にして返す。
    /// クエリ本体は実行しない（ただしサブクエリは計画時に評価される）。
    let runExplain (limits: ResultLimits) (stmt: SelectStatement) (txn: Transaction) (state: ExecState) =
        result {
            let! ctx =
                EngineSelect.contextOf limits.Budget limits.Cancel limits.Decorrelate txn state

            return! runExplainWithContext stmt state ctx
        }

    /// 実測行数表からノードの行数を引く。
    let private actualCountOf (counts: System.Collections.Generic.Dictionary<obj, int64>) (tree: Logical) =
        match counts.TryGetValue(box tree) with
        | true, n -> Some n
        | false, _ -> None

    /// 実測時間表からノードのタイマー値を引く。
    let private actualTimeOf (times: System.Collections.Generic.Dictionary<obj, int64>) (tree: Logical) =
        match times.TryGetValue(box tree) with
        | true, ticks -> Some ticks
        | false, _ -> None

    /// EXPLAIN ANALYZEの出力行を組み立てる。
    let private explainAnalyzeResult
        (counts: System.Collections.Generic.Dictionary<obj, int64>)
        (times: System.Collections.Generic.Dictionary<obj, int64>)
        (plan: PlannedQuery)
        (rows: Row array)
        (elapsed: System.TimeSpan)
        (state: ExecState)
        =
        let lines =
            PlanExplain.explainWithCounts (actualCountOf counts) (actualTimeOf times) plan.Tree plan.Input plan.Context

        let notes =
            [ joinOrderNote plan.Context.JoinOrder plan.Tree; staleStatsLine state ]
            |> List.choose id

        let summary =
            sprintf "Execution: rows=%d elapsed=%.3fms" rows.Length elapsed.TotalMilliseconds

        planResult (lines @ notes @ [ summary ]) state

    /// EXPLAIN ANALYZE用の実測カウンタと時計を用意する。
    let private measurementCounters () =
        let counts =
            System.Collections.Generic.Dictionary<obj, int64> HashIdentity.Reference

        let times = System.Collections.Generic.Dictionary<obj, int64> HashIdentity.Reference
        counts, times, System.Diagnostics.Stopwatch.StartNew()

    /// 実測を記録しながらクエリを実行し、経過時間を止める。
    let private executeMeasured
        (limits: ResultLimits)
        (plan: PlannedQuery)
        (counts: System.Collections.Generic.Dictionary<obj, int64>)
        (times: System.Collections.Generic.Dictionary<obj, int64>)
        (clock: System.Diagnostics.Stopwatch)
        =
        result {
            let! op = PlanExec.execWithCounts plan.Context counts times plan.Tree plan.Input
            let! executed = Op.toArrayLimited limits.MaxRows limits.MaxBytes op
            clock.Stop()
            return executed
        }

    let private runExplainAnalyzeWithContext (limits: ResultLimits) (stmt: SelectStatement) (state: ExecState) ctx =
        try
            result {
                let! plan = Plan.explainSelect stmt ctx
                let counts, times, clock = measurementCounters ()
                let executed = executeMeasured limits plan counts times clock
                let! rows = executed
                return! explainAnalyzeResult counts times plan rows clock.Elapsed state
            }
        finally
            ctx.Scope.DisposeAll()

    /// EXPLAIN ANALYZE: クエリを実行し、走査と結合の実測行数を推定に添える。
    /// 結果はmaterializeするが返さない（末尾に件数と経過時間の1行を足す）。
    let runExplainAnalyze (limits: ResultLimits) (stmt: SelectStatement) (txn: Transaction) (state: ExecState) =
        result {
            let! ctx =
                EngineSelect.contextOf limits.Budget limits.Cancel limits.Decorrelate txn state

            return! runExplainAnalyzeWithContext limits stmt state ctx
        }
