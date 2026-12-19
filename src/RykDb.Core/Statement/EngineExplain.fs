// ===========================================================================
// EngineExplain — EXPLAIN と EXPLAIN ANALYZE の実行。
// 依存: Catalog / EngineSelect / LoadedRow / Op / Plan / PlanExec / PlanExplain / SqlValue / StatementResult
// ===========================================================================

namespace RykDb.Core

module internal EngineExplain =
    open EngineSelect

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
        lines
        |> List.map (fun line -> LoadedRow.create [| SqlValue.Text line |])
        |> all
        |> Result.map (fun loaded -> state, StatementResult.create loaded.Length [| "plan" |] (List.toArray loaded))

    /// EXPLAIN: 実行計画を組み立て、木を1行1ノードの文字列にして返す。
    /// クエリ本体は実行しない（ただしサブクエリは計画時に評価される）。
    let runExplain (limits: ResultLimits) (stmt: SelectStatement) (txn: Transaction) (state: ExecState) =
        contextOf limits.Budget limits.Cancel limits.Decorrelate state txn
        >>= fun ctx ->
            try
                Plan.explainSelect stmt ctx
                >>= fun plan ->
                    let lines = PlanExplain.explain plan.Tree plan.Input plan.Context

                    let notes =
                        [
                            PlanExplain.joinOrderNote plan.Context.JoinOrder plan.Tree
                            staleStatsLine state
                        ]
                        |> List.choose id

                    planResult (lines @ notes) state
            finally
                ctx.Scope.DisposeAll()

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
            [
                PlanExplain.joinOrderNote plan.Context.JoinOrder plan.Tree
                staleStatsLine state
            ]
            |> List.choose id

        let summary =
            sprintf "Execution: rows=%d elapsed=%.3fms" rows.Length elapsed.TotalMilliseconds

        planResult (lines @ notes @ [ summary ]) state

    /// EXPLAIN ANALYZE: クエリを実行し、走査と結合の実測行数を推定に添える。
    /// 結果はmaterializeするが返さない（末尾に件数と経過時間の1行を足す）。
    let runExplainAnalyze (limits: ResultLimits) (stmt: SelectStatement) (txn: Transaction) (state: ExecState) =
        contextOf limits.Budget limits.Cancel limits.Decorrelate state txn
        >>= fun ctx ->
            try
                Plan.explainSelect stmt ctx
                >>= fun plan ->
                    let counts =
                        System.Collections.Generic.Dictionary<obj, int64> HashIdentity.Reference

                    let times = System.Collections.Generic.Dictionary<obj, int64> HashIdentity.Reference
                    let clock = System.Diagnostics.Stopwatch.StartNew()

                    let executed =
                        PlanExec.execWithCounts plan.Context counts times plan.Tree plan.Input
                        >>= Op.toArrayLimited limits.MaxRows limits.MaxBytes

                    clock.Stop()

                    match executed with
                    | Error e -> Error e
                    | Ok rows -> explainAnalyzeResult counts times plan rows clock.Elapsed state
            finally
                ctx.Scope.DisposeAll()
