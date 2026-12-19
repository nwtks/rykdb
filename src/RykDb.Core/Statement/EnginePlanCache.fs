// ===========================================================================
// EnginePlanCache — SELECT計画キャッシュと計画準備（prepareSelect）。
// 依存: EngineSelect / ExecContext / Expr / MemoryBudget / Plan / PlanExec / Transaction
// ===========================================================================

namespace RykDb.Core

module internal EnginePlanCache =
    open EngineSelect

    /// 読み取り経路のSELECT計画キャッシュの1エントリ。
    /// カタログ参照が変わったら捨てる（DDL・統計更新の両方で無効になる）。
    type CachedSelectPlan =
        { Catalog: Catalog; Plan: PlannedQuery }

    /// 計画キャッシュの上限（超えたら全消し）。
    [<Literal>]
    let private PlanCacheCapacity = 64

    /// 式にサブクエリが無いか（計画キャッシュ対象の判定用）。
    let private exprOk (e: Expr) = not (Expr.hasAnySubquery e)

    /// 実テーブル参照か（派生テーブルは計画時に文脈を抱えるため対象外）。
    let private sourceOk =
        function
        | TableSource.Named _ -> true
        | TableSource.Derived _ -> false

    /// 計画キャッシュに載せられるSELECTか。
    /// サブクエリ・派生テーブル・集合演算は計画時に実行結果や文脈を抱えるため対象外。
    let cacheableSelect (stmt: SelectStatement) =
        List.isEmpty stmt.SetOperations
        && Option.forall sourceOk stmt.From
        && stmt.Joins |> List.forall (fun j -> sourceOk j.Table && exprOk j.On)
        && stmt.Items |> List.forall (fun item -> exprOk item.Expression)
        && Option.forall exprOk stmt.Where
        && stmt.GroupBy |> List.forall exprOk
        && Option.forall exprOk stmt.Having
        && stmt.OrderBy |> List.forall (fun key -> exprOk key.Expression)
        && Option.forall exprOk stmt.Limit
        && Option.forall exprOk stmt.Offset

    /// SELECTの計画だけを組み立てる（実行しない）。
    /// <remarks>
    /// ベンチ・診断用の入口。
    /// 返した計画の `Context` はsnapshotを固定したまま再利用できるので、
    /// `OptimizerExec.exec` + `Op.toArrayLimited` を繰り返せば
    /// 「parse / planを除いた実行」だけを測れる。
    /// 実行のたびに `plan.Context.Scope.DisposeAll()` を呼ぶこと。
    /// snapshotを登録しないため、読み取りの間に書き込みが入る用途には使わない。
    /// </remarks>
    /// 計画用の固定snapshot文脈を作る。
    let private preparePlanContext (strategy: JoinOrderStrategy) (state: ExecState) =
        let snapshot =
            {
                SeqNo = state.Manager.LastCommitSeqNo
            }

        Transaction.create 0UL<txnId> snapshot
        |> contextOf MemoryBudget.Default System.Threading.CancellationToken.None true state
        |> Result.map (ExecContext.withJoinOrder strategy)

    /// 計画を組み立て、実行前に必要な文脈を準備する。
    let private preparedPlan (stmt: SelectStatement) (ctx: ExecContext) =
        match Plan.explainSelect stmt ctx with
        | Ok plan ->
            ret
                { plan with
                    Context = PlanExec.prepareContext plan.Context plan.Input plan.Tree
                }
        | Error e ->
            ctx.Scope.DisposeAll()
            err e

    let prepareSelectWith (strategy: JoinOrderStrategy) (stmt: SelectStatement) (state: ExecState) =
        preparePlanContext strategy state >>= preparedPlan stmt

    /// SELECTの計画だけを組み立てる（既定の結合順戦略）。
    let prepareSelect = prepareSelectWith JoinOrderStrategy.Dp

    /// SELECTを実行する。`cache` があれば単純なSELECTの計画を再利用する。
    /// キャッシュはカタログ参照が同じ間だけ有効（DDL・統計更新で無効）。
    let runSelectWithCache
        (limits: ResultLimits)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan> option)
        (key: obj)
        (stmt: SelectStatement)
        (txn: Transaction)
        (state: ExecState)
        =
        contextOf limits.Budget limits.Cancel limits.Decorrelate state txn
        >>= fun ctx ->
            try
                let planResult =
                    match cache with
                    | Some c when cacheableSelect stmt ->
                        match c.TryGetValue key with
                        | true, entry when obj.ReferenceEquals(entry.Catalog, state.Catalog) -> Ok entry.Plan
                        | _ ->
                            Plan.explainSelect stmt ctx
                            >>= fun plan ->
                                let plan =
                                    { plan with
                                        Context = PlanExec.prepareContext plan.Context plan.Input plan.Tree
                                    }

                                if c.Count >= PlanCacheCapacity then
                                    c.Clear()

                                c.[key] <- { Catalog = state.Catalog; Plan = plan }
                                ret plan
                    | _ -> Plan.explainSelect stmt ctx

                planResult
                >>= fun plan ->
                    let template = plan.Context

                    let execCtx =
                        { ctx with
                            Schemas = template.Schemas
                            ScanNeeds = template.ScanNeeds
                            JoinPlans = template.JoinPlans
                            CorrelatedPlans = template.CorrelatedPlans
                            JoinOrder = template.JoinOrder
                            Decorrelate = template.Decorrelate
                        }

                    PlanExec.exec execCtx plan.Tree plan.Input
                    |> Result.map (fun op -> plan.Header.Columns |> Array.map _.Name, op)
                    >>= fun (columns, op) -> materializeSelect limits columns op state
            finally
                ctx.Scope.DisposeAll()
