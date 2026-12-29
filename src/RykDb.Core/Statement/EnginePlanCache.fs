// ===========================================================================
// EnginePlanCache — SELECT計画キャッシュと計画準備（prepareSelect）。
// 依存: EngineSelect / ExecContext / Expr / MemoryBudget / Plan / PlanExec / Transaction
// ===========================================================================

namespace RykDb.Core

module internal EnginePlanCache =
    /// 読み取り経路のSELECT計画キャッシュの1エントリ。
    /// カタログ参照が変わったら捨てる（DDL・統計更新の両方で無効になる）。
    type internal CachedSelectPlan =
        {
            Catalog: Catalog
            Plan: PlannedQuery
            mutable LastUsed: int64
        }

    /// 計画キャッシュの上限（超えたら最も古い1件を追い出す）。
    [<Literal>]
    let private PlanCacheCapacity = 512

    /// LRU更新用の単調時刻。
    let private nowStamp () =
        System.Diagnostics.Stopwatch.GetTimestamp()

    /// 新規キーの追加で上限を超えるなら、最も古い1件を追い出す（全消ししない）。
    let private makeRoom (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan>) (key: obj) =
        if not (cache.ContainsKey key) && cache.Count >= PlanCacheCapacity then
            let victim = cache |> Seq.minBy (fun kv -> kv.Value.LastUsed)
            cache.TryRemove victim.Key |> ignore

    /// 計画をキャッシュへ入れる。
    let private putPlan
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan>)
        (key: obj)
        (catalog: Catalog)
        (plan: PlannedQuery)
        =
        makeRoom cache key

        cache.[key] <-
            {
                Catalog = catalog
                Plan = plan
                LastUsed = nowStamp ()
            }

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
    /// 計画用の固定snapshot文脈を作る。
    /// <remarks>
    /// ベンチ・診断用の入口。
    /// 返した計画の `Context` はsnapshotを固定したまま再利用できるので、
    /// `PlanExec.exec` + `Op.toArrayLimited` を繰り返せば
    /// 「parse / planを除いた実行」だけを測れる。
    /// 実行のたびに `plan.Context.Scope.DisposeAll()` を呼ぶこと。
    /// snapshotを登録しないため、読み取りの間に書き込みが入る用途には使わない。
    /// </remarks>
    let private preparePlanContext (strategy: JoinOrderStrategy) (state: ExecState) =
        let snapshot =
            {
                SeqNo = state.Manager.LastCommitSeqNo
            }

        Transaction.create 0UL<txnId> snapshot
        |> EngineSelect.contextOf MemoryBudget.Default System.Threading.CancellationToken.None true state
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

    /// 指定の結合順戦略でSELECTの計画だけを組み立てる（実行しない）。
    let prepareSelectWith (strategy: JoinOrderStrategy) (stmt: SelectStatement) (state: ExecState) =
        preparePlanContext strategy state >>= preparedPlan stmt

    /// SELECTの計画だけを組み立てる（既定の結合順戦略）。
    let prepareSelect = prepareSelectWith JoinOrderStrategy.Dp

    /// SELECTを実行する。`cache` があれば単純なSELECTの計画を再利用する。
    /// キャッシュはカタログ参照が同じ間だけ有効（DDL・統計更新で無効）。
    /// 計画済みの木を実行し、結果をmaterializeする。Scopeの破棄は呼び出し側が行う。
    let private execPlan (limits: ResultLimits) (plan: PlannedQuery) (execCtx: ExecContext) (state: ExecState) =
        PlanExec.exec execCtx plan.Tree plan.Input
        |> Result.map (fun op -> plan.Header.Columns |> Array.map _.Name, op)
        >>= fun (columns, op) -> EngineSelect.materializeSelect limits columns op state

    /// キャッシュから有効な計画を引く（LRU時刻を更新する）。
    let private cachedPlanOf (key: obj) (stmt: SelectStatement) (state: ExecState) =
        function
        | Some(c: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan>) when cacheableSelect stmt ->
            match c.TryGetValue key with
            | true, entry when obj.ReferenceEquals(entry.Catalog, state.Catalog) ->
                entry.LastUsed <- nowStamp ()
                Some entry.Plan
            | _ -> None
        | _ -> None

    /// キャッシュ済み計画を、テンプレートから作った文脈で実行する。
    let private execCachedPlan (limits: ResultLimits) (plan: PlannedQuery) (txn: Transaction) (state: ExecState) =
        let execCtx =
            ExecContext.forPlanTemplate
                state.Store
                (Snapshot.toVisible txn.Snapshot)
                state.Catalog
                txn
                limits.Budget
                limits.Cancel
                plan.Context

        try
            execPlan limits plan execCtx state
        finally
            execCtx.Scope.DisposeAll()

    /// 計画を組み立ててキャッシュへ入れる（キャッシュ対象のときだけ）。
    let private planAndCache (key: obj) (stmt: SelectStatement) (ctx: ExecContext) (state: ExecState) =
        function
        | Some c when cacheableSelect stmt ->
            EngineSelect.withTableSchemas state ctx
            >>= fun fullCtx ->
                Plan.explainSelect stmt fullCtx
                >>= fun plan ->
                    let plan =
                        { plan with
                            Context = PlanExec.prepareContext plan.Context plan.Input plan.Tree
                        }

                    putPlan c key state.Catalog plan
                    ret plan
        | _ ->
            EngineSelect.withTableSchemas state ctx
            >>= fun fullCtx -> Plan.explainSelect stmt fullCtx

    /// 計画テンプレートから実行用文脈を作る。
    let private execContextOfTemplate (ctx: ExecContext) (template: ExecContext) =
        { ctx with
            Schemas = template.Schemas
            ScanNeeds = template.ScanNeeds
            JoinPlans = template.JoinPlans
            CorrelatedPlans = template.CorrelatedPlans
            JoinOrder = template.JoinOrder
            Decorrelate = template.Decorrelate
        }

    /// キャッシュが無いときに計画を組み立てて実行する。
    let private planAndExec
        (limits: ResultLimits)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan> option)
        (key: obj)
        (stmt: SelectStatement)
        (ctx: ExecContext)
        (state: ExecState)
        =
        try
            planAndCache key stmt ctx state cache
            >>= fun plan -> execPlan limits plan (execContextOfTemplate ctx plan.Context) state
        finally
            ctx.Scope.DisposeAll()

    /// SELECTを実行する。キャッシュが有効なら計画を再利用する。
    let runSelectWithCache
        (limits: ResultLimits)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan> option)
        (key: obj)
        (stmt: SelectStatement)
        (txn: Transaction)
        (state: ExecState)
        =
        match cachedPlanOf key stmt state cache with
        | Some plan -> execCachedPlan limits plan txn state
        | None ->
            let ctx =
                EngineSelect.contextBaseOf limits.Budget limits.Cancel limits.Decorrelate state txn

            planAndExec limits cache key stmt ctx state
