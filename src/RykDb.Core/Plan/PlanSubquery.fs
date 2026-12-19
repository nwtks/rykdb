// ===========================================================================
// PlanSubquery — スカラー・EXISTS・INサブクエリの計画結果変換と相関実行。
// 依存: DbError / Eval / EvalPrepare / Expr / PlanCorrelated / PlanScope / Schema / SubqueryKey
// ===========================================================================

namespace RykDb.Core

module internal PlanSubquery =
    /// サブクエリの列数が1でないときのエラー。
    let singleColumnSubqueryMessage (count: int) =
        sprintf "サブクエリは1列だけを返す必要があります（%d列）" count |> DbError.typeError

    /// 相関スカラーサブクエリをキャッシュ付きで実行する。
    let runScalarCorrelated runner scopes ctx sel plan refs row =
        PlanCorrelated.correlatedCacheFor ctx scopes refs
        |> PlanCorrelated.memoizeCorrelated
            (fun row -> PlanCorrelated.runScalarCorrelatedSubquery runner ctx scopes sel plan row)
            row

    /// スカラーサブクエリの計画結果を式へ変換する。
    /// 継続は受け取らない。
    let scalarSubqueryResult
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        =
        if plan.Header.Columns.Length <> 1 then
            err (singleColumnSubqueryMessage plan.Header.Columns.Length)
        else
            let refs = PlanScope.outerRefs plan.Input scopes plan.Tree

            if List.isEmpty refs then
                PlanCorrelated.runScalarSubqueryFirstRow plan
                |> Result.map (function
                    | None -> Expr.Literal Literal.Null
                    | Some value -> Expr.Value value)
            else
                let run = runScalarCorrelated runner scopes ctx sel plan refs
                ret (PlanCorrelated.registerCorrelatedPlan ctx sel plan CorrelatedKind.Scalar None refs run)

    /// 等値相関を取り出したEXISTSの内側SELECTを作る。
    let extractedInnerSelect (sel: SelectStatement) (innerExpr: Expr) (remainingWhere: Expr option) =
        { sel with
            Distinct = false
            Items = [ { Expression = innerExpr; Alias = None } ]
            Where = remainingWhere
            GroupBy = []
            Having = None
            OrderBy = []
            Limit = None
            Offset = None
            SetOperations = []
        }

    /// 取り出したEXISTSの内側計画をIN集合へ置き換える（使えなければNone）。
    /// 継続は受け取らない。
    let extractedExistsResult
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (outerExpr: Expr)
        (innerPlan: PlannedQuery)
        =
        match PlanScope.outerRefs innerPlan.Input scopes innerPlan.Tree with
        | [] when innerPlan.Header.Columns.Length = 1 ->
            PlanCorrelated.withMembership
                (PlanCorrelated.ExistsMembershipPrefix + SubqueryKey.ofStatement sel)
                innerPlan
            |> Result.map (fun membership ->
                let inSet = Expr.InSet(outerExpr, membership, false)
                Some(Expr.FuncCall("COALESCE", [ inSet; Expr.Literal(Literal.Bool false) ])))
        | _ -> ret None

    /// 相関INサブクエリをキャッシュ付きで実行する。
    let runInCorrelated runner scopes ctx sel plan left negated resolve refs row =
        PlanCorrelated.correlatedCacheFor ctx scopes refs
        |> PlanCorrelated.memoizeCorrelated
            (fun row ->
                PlanCorrelated.runInCorrelatedSubquery
                    runner
                    ctx
                    scopes
                    sel
                    plan
                    (fun expr currentRow -> Eval.evalWith resolve currentRow expr)
                    left
                    negated
                    row)
            row

    /// INサブクエリの計画結果を式へ変換する。
    /// 継続は受け取らない。
    let inSubqueryResult
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (left: Expr)
        (sel: SelectStatement)
        (negated: bool)
        (plan: PlannedQuery)
        =
        if plan.Header.Columns.Length <> 1 then
            err (singleColumnSubqueryMessage plan.Header.Columns.Length)
        else
            match PlanScope.outerRefs plan.Input scopes plan.Tree with
            | [] ->
                PlanCorrelated.withMembership (SubqueryKey.ofStatement sel) plan
                |> Result.map (fun membership -> Expr.InSet(left, membership, negated))
            | refs ->
                let currentSchema =
                    match scopes with
                    | s :: _ -> s.Schema
                    | [] -> Schema.Empty

                let resolve = EvalPrepare.prepare currentSchema [ left ]
                let run = runInCorrelated runner scopes ctx sel plan left negated resolve refs

                match EvalPrepare.checkPrepared resolve with
                | Error e -> err e
                | Ok() ->
                    ret (
                        PlanCorrelated.registerCorrelatedPlan
                            ctx
                            sel
                            plan
                            (CorrelatedKind.InSubquery negated)
                            (Some left)
                            refs
                            run
                    )
