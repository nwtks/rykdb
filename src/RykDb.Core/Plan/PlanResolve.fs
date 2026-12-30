// ===========================================================================
// PlanResolve — SELECT・式・FROM/JOINの計画解決（CPS相互再帰）。
// 依存: DbError / Expr / PlanCorrelated / PlanCps / PlanScope / PlanSetOp / PlanSources / PlanSubquery
// ===========================================================================

namespace RykDb.Core

module internal PlanResolve =
    /// 文のどこかにサブクエリがあるか。
    let private selectHasSubquery (stmt: SelectStatement) =
        stmt.Items |> List.exists (fun item -> Expr.hasSubquery item.Expression)
        || stmt.Joins |> List.exists (fun j -> Expr.hasSubquery j.On)
        || stmt.Where |> Option.exists Expr.hasSubquery
        || stmt.GroupBy |> List.exists Expr.hasSubquery
        || stmt.Having |> Option.exists Expr.hasSubquery
        || stmt.OrderBy |> List.exists (fun k -> Expr.hasSubquery k.Expression)
        || stmt.Limit |> Option.exists Expr.hasSubquery
        || stmt.Offset |> Option.exists Expr.hasSubquery

    /// 派生テーブルの計画ループ（`resolveSourcesC` の本体）。
    [<TailCall>]
    let rec private resolveSourcesLoop
        (k: SelectStatement -> Map<string, PlannedQuery> -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (pending: TableSource list)
        (done': TableSource list)
        (plans: Map<string, PlannedQuery>)
        =
        match pending with
        | [] -> k (PlanSources.rewriteResolvedSources stmt (List.rev done')) plans
        | TableSource.Named r :: rest -> resolveSourcesLoop k runner ctx stmt rest (TableSource.Named r :: done') plans
        | TableSource.Derived(sel, alias) :: rest ->
            planCoreCWith
                (fun plan ->
                    let plan = PlanSources.qualifyDerivedPlan alias plan

                    resolveSourcesLoop
                        k
                        runner
                        ctx
                        stmt
                        rest
                        (TableSource.Named { Name = alias; Alias = None } :: done')
                        (Map.add (alias.ToLowerInvariant()) plan plans))
                runner
                []
                ctx
                sel

    /// FROM / JOINの派生テーブルを計画する（CPS、実行はしない）。
    /// ASTの `Derived` は実テーブル参照（別名）へ書き換え、
    /// 計画結果は別名の小文字をキーにしたMapで返す。
    and [<TailCall>] private resolveSourcesC
        (k: SelectStatement -> Map<string, PlannedQuery> -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        if not (PlanSources.hasDerivedSource stmt) then
            k stmt Map.empty
        else
            let sources = (stmt.From |> Option.toList) @ (stmt.Joins |> List.map _.Table)
            resolveSourcesLoop k runner ctx stmt sources [] Map.empty

    /// スカラーサブクエリ1つを解決する（CPS）。
    and [<TailCall>] private resolveScalarSubqueryC
        (k: Expr -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (sel: SelectStatement)
        =
        planCoreCWith
            (fun plan -> PlanSubquery.scalarSubqueryResult runner scopes ctx sel plan >>= fun e -> k e)
            runner
            scopes
            ctx
            sel

    /// 等値相関を取り出した `EXISTS` の内側SELECTを計画し、外側式の `IN` 集合へ置き換える（CPS）。
    /// 取り出した形が使えないときは `fallback`（元の `EXISTS` の相関実行）へ戻す。
    and [<TailCall>] private resolveExtractedExistsC
        (k: Expr -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (fallback: unit -> Expr)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (sel: SelectStatement)
        (outerExpr: Expr)
        (innerExpr: Expr)
        (remainingWhere: Expr option)
        =
        PlanSubquery.extractedInnerSelect sel innerExpr remainingWhere
        |> planCoreCWith
            (fun innerPlan ->
                PlanSubquery.extractedExistsResult scopes sel outerExpr innerPlan
                >>= function
                    | Some e -> k e
                    | None -> k (fallback ()))
            runner
            scopes
            ctx

    /// EXISTSサブクエリ1つを解決する（CPS）。
    /// 相関 `EXISTS` は、単一の等値相関なら `IN` 集合へ書き換える。
    and [<TailCall>] private resolveExistsSubqueryC
        (k: Expr -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (sel: SelectStatement)
        =
        planCoreCWith
            (fun plan ->
                match PlanScope.outerRefs plan.Input scopes plan.Tree with
                | [] ->
                    match PlanCorrelated.runExistsSubqueryFirstRow plan with
                    | Ok exists -> k (Expr.Literal(Literal.Bool exists))
                    | Error e -> err e
                | refs ->
                    let correlated () =
                        PlanCorrelated.registerExistsCorrelated runner ctx scopes sel plan refs

                    match PlanCorrelated.tryExtractExistsCorrelation ctx.Decorrelate plan.Input scopes sel with
                    | Some(outerExpr, innerExpr, remainingWhere) ->
                        resolveExtractedExistsC k runner correlated scopes ctx sel outerExpr innerExpr remainingWhere
                    | None -> k (correlated ()))
            runner
            scopes
            ctx
            sel

    /// INサブクエリ1つを解決する（CPS）。
    and [<TailCall>] private resolveInSubqueryC
        (k: Expr -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (left: Expr)
        (sel: SelectStatement)
        (negated: bool)
        =
        planCoreCWith
            (fun plan ->
                PlanSubquery.inSubqueryResult runner scopes ctx left sel negated plan
                >>= fun e -> k e)
            runner
            scopes
            ctx
            sel

    /// 式の葉にあるサブクエリを解決して、値・リテラル・INリストへ置き換える（CPS）。
    /// 外側の行を参照する（相関）サブクエリは、実行時に外側行を受け取る
    /// `CorrelatedSubquery` へ置き換える。
    /// `Expr.rewriteWithC` に渡すので、引数は `runner -> scopes -> ctx -> 式 -> 継続` の順。
    /// 種類ごとの処理は `resolveScalarSubqueryC` / `resolveExistsSubqueryC` / `resolveInSubqueryC` が持つ。
    /// この関数は振り分けだけを行う（自己再帰なし）。
    and [<TailCall>] private resolveLeafC
        (k: Expr -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        =
        function
        | Expr.Subquery sel -> resolveScalarSubqueryC k runner scopes ctx sel
        | Expr.Exists sel -> resolveExistsSubqueryC k runner scopes ctx sel
        | Expr.InSubquery(left, sel, negated) -> resolveInSubqueryC k runner scopes ctx left sel negated
        | other -> k other

    /// 式の中のサブクエリを解決する（CPS）。
    and [<TailCall>] resolveExprC
        (k: Expr -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (e: Expr)
        =
        if Expr.hasSubquery e then
            Expr.rewriteWithC k (fun e' cont -> resolveLeafC cont runner scopes ctx e') e
        else
            k e

    /// 省略可能な式をサブクエリ解決してから継続へ渡す。
    and [<TailCall>] private resolveOptionC
        (k: Expr option -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        =
        function
        | Some e -> resolveExprC (fun e2 -> k (Some e2)) runner scopes ctx e
        | None -> k None

    /// サブクエリを解決してから論理木を組んで実行する（CPS）。
    /// 文の各フィールドを継続の連鎖で解決する。
    /// フィールドの数は固定なので、この関数自身は再帰しない。
    /// `scopes` の先頭はこのクエリの入力スキーマ（行は実行時に確定するのでNone）。
    /// <remarks>
    /// `planCoreCWith` / `resolveSourcesC` / `resolveSelectC` / `resolveExprC` / `resolveLeafC` は相互再帰する。
    /// どれも「残りの処理」を継続として受け取り、末尾で呼ぶので、
    /// サブクエリ・派生テーブルの入れ子段数に依存せずスタックは積み上がらない
    /// （Parserの式・SELECTと同じ方針）。
    /// </remarks>
    and private resolveSelectC
        (k: SelectStatement -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        if not (selectHasSubquery stmt) then
            k stmt
        else
            PlanCps.traverseC
                (fun items ->
                    PlanCps.traverseC
                        (fun joins ->
                            resolveOptionC
                                (fun whereE ->
                                    PlanCps.traverseC
                                        (fun groupBy ->
                                            resolveOptionC
                                                (fun having ->
                                                    PlanCps.traverseC
                                                        (fun orderBy ->
                                                            resolveOptionC
                                                                (fun limit ->
                                                                    resolveOptionC
                                                                        (fun offset ->
                                                                            PlanSources.finishResolvedSelect
                                                                                k
                                                                                items
                                                                                joins
                                                                                whereE
                                                                                groupBy
                                                                                having
                                                                                orderBy
                                                                                limit
                                                                                offset
                                                                                stmt)
                                                                        runner
                                                                        scopes
                                                                        ctx
                                                                        stmt.Offset)
                                                                runner
                                                                scopes
                                                                ctx
                                                                stmt.Limit)
                                                        (fun cont s ->
                                                            resolveExprC
                                                                (fun e -> cont { s with Expression = e })
                                                                runner
                                                                scopes
                                                                ctx
                                                                s.Expression)
                                                        []
                                                        stmt.OrderBy)
                                                runner
                                                scopes
                                                ctx
                                                stmt.Having)
                                        (fun cont e -> resolveExprC cont runner scopes ctx e)
                                        []
                                        stmt.GroupBy)
                                runner
                                scopes
                                ctx
                                stmt.Where)
                        (fun cont j -> resolveExprC (fun e -> cont { j with On = e }) runner scopes ctx j.On)
                        []
                        stmt.Joins)
                (fun cont item ->
                    resolveExprC (fun e -> cont { item with Expression = e }) runner scopes ctx item.Expression)
                []
                stmt.Items

    /// 外側スコープ付きで通常のSELECTを計画する（CPS）。
    /// 実行はしない。
    /// `outer` は「このSELECTの外側」のスコープ列（先頭が直近）。
    /// `runner` は相関サブクエリを外側行ごとに再計画・実行する関数。
    and [<TailCall>] private planSimpleCWith
        (k: PlannedQuery -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        let originalItems = stmt.Items

        resolveSourcesC
            (fun rewritten derived ->
                let sources = PlanSources.sourceRefsOf rewritten

                match PlanSources.duplicateSourceName sources with
                | Some name -> sprintf "テーブル%sが重複しています（エイリアスを付けてください）" name |> DbError.name |> err
                | None ->
                    PlanSources.registerSources ctx derived sources
                    >>= fun (ctx2, inputSchema) ->
                        let scopes =
                            {
                                Schema = inputSchema
                                Row = None
                                Stable = outer |> List.forall (fun s -> s.Stable)
                            }
                            :: outer

                        resolveSelectC
                            (fun resolved ->
                                PlanSources.buildPlanFromResolved ctx2 inputSchema originalItems derived resolved
                                >>= fun plan -> k plan)
                            runner
                            scopes
                            ctx
                            rewritten)
            runner
            ctx
            stmt

    /// 集合演算の項を計画する（`INTERSECT` の連なりは1つの `SetOp` へまとめる）。
    and private planSetTerm
        (k: PlannedQuery -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (ctx: ExecContext)
        (term: SetTerm)
        =
        match term.Intersects with
        | [] -> planCoreCWith k runner outer ctx (PlanSetOp.clearSetOperations term.Head)
        | branches ->
            PlanCps.mapC
                (fun plans -> PlanSetOp.combineSetOp SetOperationKind.Intersect ctx plans >>= k)
                (fun cont b -> planCoreCWith cont runner outer ctx (PlanSetOp.clearSetOperations b))
                []
                (term.Head :: branches)

    /// 複合SELECTの `ORDER BY` / `LIMIT` / `OFFSET` を解決し、結合済みの計画へ適用する。
    and [<TailCall>] private finishCompound
        (k: PlannedQuery -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (combined: PlannedQuery)
        =
        let tailStmt = PlanSources.compoundTailStmt stmt
        let scopes = PlanSources.compoundScopes combined outer

        resolveSelectC
            (fun tail -> PlanSources.applySetTail combined tail >>= fun plan -> k plan)
            runner
            scopes
            ctx
            tailStmt

    /// 集合演算を含む複合SELECTを計画する（CPS）。
    /// 枝を `INTERSECT` > `UNION` / `EXCEPT` の優先順位で項にまとめ、
    /// 項ごとに計画してから左から順に `Logical.SetOp` で結合する。
    /// 列数は全枝で一致が必要（列名・値の型は先頭のSELECTに従う）。
    /// `ORDER BY` / `LIMIT` / `OFFSET` は結合後の結果全体へ掛ける
    /// （列名・別名・序数は先頭のSELECTの出力列で解決する）。
    and private planCompoundCWith
        (k: PlannedQuery -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        PlanCps.mapC
            (fun planned ->
                PlanSources.combineSetBranches ctx planned
                >>= fun combined -> finishCompound k runner outer ctx stmt combined)
            (fun cont term -> planSetTerm (fun plan -> cont (term.Kind, plan)) runner outer ctx term)
            []
            (PlanSetOp.groupSetTerms stmt)

    /// 外側スコープ付きでSELECTを計画する（CPS）。
    /// 実行はしない。
    /// 集合演算を含む複合文は `planCompoundCWith` へ、
    /// 通常のSELECTは `planSimpleCWith` へ振り分ける。
    and [<TailCall>] planCoreCWith
        (k: PlannedQuery -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        if List.isEmpty stmt.SetOperations then
            planSimpleCWith k runner outer ctx stmt
        else
            planCompoundCWith k runner outer ctx stmt
