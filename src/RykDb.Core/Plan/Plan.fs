// ===========================================================================
// Plan — SELECTの計画（CPS相互再帰）と実行の入口（`runSelect`）。
// 依存: DbError / Expr / PlanCorrelated / PlanExec / PlanScope / PlanSetOp / PlanSources / PlanSubquery / Schema
// ===========================================================================

namespace RykDb.Core

module internal Plan =
    open PlanSubquery
    open PlanSources

    /// CPSのリスト走査。
    /// 1件ずつ `f` に渡し、書き換え結果を積み直して最後に継続 `k` へ渡す。
    /// 継続呼び出しが末尾になるので、リスト長に依存せずスタックは積み上がらない。
    [<TailCall>]
    let rec private traverseC
        (f: 'a -> ('a -> Result<'r, DbError>) -> Result<'r, DbError>)
        (pending: 'a list)
        (acc: 'a list)
        (k: 'a list -> Result<'r, DbError>)
        =
        match pending with
        | [] -> k (List.rev acc)
        | x :: rest -> f x (fun x2 -> traverseC f rest (x2 :: acc) k)

    /// CPSのリスト走査（要素の型が変わる版）。
    /// `traverseC` は入出力が同じ型のときだけ使える。
    /// 自己再帰は `f` へ渡すラムダの中にあるので、
    /// 監査上は非末尾として扱われる（`traverseC` と同じ）。
    [<TailCall>]
    let rec private mapC
        (f: 'a -> ('b -> Result<'r, DbError>) -> Result<'r, DbError>)
        (pending: 'a list)
        (acc: 'b list)
        (k: 'b list -> Result<'r, DbError>)
        =
        match pending with
        | [] -> k (List.rev acc)
        | x :: rest -> f x (fun y -> mapC f rest (y :: acc) k)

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
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (k: SelectStatement -> Map<string, PlannedQuery> -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (pending: TableSource list)
        (done': TableSource list)
        (plans: Map<string, PlannedQuery>)
        =
        match pending with
        | [] -> k (rewriteResolvedSources stmt (List.rev done')) plans
        | TableSource.Named r :: rest -> resolveSourcesLoop runner k ctx stmt rest (TableSource.Named r :: done') plans
        | TableSource.Derived(sel, alias) :: rest ->
            planCoreCWith
                runner
                []
                (fun plan ->
                    let plan = qualifyDerivedPlan alias plan

                    resolveSourcesLoop
                        runner
                        k
                        ctx
                        stmt
                        rest
                        (TableSource.Named { Name = alias; Alias = None } :: done')
                        (Map.add (alias.ToLowerInvariant()) plan plans))
                ctx
                sel

    /// FROM / JOINの派生テーブルを計画する（CPS、実行はしない）。
    /// ASTの `Derived` は実テーブル参照（別名）へ書き換え、
    /// 計画結果は別名の小文字をキーにしたMapで返す。
    and [<TailCall>] private resolveSourcesC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (k: SelectStatement -> Map<string, PlannedQuery> -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        if not (hasDerivedSource stmt) then
            k stmt Map.empty
        else
            let sources = (stmt.From |> Option.toList) @ (stmt.Joins |> List.map _.Table)
            resolveSourcesLoop runner k ctx stmt sources [] Map.empty

    /// スカラーサブクエリ1つを解決する（CPS）。
    and [<TailCall>] private resolveScalarSubqueryC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (sel: SelectStatement)
        (k: Expr -> Result<'r, DbError>)
        =
        planCoreCWith
            runner
            scopes
            (fun plan ->
                match scalarSubqueryResult runner scopes ctx sel plan with
                | Ok e -> k e
                | Error e -> err e)
            ctx
            sel

    /// 等値相関を取り出した `EXISTS` の内側SELECTを計画し、外側式の `IN` 集合へ置き換える（CPS）。
    /// 取り出した形が使えないときは `fallback`（元の `EXISTS` の相関実行）へ戻す。
    and [<TailCall>] private resolveExtractedExistsC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (sel: SelectStatement)
        (outerExpr: Expr)
        (innerExpr: Expr)
        (remainingWhere: Expr option)
        (fallback: unit -> Expr)
        (k: Expr -> Result<'r, DbError>)
        =
        extractedInnerSelect sel innerExpr remainingWhere
        |> planCoreCWith
            runner
            scopes
            (fun innerPlan ->
                match extractedExistsResult scopes sel outerExpr innerPlan with
                | Ok(Some e) -> k e
                | Ok None -> k (fallback ())
                | Error e -> err e)
            ctx

    /// EXISTSサブクエリ1つを解決する（CPS）。
    /// 相関 `EXISTS` は、単一の等値相関なら `IN` 集合へ書き換える。
    and [<TailCall>] private resolveExistsSubqueryC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (sel: SelectStatement)
        (k: Expr -> Result<'r, DbError>)
        =
        planCoreCWith
            runner
            scopes
            (fun plan ->
                match PlanScope.outerRefs plan.Input scopes plan.Tree with
                | [] ->
                    match PlanCorrelated.runExistsSubqueryFirstRow plan with
                    | Error e -> err e
                    | Ok exists -> k (Expr.Literal(Literal.Bool exists))
                | refs ->
                    let correlated () =
                        PlanCorrelated.registerExistsCorrelated runner ctx scopes sel plan refs

                    match PlanCorrelated.tryExtractExistsCorrelation ctx.Decorrelate plan.Input scopes sel with
                    | None -> k (correlated ())
                    | Some(outerExpr, innerExpr, remainingWhere) ->
                        resolveExtractedExistsC runner scopes ctx sel outerExpr innerExpr remainingWhere correlated k)
            ctx
            sel

    /// INサブクエリ1つを解決する（CPS）。
    and [<TailCall>] private resolveInSubqueryC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (left: Expr)
        (sel: SelectStatement)
        (negated: bool)
        (k: Expr -> Result<'r, DbError>)
        =
        planCoreCWith
            runner
            scopes
            (fun plan ->
                match inSubqueryResult runner scopes ctx left sel negated plan with
                | Ok e -> k e
                | Error e -> err e)
            ctx
            sel

    /// 式の葉にあるサブクエリを解決して、値・リテラル・INリストへ置き換える（CPS）。
    /// 外側の行を参照する（相関）サブクエリは、実行時に外側行を受け取る
    /// `CorrelatedSubquery` へ置き換える。
    /// `Expr.rewriteWithC` に渡すので、引数は `runner -> scopes -> ctx -> 式 -> 継続` の順。
    /// 種類ごとの処理は `resolveScalarSubqueryC` / `resolveExistsSubqueryC` / `resolveInSubqueryC` が持つ。
    /// この関数は振り分けだけを行う（自己再帰なし）。
    and [<TailCall>] private resolveLeafC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (e: Expr)
        (k: Expr -> Result<'r, DbError>)
        =
        match e with
        | Expr.Subquery sel -> resolveScalarSubqueryC runner scopes ctx sel k
        | Expr.Exists sel -> resolveExistsSubqueryC runner scopes ctx sel k
        | Expr.InSubquery(left, sel, negated) -> resolveInSubqueryC runner scopes ctx left sel negated k
        | other -> k other

    /// 式の中のサブクエリを解決する（CPS）。
    and [<TailCall>] private resolveExprC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (k: Expr -> Result<'r, DbError>)
        (ctx: ExecContext)
        (e: Expr)
        =
        if Expr.hasSubquery e then
            Expr.rewriteWithC (resolveLeafC runner scopes ctx) k e
        else
            k e

    /// 省略可能な式をサブクエリ解決してから継続へ渡す。
    and [<TailCall>] private resolveOptionC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (v: Expr option)
        (k: Expr option -> Result<'r, DbError>)
        =
        match v with
        | None -> k None
        | Some e -> resolveExprC runner scopes (fun e2 -> k (Some e2)) ctx e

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
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (k: SelectStatement -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        let resolveItems =
            traverseC (fun (item: SelectItem) cont ->
                resolveExprC runner scopes (fun e -> cont { item with Expression = e }) ctx item.Expression)

        let resolveJoins =
            traverseC (fun (j: JoinClause) cont ->
                resolveExprC runner scopes (fun e -> cont { j with On = e }) ctx j.On)

        let resolveSorts =
            traverseC (fun (s: SortKey) cont ->
                resolveExprC runner scopes (fun e -> cont { s with Expression = e }) ctx s.Expression)

        let resolveExprs = traverseC (fun e cont -> resolveExprC runner scopes cont ctx e)

        if not (selectHasSubquery stmt) then
            k stmt
        else
            resolveItems stmt.Items [] (fun items ->
                resolveJoins stmt.Joins [] (fun joins ->
                    resolveOptionC runner scopes ctx stmt.Where (fun whereE ->
                        resolveExprs stmt.GroupBy [] (fun groupBy ->
                            resolveOptionC runner scopes ctx stmt.Having (fun having ->
                                resolveSorts stmt.OrderBy [] (fun orderBy ->
                                    resolveOptionC runner scopes ctx stmt.Limit (fun limit ->
                                        resolveOptionC runner scopes ctx stmt.Offset (fun offset ->
                                            finishResolvedSelect
                                                k
                                                items
                                                joins
                                                whereE
                                                groupBy
                                                having
                                                orderBy
                                                limit
                                                offset
                                                stmt))))))))

    /// 外側スコープ付きで通常のSELECTを計画する（CPS）。
    /// 実行はしない。
    /// `outer` は「このSELECTの外側」のスコープ列（先頭が直近）。
    /// `runner` は相関サブクエリを外側行ごとに再計画・実行する関数。
    and [<TailCall>] private planSimpleCWith
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        let originalItems = stmt.Items

        resolveSourcesC
            runner
            (fun rewritten derived ->
                let sources = sourceRefsOf rewritten

                match duplicateSourceName sources with
                | Some name -> sprintf "テーブル%sが重複しています（エイリアスを付けてください）" name |> DbError.name |> err
                | None ->
                    registerSources ctx derived sources
                    >>= fun (ctx2, inputSchema) ->
                        let scopes =
                            {
                                Schema = inputSchema
                                Row = None
                                Stable = outer |> List.forall (fun s -> s.Stable)
                            }
                            :: outer

                        resolveSelectC
                            runner
                            scopes
                            (fun resolved ->
                                match buildPlanFromResolved ctx2 inputSchema originalItems derived resolved with
                                | Ok plan -> k plan
                                | Error e -> err e)
                            ctx
                            rewritten)
            ctx
            stmt

    /// 集合演算の項を計画する（`INTERSECT` の連なりは1つの `SetOp` へまとめる）。
    and private planSetTerm
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (term: SetTerm)
        =
        match term.Intersects with
        | [] -> planCoreCWith runner outer k ctx (PlanSetOp.clearSetOperations term.Head)
        | branches ->
            mapC
                (fun b contn -> planCoreCWith runner outer contn ctx (PlanSetOp.clearSetOperations b))
                (term.Head :: branches)
                []
                (fun plans -> PlanSetOp.combineSetOp SetOperationKind.Intersect ctx plans >>= k)

    /// 複合SELECTの `ORDER BY` / `LIMIT` / `OFFSET` を解決し、結合済みの計画へ適用する。
    and [<TailCall>] private finishCompound
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (combined: PlannedQuery)
        =
        let tailStmt = compoundTailStmt stmt
        let scopes = compoundScopes combined outer

        resolveSelectC
            runner
            scopes
            (fun tail ->
                match applySetTail combined tail with
                | Ok plan -> k plan
                | Error e -> err e)
            ctx
            tailStmt

    /// 集合演算を含む複合SELECTを計画する（CPS）。
    /// 枝を `INTERSECT` > `UNION` / `EXCEPT` の優先順位で項にまとめ、
    /// 項ごとに計画してから左から順に `Logical.SetOp` で結合する。
    /// 列数は全枝で一致が必要（列名・値の型は先頭のSELECTに従う）。
    /// `ORDER BY` / `LIMIT` / `OFFSET` は結合後の結果全体へ掛ける
    /// （列名・別名・序数は先頭のSELECTの出力列で解決する）。
    and private planCompoundCWith
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        mapC
            (fun term contn -> planSetTerm runner outer (fun plan -> contn (term.Kind, plan)) ctx term)
            (PlanSetOp.groupSetTerms stmt)
            []
            (fun planned ->
                combineSetBranches ctx planned
                >>= fun combined -> finishCompound runner outer k ctx stmt combined)

    /// 外側スコープ付きでSELECTを計画する（CPS）。
    /// 実行はしない。
    /// 集合演算を含む複合文は `planCompoundCWith` へ、
    /// 通常のSELECTは `planSimpleCWith` へ振り分ける。
    and [<TailCall>] private planCoreCWith
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        if List.isEmpty stmt.SetOperations then
            planSimpleCWith runner outer k ctx stmt
        else
            planCompoundCWith runner outer k ctx stmt

    /// 計画を実行して(ヘッダ, Op)を返す。
    /// 継続は受け取らない。
    let private executePlan (plan: PlannedQuery) =
        PlanExec.exec plan.Context plan.Tree plan.Input
        |> Result.map (fun op -> plan.Header, op)

    /// サブクエリを解決してから論理木を組んで実行する（CPS）。
    let private planSelectCWith
        (outer: OuterScope list)
        (k: (Schema * Op) -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        =
        planCoreCWith
            runner
            outer
            (fun plan ->
                match executePlan plan with
                | Ok result -> k result
                | Error e -> err e)
            ctx
            stmt

    /// 相関サブクエリを外側行ごとに再計画して実行する。
    /// 外側参照を値へ置換した文を渡すので、ここから先は通常のサブクエリ解決と同じ経路を通る。
    /// <remarks>
    /// 入れ子の相関サブクエリも同じ手順で実行するため、自分自身をrunnerとして
    /// 計画関数 `planSelectCWith` に渡す必要があり `let rec` にしている。
    /// 実際の再帰呼び出しは `Run` の末尾位置で起きるので、外側行が増えてもフレームは積み上がらない。
    /// </remarks>
    let rec private runSubquery (outer: OuterScope list) (ctx: ExecContext) (stmt: SelectStatement) =
        runSubquery |> planSelectCWith outer ret ctx stmt

    /// 外側スコープなしでSELECTを計画・実行する（CPS）。
    let private planSelectC (k: (Schema * Op) -> Result<'r, DbError>) (stmt: SelectStatement) (ctx: ExecContext) =
        runSubquery |> planSelectCWith [] k ctx stmt

    /// 計画のヘッダから列名を取り出す。
    let private selectColumnNames (schema: Schema) = schema.Columns |> Array.map _.Name

    /// SELECT文を計画・実行して、結果（列名 + 未消費のOp）を返す。
    /// 行の配列化は呼び出し側（Engine）で行う。
    let runSelect = planSelectC (fun (schema, op) -> ret (selectColumnNames schema, op))

    /// EXPLAIN用にSELECTの論理計画だけを組み立てる（実行はしない）。
    /// サブクエリは計画時に解決するため、実際に評価されるものがある
    /// （通常のSELECTと同じ計画経路を通る）。
    let explainSelect (stmt: SelectStatement) (ctx: ExecContext) =
        planCoreCWith runSubquery [] ret ctx stmt

    /// DML式評価用の外側スコープを作る。
    let private dmlScopes (schema: Schema) =
        [
            {
                Schema = schema
                Row = None
                Stable = false
            }
        ]

    /// DML（INSERT / UPDATE / DELETE）の式に含まれるサブクエリを解決する。
    /// `schema` は行ごとに評価するときの対象行のスキーマ
    /// （INSERTのように行がない文は `Schema.empty`）。
    let resolveDmlExprWith (schema: Schema) (ctx: ExecContext) (e: Expr) =
        resolveExprC runSubquery (dmlScopes schema) ret ctx e

    /// DMLの式に含まれるサブクエリを解決する（対象行のスキーマなし）。
    let resolveDmlExpr = resolveDmlExprWith Schema.Empty
