// ===========================================================================
// Plan — SELECTの計画（派生テーブル・CPS 相互再帰）と実行の入口（`runSelect`）。
// ===========================================================================

namespace RykDb.Core

module internal Plan =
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

    /// FROM / JOIN の入力を `TableRef` に読み替える。
    /// `resolveSourcesC` が派生テーブルを実テーブル参照（別名）へ書き換えるので、
    /// ここに来る `Derived` は解決漏れ。
    let private sourceRef =
        function
        | TableSource.Named r -> r
        | TableSource.Derived(_, alias) -> { Name = alias; Alias = None }

    /// 派生テーブルの出力スキーマへ別名の修飾を付ける。
    let private withQualifier (alias: string) (schema: Schema) =
        {
            Columns = schema.Columns |> Array.map (fun c -> { c with Qualifier = Some alias })
            Tables = [ alias ]
        }

    /// 文の入力（FROM / JOIN）を実テーブルとして登録する。
    /// 派生テーブルはスキーマだけを連結する（カタログにも ctx.Schemas にも登録しない）。
    /// 派生の引き当ては参照名（別名があれば別名）で行う。
    /// 実表名で引くと、実表に別名を付けても他の派生の別名と衝突して別の計画を使う。
    let private registerSources (ctx: ExecContext) (derived: Map<string, PlannedQuery>) =
        foldOk
            (fun (c, acc) (r: TableRef) ->
                match derived |> Map.tryFind ((defaultArg r.Alias r.Name).ToLowerInvariant()) with
                | Some plan -> ret (c, Schema.concat acc plan.Output)
                | None ->
                    result {
                        let realName = r.Name
                        let! schema = ExecContext.schemaOf realName c
                        let c1 = ExecContext.withSchema realName schema c

                        let c2 =
                            match r.Alias with
                            | None -> c1
                            | Some a -> ExecContext.withSchema a schema c1

                        return c2, Schema.concat acc (Schema.ofTable realName r.Alias schema)
                    })
            (ctx, Schema.Empty)

    /// テーブル参照の重複判定に使う名前。
    let private sourceNameKey (r: TableRef) =
        (defaultArg r.Alias r.Name).ToLowerInvariant()

    /// サブクエリの列数が1でないときのエラー。
    let private singleColumnSubqueryMessage (count: int) =
        sprintf "サブクエリは 1列だけを返す必要があります（%d 列）" count |> DbError.typeError

    /// FROM / JOIN の派生テーブルを計画する（CPS、実行はしない）。
    /// AST の `Derived` は実テーブル参照（別名）へ書き換え、
    /// 計画結果は別名の小文字をキーにした Map で返す。
    [<TailCall>]
    let rec private resolveSourcesC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (k: SelectStatement -> Map<string, PlannedQuery> -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        let hasDerived =
            (match stmt.From with
             | Some(TableSource.Derived _) -> true
             | _ -> false)
            || stmt.Joins
               |> List.exists (fun j ->
                   match j.Table with
                   | TableSource.Derived _ -> true
                   | _ -> false)

        if not hasDerived then
            k stmt Map.empty
        else
            let sources = (stmt.From |> Option.toList) @ (stmt.Joins |> List.map _.Table)
            resolveSourcesLoop runner k ctx stmt sources [] Map.empty

    /// 派生テーブルの計画ループ（`resolveSourcesC` の本体）。
    and [<TailCall>] private resolveSourcesLoop
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (k: SelectStatement -> Map<string, PlannedQuery> -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (pending: TableSource list)
        (done': TableSource list)
        (plans: Map<string, PlannedQuery>)
        =
        match pending with
        | [] ->
            let rewritten = List.rev done'

            let fromSource, joinSources =
                if Option.isSome stmt.From then
                    match rewritten with
                    | first :: rest -> Some first, rest
                    | [] -> None, []
                else
                    None, rewritten

            let joins =
                List.map2 (fun (j: JoinClause) t -> { j with Table = t }) stmt.Joins joinSources

            k
                { stmt with
                    From = fromSource
                    Joins = joins
                }
                plans
        | TableSource.Named r :: rest -> resolveSourcesLoop runner k ctx stmt rest (TableSource.Named r :: done') plans
        | TableSource.Derived(sel, alias) :: rest ->
            planCoreCWith
                runner
                []
                (fun plan ->
                    let plan =
                        { plan with
                            Output = withQualifier alias plan.Output
                        }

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

    /// 外側スコープ付きで SELECT を計画する（CPS）。
    /// 実行はしない。
    /// 集合演算を含む複合文は `planCompoundCWith` へ、
    /// 通常の SELECT は `planSimpleCWith` へ振り分ける。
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

    /// 集合演算の項を計画する（`INTERSECT` の連なりは 1つの `SetOp` へまとめる）。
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
                (fun (b: SelectStatement) contn ->
                    planCoreCWith runner outer contn ctx (PlanSetOp.clearSetOperations b))
                (term.Head :: branches)
                []
                (fun plans -> PlanSetOp.combineSetOp SetOperationKind.Intersect ctx plans >>= k)

    /// 集合演算を含む複合SELECTを計画する（CPS）。
    /// 枝を `INTERSECT` > `UNION` / `EXCEPT` の優先順位で項にまとめ、
    /// 項ごとに計画してから左から順に `Logical.SetOp` で結合する。
    /// 列数は全枝で一致が必要（列名・値の型は先頭の SELECT に従う）。
    /// `ORDER BY` / `LIMIT` / `OFFSET` は結合後の結果全体へ掛ける
    /// （列名・別名・序数は先頭の SELECT の出力列で解決する）。
    and private planCompoundCWith
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        mapC
            (fun (term: SetTerm) contn -> planSetTerm runner outer (fun plan -> contn (term.Kind, plan)) ctx term)
            (PlanSetOp.groupSetTerms stmt)
            []
            (fun planned ->
                match planned with
                | [] -> DbError.internalError "集合演算の枝が計画されていません" |> err
                | (_, first) :: rest ->
                    foldOk
                        (fun acc (kind, plan) ->
                            match kind with
                            | Some kind -> PlanSetOp.appendSetBranch kind ctx acc plan
                            | None -> ret acc)
                        first
                        rest
                    >>= fun combined -> finishCompound runner outer k ctx stmt combined)

    /// 複合SELECTの `ORDER BY` / `LIMIT` / `OFFSET` を解決し、結合済みの計画へ適用する。
    and [<TailCall>] private finishCompound
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (combined: PlannedQuery)
        =
        let tailStmt =
            { stmt with
                Items = []
                From = None
                Joins = []
                Where = None
                GroupBy = []
                Having = None
                SetOperations = []
            }

        let scopes =
            {
                Schema = combined.Output
                Row = None
                Stable = outer |> List.forall (fun s -> s.Stable)
            }
            :: outer

        resolveSelectC
            runner
            scopes
            (fun tail ->
                PlanBuilderSelect.applySetOperationTail combined.Output tail combined.Tree
                >>= fun tree -> k { combined with Tree = tree })
            ctx
            tailStmt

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
                let sources =
                    (match rewritten.From with
                     | None -> []
                     | Some r -> [ sourceRef r ])
                    @ (rewritten.Joins |> List.map (fun j -> sourceRef j.Table))

                let duplicate =
                    sources
                    |> List.countBy sourceNameKey
                    |> List.tryFind (fun (_, c) -> c > 1)
                    |> Option.bind (fun (key, _) ->
                        sources
                        |> List.tryFind (fun r -> sourceNameKey r = key)
                        |> Option.map (fun r -> defaultArg r.Alias r.Name))

                match duplicate with
                | Some name -> sprintf "テーブル %s が重複しています（エイリアスを付けてください）" name |> DbError.name |> err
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
                                PlanBuilder.buildLogicalWith ctx2 resolved derived
                                >>= fun tree -> Decorrelate.rewrite ctx2 inputSchema tree
                                >>= fun tree ->
                                    let projection = SelectProjection.create inputSchema originalItems

                                    k
                                        {
                                            Output =
                                                {
                                                    Columns = projection.ReferenceHeader
                                                    Tables = []
                                                }
                                            Header =
                                                {
                                                    Columns = projection.DisplayHeader
                                                    Tables = []
                                                }
                                            Input = inputSchema
                                            Context = ctx2
                                            Tree = tree
                                        })
                            ctx
                            rewritten)
            ctx
            stmt

    /// 省略可能な式をサブクエリ解決してから継続へ渡す。
    and [<TailCall>] private resolveOptionC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (v: Expr option)
        (cont: Expr option -> Result<'r, DbError>)
        =
        match v with
        | None -> cont None
        | Some e -> resolveExprC runner scopes (fun e2 -> cont (Some e2)) ctx e

    /// 解決済みの各フィールドをSELECTへ戻して継続へ渡す。
    and [<TailCall>] private finishResolvedSelect
        (stmt: SelectStatement)
        (k: SelectStatement -> Result<'r, DbError>)
        items
        joins
        whereE
        groupBy
        having
        orderBy
        limit
        offset
        =
        k
            { stmt with
                Items = items
                Joins = joins
                Where = whereE
                GroupBy = groupBy
                Having = having
                OrderBy = orderBy
                Limit = limit
                Offset = offset
            }

    /// サブクエリを解決してから論理木を組んで実行する（CPS）。
    /// 文の各フィールドを継続の連鎖で解決する。
    /// フィールドの数は固定なので、この関数自身は再帰しない。
    /// `scopes` の先頭はこのクエリの入力スキーマ（行は実行時に確定するので None）。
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

        let hasSubquery =
            stmt.Items |> List.exists (fun item -> Expr.hasSubquery item.Expression)
            || stmt.Joins |> List.exists (fun j -> Expr.hasSubquery j.On)
            || stmt.Where |> Option.exists Expr.hasSubquery
            || stmt.GroupBy |> List.exists Expr.hasSubquery
            || stmt.Having |> Option.exists Expr.hasSubquery
            || stmt.OrderBy |> List.exists (fun k -> Expr.hasSubquery k.Expression)
            || stmt.Limit |> Option.exists Expr.hasSubquery
            || stmt.Offset |> Option.exists Expr.hasSubquery

        if not hasSubquery then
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
                                                stmt
                                                k
                                                items
                                                joins
                                                whereE
                                                groupBy
                                                having
                                                orderBy
                                                limit
                                                offset))))))))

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

    /// 式の葉にあるサブクエリを解決して、値・リテラル・IN リストへ置き換える（CPS）。
    /// 外側の行を参照する（相関）サブクエリは、実行時に外側行を受け取る
    /// `CorrelatedSubquery` へ置き換える。
    /// `Expr.rewriteWithC` に渡すので、引数は `runner -> scopes -> ctx -> 式 -> 継続` の順。
    /// 種類ごとの処理は `resolveScalarSubqueryC` / `resolveExistsSubqueryC` / `resolveInSubqueryC` が持つ。
    /// この関数は振り分けだけを行う（自己再帰なし）。
    and private resolveLeafC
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

    /// スカラーサブクエリ1つを解決する（CPS）。
    and private resolveScalarSubqueryC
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
                if plan.Header.Columns.Length <> 1 then
                    err (singleColumnSubqueryMessage plan.Header.Columns.Length)
                else
                    let refs = PlanScope.outerRefs plan.Input scopes plan.Tree

                    if List.isEmpty refs then
                        match PlanCorrelated.runScalarSubqueryFirstRow plan with
                        | Error e -> err e
                        | Ok None -> k (Expr.Literal Literal.Null)
                        | Ok(Some value) -> k (Expr.Value value)
                    else
                        let cache = PlanCorrelated.correlatedCacheFor ctx scopes refs

                        let run row =
                            PlanCorrelated.memoizeCorrelated
                                cache
                                (fun row -> PlanCorrelated.runScalarCorrelatedSubquery runner ctx scopes sel plan row)
                                row

                        PlanCorrelated.registerCorrelatedPlan ctx sel plan CorrelatedKind.Scalar None refs run k)
            ctx
            sel

    /// EXISTS サブクエリ1つを解決する（CPS）。
    /// 相関 `EXISTS` は、単一の等値相関なら `IN` 集合へ書き換える。
    and private resolveExistsSubqueryC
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
                        PlanCorrelated.registerExistsCorrelated runner ctx scopes sel plan refs k

                    match PlanCorrelated.tryExtractExistsCorrelation ctx.Decorrelate plan.Input scopes sel with
                    | None -> correlated ()
                    | Some(outerExpr, innerExpr, remainingWhere) ->
                        resolveExtractedExistsC runner scopes ctx sel outerExpr innerExpr remainingWhere correlated k)
            ctx
            sel

    /// 等値相関を取り出した `EXISTS` の内側SELECTを計画し、外側式の `IN` 集合へ置き換える（CPS）。
    /// 取り出した形が使えないときは `fallback`（元の `EXISTS` の相関実行）へ戻す。
    and private resolveExtractedExistsC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (sel: SelectStatement)
        (outerExpr: Expr)
        (innerExpr: Expr)
        (remainingWhere: Expr option)
        (fallback: unit -> Result<'r, DbError>)
        (k: Expr -> Result<'r, DbError>)
        =
        let innerSel =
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

        planCoreCWith
            runner
            scopes
            (fun innerPlan ->
                match PlanScope.outerRefs innerPlan.Input scopes innerPlan.Tree with
                | [] when innerPlan.Header.Columns.Length = 1 ->
                    PlanCorrelated.withMembership ("exists:" + SubqueryKey.ofStatement sel) innerPlan
                    >>= fun membership ->
                        let inSet = Expr.InSet(outerExpr, membership, false)

                        k (Expr.FuncCall("COALESCE", [ inSet; Expr.Literal(Literal.Bool false) ]))
                | _ -> fallback ())
            ctx
            innerSel

    /// INサブクエリ1つを解決する（CPS）。
    and private resolveInSubqueryC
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
                if plan.Header.Columns.Length <> 1 then
                    err (singleColumnSubqueryMessage plan.Header.Columns.Length)
                else
                    match PlanScope.outerRefs plan.Input scopes plan.Tree with
                    | [] ->
                        PlanCorrelated.withMembership (SubqueryKey.ofStatement sel) plan
                        >>= fun membership -> k (Expr.InSet(left, membership, negated))
                    | refs ->
                        let currentSchema =
                            match scopes with
                            | s :: _ -> s.Schema
                            | [] -> Schema.Empty

                        let resolve = Eval.prepare currentSchema [ left ]
                        let cache = PlanCorrelated.correlatedCacheFor ctx scopes refs

                        let run row =
                            PlanCorrelated.memoizeCorrelated
                                cache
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

                        match Eval.checkPrepared resolve with
                        | Error e -> err e
                        | Ok() ->
                            PlanCorrelated.registerCorrelatedPlan
                                ctx
                                sel
                                plan
                                (CorrelatedKind.InSubquery negated)
                                (Some left)
                                refs
                                run
                                k)
            ctx
            sel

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
                OptimizerExec.exec plan.Context plan.Tree plan.Input
                >>= fun op -> k (plan.Header, op))
            ctx
            stmt

    /// 相関サブクエリを外側行ごとに再計画して実行する。
    /// 外側参照を値へ置換した文を渡すので、ここから先は通常のサブクエリ解決と同じ経路を通る。
    /// <remarks>
    /// 入れ子の相関サブクエリも同じ手順で実行するため、自分自身を runner として
    /// 計画関数 `planSelectCWith` に渡す必要があり `let rec` にしている。
    /// 実際の再帰呼び出しは `Run` の末尾位置で起きるので、外側行が増えてもフレームは積み上がらない。
    /// </remarks>
    let rec private runSubquery (outer: OuterScope list) (ctx: ExecContext) (stmt: SelectStatement) =
        runSubquery |> planSelectCWith outer ret ctx stmt

    /// DML（INSERT / UPDATE / DELETE）の式に含まれるサブクエリを解決する。
    /// `schema` は行ごとに評価するときの対象行のスキーマ
    /// （INSERTのように行がない文は `Schema.empty`）。
    let resolveDmlExprWith (schema: Schema) (ctx: ExecContext) =
        resolveExprC
            runSubquery
            [
                {
                    Schema = schema
                    Row = None
                    Stable = false
                }
            ]
            ret
            ctx

    /// DMLの式に含まれるサブクエリを解決する（対象行のスキーマなし）。
    let resolveDmlExpr = resolveDmlExprWith Schema.Empty

    /// 外側スコープなしでSELECTを計画・実行する（CPS）。
    let private planSelectC (k: (Schema * Op) -> Result<'r, DbError>) (ctx: ExecContext) (stmt: SelectStatement) =
        runSubquery |> planSelectCWith [] k ctx stmt

    /// SELECT文を計画・実行して、結果（列名 + 未消費の Op）を返す。
    /// 行の配列化は呼び出し側（Engine）で行う。
    let runSelect =
        planSelectC (fun (schema, op) -> ret (schema.Columns |> Array.map (fun c -> c.Name), op))

    /// EXPLAIN用にSELECTの論理計画だけを組み立てる（実行はしない）。
    /// サブクエリは計画時に解決するため、実際に評価されるものがある
    /// （通常の SELECT と同じ計画経路を通る）。
    let explainSelect (ctx: ExecContext) (stmt: SelectStatement) =
        planCoreCWith runSubquery [] ret ctx stmt
