// ===========================================================================
// Plan — SELECTの計画（派生テーブル・CPS相互再帰）と実行の入口（`runSelect`）。
// ===========================================================================

namespace RykDb.Core

module internal Plan =
    /// サブクエリの列数が1でないときのエラー。
    let private singleColumnSubqueryMessage (count: int) =
        sprintf "サブクエリは1列だけを返す必要があります（%d列）" count |> DbError.typeError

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

    /// FROM / JOINの入力を `TableRef` に読み替える。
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

    /// 別名を実行文脈へ登録する（無ければそのまま）。
    let private withSourceAlias (schema: TableSchema) (alias: string option) (c: ExecContext) =
        match alias with
        | None -> c
        | Some a -> ExecContext.withSchema a schema c

    /// 1つのテーブル参照を実行文脈と入力スキーマへ登録する。
    let private registerOneSource (derived: Map<string, PlannedQuery>) (c: ExecContext, acc: Schema) (r: TableRef) =
        match derived |> Map.tryFind ((defaultArg r.Alias r.Name).ToLowerInvariant()) with
        | Some plan -> ret (c, Schema.concat acc plan.Output)
        | None ->
            result {
                let realName = r.Name
                let! schema = ExecContext.schemaOf realName c
                let c1 = ExecContext.withSchema realName schema c
                let c2 = withSourceAlias schema r.Alias c1
                return c2, Schema.concat acc (Schema.ofTable realName r.Alias schema)
            }

    /// 文の入力（FROM / JOIN）を実テーブルとして登録する。
    /// 派生テーブルはスキーマだけを連結する（カタログにもctx.Schemasにも登録しない）。
    /// 派生の引き当ては参照名（別名があれば別名）で行う。
    /// 実表名で引くと、実表に別名を付けても他の派生の別名と衝突して別の計画を使う。
    let private registerSources (ctx: ExecContext) (derived: Map<string, PlannedQuery>) =
        foldOk (registerOneSource derived) (ctx, Schema.Empty)

    /// テーブル参照の重複判定に使う名前。
    let private sourceNameKey (r: TableRef) =
        (defaultArg r.Alias r.Name).ToLowerInvariant()

    /// 解決済みのソースをFROMとJOINに分ける。
    let private splitFromAndJoins (stmt: SelectStatement) (rewritten: TableSource list) =
        if Option.isSome stmt.From then
            match rewritten with
            | first :: rest -> Some first, rest
            | [] -> None, []
        else
            None, rewritten

    /// 解決済みのFROM/JOINから文を組み直す。
    let private rewriteResolvedSources (stmt: SelectStatement) (rewritten: TableSource list) =
        let fromSource, joinSources = splitFromAndJoins stmt rewritten

        let joins =
            List.map2 (fun (j: JoinClause) t -> { j with Table = t }) stmt.Joins joinSources

        { stmt with
            From = fromSource
            Joins = joins
        }

    /// 集合演算の1枝を結合する。
    let private appendSetBranch
        (ctx: ExecContext)
        (acc: PlannedQuery)
        (kind: SetOperationKind option, plan: PlannedQuery)
        =
        match kind with
        | Some kind -> PlanSetOp.appendSetBranch kind ctx acc plan
        | None -> ret acc

    /// 計画済みの集合演算枝を左から結合する。
    let private combineSetBranches (ctx: ExecContext) (planned: (SetOperationKind option * PlannedQuery) list) =
        match planned with
        | [] -> DbError.internalError "集合演算の枝が計画されていません" |> err
        | (_, first) :: rest -> foldOk (appendSetBranch ctx) first rest

    /// 複合SELECTの末尾句だけを残した文を作る。
    let private compoundTailStmt (stmt: SelectStatement) =
        { stmt with
            Items = []
            From = None
            Joins = []
            Where = None
            GroupBy = []
            Having = None
            SetOperations = []
        }

    /// 複合SELECTの外側スコープを作る。
    let private compoundScopes (combined: PlannedQuery) (outer: OuterScope list) =
        {
            Schema = combined.Output
            Row = None
            Stable = outer |> List.forall (fun s -> s.Stable)
        }
        :: outer

    /// 重複するテーブル参照の表示名を返す。
    let private duplicateSourceName (sources: TableRef list) =
        sources
        |> List.countBy sourceNameKey
        |> List.tryFind (fun (_, c) -> c > 1)
        |> Option.bind (fun (key, _) ->
            sources
            |> List.tryFind (fun r -> sourceNameKey r = key)
            |> Option.map (fun r -> defaultArg r.Alias r.Name))

    /// 計画結果のレコードを組み立てる。
    let private plannedQueryOf inputSchema ctx2 tree projection =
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
        }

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

    /// FROM / JOINに派生テーブルがあるか。
    let private hasDerivedSource (stmt: SelectStatement) =
        (match stmt.From with
         | Some(TableSource.Derived _) -> true
         | _ -> false)
        || stmt.Joins
           |> List.exists (fun j ->
               match j.Table with
               | TableSource.Derived _ -> true
               | _ -> false)

    /// 派生テーブルの計画へ別名の修飾を付ける。
    let private qualifyDerivedPlan (alias: string) (plan: PlannedQuery) =
        { plan with
            Output = withQualifier alias plan.Output
        }

    /// 文のFROM / JOINからテーブル参照を列挙する。
    let private sourceRefsOf (stmt: SelectStatement) =
        (match stmt.From with
         | None -> []
         | Some r -> [ sourceRef r ])
        @ (stmt.Joins |> List.map (fun j -> sourceRef j.Table))

    /// 相関スカラーサブクエリをキャッシュ付きで実行する。
    let private runScalarCorrelated runner scopes ctx sel plan refs row =
        PlanCorrelated.correlatedCacheFor ctx scopes refs
        |> PlanCorrelated.memoizeCorrelated
            (fun row -> PlanCorrelated.runScalarCorrelatedSubquery runner ctx scopes sel plan row)
            row

    /// スカラーサブクエリの計画結果を式へ変換する。
    /// 継続は受け取らない。
    let private scalarSubqueryResult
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
    let private extractedInnerSelect (sel: SelectStatement) (innerExpr: Expr) (remainingWhere: Expr option) =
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
    let private extractedExistsResult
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
    let private runInCorrelated runner scopes ctx sel plan left negated resolve refs row =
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
    let private inSubqueryResult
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

    /// 解決済みのSELECTから論理木を組み、計画レコードを返す。
    /// 継続は受け取らない。
    let private buildPlanFromResolved
        (ctx: ExecContext)
        (schema: Schema)
        (items: SelectItem list)
        (derived: Map<string, PlannedQuery>)
        (resolved: SelectStatement)
        =
        result {
            let! tree = PlanBuilder.buildLogicalWith ctx resolved derived
            let! tree = Decorrelate.rewrite ctx schema tree
            return plannedQueryOf schema ctx tree (SelectProjection.create schema items)
        }

    /// 複合SELECTの末尾句を結合済みの計画へ適用する。
    /// 継続は受け取らない。
    let private applySetTail (combined: PlannedQuery) (tail: SelectStatement) =
        PlanBuilderSelect.applySetOperationTail combined.Output tail combined.Tree
        |> Result.map (fun tree -> { combined with Tree = tree })

    /// 解決済みの各フィールドをSELECTへ戻して継続へ渡す。
    let private finishResolvedSelect
        (k: SelectStatement -> Result<'r, DbError>)
        (items: SelectItem list)
        (joins: JoinClause list)
        (whereE: Expr option)
        (groupBy: Expr list)
        (having: Expr option)
        (orderBy: SortKey list)
        (limit: Expr option)
        (offset: Expr option)
        (stmt: SelectStatement)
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
        let indexOnly = List.isEmpty stmt.OrderBy && stmt.Limit.IsNone && stmt.Offset.IsNone
        let ctx = ExecContext.withIndexOnly indexOnly ctx

        if List.isEmpty stmt.SetOperations then
            planSimpleCWith runner outer k ctx stmt
        else
            planCompoundCWith runner outer k ctx stmt

    /// 計画を実行して(ヘッダ, Op)を返す。
    /// 継続は受け取らない。
    let private executePlan (plan: PlannedQuery) =
        OptimizerExec.exec plan.Context plan.Tree plan.Input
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
        let indexOnly = List.isEmpty stmt.OrderBy && stmt.Limit.IsNone && stmt.Offset.IsNone
        planCoreCWith runSubquery [] ret (ExecContext.withIndexOnly indexOnly ctx) stmt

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
