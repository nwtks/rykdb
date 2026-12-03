// ===========================================================================
// PlanBuilderSelect — 集約・並び・投影・LIMITの組み立て。
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilderSelect =
    /// 集約クエリの部品（修飾済みのSELECT / ORDER BY / HAVING / GROUP BYと集約呼び出し）。
    type private AggParts =
        {
            SelectExprs: Expr list
            OrderExprs: Expr list
            Having: Expr option
            GroupBy: Expr list
            AllAggs: (AggFunc * bool * bool * Expr) list
        }

    /// HAVING 1式を修飾して集約呼び出しを集める。
    let private qualifyHavingOne (schema: Schema) (aliases: Map<string, Expr>) (h: Expr) =
        result {
            let! h' = Alias.substitute schema aliases h
            let! hs = Binder.qualifyMany schema [ h' ]

            match hs with
            | [ hv ] -> return Some hv, AggExpr.aggCalls [ hv ]
            | _ -> return! err (DbError.internalError "HAVING の修飾に失敗")
        }

    /// HAVINGを別名・修飾し、集約呼び出しも集める。
    let private qualifyHaving (schema: Schema) (aliases: Map<string, Expr>) (having: Expr option) =
        match having with
        | None -> ret (None, [])
        | Some h -> qualifyHavingOne schema aliases h

    /// GROUP BYを別名（集約を除く）・修飾する。
    let private qualifyGroupBy (schema: Schema) (aliases: Map<string, Expr>) (groups: Expr list) =
        let groupAliases = Alias.withoutAggregates aliases

        groups
        |> List.map (Alias.substitute schema groupAliases)
        |> all
        >>= Binder.qualifyMany schema

    /// SELECT項から星を除いた式を取り出す。
    let private selectExprsOf (stmt: SelectStatement) =
        stmt.Items
        |> List.map (fun item -> item.Expression)
        |> List.filter (function
            | Expr.Star -> false
            | Expr.QualifiedStar _ -> false
            | _ -> true)

    /// 修飾済み式からSELECT / ORDER BYの集約呼び出しを集める。
    let private aggCallsOf (qs: Expr list) (selectCount: int) =
        AggExpr.aggCalls (qs |> List.take selectCount), qs |> List.skip selectCount |> AggExpr.aggCalls

    /// ORDER BYの式を別名置換して修飾する。
    let private qualifiedOrderExprsOf (schema: Schema) (aliases: Map<string, Expr>) (stmt: SelectStatement) =
        stmt.OrderBy
        |> List.map (fun k -> Alias.substitute schema aliases k.Expression)
        |> all

    /// 修飾結果から集約クエリの部品を組み立てる。
    let private aggPartsOf selectExprs orderExprs having groupBy selectAggs orderAggs havingAggs =
        {
            SelectExprs = selectExprs
            OrderExprs = orderExprs
            Having = having
            GroupBy = groupBy
            AllAggs = selectAggs @ orderAggs @ havingAggs
        }

    /// SELECT / ORDER BYを修飾して集約呼び出しを集める。
    let private qualifiedSelectOrderAggsOf (schema: Schema) (aliases: Map<string, Expr>) (stmt: SelectStatement) =
        result {
            let selectExprs = selectExprsOf stmt
            let! orderExprs = qualifiedOrderExprsOf schema aliases stmt
            let! qs = Binder.qualifyMany schema (selectExprs @ orderExprs)
            let selectAggs, orderAggs = aggCallsOf qs (List.length selectExprs)
            return selectExprs, orderExprs, selectAggs, orderAggs
        }

    /// SELECT / ORDER BY / HAVING / GROUP BYを修飾し、集約呼び出しを集める。
    let private collectAggParts (schema: Schema) (stmt: SelectStatement) =
        let aliases = Alias.dropCyclic (Alias.ofItems stmt.Items)

        result {
            let! selectExprs, orderExprs, selectAggs, orderAggs =
                qualifiedSelectOrderAggsOf schema aliases stmt

            let! having, havingAggs = qualifyHaving schema aliases stmt.Having
            let! groupBy = qualifyGroupBy schema aliases stmt.GroupBy
            return aggPartsOf selectExprs orderExprs having groupBy selectAggs orderAggs havingAggs
        }

    /// SELECT * かどうか。
    let private hasStarOf (stmt: SelectStatement) =
        stmt.Items.IsEmpty
        || stmt.Items
           |> List.exists (fun item ->
               match item.Expression with
               | Expr.Star
               | Expr.QualifiedStar _ -> true
               | _ -> false)

    /// HAVINGに相関サブクエリがあるか。
    let private havingCorrelatedOf (parts: AggParts) =
        match parts.Having with
        | Some h -> Expr.hasCorrelated h
        | None -> false

    /// 出力式に相関サブクエリがあるか。
    let private correlatedInOutputOf (parts: AggParts) =
        parts.SelectExprs |> List.exists Expr.hasCorrelated
        || parts.OrderExprs |> List.exists Expr.hasCorrelated
        || parts.GroupBy |> List.exists Expr.hasCorrelated
        || havingCorrelatedOf parts

    /// 集約もGROUP BYもないときのHAVINGエラー。
    let private havingOnlyErrorOf (parts: AggParts) =
        match parts.Having with
        | Some _ -> "HAVING には GROUP BY か集約関数が必要です" |> DbError.create ErrorKind.SyntaxError |> Some
        | None -> None

    /// 集約クエリの静的な検査エラー（相関サブクエリ・SELECT *・HAVING単独）。
    let private aggQueryErrorOf (stmt: SelectStatement) (parts: AggParts) =
        let hasAgg = not (List.isEmpty parts.AllAggs)
        let hasGroupBy = not (List.isEmpty parts.GroupBy)

        if (hasAgg || hasGroupBy) && correlatedInOutputOf parts then
            "GROUP BY / 集約関数を使うクエリの SELECT / HAVING / ORDER BY では相関サブクエリを使えません"
            |> DbError.create ErrorKind.SyntaxError
            |> Some
        elif (hasAgg || hasGroupBy) && hasStarOf stmt then
            "GROUP BY / 集約関数を使うときは SELECT * を書けません（列を明示してください）"
            |> DbError.create ErrorKind.SyntaxError
            |> Some
        elif not (hasAgg || hasGroupBy) then
            havingOnlyErrorOf parts
        else
            None

    /// 集約クエリを静的に検査する。
    let private checkAggQuery (stmt: SelectStatement) (parts: AggParts) =
        match aggQueryErrorOf stmt parts with
        | Some e -> err e
        | None -> ret ()

    /// 集約ノード（とHAVING）を作る。
    let private aggNodeOf (parts: AggParts) (tree: Logical) =
        let aggNode = Logical.Aggregate(parts.GroupBy, parts.AllAggs, tree)

        match parts.Having with
        | None -> aggNode
        | Some hv -> Logical.Having(hv, parts.AllAggs, parts.GroupBy, aggNode)

    /// 集約ノード（とHAVING）を張る。
    let private aggregateTree (schema: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! parts = collectAggParts schema stmt
            let! () = checkAggQuery stmt parts

            if List.isEmpty parts.AllAggs && List.isEmpty parts.GroupBy then
                return tree
            else
                return aggNodeOf parts tree
        }

    /// 集約・GROUP BY・HAVINGがあるか。
    let private hasAggregateOrGroupOf (stmt: SelectStatement) =
        not (List.isEmpty stmt.GroupBy)
        || stmt.Having.IsSome
        || stmt.Items |> List.exists (fun item -> Expr.isAggregate item.Expression)
        || stmt.OrderBy |> List.exists (fun k -> Expr.isAggregate k.Expression)

    /// 集約・GROUP BY・HAVINGがあれば集約ノードを張る。
    let private applyAggregate (schema: Schema) (stmt: SelectStatement) (tree: Logical) =
        if not (hasAggregateOrGroupOf stmt) then
            ret tree
        else
            aggregateTree schema stmt tree

    /// 星をスキーマの列式へ展開する（失敗したら元の式）。
    let private starColumnsOf (schema: Schema) (e: Expr) =
        match Schema.expandStar e schema with
        | Some(_, cols) ->
            cols
            |> List.map (fun c ->
                Expr.Column
                    {
                        Qualifier = c.Qualifier
                        Name = c.Name
                    })
        | None -> [ e ]

    /// SELECT項を展開する（`*` / `t.*` はスキーマの列並びへ）。
    let private expandItem (schema: Schema) (item: SelectItem) =
        match item.Expression with
        | Expr.Star
        | Expr.QualifiedStar _ -> starColumnsOf schema item.Expression
        | e -> [ e ]

    /// ORDER BYの序数を出力式へ解決する。
    let private ordinalItemOf (outputExprs: Expr list) (itemCount: int) (n: int64) =
        if n < 1L || n > int64 itemCount then
            sprintf "ORDER BY の列番号 %d は範囲外です" n
            |> DbError.create ErrorKind.SyntaxError
            |> err
        else
            match List.tryItem (int n - 1) outputExprs with
            | None -> err (DbError.internalError "ORDER BY の列番号が解決できません")
            | Some item -> ret item

    /// ORDER BYの序数（`ORDER BY 2`）を出力式へ解決する。
    let private ordinalExpr (outputExprs: Expr list) (itemCount: int) =
        function
        | Expr.Literal(Literal.Int n) -> ordinalItemOf outputExprs itemCount n
        | e -> ret e

    /// ORDER BYの式を序数解決と別名置換へ変換する。
    let private orderExprsOf
        (schema: Schema)
        (aliases: Map<string, Expr>)
        (outputExprs: Expr list)
        (stmt: SelectStatement)
        =
        let itemCount = List.length outputExprs

        stmt.OrderBy
        |> List.map (fun k ->
            ordinalExpr outputExprs itemCount k.Expression
            >>= Alias.substitute schema aliases)
        |> all

    /// 修飾済み式からSortKeyを作る。
    let private sortKeysOf (qualified: Expr list) (stmt: SelectStatement) =
        List.map2 (fun e (k: SortKey) -> { k with Expression = e }) qualified stmt.OrderBy

    /// 走査順で間に合うなら並び替えを省略する。
    let private sortTreeOf (ctx: ExecContext) (stmt: SelectStatement) (schema: Schema) keys tree =
        if JoinPlanning.sortIsRedundant ctx stmt schema keys tree then
            tree
        else
            Logical.Sort(keys, tree)

    /// ORDER BYの式を修飾してSortKeyを作る。
    let private qualifiedSortKeysOf (schema: Schema) (stmt: SelectStatement) =
        result {
            let aliases = Alias.dropCyclic (Alias.ofItems stmt.Items)
            let outputExprs = stmt.Items |> List.collect (expandItem schema)
            let! exprs = orderExprsOf schema aliases outputExprs stmt
            let! qualified = Binder.qualifyMany schema exprs
            return sortKeysOf qualified stmt
        }

    /// ORDER BYを張る。走査順で間に合うなら省略する。
    let private applySort (ctx: ExecContext) (stmt: SelectStatement) (schema: Schema) (tree: Logical) =
        if List.isEmpty stmt.OrderBy then
            ret tree
        else
            result {
                let! keys = qualifiedSortKeysOf schema stmt
                return sortTreeOf ctx stmt schema keys tree
            }

    /// SELECT項の式を修飾する。
    let private qualifyItems (schema: Schema) =
        List.map (fun item ->
            Binder.qualify schema item.Expression
            |> Result.map (fun e -> { item with Expression = e }))
        >> all

    /// LIMIT / OFFSETの値を評価する。
    let private countOf (label: string) (e: Expr option) (defaultValue: int) =
        match e with
        | None -> ret defaultValue
        | Some e -> JoinPlanning.evalCount label e

    /// LIMIT / OFFSETを張る。
    let private applyLimit (stmt: SelectStatement) (tree: Logical) =
        match stmt.Limit, stmt.Offset with
        | None, None -> ret tree
        | _ ->
            result {
                let! limit = countOf "LIMIT" stmt.Limit -1
                let! offset = countOf "OFFSET" stmt.Offset 0
                return Logical.Limit(offset, limit, tree)
            }

    /// DISTINCTを適用する。
    let private dedupeOf (stmt: SelectStatement) (tree: Logical) =
        if stmt.Distinct then Logical.Distinct tree else tree

    /// 投影とDISTINCTを適用する。
    let private projectedTreeOf (schema: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! items = qualifyItems schema stmt.Items
            return dedupeOf stmt (Logical.Project(items, tree))
        }

    /// 残り述語・集約・並び・投影・DISTINCT・LIMITを適用する。
    let finalTreeOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (allSchema: Schema)
        (remaining: Expr list)
        (joined: Logical)
        =
        result {
            let! filtered = JoinPlanning.withPredicates remaining joined
            let! withAgg = applyAggregate allSchema stmt filtered
            let! withSorted = applySort ctx stmt allSchema withAgg
            let! projected = projectedTreeOf allSchema stmt withSorted
            return! applyLimit stmt projected
        }

    /// ORDER BYの序数を出力スキーマの列名へ解決する。
    let private ordinalOutputKeyOf (output: Schema) (n: int64) =
        if n < 1L || n > int64 output.Columns.Length then
            sprintf "ORDER BY の列番号 %d は範囲外です" n
            |> DbError.create ErrorKind.SyntaxError
            |> err
        else
            ret
                {
                    Qualifier = None
                    Name = output.Columns.[int n - 1].Name
                }

    /// ORDER BYの序数を出力スキーマの列名へ解決する。
    let private sortKeyOfOutput (output: Schema) (k: SortKey) =
        match k.Expression with
        | Expr.Literal(Literal.Int n) ->
            ordinalOutputKeyOf output n
            |> Result.map (fun column ->
                { k with
                    Expression = Expr.Column column
                })
        | e -> ret { k with Expression = e }

    /// LIMIT / OFFSETの値を評価する（既定値付き）。
    let private countValueOf (label: string) (e: Expr option) (defaultValue: int) =
        match e with
        | None -> ret defaultValue
        | Some e -> JoinPlanning.evalCount label e

    /// LIMIT / OFFSETを評価する。
    let private limitOffsetOf (stmt: SelectStatement) =
        result {
            let! limit = countValueOf "LIMIT" stmt.Limit -1
            let! offset = countValueOf "OFFSET" stmt.Offset 0
            return limit, offset
        }

    /// 集合演算のORDER BYを出力スキーマで解決する。
    let private sortKeysOfOutput (output: Schema) (stmt: SelectStatement) =
        stmt.OrderBy |> List.map (sortKeyOfOutput output) |> all

    /// 集合演算全体のORDER BYを張る。
    let private sortedTreeOf (output: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! keys = sortKeysOfOutput output stmt
            return if List.isEmpty keys then tree else Logical.Sort(keys, tree)
        }

    /// LIMIT / OFFSETを適用する。
    let private limitTreeOf (stmt: SelectStatement) (tree: Logical) =
        if stmt.Limit.IsNone && stmt.Offset.IsNone then
            ret tree
        else
            result {
                let! limit, offset = limitOffsetOf stmt
                return Logical.Limit(offset, limit, tree)
            }

    /// 集合演算全体に掛かるORDER BY / LIMIT / OFFSETを論理木へ適用する。
    /// ORDER BYは先頭のSELECTの出力列（列名・別名・序数）で解決する。
    /// 枝単位のORDER BY / LIMITは持てない（構文上も全体に掛かる）。
    let applySetOperationTail (output: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! sorted = sortedTreeOf output stmt tree
            return! limitTreeOf stmt sorted
        }
