// ===========================================================================
// PlanBuilderAggregate — 集約・GROUP BY・HAVINGの修飾と集約木の組み立て。
// 依存: AggExpr / Alias / Binder / DbError / Expr / Logical
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilderAggregate =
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
            | _ -> return! err (DbError.internalError "HAVINGの修飾に失敗")
        }

    /// HAVINGを別名・修飾し、集約呼び出しも集める。
    let private qualifyHaving (schema: Schema) (aliases: Map<string, Expr>) =
        function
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
        | Some _ -> "HAVINGにはGROUP BYか集約関数が必要です" |> DbError.create ErrorKind.SyntaxError |> Some
        | None -> None

    /// 集約クエリの静的な検査エラー（相関サブクエリ・SELECT *・HAVING単独）。
    let private aggQueryErrorOf (stmt: SelectStatement) (parts: AggParts) =
        let hasAgg = not (List.isEmpty parts.AllAggs)
        let hasGroupBy = not (List.isEmpty parts.GroupBy)

        if (hasAgg || hasGroupBy) && correlatedInOutputOf parts then
            "GROUP BY / 集約関数を使うクエリのSELECT / HAVING / ORDER BYでは相関サブクエリを使えません"
            |> DbError.create ErrorKind.SyntaxError
            |> Some
        elif (hasAgg || hasGroupBy) && hasStarOf stmt then
            "GROUP BY / 集約関数を使うときはSELECT '*' を書けません（列を明示してください）"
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
    let applyAggregate (schema: Schema) (stmt: SelectStatement) (tree: Logical) =
        if not (hasAggregateOrGroupOf stmt) then
            ret tree
        else
            aggregateTree schema stmt tree
