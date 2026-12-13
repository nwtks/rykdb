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
    let private applyAggregate (schema: Schema) (stmt: SelectStatement) (tree: Logical) =
        if not (hasAggregateOrGroupOf stmt) then
            ret tree
        else
            aggregateTree schema stmt tree

    /// 索引順で先頭から読める型か。
    /// REALは索引キーの順序が `compareValuesV`（NaN・±0.0）と一致しない場合があるため除く。
    let private minEndpointTypeOk =
        function
        | DataType.Integer
        | DataType.Decimal
        | DataType.Text
        | DataType.Date
        | DataType.Timestamp -> true
        | _ -> false

    /// Filterを剥がしてSeqScanを探す。
    [<TailCall>]
    let rec private baseSeqScanOf =
        function
        | Logical.Filter(_, child) -> baseSeqScanOf child
        | Logical.Scan(name, ScanMethod.SeqScan) -> Some name
        | _ -> None

    /// 積んだ述語を内側から順にFilterで包む。
    let private wrapWithPredicates (predicates: Expr list) (node: Logical) =
        predicates
        |> List.fold (fun acc predicate -> Logical.Filter(predicate, acc)) node

    /// SeqScanを指定の走査方法へ置き換える（Filterの下まで辿る）。
    /// 述語は明示スタックに積み、戻りで組み直す（末尾再帰）。
    [<TailCall>]
    let rec private replaceSeqScanLoop (name: string) (method: ScanMethod) (predicates: Expr list) =
        function
        | Logical.Scan(n, ScanMethod.SeqScan) when SqlName.equal n name ->
            wrapWithPredicates predicates (Logical.Scan(n, method))
        | Logical.Filter(p, child) -> replaceSeqScanLoop name method (p :: predicates) child
        | other -> wrapWithPredicates predicates other

    /// Filterを保ったままSeqScanの走査方法を差し替える。
    let private replaceSeqScanWith (name: string) (method: ScanMethod) (tree: Logical) =
        replaceSeqScanLoop name method [] tree

    /// Filterを剥がして走査ノード（名前と方法）を探す。
    [<TailCall>]
    let rec private baseScanNodeOf =
        function
        | Logical.Filter(_, child) -> baseScanNodeOf child
        | Logical.Scan(name, method) -> Some(name, method)
        | _ -> None

    /// 走査ノードの走査方法を差し替える（Filterは保つ）。
    [<TailCall>]
    let rec private replaceScanMethodLoop (predicates: Expr list) (name: string) (method: ScanMethod) =
        function
        | Logical.Scan(n, _) when SqlName.equal n name -> wrapWithPredicates predicates (Logical.Scan(n, method))
        | Logical.Filter(p, child) -> replaceScanMethodLoop (p :: predicates) name method child
        | other -> wrapWithPredicates predicates other

    /// Filterを保ったまま走査方法を差し替える。
    let private replaceScanMethodWith = replaceScanMethodLoop []

    /// 昇順の走査方法が先頭に返す列（主キー先頭 / 索引先頭）。
    let private ascendingLeadingColumnOf (table: TableSchema) =
        function
        | ScanMethod.RangeScan _
        | ScanMethod.PkPrefixScan _
        | ScanMethod.PkPrefixRangeScan _ -> TableSchema.primaryKeyColumns table |> Array.tryHead
        | ScanMethod.IndexRangeScan(indexName, _, _) ->
            table.Indexes
            |> List.tryFind (fun idx -> SqlName.equal idx.Name indexName)
            |> Option.bind (fun idx -> List.tryHead idx.Columns)
        | _ -> None

    /// 昇順の範囲走査を降順の走査へ変換する（既に降順ならそのまま）。
    /// 境界は両端包含のまま引き継ぐ（厳密な比較はFilterが担う）。
    let private descendingOf =
        function
        | ScanMethod.RangeScan(name, lower, upper) ->
            Some(ScanMethod.RangeScanDesc(name, (if lower.Length = 0 then None else Some lower), upper))
        | ScanMethod.IndexRangeScan(indexName, lower, upper) ->
            Some(ScanMethod.IndexRangeScanDesc(indexName, (if lower.Length = 0 then None else Some lower), upper))
        | ScanMethod.RangeScanDesc _
        | ScanMethod.IndexRangeScanDesc _ as method -> Some method
        | _ -> None

    /// 降順の走査方法が先頭に返す列（主キー先頭 / 索引先頭）。
    let private descendingLeadingColumnOf (table: TableSchema) =
        function
        | ScanMethod.RangeScanDesc _ -> TableSchema.primaryKeyColumns table |> Array.tryHead
        | ScanMethod.IndexRangeScanDesc(indexName, _, _) ->
            table.Indexes
            |> List.tryFind (fun idx -> SqlName.equal idx.Name indexName)
            |> Option.bind (fun idx -> List.tryHead idx.Columns)
        | _ -> None

    /// 端点最適化で使うテーブル定義（索引込み）。
    let private endpointTableOf (ctx: ExecContext) (r: TableRef) =
        Catalog.findTable r.Name ctx.Catalog
        |> Option.bind (fun defn ->
            match Catalog.toSchema defn with
            | Error _ -> None
            | Ok table ->
                Some
                    { table with
                        Indexes = Catalog.indexSchemasOf r.Name ctx.Catalog
                    })

    /// MINの引数の列を、主キー先頭または索引先頭の昇順で先頭から読める走査方法へ変換する。
    let private minEndpointScanOf (displaySchema: Schema) (table: TableSchema) (column: ColumnRef) (scanName: string) =
        match Schema.resolve column displaySchema with
        | Error _ -> None
        | Ok index ->
            let col = table.Columns.[index]

            if not (minEndpointTypeOk col.DataType) then
                None
            else
                let pkColumns = TableSchema.primaryKeyColumns table

                if pkColumns.Length > 0 && SqlName.equal pkColumns.[0] col.Name then
                    Some(ScanMethod.RangeScan(scanName, [||], None))
                else
                    table.Indexes
                    |> List.tryPick (fun idx ->
                        match idx.Columns with
                        | first :: _ when SqlName.equal first col.Name ->
                            Some(ScanMethod.IndexRangeScan(idx.Name, [||], None))
                        | _ -> None)

    /// 列参照の修飾子がテーブル参照の名前（別名または実表名）と一致するか。
    let private qualifierMatches (column: ColumnRef) (r: TableRef) =
        match column.Qualifier with
        | Some q -> SqlName.equal q (defaultArg r.Alias r.Name) || SqlName.equal q r.Name
        | None -> true

    /// 外側の列を参照しているか（相関サブクエリの内側ならtrue）。
    /// 端点走査へ置き換えるとdecorrelationが`Limit`を剥がせなくなるため、
    /// 外側参照がある文ではMIN/MAXの端点最適化をしない。
    let private hasOuterRefs (schema: Schema) (stmt: SelectStatement) =
        let exprs = Option.toList stmt.Where @ Option.toList stmt.Having

        exprs
        |> List.exists (fun e ->
            Expr.columnRefs e
            |> List.exists (fun c -> Schema.resolve c schema |> Result.isError))

    /// MIN(列) を索引端点（先頭1行）で求める子木を作る。
    /// 単一テーブル・GROUP BYなし・MINが1つだけのときに限る。
    /// 主キー先頭列なら主キー順、そうでなければ列が先頭の索引を使う。
    /// 既に昇順の索引走査が選ばれている場合は先頭1行で打ち切るだけでよい。
    let private minEndpointChildOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (column: ColumnRef)
        (child: Logical)
        =
        match stmt.From with
        | Some(TableSource.Named r) when
            List.isEmpty stmt.Joins
            && not stmt.Distinct
            && qualifierMatches column r
            && not (hasOuterRefs schema stmt)
            ->
            match baseScanNodeOf child with
            | None -> child
            | Some(scanName, method) ->
                match endpointTableOf ctx r with
                | None -> child
                | Some table ->
                    let displaySchema = Schema.ofTable r.Name r.Alias table

                    match Schema.resolve column displaySchema with
                    | Error _ -> child
                    | Ok index ->
                        let col = table.Columns.[index]
                        let notNull = Expr.IsNull(Expr.Column column, true)

                        if not (minEndpointTypeOk col.DataType) then
                            child
                        else
                            match method with
                            | ScanMethod.SeqScan ->
                                match minEndpointScanOf displaySchema table column scanName with
                                | Some scanMethod ->
                                    let scan = replaceSeqScanWith scanName scanMethod child
                                    Logical.Limit(0, 1, Logical.Filter(notNull, scan))
                                | None -> child
                            | _ ->
                                match ascendingLeadingColumnOf table method with
                                | Some leading when SqlName.equal leading col.Name ->
                                    Logical.Limit(0, 1, Logical.Filter(notNull, child))
                                | _ -> child
        | _ -> child

    /// MINが1つだけで、引数が単純な列参照ならその列を返す。
    let private minColumnOf =
        function
        | [ AggFunc.Min, false, false, Expr.Column column ] -> Some column
        | _ -> None

    /// MAXが1つだけで、引数が単純な列参照ならその列を返す。
    let private maxColumnOf =
        function
        | [ AggFunc.Max, false, false, Expr.Column column ] -> Some column
        | _ -> None

    /// MAXの引数の列を、主キー先頭または索引先頭の降順で先頭から読める走査方法へ変換する。
    let private maxEndpointScanOf (displaySchema: Schema) (table: TableSchema) (column: ColumnRef) (scanName: string) =
        match Schema.resolve column displaySchema with
        | Error _ -> None
        | Ok index ->
            let col = table.Columns.[index]

            if not (minEndpointTypeOk col.DataType) then
                None
            else
                let pkColumns = TableSchema.primaryKeyColumns table

                if pkColumns.Length > 0 && SqlName.equal pkColumns.[0] col.Name then
                    Some(ScanMethod.RangeScanDesc(scanName, None, None))
                else
                    table.Indexes
                    |> List.tryPick (fun idx ->
                        match idx.Columns with
                        | first :: _ when SqlName.equal first col.Name ->
                            Some(ScanMethod.IndexRangeScanDesc(idx.Name, None, None))
                        | _ -> None)

    /// MAX(列) を主キー先頭または索引先頭の逆順端点（先頭1行）で求める子木を作る。
    /// 既に昇順の範囲走査が選ばれている場合は境界を引き継いで降順走査へ変換する。
    let private maxEndpointChildOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (column: ColumnRef)
        (child: Logical)
        =
        match stmt.From with
        | Some(TableSource.Named r) when
            List.isEmpty stmt.Joins
            && not stmt.Distinct
            && qualifierMatches column r
            && not (hasOuterRefs schema stmt)
            ->
            match baseScanNodeOf child with
            | None -> child
            | Some(scanName, method) ->
                match endpointTableOf ctx r with
                | None -> child
                | Some table ->
                    let displaySchema = Schema.ofTable r.Name r.Alias table

                    match Schema.resolve column displaySchema with
                    | Error _ -> child
                    | Ok index ->
                        let col = table.Columns.[index]
                        let notNull = Expr.IsNull(Expr.Column column, true)

                        if not (minEndpointTypeOk col.DataType) then
                            child
                        else
                            match method with
                            | ScanMethod.SeqScan ->
                                match maxEndpointScanOf displaySchema table column scanName with
                                | Some scanMethod ->
                                    let scan = replaceSeqScanWith scanName scanMethod child
                                    Logical.Limit(0, 1, Logical.Filter(notNull, scan))
                                | None -> child
                            | _ ->
                                match descendingOf method with
                                | Some descMethod when
                                    Option.exists (SqlName.equal col.Name) (descendingLeadingColumnOf table descMethod)
                                    ->
                                    let scan = replaceScanMethodWith scanName descMethod child
                                    Logical.Limit(0, 1, Logical.Filter(notNull, scan))
                                | _ -> child
        | _ -> child

    /// 列参照をスキーマの列名へ解決する。
    let private columnNameOfInput (schema: Schema) (e: Expr) =
        match Schema.tryAsColumnRef e with
        | Some c ->
            match Schema.resolve c schema with
            | Ok i -> Some schema.Columns.[i].Name
            | Error _ -> None
        | None -> None

    /// 式の並びをスキーマの列名へ解決する（列参照でない・解決できない場合はNone）。
    let private simpleColumnNamesOf (schema: Schema) (exprs: Expr list) =
        let names = exprs |> List.map (columnNameOfInput schema)

        if names |> List.exists Option.isNone then
            None
        else
            Some(names |> List.choose id)

    /// ORDER BYが単純な昇順の列参照だけで、その並びが `order` の先頭と一致するか。
    /// 一致すれば索引順の走査結果がそのままORDER BYを満たす。
    let private orderMatchesPrefix (stmt: SelectStatement) (order: string list) =
        let names =
            stmt.OrderBy
            |> List.map (fun k ->
                if k.Direction <> SortDirection.Ascending then
                    None
                else
                    Schema.tryAsColumnRef k.Expression |> Option.map _.Name)

        not (List.isEmpty names)
        && not (names |> List.exists Option.isNone)
        && (let wanted = names |> List.choose id

            List.length wanted <= List.length order
            && List.forall2 SqlName.equal wanted (List.truncate wanted.Length order))

    /// ORDER BY + LIMIT のときだけ、GROUP BYの並びを満たす全走査を選ぶ。
    /// 索引順で読めばSortを省けるうえ、LIMITで必要な先頭グループだけを計算できる。
    /// 単一テーブルでSeqScan（Filter越しを含む）のときだけ差し替える。
    /// 差し替えた場合は保証される並び（GROUP BY列）を返す。
    let private orderedScanFor (ctx: ExecContext) (stmt: SelectStatement) (names: string list) (tree: Logical) =
        if stmt.Limit.IsNone || not (orderMatchesPrefix stmt names) then
            tree, None
        else
            match stmt.From with
            | Some(TableSource.Named r) when List.isEmpty stmt.Joins ->
                match baseSeqScanOf tree with
                | Some scanName ->
                    Catalog.findTable r.Name ctx.Catalog
                    |> Option.bind (fun defn ->
                        match Catalog.toSchema defn with
                        | Error _ -> None
                        | Ok table ->
                            let table =
                                { table with
                                    Indexes = Catalog.indexSchemasOf r.Name ctx.Catalog
                                }

                            let binding: TableBinding =
                                {
                                    Ref = r
                                    RealName = r.Name
                                    Schema = table
                                }

                            ScanPlanner.chooseOrderedScan ctx.Catalog binding (JoinBuild.filterPredicatesOf tree) names)
                    |> Option.map (fun scanMethod -> replaceSeqScanWith scanName scanMethod tree, Some names)
                    |> Option.defaultValue (tree, None)
                | None -> tree, None
            | _ -> tree, None

    /// Havingの外側の部品を、内側の木へ内側から順に包み直す。並び順の保証はそのまま引き継ぐ。
    let private rewrapHaving
        (having: (Expr * (AggFunc * bool * bool * Expr) list * Expr list) list)
        (inner: Logical)
        (order: string list option)
        =
        having
        |> List.fold (fun acc (h, aggs, groupBy) -> Logical.Having(h, aggs, groupBy, acc)) inner,
        order

    /// GROUP BYを索引順で読むように走査を差し替える。
    /// Havingの入れ子を辿るときは外側の部品を明示スタックへ積み、内側から包み直す（末尾再帰）。
    [<TailCall>]
    let rec private groupOrderedTreeLoop
        (having: (Expr * (AggFunc * bool * bool * Expr) list * Expr list) list)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        =
        function
        | Logical.Aggregate(groupBy, aggs, child) as node when not (List.isEmpty groupBy) ->
            match simpleColumnNamesOf schema groupBy with
            | Some names ->
                let child, order = orderedScanFor ctx stmt names child
                rewrapHaving having (Logical.Aggregate(groupBy, aggs, child)) order
            | None -> rewrapHaving having node None
        | Logical.Having(h, aggs, groupBy, inner) ->
            groupOrderedTreeLoop ((h, aggs, groupBy) :: having) ctx stmt schema inner
        | other -> rewrapHaving having other None

    /// GROUP BYを索引順で読むように走査を差し替える。
    let private groupOrderedTreeOf = groupOrderedTreeLoop []

    /// DISTINCTの射影が単純な列参照なら、その列順の索引走査へ差し替える。
    /// LIMITがあるか ORDER BY がその列順に一致するときだけ差し替える（索引の全走査は SeqScan より遅いため）。
    /// 差し替えた場合は保証される並び（SELECT項目の列）を返す。
    let private distinctOrderedTreeOf (ctx: ExecContext) (stmt: SelectStatement) (schema: Schema) (tree: Logical) =
        if not stmt.Distinct || List.isEmpty stmt.Items then
            tree, None
        else
            let names =
                stmt.Items |> List.map (fun item -> columnNameOfInput schema item.Expression)

            if names |> List.exists Option.isNone then
                tree, None
            else
                let names = names |> List.choose id

                if stmt.Limit.IsNone && not (orderMatchesPrefix stmt names) then
                    tree, None
                else
                    match stmt.From with
                    | Some(TableSource.Named r) when List.isEmpty stmt.Joins ->
                        match baseSeqScanOf tree with
                        | Some scanName ->
                            Catalog.findTable r.Name ctx.Catalog
                            |> Option.bind (fun defn ->
                                match Catalog.toSchema defn with
                                | Error _ -> None
                                | Ok table ->
                                    let table =
                                        { table with
                                            Indexes = Catalog.indexSchemasOf r.Name ctx.Catalog
                                        }

                                    let binding =
                                        {
                                            Ref = r
                                            RealName = r.Name
                                            Schema = table
                                        }

                                    ScanPlanner.chooseOrderedScan
                                        ctx.Catalog
                                        binding
                                        (JoinBuild.filterPredicatesOf tree)
                                        names)
                            |> Option.map (fun method -> replaceSeqScanWith scanName method tree, Some names)
                            |> Option.defaultValue (tree, None)
                        | None -> tree, None
                    | _ -> tree, None

    /// 集約ノードの子をMAXの逆順端点走査へ置き換える。
    let private maxEndpointTreeOf (ctx: ExecContext) (stmt: SelectStatement) (schema: Schema) =
        function
        | Logical.Aggregate([], aggs, child) as tree ->
            match maxColumnOf aggs with
            | Some column -> Logical.Aggregate([], aggs, maxEndpointChildOf ctx stmt schema column child)
            | None -> tree
        | Logical.Having(h, aggs, groupBy, Logical.Aggregate([], innerAggs, child)) as tree ->
            match maxColumnOf innerAggs with
            | Some column ->
                Logical.Having(
                    h,
                    aggs,
                    groupBy,
                    Logical.Aggregate([], innerAggs, maxEndpointChildOf ctx stmt schema column child)
                )
            | None -> tree
        | tree -> tree

    /// 集約ノードの子をMINの索引端点走査へ置き換える。
    let private minEndpointTreeOf (ctx: ExecContext) (stmt: SelectStatement) (schema: Schema) =
        function
        | Logical.Aggregate([], aggs, child) as tree ->
            match minColumnOf aggs with
            | Some column -> Logical.Aggregate([], aggs, minEndpointChildOf ctx stmt schema column child)
            | None -> tree
        | Logical.Having(h, aggs, groupBy, Logical.Aggregate([], innerAggs, child)) as tree ->
            match minColumnOf innerAggs with
            | Some column ->
                Logical.Having(
                    h,
                    aggs,
                    groupBy,
                    Logical.Aggregate([], innerAggs, minEndpointChildOf ctx stmt schema column child)
                )
            | None -> tree
        | tree -> tree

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
            sprintf "ORDER BYの列番号%dは範囲外です" n |> DbError.create ErrorKind.SyntaxError |> err
        else
            match List.tryItem (int n - 1) outputExprs with
            | None -> err (DbError.internalError "ORDER BYの列番号が解決できません")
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
        if JoinBuild.sortIsRedundant ctx stmt schema keys tree then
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
    /// `streamOrder` は集約が索引順に出力することを保証する列並び（GROUP BYの索引走査）。
    let private applySort
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (streamOrder: string list option)
        (tree: Logical)
        =
        if List.isEmpty stmt.OrderBy then
            ret tree
        else
            result {
                let! keys = qualifiedSortKeysOf schema stmt
                let orderedTree = JoinBuild.tryOrderedScan ctx stmt schema keys tree
                let streamOk = streamOrder |> Option.exists (orderMatchesPrefix stmt)

                return
                    if streamOk then
                        orderedTree
                    else
                        sortTreeOf ctx stmt schema keys orderedTree
            }

    /// SELECT項の式を修飾する。
    let private qualifyItems (schema: Schema) =
        List.map (fun item ->
            Binder.qualify schema item.Expression
            |> Result.map (fun e -> { item with Expression = e }))
        >> all

    /// LIMIT / OFFSETの値を評価する。
    let private countOf (label: string) (defaultValue: int) =
        function
        | None -> ret defaultValue
        | Some e -> JoinBuild.evalCount label e

    /// LIMIT / OFFSETを張る。
    let private applyLimit (stmt: SelectStatement) (tree: Logical) =
        match stmt.Limit, stmt.Offset with
        | None, None -> ret tree
        | _ ->
            result {
                let! limit = countOf "LIMIT" -1 stmt.Limit
                let! offset = countOf "OFFSET" 0 stmt.Offset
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
            let! filtered = JoinBuild.withPredicates remaining joined
            let! withAgg = applyAggregate allSchema stmt filtered
            let withAgg = minEndpointTreeOf ctx stmt allSchema withAgg
            let withAgg = maxEndpointTreeOf ctx stmt allSchema withAgg
            let withAgg, distinctOrder = distinctOrderedTreeOf ctx stmt allSchema withAgg
            let withAgg, groupOrder = groupOrderedTreeOf ctx stmt allSchema withAgg
            let streamOrder = groupOrder |> Option.orElse distinctOrder
            let! withSorted = applySort ctx stmt allSchema streamOrder withAgg
            let! projected = projectedTreeOf allSchema stmt withSorted
            return! applyLimit stmt projected
        }

    /// ORDER BYの序数を出力スキーマの列名へ解決する。
    let private ordinalOutputKeyOf (output: Schema) (n: int64) =
        if n < 1L || n > int64 output.Columns.Length then
            sprintf "ORDER BYの列番号%dは範囲外です" n |> DbError.create ErrorKind.SyntaxError |> err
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

    /// 集合演算のORDER BYを出力スキーマで解決する。
    let private sortKeysOfOutput (output: Schema) (stmt: SelectStatement) =
        stmt.OrderBy |> List.map (sortKeyOfOutput output) |> all

    /// 集合演算全体のORDER BYを張る。
    let private sortedTreeOf (output: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! keys = sortKeysOfOutput output stmt
            return if List.isEmpty keys then tree else Logical.Sort(keys, tree)
        }

    /// 集合演算全体に掛かるORDER BY / LIMIT / OFFSETを論理木へ適用する。
    /// ORDER BYは先頭のSELECTの出力列（列名・別名・序数）で解決する。
    /// 枝単位のORDER BY / LIMITは持てない（構文上も全体に掛かる）。
    let applySetOperationTail (output: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! sorted = sortedTreeOf output stmt tree
            return! applyLimit stmt sorted
        }
