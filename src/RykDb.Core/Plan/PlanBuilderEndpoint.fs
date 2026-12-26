// ===========================================================================
// PlanBuilderEndpoint — MIN/MAXの端点走査・木の書き換え。
// 依存: AggFunc / Catalog / DataType / Expr / JoinBuild / Logical / ScanMethod / ScanPlanner / Schema / SqlName / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilderEndpoint =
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
    let rec baseSeqScanOf =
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
    let replaceSeqScanWith (name: string) (method: ScanMethod) (tree: Logical) = replaceSeqScanLoop name method [] tree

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

    /// 索引名から先頭列を引く。
    let private indexLeadingColumnOf (table: TableSchema) (indexName: string) =
        table.Indexes
        |> List.tryFind (fun idx -> SqlName.equal idx.Name indexName)
        |> Option.bind (fun idx -> List.tryHead idx.Columns)

    /// 昇順の走査方法が先頭に返す列（主キー先頭 / 索引先頭）。
    let private ascendingLeadingColumnOf (table: TableSchema) =
        function
        | ScanMethod.RangeScan _
        | ScanMethod.PkPrefixScan _
        | ScanMethod.PkPrefixRangeScan _ -> TableSchema.primaryKeyColumns table |> Array.tryHead
        | ScanMethod.IndexRangeScan(indexName, _, _) -> indexLeadingColumnOf table indexName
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
        | ScanMethod.IndexRangeScanDesc(indexName, _, _) -> indexLeadingColumnOf table indexName
        | _ -> None

    /// 端点最適化で使うテーブル定義（索引込み）。
    let private endpointTableOf (ctx: ExecContext) (r: TableRef) =
        Catalog.findTable r.Name ctx.Catalog
        |> Option.bind (fun defn ->
            match Catalog.toTableSchema defn with
            | Error _ -> None
            | Ok table ->
                Some
                    { table with
                        Indexes = Catalog.indexSchemasOf r.Name ctx.Catalog
                    })

    /// 端点走査の走査方法を作る（主キー先頭ならpkScan、先頭列の索引ならindexScan）。
    let private endpointScanOf
        (displaySchema: Schema)
        (table: TableSchema)
        (column: ColumnRef)
        (scanName: string)
        (pkScan: string -> ScanMethod)
        (indexScan: string -> ScanMethod)
        =
        match Schema.resolve column displaySchema with
        | Error _ -> None
        | Ok index ->
            let col = table.Columns.[index]

            if not (minEndpointTypeOk col.DataType) then
                None
            else
                let pkColumns = TableSchema.primaryKeyColumns table

                if pkColumns.Length > 0 && SqlName.equal pkColumns.[0] col.Name then
                    Some(pkScan scanName)
                else
                    table.Indexes
                    |> List.tryPick (fun idx ->
                        match idx.Columns with
                        | first :: _ when SqlName.equal first col.Name -> Some(indexScan idx.Name)
                        | _ -> None)

    /// MINの引数の列を、主キー先頭または索引先頭の昇順で先頭から読める走査方法へ変換する。
    let private minEndpointScanOf (displaySchema: Schema) (table: TableSchema) (column: ColumnRef) (scanName: string) =
        endpointScanOf
            displaySchema
            table
            column
            scanName
            (fun name -> ScanMethod.RangeScan(name, [||], None))
            (fun name -> ScanMethod.IndexRangeScan(name, [||], None))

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

    /// 端点最適化の対象（テーブル・列・走査名・走査方法・NOT NULL述語）を求める。
    let private endpointTargetOf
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
            | None -> None
            | Some(scanName, method) ->
                match endpointTableOf ctx r with
                | None -> None
                | Some table ->
                    let displaySchema = Schema.ofTable r.Name r.Alias table

                    match Schema.resolve column displaySchema with
                    | Error _ -> None
                    | Ok index ->
                        let col = table.Columns.[index]

                        if not (minEndpointTypeOk col.DataType) then
                            None
                        else
                            Some(table, displaySchema, col, scanName, method, Expr.IsNull(Expr.Column column, true))
        | _ -> None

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
        match endpointTargetOf ctx stmt schema column child with
        | None -> child
        | Some(table, displaySchema, col, scanName, method, notNull) ->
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
        endpointScanOf
            displaySchema
            table
            column
            scanName
            (fun name -> ScanMethod.RangeScanDesc(name, None, None))
            (fun name -> ScanMethod.IndexRangeScanDesc(name, None, None))

    /// MAX(列) を主キー先頭または索引先頭の逆順端点（先頭1行）で求める子木を作る。
    /// 既に昇順の範囲走査が選ばれている場合は境界を引き継いで降順走査へ変換する。
    let private maxEndpointChildOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (column: ColumnRef)
        (child: Logical)
        =
        match endpointTargetOf ctx stmt schema column child with
        | None -> child
        | Some(table, displaySchema, col, scanName, method, notNull) ->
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

    /// 集約ノードの子を端点走査へ置き換える（MIN/MAXで共有）。
    let private endpointTreeOf
        (columnOf: (AggFunc * bool * bool * Expr) list -> ColumnRef option)
        (childOf: ExecContext -> SelectStatement -> Schema -> ColumnRef -> Logical -> Logical)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        =
        function
        | Logical.Aggregate([], aggs, child) as tree ->
            match columnOf aggs with
            | Some column -> Logical.Aggregate([], aggs, childOf ctx stmt schema column child)
            | None -> tree
        | Logical.Having(h, aggs, groupBy, Logical.Aggregate([], innerAggs, child)) as tree ->
            match columnOf innerAggs with
            | Some column ->
                Logical.Having(h, aggs, groupBy, Logical.Aggregate([], innerAggs, childOf ctx stmt schema column child))
            | None -> tree
        | tree -> tree

    /// 集約ノードの子をMAXの逆順端点走査へ置き換える。
    let maxEndpointTreeOf = endpointTreeOf maxColumnOf maxEndpointChildOf

    /// 集約ノードの子をMINの索引端点走査へ置き換える。
    let minEndpointTreeOf = endpointTreeOf minColumnOf minEndpointChildOf

    /// MIN/MAXの端点走査を1つ求める（SeqScanを境界付き走査へ差し替える）。
    let private endpointScanMethodOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (child: Logical)
        (binding: TableBinding option)
        (predicates: Expr list)
        (isMax: bool)
        (column: ColumnRef)
        =
        match endpointTargetOf ctx stmt schema column child with
        | Some(table, displaySchema, _, scanName, ScanMethod.SeqScan, _) ->
            let bounded =
                binding
                |> Option.bind (fun b ->
                    if isMax then
                        ScanPlanner.chooseOrderedScanDesc ctx.Catalog b predicates [ column.Name ]
                    else
                        ScanPlanner.chooseOrderedScan ctx.Catalog b predicates [ column.Name ])

            let method =
                bounded
                |> Option.orElse (
                    if isMax then
                        maxEndpointScanOf displaySchema table column scanName
                    else
                        minEndpointScanOf displaySchema table column scanName
                )

            method |> Option.map (fun scanMethod -> isMax, column, scanName, scanMethod)
        | _ -> None

    /// 集約呼び出し1つから端点走査を取り出す（MIN/MAXだけ）。
    let private endpointOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (child: Logical)
        (binding: TableBinding option)
        (predicates: Expr list)
        =
        function
        | AggFunc.Min, false, false, Expr.Column column ->
            endpointScanMethodOf ctx stmt schema child binding predicates false column
        | AggFunc.Max, false, false, Expr.Column column ->
            endpointScanMethodOf ctx stmt schema child binding predicates true column
        | _ -> None

    /// MIN/MAXだけの集約で、列ごとの端点走査を1行ずつUnionAllし、上で集約する子木を作る。
    /// 端点最適化の対象外が1つでもあれば元の子を返す。
    /// 端点半分の行は他の行より列の値が外側にあるため、和集合の上でMIN/MAXを取っても結果は変わらない。
    let private endpointUnionChildOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (child: Logical)
        =
        let predicates = JoinBuildOrdered.filterPredicatesOf child

        let binding =
            match stmt.From with
            | Some(TableSource.Named r) -> JoinBuildOrdered.tryBindingOf ctx r
            | _ -> None

        if List.length aggs < 2 then
            child
        else
            let endpoints =
                aggs |> List.map (endpointOf ctx stmt schema child binding predicates)

            if endpoints |> List.exists Option.isNone then
                child
            else
                let branches =
                    endpoints
                    |> List.choose id
                    |> List.distinctBy (fun (isMax, column, _, _) -> isMax, column.Name.ToLowerInvariant())
                    |> List.map (fun (_, column, scanName, method) ->
                        let scan = replaceSeqScanWith scanName method child

                        {
                            Output = schema
                            Header = schema
                            Input = schema
                            Context = ctx
                            Tree = Logical.Limit(0, 1, Logical.Filter(Expr.IsNull(Expr.Column column, true), scan))
                        })

                Logical.SetOp(SetOperationKind.UnionAll, branches)

    /// MIN/MAXだけの集約を、端点走査のUnionAllで求める。
    let endpointUnionTreeOf (ctx: ExecContext) (stmt: SelectStatement) (schema: Schema) =
        function
        | Logical.Aggregate([], aggs, child) ->
            Logical.Aggregate([], aggs, endpointUnionChildOf ctx stmt schema aggs child)
        | Logical.Having(h, aggs, groupBy, Logical.Aggregate([], innerAggs, child)) ->
            Logical.Having(
                h,
                aggs,
                groupBy,
                Logical.Aggregate([], innerAggs, endpointUnionChildOf ctx stmt schema innerAggs child)
            )
        | tree -> tree
