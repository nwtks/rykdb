// ===========================================================================
// JoinBuild — 結合順の材料・bushy木・結合ノードの組み立て。
// ===========================================================================

namespace RykDb.Core

/// FROM / JOINの束縛。実テーブルと派生テーブル（FROMのサブクエリ）を区別する。
type internal SourceBinding =
    | Base of TableBinding
    | DerivedSource of TableRef * PlannedQuery

/// bushy木の畳み込みに使う入力（束縛・走査・述語）。
type internal BushyEnv =
    {
        Bindings: SourceBinding list
        Scans: Logical array
        ByName: Map<string, int>
        OnPredicates: (int * Set<string> * Expr) array
        JoinPredicates: (Set<string> * Expr) array
    }

/// bushy木の畳み込み結果（部分木・出力スキーマ・名前集合・取り込み済み述語）。
type internal BushyNode =
    {
        Tree: Logical
        Schema: Schema
        Names: Set<string>
        UsedOn: Set<int>
        UsedWhere: Set<int>
    }

module internal JoinBuild =
    /// 単一テーブル・JOINなし・DISTINCTなしのときのテーブルスキーマ（索引込み）。
    let private singleTableSchemaOf (ctx: ExecContext) (stmt: SelectStatement) =
        match stmt.From with
        | Some(TableSource.Named r) when List.isEmpty stmt.Joins && not stmt.Distinct ->
            Catalog.findTable r.Name ctx.Catalog
            |> Option.bind (fun defn ->
                match Catalog.toSchema defn with
                | Ok table ->
                    Some
                        { table with
                            Indexes = Catalog.indexSchemasOf r.Name ctx.Catalog
                        }
                | Error _ -> None)
        | _ -> None

    /// 単一テーブル走査の自然順（主キーまたは索引の列順）を引く。
    /// 単一テーブル・JOINなし・DISTINCTなしのときだけ判定する。
    let private scanOrderOfSingleTable (ctx: ExecContext) (stmt: SelectStatement) (tree: Logical) =
        singleTableSchemaOf ctx stmt
        |> Option.bind (fun table -> ScanPlanner.scanOrder (fun _ -> Some table) tree)

    /// 単一テーブル走査の逆順（キー降順）を引く。
    let private scanOrderDescOfSingleTable (ctx: ExecContext) (stmt: SelectStatement) (tree: Logical) =
        singleTableSchemaOf ctx stmt
        |> Option.bind (fun table -> ScanPlanner.scanOrderDesc (fun _ -> Some table) tree)

    /// ORDER BYキーを列位置と方向へ解決する。
    let private resolveSortKeys (schema: Schema) (keys: SortKey list) =
        keys
        |> List.map (fun k ->
            match Schema.tryAsColumnRef k.Expression with
            | Some c ->
                match Schema.resolve c schema with
                | Ok i -> Some(i, k.Direction)
                | Error _ -> None
            | None -> None)

    /// 2つのキー配列の先頭から一致する要素数（末尾再帰）。
    [<TailCall>]
    let rec private commonPrefixCount (lower: SqlValue array) (i: int) (n: int) (u: SqlValue array) =
        if i < n && lower.[i] = u.[i] then
            commonPrefixCount lower (i + 1) n u
        else
            i

    /// 下限・上限の先頭から一致する列数（共通プレフィックスは等値で固定）。
    let private commonPrefixLength (lower: SqlValue array) (upper: SqlValue array option) =
        match upper with
        | None -> 0
        | Some u -> commonPrefixCount lower 0 (min lower.Length u.Length) u

    /// 走査が先頭から等値で固定している列数（Sort省略の判定に使う）。
    let private scanFixedPrefixLength =
        function
        | ScanMethod.PkPrefixScan(columns, _) -> columns.Length
        | ScanMethod.PkPrefixRangeScan(columns, lower, upper) ->
            max (max 0 (columns.Length - 1)) (commonPrefixLength lower upper)
        | ScanMethod.PkLookup values -> values.Length
        | ScanMethod.IndexLookup(_, values) -> values.Length
        | ScanMethod.RangeScan(_, lower, upper) -> commonPrefixLength lower upper
        | ScanMethod.IndexRangeScan(_, lower, upper) -> commonPrefixLength lower upper
        | _ -> 0

    /// 降順走査が等値で固定している先頭列数（両端の共通プレフィックス）。
    let private descScanFixedPrefixLength =
        function
        | ScanMethod.RangeScanDesc(_, lower, upper) -> lower |> Option.map (fun l -> commonPrefixLength l upper)
        | ScanMethod.IndexRangeScanDesc(_, lower, upper) -> lower |> Option.map (fun l -> commonPrefixLength l upper)
        | _ -> None

    /// Filterを剥がして走査方法を探す。
    [<TailCall>]
    let rec private baseScanMethodOf =
        function
        | Logical.Filter(_, child) -> baseScanMethodOf child
        | Logical.Scan(_, method) -> Some method
        | _ -> None

    /// Filterを剥がして走査ノード（名前と方法）を探す。
    [<TailCall>]
    let rec private baseScanNodeOf =
        function
        | Logical.Filter(_, child) -> baseScanNodeOf child
        | Logical.Scan(name, method) -> Some(name, method)
        | _ -> None

    /// 単一テーブル走査の自然順から、先頭の等値固定列を除いた並びを返す。
    /// 先頭が等値で固定なら、その列を除いた並びでも Sort を省略できる。
    let private scanOrderAfterFixedOfSingleTable (ctx: ExecContext) (stmt: SelectStatement) (tree: Logical) =
        match singleTableSchemaOf ctx stmt, baseScanMethodOf tree with
        | Some table, Some method ->
            let fixedCount = scanFixedPrefixLength method

            if fixedCount = 0 then
                None
            else
                ScanPlanner.scanOrder (fun _ -> Some table) tree
                |> Option.bind (fun order ->
                    if List.length order <= fixedCount then
                        None
                    else
                        Some(List.skip fixedCount order))
        | _ -> None

    /// 解決済みキーが走査順の先頭と一致するか。
    /// 主キー・索引は一意でなくても、先頭の一致だけでORDER BYを満たせる
    /// （後続の列は同値内の並びを決めるだけ）。
    let private sortMatchesScanOrder
        (direction: SortDirection)
        (schema: Schema)
        (order: string list)
        (resolved: (int * SortDirection) list)
        =
        let names =
            resolved
            |> List.map (fun (i, keyDirection) -> schema.Columns.[i].Name, keyDirection)

        names |> List.forall (fun (_, keyDirection) -> keyDirection = direction)
        && List.length order >= List.length names
        && List.forall2 (fun (name, _) o -> SqlName.equal name o) names (List.truncate names.Length order)

    /// 解決済みORDER BYキーが昇順の走査順の先頭と一致するか。
    let private matchesAscendingOrder (schema: Schema) (resolved: (int * SortDirection) list) (order: string list) =
        sortMatchesScanOrder SortDirection.Ascending schema order resolved

    /// 解決済みORDER BYキーが降順の走査順の先頭と一致するか。
    let private matchesDescendingOrder (schema: Schema) (resolved: (int * SortDirection) list) (order: string list) =
        sortMatchesScanOrder SortDirection.Descending schema order resolved

    /// 昇順の走査順がORDER BYを満たすか（等値固定列のドロップを含む）。
    let private ascendingOrderMatchesOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (resolved: (int * SortDirection) list)
        (tree: Logical)
        =
        match scanOrderOfSingleTable ctx stmt tree with
        | Some order when List.isEmpty order -> true
        | Some order ->
            matchesAscendingOrder schema resolved order
            || match scanOrderAfterFixedOfSingleTable ctx stmt tree with
               | Some dropped -> matchesAscendingOrder schema resolved dropped
               | None -> false
        | None -> false

    /// 降順の走査順がORDER BYを満たすか（等値固定列のドロップを含む）。
    let private descendingOrderMatchesOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (resolved: (int * SortDirection) list)
        (tree: Logical)
        =
        match scanOrderDescOfSingleTable ctx stmt tree with
        | Some order when List.isEmpty order -> true
        | Some order ->
            matchesDescendingOrder schema resolved order
            || match baseScanMethodOf tree |> Option.bind descScanFixedPrefixLength with
               | Some fixedCount when fixedCount > 0 && List.length order > fixedCount ->
                   matchesDescendingOrder schema resolved (List.skip fixedCount order)
               | _ -> false
        | None -> false

    /// ORDER BYを省略できるか。
    /// 走査が自然順（主キーまたは索引）を返し、ORDER BYの先頭がその列順と一致するなら省略する。
    /// 走査方法は `ScanPlanner.scanOrder` が保証する順序だけを使う。
    let sortIsRedundant
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        =
        let resolved = resolveSortKeys schema keys

        if resolved |> List.exists Option.isNone then
            false
        else
            let resolved = resolved |> List.choose id

            ascendingOrderMatchesOf ctx stmt schema resolved tree
            || descendingOrderMatchesOf ctx stmt schema resolved tree

    /// ORDER BYの列式を、指定方向の出力列名へ解決する。
    let private orderNamesWith (direction: SortDirection) (schema: Schema) (keys: SortKey list) =
        let names =
            keys
            |> List.map (fun k ->
                if k.Direction <> direction then
                    None
                else
                    match Schema.tryAsColumnRef k.Expression with
                    | Some c ->
                        match Schema.resolve c schema with
                        | Ok i -> Some schema.Columns.[i].Name
                        | Error _ -> None
                    | None -> None)

        if names |> List.exists Option.isNone then
            None
        else
            Some(names |> List.choose id)

    /// ORDER BYの列式を、出力スキーマ上の列名（昇順）へ解決する。
    let private orderNamesOf = orderNamesWith SortDirection.Ascending

    /// ORDER BYの列式を、出力スキーマ上の列名（降順）へ解決する。
    let private orderNamesDescOf = orderNamesWith SortDirection.Descending

    /// 木に残っているFilter述語（WHEREから下限/上限を導く用）。
    [<TailCall>]
    let rec private filterPredicatesOfLoop acc =
        function
        | Logical.Filter(predicate, child) -> filterPredicatesOfLoop (predicate :: acc) child
        | Logical.Limit(_, _, child) -> filterPredicatesOfLoop acc child
        | _ -> acc

    /// 木に残っているFilter述語（ORDER BYの走査境界を導く用）。
    let filterPredicatesOf = filterPredicatesOfLoop []

    /// 積んだ述語を内側から順にFilterで包む。
    let private wrapWithPredicates (predicates: Expr list) (node: Logical) =
        predicates
        |> List.fold (fun acc predicate -> Logical.Filter(predicate, acc)) node

    /// SeqScanを指定の走査方法へ置き換える（Filterの下まで辿る）。
    /// 述語は明示スタックに積み、戻りで組み直す（末尾再帰）。
    [<TailCall>]
    let rec private replaceSeqScanLoop (predicates: Expr list) (method: ScanMethod) =
        function
        | Logical.Scan(name, ScanMethod.SeqScan) -> wrapWithPredicates predicates (Logical.Scan(name, method))
        | Logical.Filter(predicate, child) -> replaceSeqScanLoop (predicate :: predicates) method child
        | other -> wrapWithPredicates predicates other

    /// SeqScanを指定の走査方法へ置き換える。
    let private replaceSeqScanWith = replaceSeqScanLoop []

    /// 走査順がORDER BYの先頭と一致するか。
    let private scanOrderStartsWith (wanted: string list) (order: string list) =
        List.length order >= List.length wanted
        && List.forall2 SqlName.equal wanted (List.truncate wanted.Length order)

    /// 既存の走査を降順へ置き換える方法を作る。
    /// 走査が吸収済みの述語（Filterから消えた等値/範囲）を失わないよう、
    /// 既定の降順走査ではなく既存走査の境界を優先して引き継ぐ。
    let private descScanOfExisting (name: string) =
        function
        | ScanMethod.RangeScan(_, lower, upper) ->
            Some(ScanMethod.RangeScanDesc(name, (if lower.Length = 0 then None else Some lower), upper))
        | ScanMethod.IndexRangeScan(indexName, lower, upper) ->
            Some(ScanMethod.IndexRangeScanDesc(indexName, (if lower.Length = 0 then None else Some lower), upper))
        | ScanMethod.PkLookup values -> Some(ScanMethod.RangeScanDesc(name, Some values, Some values))
        | ScanMethod.PkPrefixScan(_, prefix) -> Some(ScanMethod.RangeScanDesc(name, Some prefix, Some prefix))
        | ScanMethod.PkPrefixRangeScan(_, lower, upper) -> Some(ScanMethod.RangeScanDesc(name, Some lower, upper))
        | ScanMethod.IndexLookup(indexName, values) ->
            Some(ScanMethod.IndexRangeScanDesc(indexName, Some values, Some values))
        | _ -> None

    /// 既存走査を降順へ差し替えるべきか（SeqScanは常に、範囲/索引は自然順が一致するときだけ）。
    let private shouldReplaceOrderedScanOf
        (orderNames: string list)
        (table: TableSchema)
        (name: string)
        (existing: ScanMethod)
        =
        match existing with
        | ScanMethod.SeqScan -> true
        | _ ->
            match ScanPlanner.scanOrder (fun _ -> Some table) (Logical.Scan(name, existing)) with
            | Some order ->
                let fixedCount = scanFixedPrefixLength existing

                scanOrderStartsWith orderNames order
                || fixedCount > 0
                   && List.length order > fixedCount
                   && scanOrderStartsWith orderNames (List.skip fixedCount order)
            | None -> false

    /// 既に選ばれている走査がORDER BYの自然順と一致するなら、降順走査へ置き換える。
    /// SeqScanは常に置き換え、範囲/索引走査は自然順が一致する場合だけ置き換える。
    [<TailCall>]
    let rec private replaceOrderedScanLoop
        (predicates: Expr list)
        (method: ScanMethod)
        (orderNames: string list)
        (table: TableSchema)
        =
        function
        | Logical.Scan(name, existing) ->
            let replace = shouldReplaceOrderedScanOf orderNames table name existing

            if replace then
                let method = descScanOfExisting name existing |> Option.defaultValue method
                wrapWithPredicates predicates (Logical.Scan(name, method))
            else
                wrapWithPredicates predicates (Logical.Scan(name, existing))
        | Logical.Filter(predicate, child) ->
            replaceOrderedScanLoop (predicate :: predicates) method orderNames table child
        | other -> wrapWithPredicates predicates other

    /// 走査方法を差し替える（Filterは残して再評価する）。末尾再帰。
    [<TailCall>]
    let rec private replaceScanMethodWith (predicates: Expr list) (name: string) (method: ScanMethod) =
        function
        | Logical.Scan(n, _) when SqlName.equal n name -> wrapWithPredicates predicates (Logical.Scan(n, method))
        | Logical.Filter(predicate, child) -> replaceScanMethodWith (predicate :: predicates) name method child
        | other -> wrapWithPredicates predicates other

    /// スキーマの列名を大文字小文字を無視して引く。
    let private columnOfName (schema: TableSchema) (name: string) =
        schema.Columns
        |> List.tryFind (fun c -> SqlName.equal c.Name name)
        |> Option.map _.Name

    /// 文が参照する列名（小文字）。`*`の射影・未解決の名前・サブクエリを含む場合は
    /// 被覆を判定できないのでNone。
    /// この段階の文は束縛前で、列参照が `Expr.Name`（裸の名前）のことがあるため、
    /// テーブルの列名へ解決してから集める。
    let private neededColumnNamesOf (schema: TableSchema) (stmt: SelectStatement) =
        let exprs =
            (stmt.Items |> List.map _.Expression)
            @ (stmt.Where |> Option.toList)
            @ stmt.GroupBy
            @ (stmt.Having |> Option.toList)
            @ (stmt.OrderBy |> List.map _.Expression)

        let hasStarProjection =
            stmt.Items
            |> List.exists (fun item ->
                match item.Expression with
                | Expr.Star
                | Expr.QualifiedStar _ -> true
                | _ -> false)

        let hasUnresolvedName =
            exprs
            |> List.exists (
                Expr.fold
                    (fun found node ->
                        found
                        || match node with
                           | Expr.Name name -> (columnOfName schema name).IsNone
                           | _ -> false)
                    false
            )

        if
            hasStarProjection
            || hasUnresolvedName
            || exprs |> List.exists Expr.hasAnySubquery
        then
            None
        else
            exprs
            |> List.collect (
                Expr.fold
                    (fun acc node ->
                        match node with
                        | Expr.Column c -> c.Name :: acc
                        | Expr.Name name -> (columnOfName schema name |> Option.toList) @ acc
                        | _ -> acc)
                    []
            )
            |> List.map _.ToLowerInvariant()
            |> Set.ofList
            |> Some

    /// 索引走査の索引名（索引を使わない走査ならNone）。
    let private indexNameOf =
        function
        | ScanMethod.IndexLookup(name, _) -> Some name
        | ScanMethod.IndexInLookup(name, _) -> Some name
        | ScanMethod.IndexRangeScan(name, _, _) -> Some name
        | ScanMethod.IndexRangeScanDesc(name, _, _) -> Some name
        | _ -> None

    /// 走査が文の参照列を索引列 + 主キーで賄えるか（非索引走査は全列を返すのでtrue）。
    let private scanCoversColumnsOf
        (ctx: ExecContext)
        (binding: TableBinding)
        (method: ScanMethod)
        (needed: Set<string>)
        =
        match indexNameOf method with
        | None -> true
        | Some indexName ->
            Catalog.indexSchemasOf binding.RealName ctx.Catalog
            |> List.tryFind (fun idx -> SqlName.equal idx.Name indexName)
            |> Option.map (fun idx ->
                let pkNames =
                    binding.Schema.PrimaryKey
                    |> List.choose (fun i -> binding.Schema.Columns |> List.tryItem i |> Option.map _.Name)

                let available = idx.Columns @ pkNames |> List.map _.ToLowerInvariant() |> Set.ofList
                Set.isSubset needed available)
            |> Option.defaultValue false

    /// LIMITが無くても索引順の走査へ差し替えてよいか。
    /// 参照列が索引 + 主キーで被覆され、かつWHEREが全走査の1/4未満には絞らないときだけ許す
    /// （選択的な索引引きがあるなら、その走査 + Sort のほうが読む行数が少ない）。
    let allowsOrderedScanWithoutLimit
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (binding: TableBinding)
        (method: ScanMethod)
        (predicates: Expr list)
        =
        let covered =
            match neededColumnNamesOf binding.Schema stmt with
            | Some needed -> scanCoversColumnsOf ctx binding method needed
            | None -> false

        if not covered then
            false
        elif List.isEmpty predicates then
            true
        else
            let statsOf name = ExecContext.statsOf name ctx

            let selectivity =
                predicates
                |> List.map (CostSelectivity.filterSelectivity statsOf)
                |> List.fold (*) 1.0

            selectivity >= 0.25

    /// テーブル参照を実テーブルの束縛へ解決する（解決できなければNone）。
    /// 索引も添える（吸収済み述語の再構成と走査順の判定に使う）。
    let tryBindingOf (ctx: ExecContext) (r: TableRef) =
        Catalog.findTable r.Name ctx.Catalog
        |> Option.bind (fun defn ->
            match Catalog.toSchema defn with
            | Error _ -> None
            | Ok table ->
                let schema: TableSchema =
                    { table with
                        Indexes = Catalog.indexSchemasOf r.Name ctx.Catalog
                    }

                Some
                    {
                        Ref = r
                        RealName = r.Name
                        Schema = schema
                    })

    /// 降順のORDER BYに対する走査候補を選ぶ（索引順が無ければ既存走査の境界を引き継ぐ）。
    let private descendingCandidateOf (ctx: ExecContext) (binding: TableBinding) (names: string list) (tree: Logical) =
        let chosen =
            ScanPlanner.chooseOrderedScanDesc ctx.Catalog binding (filterPredicatesOf tree) names

        match chosen with
        | Some method -> Some(method, names, true, binding)
        | None ->
            match baseScanNodeOf tree with
            | Some(scanName, existing) ->
                match descScanOfExisting scanName existing with
                | Some method when descScanFixedPrefixLength method |> Option.exists (fun n -> n > 0) ->
                    Some(method, names, true, binding)
                | _ -> None
            | None -> None

    /// 定数式が非負の整数リテラルなら値を返す。
    let private intLiteralOf =
        function
        | Some e ->
            match CostModel.literalOf e with
            | Some(SqlValue.Int n) -> Some(int n)
            | _ -> None
        | None -> Some 0

    /// 定数のLIMITとOFFSETの合計（読む必要がある行数）を取り出す。
    let private pageSizeOf (stmt: SelectStatement) =
        match stmt.Limit with
        | None -> None
        | Some _ ->
            match intLiteralOf stmt.Limit, intLiteralOf stmt.Offset with
            | Some limit, Some offset -> Some(limit + offset)
            | _ -> None

    /// 既存の索引/範囲走査がORDER BYの自然順と違うとき、索引順の走査へ差し替える。
    /// 既存走査が吸収した等値はFilterへ戻して再評価し、結果を変えない。
    /// LIMIT件に届くまでに読むと見積れる行数が、元の走査の出力行数より少ないときだけ選ぶ。
    let private alternateOrderedScanCoreOf
        (choose: TableBinding -> Expr list -> string list -> ScanMethod option)
        (orderNames: Schema -> SortKey list -> string list option)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        =
        match stmt.From, baseScanNodeOf tree, orderNames schema keys, pageSizeOf stmt with
        | Some(TableSource.Named _), Some(_, ScanMethod.SeqScan), _, _ -> tree
        | Some(TableSource.Named r), Some(scanName, existing), Some names, Some page ->
            tryBindingOf ctx r
            |> Option.bind (fun binding ->
                if not (SqlName.equal scanName binding.RealName) then
                    None
                else
                    match JoinStrategy.absorbedPredicates binding.Schema binding.RealName existing with
                    | None -> None
                    | Some absorbed ->
                        let predicates = filterPredicatesOf tree @ absorbed
                        let statsOf name = ExecContext.statsOf name ctx

                        let selectivity =
                            predicates
                            |> List.map (CostSelectivity.filterSelectivity statsOf)
                            |> List.fold (*) 1.0

                        let tableRows =
                            statsOf binding.RealName
                            |> Option.map (fun stats -> float stats.RowCount)
                            |> Option.defaultValue System.Double.PositiveInfinity

                        if selectivity <= 0.0 || not (System.Double.IsFinite tableRows) then
                            None
                        else
                            let expectedRows = min tableRows (float page / selectivity)
                            let baseRows = CostRows.estimateRowsWith statsOf tree

                            if expectedRows >= baseRows then
                                None
                            else
                                choose binding predicates names |> Option.map (fun method -> method, absorbed))
            |> Option.map (fun (method, absorbed) -> replaceScanMethodWith absorbed scanName method tree)
            |> Option.defaultValue tree
        | _ -> tree

    /// 昇順のORDER BYに対する代替索引順の走査。
    let private alternateOrderedScanOf ctx stmt schema keys tree =
        alternateOrderedScanCoreOf
            (fun binding predicates names -> ScanPlanner.chooseOrderedScan ctx.Catalog binding predicates names)
            orderNamesOf
            ctx
            stmt
            schema
            keys
            tree

    /// 降順のORDER BYに対する代替索引順の走査。
    let private alternateOrderedScanDescOf ctx stmt schema keys tree =
        alternateOrderedScanCoreOf
            (fun binding predicates names -> ScanPlanner.chooseOrderedScanDesc ctx.Catalog binding predicates names)
            orderNamesDescOf
            ctx
            stmt
            schema
            keys
            tree

    /// ORDER BYを満たす主キー/索引走査へSeqScanを置き換える。
    /// 置き換えた走査の自然順を `sortIsRedundant` が認識し、Sortを省ける。
    /// LIMITが無いときは、参照列が索引 + 主キーで被覆されるときだけ差し替える。
    let tryOrderedScan
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        =
        if not (List.isEmpty stmt.Joins) || stmt.Distinct then
            tree
        else
            let ordered =
                match stmt.From with
                | Some(TableSource.Named r) ->
                    tryBindingOf ctx r
                    |> Option.bind (fun binding ->
                        match orderNamesOf schema keys with
                        | Some names ->
                            ScanPlanner.chooseOrderedScan ctx.Catalog binding (filterPredicatesOf tree) names
                            |> Option.map (fun method -> method, names, false, binding)
                        | None ->
                            match orderNamesDescOf schema keys with
                            | Some names -> descendingCandidateOf ctx binding names tree
                            | None -> None)
                | _ -> None

            match ordered with
            | Some(method, names, true, binding) ->
                let table =
                    { binding.Schema with
                        Indexes = Catalog.indexSchemasOf binding.RealName ctx.Catalog
                    }

                let replaceable =
                    match baseScanNodeOf tree with
                    | Some(scanName, existing) -> shouldReplaceOrderedScanOf names table scanName existing
                    | None -> true

                if replaceable then
                    if
                        stmt.Limit.IsSome
                        || allowsOrderedScanWithoutLimit ctx stmt binding method (filterPredicatesOf tree)
                    then
                        replaceOrderedScanLoop [] method names table tree
                    else
                        tree
                else
                    alternateOrderedScanDescOf ctx stmt schema keys tree
            | Some(method, _, false, binding) ->
                match baseScanNodeOf tree with
                | Some(_, ScanMethod.SeqScan) ->
                    if
                        stmt.Limit.IsSome
                        || allowsOrderedScanWithoutLimit ctx stmt binding method (filterPredicatesOf tree)
                    then
                        replaceSeqScanWith method tree
                    else
                        tree
                | _ -> alternateOrderedScanOf ctx stmt schema keys tree
            | None ->
                match orderNamesOf schema keys with
                | Some _ -> alternateOrderedScanOf ctx stmt schema keys tree
                | None -> alternateOrderedScanDescOf ctx stmt schema keys tree

    /// 束縛の参照名（別名があれば別名）。
    let bindingName =
        function
        | Base b -> ScanPlanner.refName b
        | DerivedSource(r, _) -> r.Name

    /// 束縛の出力スキーマ。
    let bindingSchema =
        function
        | Base b -> ScanPlanner.schemaOf b
        | DerivedSource(_, plan) -> plan.Output

    /// 実テーブル束縛のスキーマ（派生テーブルはNone）。
    let bindingTableSchema =
        function
        | Base b -> Some b.Schema
        | DerivedSource _ -> None

    /// 等値述語の両側のテーブル名 -> 列名。
    let equalityColumns =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match Schema.tryAsColumnRef a, Schema.tryAsColumnRef b with
            | Some ca, Some cb ->
                match ca.Qualifier, cb.Qualifier with
                | Some qa, Some qb when not (SqlName.equal qa qb) ->
                    Map.ofList [ qa.ToLowerInvariant(), ca.Name; qb.ToLowerInvariant(), cb.Name ]
                | _ -> Map.empty
            | _ -> Map.empty
        | _ -> Map.empty

    /// 主キーを疑似索引として作る。
    let private primaryKeyIndexOf (tb: TableBinding) =
        let pkColumns = TableSchema.primaryKeyColumns tb.Schema |> List.ofArray

        if List.isEmpty pkColumns then
            []
        else
            [
                {
                    IndexName = JoinOrder.PrimaryKeyIndexName
                    IndexColumns = pkColumns
                    PrefixNDV = []
                    Unique = true
                }
            ]

    /// 索引名に対応するPrefixNDVを取り出す（統計が無ければ空）。
    let private indexStatsOf (stats: TableStats option) (name: string) =
        stats
        |> Option.bind (fun s -> s.Indexes |> List.tryFind (fun (i: IndexStats) -> SqlName.equal i.Name name))
        |> Option.map _.PrefixNDV
        |> Option.defaultValue []

    /// スキーマの索引を結合順の候補へ変換する。
    let private schemaIndexesOf (stats: TableStats option) (tb: TableBinding) =
        tb.Schema.Indexes
        |> List.map (fun index ->
            {
                IndexName = index.Name
                IndexColumns = index.Columns
                PrefixNDV = indexStatsOf stats index.Name
                Unique = index.Unique
            })

    /// 結合順の候補に載せる索引（主キー + スキーマの索引）。
    let private joinItemIndexes (stats: TableStats option) (tb: TableBinding) : JoinOrderIndex list =
        primaryKeyIndexOf tb @ schemaIndexesOf stats tb

    /// 結合順の候補に載せる行幅（統計が無ければ型から見積る）。
    let private joinItemRowBytes (stats: TableStats option) (tb: TableBinding) =
        stats
        |> Option.filter (fun s -> s.RowBytes > 0.0)
        |> Option.map _.RowBytes
        |> Option.defaultValue (CostModel.rowBytesOfTypes (tb.Schema.Columns |> Seq.map (fun c -> Some c.DataType)))

    /// 実テーブルの結合順候補を作る。
    let private baseJoinItem
        (statsOf: string -> TableStats option)
        (position: int)
        (scan: Logical)
        (rows: float)
        (binding: SourceBinding)
        (tb: TableBinding)
        =
        let stats = statsOf (bindingName binding)

        {
            Name = (bindingName binding).ToLowerInvariant()
            Rows = rows
            Position = position
            Indexes = joinItemIndexes stats tb
            RowBytes = joinItemRowBytes stats tb
            NaturalOrder = ScanPlanner.scanOrder (fun _ -> Some tb.Schema) scan
            Lookupable = JoinStrategy.canScanJoinRight scan
        }

    /// 派生テーブルの結合順候補を作る。
    let private derivedJoinItem (position: int) (rows: float) (binding: SourceBinding) (plan: PlannedQuery) =
        {
            Name = (bindingName binding).ToLowerInvariant()
            Rows = rows
            Position = position
            Indexes = []
            RowBytes = CostModel.rowBytesOfTypes (plan.Output.Columns |> Seq.map _.DataType)
            NaturalOrder = None
            Lookupable = false
        }

    /// 結合順の候補を作る。
    let joinItem (statsOf: string -> TableStats option) (position: int) (scan: Logical) (rows: float) =
        function
        | Base tb as binding -> baseJoinItem statsOf position scan rows binding tb
        | DerivedSource(_, plan) as binding -> derivedJoinItem position rows binding plan

    /// LIMIT / OFFSETの定数式を評価する（0以上のint）。
    let evalCount (what: string) =
        function
        | Expr.Literal(Literal.Int i) when i >= 0L && i <= int64 System.Int32.MaxValue -> ret (int i)
        | e when Expr.hasCorrelated e -> sprintf "%sに相関サブクエリは使えません" what |> DbError.create ErrorKind.SyntaxError |> err
        | e ->
            Eval.eval Schema.Empty [||] e
            >>= function
                | SqlValue.Int i when i >= 0L && i <= int64 System.Int32.MaxValue -> ret (int i)
                | SqlValue.Int _ ->
                    sprintf "%sは0以上%d以下の整数で指定してください" what System.Int32.MaxValue
                    |> DbError.create ErrorKind.SyntaxError
                    |> err
                | _ -> sprintf "%sは0以上の整数で指定してください" what |> DbError.create ErrorKind.SyntaxError |> err

    /// 述語が左右の部分木の両方を参照するか。
    let private crossesNames
        (both: Set<string>)
        (leftNames: Set<string>)
        (rightNames: Set<string>)
        (refs: Set<string>)
        =
        Set.isSubset refs both
        && not (Set.isEmpty (Set.intersect refs leftNames))
        && not (Set.isEmpty (Set.intersect refs rightNames))

    /// 両方の部分木を参照する述語を集める（ON / WHEREで共有）。
    let private collectCrossPredicatesOf
        (predicates: (int * Set<string> * Expr) array)
        (both: Set<string>)
        (leftNames: Set<string>)
        (rightNames: Set<string>)
        (initialUsed: Set<int>)
        =
        predicates
        |> Array.fold
            (fun (take, used) (k, refs, e) ->
                if not (Set.contains k used) && crossesNames both leftNames rightNames refs then
                    e :: take, Set.add k used
                else
                    take, used)
            ([], initialUsed)

    /// 両方を参照するON述語を集める。
    let private collectOns (env: BushyEnv) (both: Set<string>) (left: BushyNode) (right: BushyNode) =
        collectCrossPredicatesOf env.OnPredicates both left.Names right.Names right.UsedOn

    /// 両方を参照するWHERE述語を集める。
    let private collectWheres (env: BushyEnv) (both: Set<string>) (left: BushyNode) (right: BushyNode) =
        let predicates = env.JoinPredicates |> Array.mapi (fun k (refs, p) -> k, refs, p)
        collectCrossPredicatesOf predicates both left.Names right.Names right.UsedWhere

    /// 集めた述語からON式を作る。
    let private joinOnOf (wheres: Expr list) (ons: Expr list) =
        Predicate.joinConjuncts (List.rev wheres @ List.rev ons)
        |> Option.defaultValue (Expr.Literal(Literal.Bool true))

    /// 左右の部分木を結合し、両方を参照する述語をONに取り込む。
    let private joinBushy (env: BushyEnv) (left: BushyNode) (right: BushyNode) (rightName: string) =
        let both = Set.union left.Names right.Names
        let ons, usedOn = collectOns env both left right
        let wheres, usedWhere = collectWheres env both left right

        {
            Tree = Logical.Join(JoinKind.Inner, rightName, joinOnOf wheres ons, left.Tree, right.Tree)
            Schema = Schema.concat left.Schema right.Schema
            Names = both
            UsedOn = usedOn
            UsedWhere = usedWhere
        }

    /// bushy木の葉から部分木ノードを作る。
    let private leafNodeOf (env: BushyEnv) (name: string) (usedOn: Set<int>) (usedWhere: Set<int>) =
        match env.ByName |> Map.tryFind name with
        | None -> err (DbError.internalError "bushy計画の葉がFROM / JOINの別名に対応しません")
        | Some index ->
            ret
                {
                    Tree = env.Scans.[index]
                    Schema = bindingSchema env.Bindings.[index]
                    Names = Set.singleton name
                    UsedOn = usedOn
                    UsedWhere = usedWhere
                }

    /// 右部分木の参照名（葉なら別名、節なら空）。
    let private rightNameOf =
        function
        | JoinOrderTree.Leaf n -> n
        | JoinOrderTree.Branch _ -> ""

    /// bushy木を後行順に畳む（CPS）。
    /// 自己再帰は継続の末尾呼び出しだけなので、木の深さにスタックは依存しない。
    /// 右部分木への再帰は継続ラムダの中で、監査上は非末尾として扱われる。
    [<TailCall>]
    let rec foldBushy
        (env: BushyEnv)
        (tree: JoinOrderTree)
        (usedOn: Set<int>)
        (usedWhere: Set<int>)
        (k: BushyNode -> Result<'r, DbError>)
        =
        match tree with
        | JoinOrderTree.Leaf name -> leafNodeOf env name usedOn usedWhere |> Result.bind k
        | JoinOrderTree.Branch(l, r) ->
            foldBushy env l usedOn usedWhere (fun left ->
                foldBushy env r left.UsedOn left.UsedWhere (fun right -> joinBushy env left right (rightNameOf r) |> k))

    /// 束縛の参照名（小文字）。
    let lowerName (b: SourceBinding) = (bindingName b).ToLowerInvariant()

    /// 全束縛の出力スキーマを左から連結する。
    let concatSchemas = List.map bindingSchema >> Schema.concatAll

    /// 裸の列名があるか。
    let private hasBareNameOf =
        Expr.fold
            (fun found e ->
                found
                || match e with
                   | Expr.Name _ -> true
                   | _ -> false)
            false

    /// 修飾子付き列参照のテーブル名（小文字）を集める。
    let private qualifiedNamesOf =
        Expr.columnRefs
        >> List.choose (fun (c: ColumnRef) -> c.Qualifier)
        >> List.map (fun q -> q.ToLowerInvariant())
        >> Set.ofList

    /// 述語が参照するテーブル名（小文字）の集合。
    /// 裸の列名が混ざる・修飾が混在する・相関サブクエリがある場合は判定できないのでNone。
    let referencedTables (p: Expr) =
        let allQualified =
            Expr.columnRefs p
            |> List.forall (fun (c: ColumnRef) -> Option.isSome c.Qualifier)

        if hasBareNameOf p || not allQualified || Expr.hasCorrelated p then
            None
        else
            Some(qualifiedNamesOf p)

    /// 述語のリストをnodeの上に張る（空ならそのまま）。
    let withPredicates (preds: Expr list) (node: Logical) =
        match Predicate.joinConjuncts preds with
        | None -> ret node
        | Some p -> ret (Logical.Filter(p, node))

    /// FROM / JOINの1テーブルを束縛する（派生テーブルは計画済みの計画を使う）。
    /// 派生の引き当ては参照名（別名があれば別名）で行う
    /// （実表名で引くと、別名付きの実表が他の派生の別名と衝突する）。
    let private bindSource (ctx: ExecContext) (derived: Map<string, PlannedQuery>) (r: TableRef) =
        match derived |> Map.tryFind ((defaultArg r.Alias r.Name).ToLowerInvariant()) with
        | Some plan -> ret (DerivedSource(r, plan))
        | None -> ScanPlanner.bindTable ctx r |> Result.map Base

    /// TableSourceを束縛する（派生は別名で引く）。
    let private bindTableSource (ctx: ExecContext) (derived: Map<string, PlannedQuery>) =
        function
        | TableSource.Named r -> bindSource ctx derived r
        | TableSource.Derived(_, alias) -> bindSource ctx derived { Name = alias; Alias = None }

    /// FROMの1テーブルを束縛する。
    let private bindFrom (ctx: ExecContext) (derived: Map<string, PlannedQuery>) (stmt: SelectStatement) =
        match stmt.From with
        | None -> ret []
        | Some source -> bindTableSource ctx derived source |> Result.map (fun b -> [ b ])

    /// JOINのテーブルを左から順に追加する。
    let private bindJoins
        (ctx: ExecContext)
        (derived: Map<string, PlannedQuery>)
        (joins: JoinClause list)
        (initial: Result<SourceBinding list, DbError>)
        =
        joins
        |> List.fold
            (fun acc j ->
                result {
                    let! bs = acc
                    let! b = bindTableSource ctx derived j.Table
                    return bs @ [ b ]
                })
            initial

    /// FROMとJOINの全テーブルを左から順に束縛する。
    let bindTables (ctx: ExecContext) (derived: Map<string, PlannedQuery>) (stmt: SelectStatement) =
        bindFrom ctx derived stmt |> bindJoins ctx derived stmt.Joins

    /// 1つのテーブルだけを参照する述語を集める。
    let localPreds (name: string) =
        List.choose (fun (p, refs) ->
            match refs with
            | Some s when Set.count s = 1 && SqlName.equal (Set.minElement s) name -> Some p
            | _ -> None)

    /// SELECT項の `*` / `t.*` を検査する。
    let validateStars (stmt: SelectStatement) (schema: Schema) =
        stmt.Items
        |> List.tryPick (fun item ->
            match item.Expression with
            | Expr.Star when Array.isEmpty schema.Columns ->
                Some(DbError.create ErrorKind.SyntaxError "FROMのないSELECTでは '*' を使えません（列を明示してください）")
            | Expr.QualifiedStar q when not (Schema.hasQualifier q schema) ->
                Some(sprintf "テーブルまたは別名 '%s' がFROMにありません" q |> DbError.name)
            | _ -> None)
        |> function
            | Some e -> err e
            | None -> ret ()

    /// 実テーブルの走査を作る（吸収済み述語を除く）。
    let private baseScanOf
        (statsOf: string -> TableStats option)
        (catalog: Catalog)
        (local: Expr list)
        (b: SourceBinding)
        (tb: TableBinding)
        =
        result {
            let! method = ScanPlanner.chooseScanMethod statsOf tb catalog local

            let remaining =
                local
                |> List.filter (fun p -> not (ScanPlanner.impliedByScan catalog tb method p))

            return! withPredicates remaining (Logical.Scan(bindingName b, method))
        }

    /// 1つの束縛に対する走査を作り、走査で処理済みの述語を除いて残りを上に張る。
    let buildScan (statsOf: string -> TableStats option) (catalog: Catalog) (local: Expr list) =
        function
        | DerivedSource(_, plan) -> withPredicates local (Logical.Derived plan)
        | Base tb as b -> baseScanOf statsOf catalog local b tb

    /// 昇格済み述語をONへ連結する。
    let private onWithPromotedOf (qualified: Expr) =
        function
        | [] -> qualified
        | ps -> Predicate.joinConjuncts (qualified :: ps) |> Option.defaultValue qualified

    /// 右側の束縛を1つ結合する。ONを修飾し、昇格済み述語を連結する。
    let buildJoin
        (bindings: SourceBinding list)
        (scans: Logical array)
        (acc: Logical)
        (accSchema: Schema)
        (kind: JoinKind)
        (rightIndex: int)
        (promoted: Expr list)
        (on: Expr)
        =
        let right = bindings.[rightIndex]
        let rightSchema = bindingSchema right

        Binder.qualify (Schema.concat accSchema rightSchema) on
        |> Result.map (fun qualified ->
            Logical.Join(kind, bindingName right, onWithPromotedOf qualified promoted, acc, scans.[rightIndex]),
            Schema.concat accSchema rightSchema)

    /// 式が列参照なら修飾子を返す。
    let private qualifierOfColumn (e: Expr) =
        match Schema.tryAsColumnRef e with
        | Some(r: ColumnRef) -> r.Qualifier
        | None -> None

    /// 等値連言1つを結合リンクへ分解する。
    let private equiLinkOf (schema: Schema) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) as conjunct ->
            match qualifierOfColumn a, qualifierOfColumn b with
            | Some qa, Some qb when not (SqlName.equal qa qb) ->
                let columns =
                    if CostModel.isJoinKeyEquality schema conjunct then
                        equalityColumns conjunct
                    else
                        Map.empty

                let hashable =
                    not (Map.isEmpty columns) || JoinStrategy.isHashableEquality schema conjunct

                Some(Set.ofList [ qa.ToLowerInvariant(); qb.ToLowerInvariant() ], conjunct, columns, hashable)
            | _ -> None
        | _ -> None

    /// 等値述語を（参照テーブル集合, 述語, テーブル名 -> 結合キー列, ハッシュ可能）に分解する。
    let equiLinks (schema: Schema) (e: Expr) =
        Predicate.splitConjuncts e |> List.choose (equiLinkOf schema)

    /// 1つのWHERE述語を次テーブルへ昇格できるか。
    let private canPromoteAt (joined: Set<string>) (next: string) (used: Set<int>) (k: int) (refs: Set<string>) =
        not (Set.contains k used)
        && Set.contains next refs
        && Set.isSubset refs (Set.add next joined)

    /// 次に結合するテーブルに取り込めるWHERE述語を集める。
    let promoteAt (joinPredicates: (Set<string> * Expr) array) (joined: Set<string>) (used: Set<int>) (next: string) =
        let take, used' =
            joinPredicates
            |> Array.indexed
            |> Array.fold
                (fun (take, used) (k, (refs, p)) ->
                    if canPromoteAt joined next used k refs then
                        p :: take, Set.add k used
                    else
                        take, used)
                ([], used)

        List.rev take, used'
