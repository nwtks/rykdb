// ===========================================================================
// JoinBuildSort — 単一テーブル走査の自然順とORDER BY省略の判定。
// 依存: Catalog / Logical / ScanMethod / ScanPlanner / Schema / SqlName
// ===========================================================================

namespace RykDb.Core

module internal JoinBuildSort =
    /// 単一テーブル・JOINなし・DISTINCTなしのときのテーブルスキーマ（索引込み）。
    let private singleTableSchemaOf (ctx: ExecContext) (stmt: SelectStatement) =
        match stmt.From with
        | Some(TableSource.Named r) when List.isEmpty stmt.Joins && not stmt.Distinct ->
            Catalog.findTable r.Name ctx.Catalog
            |> Option.bind (fun defn ->
                match Catalog.toTableSchema defn with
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
    let scanFixedPrefixLength =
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
    let descScanFixedPrefixLength =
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
    let orderNamesOf = orderNamesWith SortDirection.Ascending

    /// ORDER BYの列式を、出力スキーマ上の列名（降順）へ解決する。
    let orderNamesDescOf = orderNamesWith SortDirection.Descending
