// ===========================================================================
// PlanBuilderOrder — 順序走査の書き換えとORDER BYの並び替え。
// 依存: Alias / Binder / Catalog / DbError / Expr / JoinBuild / Logical / PlanBuilderEndpoint / ScanPlanner / Schema / SqlName
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilderOrder =
    /// Filterを剥がしてSeqScanを探す。
    [<TailCall>]
    let rec private baseSeqScanOf =
        function
        | Logical.Filter(_, child) -> baseSeqScanOf child
        | Logical.Scan(name, ScanMethod.SeqScan) -> Some name
        | _ -> None

    /// 列参照をスキーマの列名へ解決する。
    let private columnNameOfInput (schema: Schema) (e: Expr) =
        Schema.tryAsColumnRef e
        |> Option.bind (fun c ->
            match Schema.resolve c schema with
            | Ok i -> Some schema.Columns.[i].Name
            | Error _ -> None)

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

    /// 単一テーブルのSeqScanを、namesの順を満たす索引走査へ差し替える。
    /// LIMITが無いときは `allowWithoutLimit` が許す走査（参照列が被覆される等）だけ選ぶ。
    let private orderedScanWithOf
        (allowWithoutLimit: TableBinding -> ScanMethod -> bool)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (names: string list)
        (tree: Logical)
        =
        match stmt.From with
        | Some(TableSource.Named r) when List.isEmpty stmt.Joins ->
            match baseSeqScanOf tree with
            | Some scanName ->
                Catalog.findTable r.Name ctx.Catalog
                |> Option.bind (fun defn ->
                    match Catalog.toTableSchema defn with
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

                        ScanPlanner.chooseOrderedScan
                            ctx.Catalog
                            binding
                            (JoinBuildOrdered.filterPredicatesOf tree)
                            names
                        |> Option.filter (fun scanMethod -> stmt.Limit.IsSome || allowWithoutLimit binding scanMethod)
                    | Error _ -> None)
                |> Option.map (fun scanMethod ->
                    PlanBuilderEndpoint.replaceSeqScanWith scanName scanMethod tree, Some names)
                |> Option.defaultValue (tree, None)
            | None -> tree, None
        | _ -> tree, None

    /// ORDER BY + LIMIT のときだけ、GROUP BYの並びを満たす全走査を選ぶ。
    /// 索引順で読めばSortを省けるうえ、LIMITで必要な先頭グループだけを計算できる。
    /// 単一テーブルでSeqScan（Filter越しを含む）のときだけ差し替える。
    /// 差し替えた場合は保証される並び（GROUP BY列）を返す。
    let private orderedScanFor (ctx: ExecContext) (stmt: SelectStatement) (names: string list) (tree: Logical) =
        if not (orderMatchesPrefix stmt names) then
            tree, None
        else
            let allowWithoutLimit binding method =
                JoinBuildOrdered.allowsOrderedScanWithoutLimit
                    ctx
                    stmt
                    binding
                    method
                    (JoinBuildOrdered.filterPredicatesOf tree)

            orderedScanWithOf allowWithoutLimit ctx stmt names tree

    /// Havingの外側の部品を、内側の木へ内側から順に包み直す。並び順の保証はそのまま引き継ぐ。
    let private rewrapHaving (having: (Expr * (AggFunc * bool * bool * Expr) list * Expr list) list) (inner: Logical) =
        having
        |> List.fold (fun acc (h, aggs, groupBy) -> Logical.Having(h, aggs, groupBy, acc)) inner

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
                rewrapHaving having (Logical.Aggregate(groupBy, aggs, child)), order
            | None -> rewrapHaving having node, None
        | Logical.Having(h, aggs, groupBy, inner) ->
            groupOrderedTreeLoop ((h, aggs, groupBy) :: having) ctx stmt schema inner
        | other -> rewrapHaving having other, None

    /// GROUP BYを索引順で読むように走査を差し替える。
    let groupOrderedTreeOf = groupOrderedTreeLoop []

    /// DISTINCTの射影が単純な列参照なら、その列順の索引走査へ差し替える。
    /// LIMITがあるか ORDER BY がその列順に一致するときだけ差し替える（索引の全走査は SeqScan より遅いため）。
    /// 差し替えた場合は保証される並び（SELECT項目の列）を返す。
    let distinctOrderedTreeOf (ctx: ExecContext) (stmt: SelectStatement) (schema: Schema) (tree: Logical) =
        if not stmt.Distinct || List.isEmpty stmt.Items then
            tree, None
        else
            let names =
                stmt.Items |> List.map (fun item -> columnNameOfInput schema item.Expression)

            if names |> List.exists Option.isNone then
                tree, None
            else
                let names = names |> List.choose id

                let allowWithoutLimit binding method =
                    orderMatchesPrefix stmt names
                    || JoinBuildOrdered.allowsOrderedScanWithoutLimit
                        ctx
                        stmt
                        binding
                        method
                        (JoinBuildOrdered.filterPredicatesOf tree)

                orderedScanWithOf allowWithoutLimit ctx stmt names tree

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

    /// ORDER BYの序数が範囲外ならSyntaxError。
    let private ordinalErrorOf (n: int64) =
        sprintf "ORDER BYの列番号%dは範囲外です" n |> DbError.create ErrorKind.SyntaxError |> err

    /// ORDER BYの序数を出力式へ解決する。
    let private ordinalItemOf (outputExprs: Expr list) (itemCount: int) (n: int64) =
        if n < 1L || n > int64 itemCount then
            ordinalErrorOf n
        else
            match List.tryItem (int n - 1) outputExprs with
            | Some item -> ret item
            | None -> DbError.internalError "ORDER BYの列番号が解決できません" |> err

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
        if JoinBuildSort.sortIsRedundant ctx stmt schema keys tree then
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
    let applySort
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
                let orderedTree = JoinBuildOrdered.tryOrderedScan ctx stmt schema keys tree
                let streamOk = streamOrder |> Option.exists (orderMatchesPrefix stmt)

                return
                    if streamOk then
                        orderedTree
                    else
                        sortTreeOf ctx stmt schema keys orderedTree
            }

    /// ORDER BYの序数を出力スキーマの列名へ解決する。
    let private ordinalOutputKeyOf (output: Schema) (n: int64) =
        if n < 1L || n > int64 output.Columns.Length then
            ordinalErrorOf n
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
    let sortedTreeOf (output: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! keys = sortKeysOfOutput output stmt
            return if List.isEmpty keys then tree else Logical.Sort(keys, tree)
        }
