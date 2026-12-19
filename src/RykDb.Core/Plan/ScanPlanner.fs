// ===========================================================================
// ScanPlanner — テーブルの束縛と走査方法の選択。
// 依存: Catalog / ExecContext / Logical / ScanBounds / ScanMethod / Schema
// ===========================================================================

namespace RykDb.Core

module internal ScanPlanner =
    open ScanBounds

    /// テーブル参照を解決してバインディングを作る。
    let bindTable (ctx: ExecContext) (r: TableRef) =
        let realName = r.Name

        ExecContext.schemaOf realName ctx
        |> Result.map (fun schema ->
            let schema =
                { schema with
                    Indexes = Catalog.indexSchemasOf realName ctx.Catalog
                }

            {
                Ref = r
                RealName = realName
                Schema = schema
            })

    /// テーブル参照の解決名（別名があれば別名）。
    let refName (b: TableBinding) = ScanBounds.refName b

    /// テーブルの出力スキーマ。
    let schemaOf (b: TableBinding) =
        Schema.ofTable b.RealName b.Ref.Alias b.Schema

    /// 走査結果が昇順で並ぶ列名（主キー / 索引の列）。
    /// 単一行しか返さない走査は空リスト（任意の順序でよい）。
    /// 並び順が保証されない木はNone。
    /// <remarks>
    /// マージ結合は「両入力が結合キーで昇順」の場合にだけ使える。
    /// LSMの走査はキーのバイト順 = 主キー / 索引列のSQL順なので、主キー走査・索引走査はこの並びを返す。
    /// `Filter` / `Limit` は順序を変えない。
    /// </remarks>
    [<TailCall>]
    let rec scanOrder (tableOf: string -> TableSchema option) =
        function
        | Logical.Scan(name, method) -> scanOrderOfScan tableOf name method
        | Logical.Filter(_, child)
        | Logical.Limit(_, _, child) -> scanOrder tableOf child
        | Logical.Values _ -> Some []
        | _ -> None

    /// 逆順走査が保証するキー降順の列名。`RangeScanDesc` 以外はNone。
    [<TailCall>]
    let rec scanOrderDesc (tableOf: string -> TableSchema option) =
        function
        | Logical.Scan(name, ScanMethod.RangeScanDesc _) -> tableOf name |> Option.bind primaryKeyOrder
        | Logical.Scan(name, ScanMethod.IndexRangeScanDesc(indexName, _, _)) -> indexOrderOf tableOf name indexName
        | Logical.Filter(_, child)
        | Logical.Limit(_, _, child) -> scanOrderDesc tableOf child
        | _ -> None

    /// ORDER BYを満たす索引範囲走査（昇順）を選ぶ。
    let private orderedIndexScanOf
        (catalog: Catalog)
        (b: TableBinding)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        (orderNames: string list)
        =
        Catalog.indexesOf b.RealName catalog
        |> List.filter (fun index -> prefixMatches orderNames (indexDefOrderColumns pkNames index))
        |> List.sortByDescending (fun index -> List.length (indexDefOrderColumns pkNames index))
        |> List.tryHead
        |> Option.map (fun index ->
            let lower, upper =
                orderedKeysOf b predicates tn (indexDefOrderColumns pkNames index)

            ScanMethod.IndexRangeScan(index.IndexName, Option.defaultValue [||] lower, upper))

    /// ORDER BYを満たす全走査（主キー範囲または索引範囲）を選ぶ。
    /// LIMIT付きのORDER BYで、先頭から必要な行だけを読むために使う。
    /// WHEREの等値/範囲があれば走査の境界として引き継ぎ、不要な行を読まない。
    let chooseOrderedScan (catalog: Catalog) (b: TableBinding) (predicates: Expr list) (orderNames: string list) =
        if List.isEmpty orderNames then
            None
        else
            let tn = refName b
            let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)

            if not (List.isEmpty pkNames) && prefixMatches orderNames pkNames then
                let lower, upper = orderedKeysOf b predicates tn pkNames
                Some(ScanMethod.RangeScan(tn, Option.defaultValue [||] lower, upper))
            else
                orderedIndexScanOf catalog b predicates tn pkNames orderNames

    /// ORDER BYを満たす索引範囲走査（降順）を選ぶ。
    let private orderedIndexScanDescOf
        (catalog: Catalog)
        (b: TableBinding)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        (orderNames: string list)
        =
        Catalog.indexSchemasOf b.RealName catalog
        |> List.tryPick (fun idx ->
            let columns = indexOrderColumns pkNames idx

            if prefixMatches orderNames columns then
                let lower, upper = orderedKeysOf b predicates tn columns
                Some(ScanMethod.IndexRangeScanDesc(idx.Name, lower, upper))
            else
                None)

    /// ORDER BYを満たす逆順走査（主キーまたは索引）を選ぶ。
    /// WHEREの上限があればその位置から読み始める。
    let chooseOrderedScanDesc (catalog: Catalog) (b: TableBinding) (predicates: Expr list) (orderNames: string list) =
        if List.isEmpty orderNames then
            None
        else
            let tn = refName b
            let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)

            if not (List.isEmpty pkNames) && prefixMatches orderNames pkNames then
                let lower, upper = orderedKeysOf b predicates tn pkNames
                Some(ScanMethod.RangeScanDesc(tn, lower, upper))
            else
                orderedIndexScanDescOf catalog b predicates tn pkNames orderNames

    /// WHEREから等価条件を探して走査方法を決める。
    /// 統計があるときは索引候補の推定行数と表の行数を比較し、
    /// 索引が十分に絞れない場合は全走査を選ぶ。
    let chooseScanMethod
        (statsOf: string -> TableStats option)
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        =
        ScanMethod.chooseScanMethod statsOf b catalog predicates

    /// 走査方法が同じ等値条件を保証するか。
    /// `PkLookup` / `IndexLookup` が吸収済みの `col = 定数` をFilterから落とすために使う
    /// （残しても結果は変わらないが、行ごとに二重評価になる）。
    let impliedByScan (catalog: Catalog) (b: TableBinding) (method: ScanMethod) (predicate: Expr) =
        ScanMethod.impliedByScan catalog b method predicate
