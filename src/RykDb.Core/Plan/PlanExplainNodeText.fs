// ===========================================================================
// PlanExplainNodeText — EXPLAINの走査・式・集約・ソート・集合演算のノード表記。
// 依存: ExecAccess / Expr / PlanCorrelated / PlanExplainNodeTypes / ScanMethod / SqlLiteral
// ===========================================================================

namespace RykDb.Core

module internal PlanExplainNodeText =
    /// 値配列をカンマ区切り文字列へ変換する。
    let private explainValuesText =
        Array.map SqlLiteral.toSqlLiteral >> String.concat ", "

    /// 範囲走査のキー表示を作る。
    let private explainRangeText (lower: SqlValue array) (upper: SqlValue array option) =
        let upper = upper |> Option.map explainValuesText |> Option.defaultValue "*"
        sprintf "%s..%s" (explainValuesText lower) upper

    /// 下限・上限がどちらも省略可能な範囲の表示（逆順走査用）。
    let private explainBoundedRangeText (lower: SqlValue array option) (upper: SqlValue array option) =
        let lower = lower |> Option.map explainValuesText |> Option.defaultValue "*"
        let upper = upper |> Option.map explainValuesText |> Option.defaultValue "*"
        sprintf "%s..%s" lower upper

    /// 走査方法の表示を作る。
    /// INリストのキー並びを表示する。
    let private explainKeyListText = Array.map explainValuesText >> String.concat "; "

    /// 走査方法の説明文字列を作る。
    let private explainScanText (name: string) =
        function
        | ScanMethod.SeqScan -> sprintf "%s, SeqScan" name
        | ScanMethod.PkLookup values -> sprintf "%s, PkLookup(%s)" name (explainValuesText values)
        | ScanMethod.PkPrefixScan(_, prefix) -> sprintf "%s, PkPrefixScan(%s)" name (explainValuesText prefix)
        | ScanMethod.PkPrefixRangeScan(_, lower, upper) ->
            sprintf "%s, PkPrefixRangeScan(%s)" name (explainRangeText lower upper)
        | ScanMethod.PkPrefixInLookup(_, keys) ->
            let text = keys |> Array.map explainValuesText |> String.concat "; "
            sprintf "%s, PkPrefixInLookup(%s)" name text
        | ScanMethod.PkInLookup keys -> sprintf "%s, PkInLookup(%s)" name (explainKeyListText keys)
        | ScanMethod.IndexInLookup(index, keys) ->
            sprintf "%s, IndexInLookup(%s, %s)" name index (explainKeyListText keys)
        | ScanMethod.IndexLookup(index, values) ->
            sprintf "%s, IndexLookup(%s, %s)" name index (explainValuesText values)
        | ScanMethod.RangeScan(_, lower, upper) -> sprintf "%s, RangeScan(%s)" name (explainRangeText lower upper)
        | ScanMethod.RangeScanDesc(_, lower, upper) ->
            match lower, upper with
            | None, None -> sprintf "%s, RangeScanDesc" name
            | lo, up -> sprintf "%s, RangeScanDesc(%s)" name (explainBoundedRangeText lo up)
        | ScanMethod.IndexRangeScanDesc(indexName, lower, upper) ->
            match lower, upper with
            | None, None -> sprintf "%s, IndexRangeScanDesc(%s)" name indexName
            | lo, up -> sprintf "%s, IndexRangeScanDesc(%s, %s)" name indexName (explainBoundedRangeText lo up)
        | ScanMethod.IndexRangeScan(index, lower, upper) ->
            sprintf "%s, IndexRangeScan(%s, %s)" name index (explainRangeText lower upper)

    /// 索引走査で本体からfetchする列のマスクを返す（不要ならNone）。
    let private fetchMaskOf (item: ExplainItem) (name: string) (indexName: string) =
        match item.Context.ScanNeeds.TryGetValue(box item.Tree) with
        | true, mask ->
            match ExecAccess.indexAccessMasks item.Context name indexName mask with
            | Ok(_, fetchMask) when fetchMask |> Array.exists id -> Some fetchMask
            | _ -> None
        | _ -> None

    /// 索引走査で主キーfetchが必要なときの表示（` + Fetch`）を返す。
    let private explainFetchSuffix (item: ExplainItem) (name: string) =
        function
        | ScanMethod.IndexLookup(indexName, _)
        | ScanMethod.IndexInLookup(indexName, _)
        | ScanMethod.IndexRangeScan(indexName, _, _) ->
            if (fetchMaskOf item name indexName).IsSome then
                " + Fetch"
            else
                ""
        | _ -> ""

    /// Scanノードの表示を作る。
    let scanTextOf (item: ExplainItem) (name: string) (method: ScanMethod) =
        sprintf "Scan(%s)" (explainScanText name method)
        + explainFetchSuffix item name method

    /// Valuesノードの表示を作る（空なら`Values`）。
    let valuesTextOf (values: Row) =
        if Array.isEmpty values then
            "Values"
        else
            sprintf "Values(%s)" (explainValuesText values)

    /// `Plan` がEXISTSをValueSetへ置き換えた印（`Membership.Id` の接頭辞）を含む式か。
    let private hasExistsInSetRewrite =
        Expr.exists (function
            | Expr.InSet(_, set, false) ->
                set.Id.StartsWith(PlanCorrelated.ExistsMembershipPrefix, System.StringComparison.Ordinal)
            | _ -> false)

    /// Filterノードの表示を作る。
    let filterTextOf (predicate: Expr) =
        let rewrite =
            if hasExistsInSetRewrite predicate then
                " [EXISTS->IN-SET]"
            else
                ""

        sprintf "Filter(%s)%s" (Expr.toDisplayString predicate) rewrite

    /// SELECT項目の表示文字列を作る。
    let private explainItemText (item: SelectItem) =
        let expression = Expr.toDisplayString item.Expression

        match item.Alias with
        | Some alias -> sprintf "%s AS %s" expression alias
        | None -> expression

    /// Projectノードの表示を作る。
    let projectTextOf (items: SelectItem list) =
        items |> List.map explainItemText |> String.concat ", " |> sprintf "Project(%s)"

    /// 集約呼び出しの表示を作る。
    let private explainAggText (f: AggFunc, star: bool, distinct: bool, arg: Expr) =
        let body = if star then "*" else Expr.toDisplayString arg
        sprintf "%s(%s%s)" f.Name (if distinct then "DISTINCT " else "") body

    /// Aggregateノードの表示を作る。
    let aggregateTextOf groupBy aggs =
        sprintf
            "Aggregate(group by [%s], aggregates [%s])"
            (groupBy |> List.map Expr.toDisplayString |> String.concat ", ")
            (aggs |> List.map explainAggText |> String.concat ", ")

    /// 並び替えキーの表示を作る。
    let private explainSortText (k: SortKey) =
        let direction =
            match k.Direction with
            | SortDirection.Ascending -> "ASC"
            | SortDirection.Descending -> "DESC"

        sprintf "%s %s" (Expr.toDisplayString k.Expression) direction

    /// Sortノードの表示を作る。
    let sortTextOf (keys: SortKey list) =
        keys |> List.map explainSortText |> String.concat ", " |> sprintf "Sort(%s)"

    /// LIMITノードの表示を作る。
    let limitText (offset: int) (limit: int) =
        if limit >= 0 then
            sprintf "Limit(offset=%d, count=%d)" offset limit
        else
            sprintf "Limit(offset=%d)" offset

    /// 集合演算のEXPLAIN表記。
    let explainSetOperationText =
        function
        | SetOperationKind.UnionAll -> "UnionAll"
        | SetOperationKind.Union -> "Union"
        | SetOperationKind.Intersect -> "Intersect"
        | SetOperationKind.Except -> "Except"

    /// SetOpノードの子項目を作る。
    let setOpChildrenOf (item: ExplainItem) (plans: PlannedQuery list) =
        plans
        |> List.map (fun plan ->
            PlanExplainNodeTypes.explainChildItem (item.Indent + 1) plan.Tree plan.Input plan.Context)
