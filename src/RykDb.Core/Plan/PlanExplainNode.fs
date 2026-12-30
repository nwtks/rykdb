// ===========================================================================
// PlanExplainNode — EXPLAINのノード表記・子項目展開・結合順注記。
// 依存: CostModel / CostRows / ExecAccess / ExecContext / Expr / JoinOrder / JoinPlan / JoinStrategy / Logical / OutputSchema / PlanCorrelated / ScanMethod / Schema / SqlLiteral
// ===========================================================================

namespace RykDb.Core

module internal PlanExplainNode =
    /// 論理木の結合項目数を明示的な待ち行列で数える（末尾再帰）。
    /// 派生テーブルは外側の結合項目1つとして数える（内側は別の計画）。
    [<TailCall>]
    let rec private countJoinTablesLoop (count: int) =
        function
        | [] -> count
        | node :: rest ->
            match node with
            | Logical.Join(_, _, _, left, right)
            | Logical.SemiJoin(_, left, right)
            | Logical.AntiJoin(_, left, right)
            | Logical.MarkJoin(_, _, _, _, left, right) -> countJoinTablesLoop count (left :: right :: rest)
            | Logical.Filter(_, inner)
            | Logical.Project(_, inner)
            | Logical.Distinct inner
            | Logical.Sort(_, inner)
            | Logical.Limit(_, _, inner)
            | Logical.Aggregate(_, _, inner)
            | Logical.Having(_, _, _, inner) -> countJoinTablesLoop count (inner :: rest)
            | Logical.Scan _ -> countJoinTablesLoop (count + 1) rest
            | Logical.Derived _ -> countJoinTablesLoop (count + 1) rest
            | _ -> countJoinTablesLoop count rest

    /// 結合順がDPを使わず貪欲法へ落ちたときの注記（無ければNone）。
    /// EXPLAINの末尾に出す。
    /// <remarks>
    /// 深い結合木でもスタックを消費しないよう、明示的な待ち行列で数える。
    /// </remarks>
    let joinOrderNote (strategy: JoinOrderStrategy) (tree: Logical) =
        let tableCount = countJoinTablesLoop 0 [ tree ]

        if strategy = JoinOrderStrategy.Dp && tableCount > JoinOrder.SelingerMaxTables then
            Some(sprintf "Join order: %d tables, greedy fallback (DP limit %d)" tableCount JoinOrder.SelingerMaxTables)
        else
            None

    /// EXPLAINの作業項目。
    type ExplainItem =
        {
            Indent: int
            Tree: Logical
            Schema: Schema
            /// このノードを実行するときの文脈
            /// （派生テーブルの内側は別の文脈を持つ）。
            Context: ExecContext
        }

    /// EXPLAINの作業項目を作る。
    let explainChildItem (indent: int) (tree: Logical) (schema: Schema) (context: ExecContext) =
        {
            Indent = indent
            Tree = tree
            Schema = schema
            Context = context
        }

    /// 子ノードの作業項目を作る。
    let private explainChildOf (item: ExplainItem) (tree: Logical) (schema: Schema) =
        explainChildItem (item.Indent + 1) tree schema item.Context

    /// 値をSQLリテラル表記へ変換する。
    let private explainValueText = SqlLiteral.toSqlLiteral

    /// 値配列をカンマ区切り文字列へ変換する。
    let private explainValuesText = Array.map explainValueText >> String.concat ", "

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
    let private scanTextOf (item: ExplainItem) (name: string) (method: ScanMethod) =
        sprintf "Scan(%s)" (explainScanText name method)
        + explainFetchSuffix item name method

    /// Valuesノードの表示を作る（空なら`Values`）。
    let private valuesTextOf (values: Row) =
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
    let private filterTextOf (predicate: Expr) =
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
    let private projectTextOf (items: SelectItem list) =
        items |> List.map explainItemText |> String.concat ", " |> sprintf "Project(%s)"

    /// 結合アルゴリズムの表示を作る。
    let private explainAlgorithmText =
        function
        | JoinAlgorithm.NestedLoop -> "NestedLoop"
        | JoinAlgorithm.HashJoin -> "HashJoin"
        | JoinAlgorithm.MergeJoin -> "MergeJoin"
        | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey -> "IndexNestedLoop(pk)"
        | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index index) -> sprintf "IndexNestedLoop(%s)" index

    /// JOINの右側の出力スキーマと実テーブルを求める。
    let private rightSchemaOf (memo: OutputSchemaMemo) (item: ExplainItem) (name: string) (right: Logical) =
        match OutputSchema.stripWrappers right with
        | Logical.Derived plan -> plan.Output, None
        | Logical.Join _ -> OutputSchema.outputOfMemo item.Context item.Schema memo right, None
        | _ ->
            let table = OutputSchema.defaultSchema item.Context name
            Schema.ofTable name None table, Some table

    /// スキーマの管理メモリ概算を返す。
    let private explainRowBytesOfSchema (schema: Schema) =
        CostModel.rowBytesOfTypes (schema.Columns |> Seq.map _.DataType)

    /// スピル見積りを添えたハッシュ結合の表示を作る。
    let private spilledBuildText (ctx: ExecContext) (buildRows: float) (buildRowBytes: float) =
        let spilled =
            CostModel.spilledBuildRows
                buildRows
                buildRowBytes
                (if ctx.Budget.Work >= 0L then
                     float ctx.Budget.Work
                 else
                     -1.0)

        if spilled > 0.0 then
            sprintf "HashJoin(spill=%.0fKB)" (spilled * buildRowBytes / 1024.0)
        else
            "HashJoin"

    /// ハッシュ結合の表示（build側とスピル見積りを添える）。
    let private explainHashJoinText
        (statsOf: string -> TableStats option)
        (ctx: ExecContext)
        (kind: JoinKind)
        (left: Logical)
        (right: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        =
        let buildSide =
            JoinPlan.hashBuildSide statsOf JoinAlgorithm.HashJoin kind left right

        match buildSide with
        | HashBuildLeft -> "HashJoin(left)"
        | HashBuildRight ->
            let leftRows = CostRows.estimateRowsWith statsOf left
            let rightRows = CostRows.estimateRowsWith statsOf right
            let buildRows = min leftRows rightRows

            let buildRowBytes =
                if leftRows < rightRows then
                    explainRowBytesOfSchema leftSchema
                else
                    explainRowBytesOfSchema rightSchema

            spilledBuildText ctx buildRows buildRowBytes

    /// JOIN種別の表示を作る。
    let private explainJoinKindText =
        function
        | JoinKind.Inner -> "INNER"
        | JoinKind.Left -> "LEFT"
        | JoinKind.Cross -> "CROSS"

    /// JOINノードの表示文字列を作る。
    let private joinTextOf (kind: JoinKind) (algorithmText: string) (name: string) (on: Expr) =
        sprintf "Join(%s, %s, right=%s, on=%s)" (explainJoinKindText kind) algorithmText name (Expr.toDisplayString on)

    /// JOINノードの表示と子項目を作る。
    let private explainJoinNode
        (memo: OutputSchemaMemo)
        (item: ExplainItem)
        (kind: JoinKind)
        (name: string)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = OutputSchema.outputOfMemo item.Context item.Schema memo left
        let rightSchema, rightTable = rightSchemaOf memo item name right
        let statsOf = JoinPlan.statsOfContext item.Context

        let algorithm, _, _ =
            JoinStrategy.chooseJoinAlgorithmWith
                statsOf
                (OutputSchema.tableOf item.Context)
                leftSchema
                rightSchema
                rightTable
                left
                right
                on

        let algorithmTextValue =
            match algorithm with
            | JoinAlgorithm.HashJoin -> explainHashJoinText statsOf item.Context kind left right leftSchema rightSchema
            | _ -> explainAlgorithmText algorithm

        let text = joinTextOf kind algorithmTextValue name on
        text, [ explainChildOf item left leftSchema; explainChildOf item right rightSchema ]

    /// セミ / アンチ結合のEXPLAIN表示と子項目を作る。
    let private explainSemiAntiNode
        (memo: OutputSchemaMemo)
        (item: ExplainItem)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = OutputSchema.outputOfMemo item.Context item.Schema memo left
        let rightSchema = OutputSchema.outputOfMemo item.Context item.Schema memo right
        let plan = JoinPlan.semiAntiPlan item.Context leftSchema rightSchema left right on

        let kindText =
            match item.Tree with
            | Logical.AntiJoin _ -> "AntiJoin"
            | _ -> "SemiJoin"

        let text =
            sprintf "%s(%s, on=%s)" kindText (explainAlgorithmText plan.Algorithm) (Expr.toDisplayString on)

        text, [ explainChildOf item left leftSchema; explainChildOf item right rightSchema ]

    /// マーク結合の表示用アルゴリズム（マージはハッシュ、INLは入れ子ループとして扱う）。
    let private markExplainAlgorithm
        (ctx: ExecContext)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Logical)
        (right: Logical)
        (whereOn: Expr)
        =
        let algorithm, keys, _ =
            JoinStrategy.chooseJoinAlgorithmWith
                (JoinPlan.statsOfContext ctx)
                (OutputSchema.tableOf ctx)
                leftSchema
                rightSchema
                None
                left
                right
                whereOn

        match algorithm with
        | _ when keys |> Option.exists _.HasExpressionKeys -> JoinAlgorithm.NestedLoop
        | JoinAlgorithm.MergeJoin -> JoinAlgorithm.HashJoin
        | JoinAlgorithm.IndexNestedLoop _ -> JoinAlgorithm.NestedLoop
        | other -> other

    /// キー引きになるマーク結合か（表示用）。
    let private markIsKeyed (algorithm: JoinAlgorithm) (leftSchema: Schema) (rightSchema: Schema) (keyOn: Expr option) =
        match algorithm, keyOn with
        | JoinAlgorithm.NestedLoop, Some k -> (JoinStrategyKeys.joinKeyPairsComparable leftSchema rightSchema k).IsSome
        | _ -> false

    /// マーク結合のアルゴリズム表示を作る。
    let private markAlgorithmTextOf
        (algorithm: JoinAlgorithm)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (keyOn: Expr option)
        =
        if markIsKeyed algorithm leftSchema rightSchema keyOn then
            "HashJoin(in)"
        else
            explainAlgorithmText algorithm

    /// マーク結合の表示テキスト。
    let private markJoinText
        (algorithmText: string)
        (name: string)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        =
        let keyText =
            match keyOn with
            | None -> ""
            | Some k -> sprintf ", in=%s" (Expr.toDisplayString k)

        let nullText =
            match nullKey with
            | None -> ""
            | Some p -> sprintf ", null=%s" (Expr.toDisplayString p)

        sprintf "MarkJoin(%s, as %s, where=%s%s%s)" algorithmText name (Expr.toDisplayString whereOn) keyText nullText

    /// マーク結合のEXPLAIN表示と子項目を作る。
    let private explainMarkNode
        (memo: OutputSchemaMemo)
        (item: ExplainItem)
        (name: string)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = OutputSchema.outputOfMemo item.Context item.Schema memo left
        let rightSchema = OutputSchema.outputOfMemo item.Context item.Schema memo right

        let algorithm =
            markExplainAlgorithm item.Context leftSchema rightSchema left right whereOn

        let algorithmText = markAlgorithmTextOf algorithm leftSchema rightSchema keyOn
        let text = markJoinText algorithmText name whereOn keyOn nullKey
        text, [ explainChildOf item left leftSchema; explainChildOf item right rightSchema ]

    /// 集約呼び出しの表示を作る。
    let private explainAggText (f: AggFunc, star: bool, distinct: bool, arg: Expr) =
        let body = if star then "*" else Expr.toDisplayString arg
        sprintf "%s(%s%s)" f.Name (if distinct then "DISTINCT " else "") body

    /// Aggregateノードの表示を作る。
    let private aggregateTextOf groupBy aggs =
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
    let private sortTextOf (keys: SortKey list) =
        keys |> List.map explainSortText |> String.concat ", " |> sprintf "Sort(%s)"

    /// LIMITノードの表示を作る。
    let private limitText (offset: int) (limit: int) =
        if limit >= 0 then
            sprintf "Limit(offset=%d, count=%d)" offset limit
        else
            sprintf "Limit(offset=%d)" offset

    /// 集合演算のEXPLAIN表記。
    let private explainSetOperationText =
        function
        | SetOperationKind.UnionAll -> "UnionAll"
        | SetOperationKind.Union -> "Union"
        | SetOperationKind.Intersect -> "Intersect"
        | SetOperationKind.Except -> "Except"

    /// SetOpノードの子項目を作る。
    let private setOpChildrenOf (item: ExplainItem) (plans: PlannedQuery list) =
        plans
        |> List.map (fun plan -> explainChildItem (item.Indent + 1) plan.Tree plan.Input plan.Context)

    /// 1ノードをEXPLAINの行と子項目へ変換する。
    let explainDescribe (memo: OutputSchemaMemo) (item: ExplainItem) =
        match item.Tree with
        | Logical.Scan(name, method) -> scanTextOf item name method, []
        | Logical.Values values -> valuesTextOf values, []
        | Logical.Filter(predicate, child) -> filterTextOf predicate, [ explainChildOf item child item.Schema ]
        | Logical.Project(items, child) -> projectTextOf items, [ explainChildOf item child item.Schema ]
        | Logical.Join(kind, name, on, left, right) -> explainJoinNode memo item kind name on left right
        | Logical.SemiJoin(on, left, right)
        | Logical.AntiJoin(on, left, right) -> explainSemiAntiNode memo item on left right
        | Logical.MarkJoin(name, whereOn, keyOn, nullKey, left, right) ->
            explainMarkNode memo item name whereOn keyOn nullKey left right
        | Logical.Aggregate(groupBy, aggs, child) ->
            aggregateTextOf groupBy aggs, [ explainChildOf item child item.Schema ]
        | Logical.Having(predicate, _, _, child) ->
            sprintf "Having(%s)" (Expr.toDisplayString predicate), [ explainChildOf item child item.Schema ]
        | Logical.Distinct child -> "Distinct", [ explainChildOf item child item.Schema ]
        | Logical.Sort(keys, child) -> sortTextOf keys, [ explainChildOf item child item.Schema ]
        | Logical.Limit(offset, limit, child) -> limitText offset limit, [ explainChildOf item child item.Schema ]
        | Logical.Derived plan -> "Derived", [ explainChildItem (item.Indent + 1) plan.Tree plan.Input plan.Context ]
        | Logical.SetOp(kind, plans) -> explainSetOperationText kind, setOpChildrenOf item plans
