// ===========================================================================
// OptimizerExplain — EXPLAIN と公開 API。
// ===========================================================================

namespace RykDb.Core

open OptimizerShared
open OptimizerExec

module internal OptimizerExplain =
    // 実行系は OptimizerExec に分離済み（公開面は維持）。
    let prepareContext = OptimizerExec.prepareContext
    let exec = OptimizerExec.exec
    let execWithCounts = OptimizerExec.execWithCounts

    /// EXPLAIN の作業項目。
    type private ExplainItem =
        {
            Indent: int
            Tree: Logical
            Schema: Schema
            /// このノードを実行するときの文脈
            /// （派生テーブルの内側は別の文脈を持つ）。
            Context: ExecContext
        }

    /// EXPLAIN の作業項目を作る。
    let private explainChildItem (indent: int) (tree: Logical) (schema: Schema) (context: ExecContext) =
        {
            Indent = indent
            Tree = tree
            Schema = schema
            Context = context
        }

    /// 子ノードの作業項目を作る。
    let private explainChildOf (item: ExplainItem) (tree: Logical) (schema: Schema) =
        explainChildItem (item.Indent + 1) tree schema item.Context

    /// 値を SQL リテラル表記へ変換する。
    let private explainValueText = SqlLiteral.toSqlLiteral

    /// 値配列をカンマ区切り文字列へ変換する。
    let private explainValuesText = Array.map explainValueText >> String.concat ", "

    /// SELECT 項目の表示文字列を作る。
    let private explainItemText (item: SelectItem) =
        let expression = Expr.toDisplayString item.Expression

        match item.Alias with
        | Some alias -> sprintf "%s AS %s" expression alias
        | None -> expression

    /// 範囲走査のキー表示を作る。
    let private explainRangeText (lower: SqlValue array) (upper: SqlValue array option) =
        let upper = upper |> Option.map explainValuesText |> Option.defaultValue "*"
        sprintf "%s..%s" (explainValuesText lower) upper

    /// 走査方法の表示を作る。
    let private explainScanText (name: string) =
        function
        | ScanMethod.SeqScan -> sprintf "%s, SeqScan" name
        | ScanMethod.PkLookup values -> sprintf "%s, PkLookup(%s)" name (explainValuesText values)
        | ScanMethod.IndexLookup(index, values) ->
            sprintf "%s, IndexLookup(%s, %s)" name index (explainValuesText values)
        | ScanMethod.RangeScan(_, lower, upper) -> sprintf "%s, RangeScan(%s)" name (explainRangeText lower upper)
        | ScanMethod.IndexRangeScan(index, lower, upper) ->
            sprintf "%s, IndexRangeScan(%s, %s)" name index (explainRangeText lower upper)

    /// 結合アルゴリズムの表示を作る。
    let private explainAlgorithmText =
        function
        | JoinAlgorithm.NestedLoop -> "NestedLoop"
        | JoinAlgorithm.HashJoin -> "HashJoin"
        | JoinAlgorithm.MergeJoin -> "MergeJoin"
        | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey -> "IndexNestedLoop(pk)"
        | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index index) -> sprintf "IndexNestedLoop(%s)" index

    /// JOIN 種別の表示を作る。
    let private explainJoinKindText =
        function
        | JoinKind.Inner -> "INNER"
        | JoinKind.Left -> "LEFT"
        | JoinKind.Cross -> "CROSS"

    /// 集約呼び出しの表示を作る。
    let private explainAggText (f: AggFunc, star: bool, distinct: bool, arg: Expr) =
        let body = if star then "*" else Expr.toDisplayString arg
        sprintf "%s(%s%s)" f.Name (if distinct then "DISTINCT " else "") body

    /// 並び替えキーの表示を作る。
    let private explainSortText (k: SortKey) =
        let direction =
            match k.Direction with
            | SortDirection.Ascending -> "ASC"
            | SortDirection.Descending -> "DESC"

        sprintf "%s %s" (Expr.toDisplayString k.Expression) direction

    /// スキーマの管理メモリ概算を返す。
    let private explainRowBytesOfSchema (schema: Schema) =
        Analyzer.rowBytesOfTypes (schema.Columns |> Seq.map _.DataType)

    /// 索引走査で主キー fetch が必要なときの表示（` + Fetch`）を返す。
    let private explainFetchSuffix (item: ExplainItem) (name: string) (method: ScanMethod) =
        match method with
        | ScanMethod.IndexLookup(indexName, _)
        | ScanMethod.IndexRangeScan(indexName, _, _) ->
            match item.Context.ScanNeeds.TryGetValue(box item.Tree) with
            | true, mask ->
                match ExecContext.indexAccessMasks item.Context name indexName mask with
                | Ok(_, fetchMask) when fetchMask |> Array.exists id -> " + Fetch"
                | _ -> ""
            | _ -> ""
        | _ -> ""

    /// ハッシュ結合の表示（build 側とスピル見積りを添える）。
    let private explainHashJoinText
        (statsOf: string -> TableStats option)
        (ctx: ExecContext)
        (kind: JoinKind)
        (left: Logical)
        (right: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        =
        let buildSide = hashBuildSide statsOf JoinAlgorithm.HashJoin kind left right

        match buildSide with
        | HashBuildLeft -> "HashJoin(left)"
        | HashBuildRight ->
            let leftRows = Analyzer.estimateRowsWith statsOf left
            let rightRows = Analyzer.estimateRowsWith statsOf right
            let buildRows = min leftRows rightRows

            let buildRowBytes =
                if leftRows < rightRows then
                    explainRowBytesOfSchema leftSchema
                else
                    explainRowBytesOfSchema rightSchema

            let spilled =
                Analyzer.spilledBuildRows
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

    /// JOIN ノードの表示と子項目を作る。
    let private explainJoinNode
        (memo: OutputSchemaMemo)
        (item: ExplainItem)
        (kind: JoinKind)
        (name: string)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = outputOfMemo item.Context item.Schema memo left

        let rightSchema, rightTable =
            match stripWrappers right with
            | Logical.Derived plan -> plan.Output, None
            | Logical.Join _ -> outputOfMemo item.Context item.Schema memo right, None
            | _ ->
                let table = defaultSchema item.Context name
                Schema.ofTable name None table, Some table

        let statsOf = statsOfContext item.Context

        let algorithm, _, _ =
            Analyzer.chooseJoinAlgorithmWith
                statsOf
                (tableOf item.Context)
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

        let text =
            sprintf
                "Join(%s, %s, right=%s, on=%s)"
                (explainJoinKindText kind)
                algorithmTextValue
                name
                (Expr.toDisplayString on)

        text, [ explainChildOf item left leftSchema; explainChildOf item right rightSchema ]

    /// セミ / アンチ結合の EXPLAIN 表示と子項目を作る。
    let private explainSemiAntiNode
        (memo: OutputSchemaMemo)
        (item: ExplainItem)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = outputOfMemo item.Context item.Schema memo left
        let rightSchema = outputOfMemo item.Context item.Schema memo right
        let plan = semiAntiPlan item.Context leftSchema rightSchema left right on

        let kindText =
            match item.Tree with
            | Logical.AntiJoin _ -> "AntiJoin"
            | _ -> "SemiJoin"

        let text =
            sprintf "%s(%s, on=%s)" kindText (explainAlgorithmText plan.Algorithm) (Expr.toDisplayString on)

        text, [ explainChildOf item left leftSchema; explainChildOf item right rightSchema ]

    /// マーク結合の表示用アルゴリズム（マージはハッシュ、INL は入れ子ループとして扱う）。
    let private markExplainAlgorithm
        (ctx: ExecContext)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Logical)
        (right: Logical)
        (whereOn: Expr)
        =
        let algorithm, _, _ =
            Analyzer.chooseJoinAlgorithmWith
                (statsOfContext ctx)
                (tableOf ctx)
                leftSchema
                rightSchema
                None
                left
                right
                whereOn

        match algorithm with
        | JoinAlgorithm.MergeJoin -> JoinAlgorithm.HashJoin
        | JoinAlgorithm.IndexNestedLoop _ -> JoinAlgorithm.NestedLoop
        | other -> other

    /// キー引きになるマーク結合か（表示用）。
    let private markIsKeyed (algorithm: JoinAlgorithm) (leftSchema: Schema) (rightSchema: Schema) (keyOn: Expr option) =
        match algorithm, keyOn with
        | JoinAlgorithm.NestedLoop, Some k -> (Analyzer.joinKeyPairsComparable leftSchema rightSchema k).IsSome
        | _ -> false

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

    /// マーク結合の EXPLAIN 表示と子項目を作る。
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
        let leftSchema = outputOfMemo item.Context item.Schema memo left
        let rightSchema = outputOfMemo item.Context item.Schema memo right

        let algorithm =
            markExplainAlgorithm item.Context leftSchema rightSchema left right whereOn

        let algorithmText =
            if markIsKeyed algorithm leftSchema rightSchema keyOn then
                "HashJoin(in)"
            else
                explainAlgorithmText algorithm

        let text = markJoinText algorithmText name whereOn keyOn nullKey

        text, [ explainChildOf item left leftSchema; explainChildOf item right rightSchema ]

    /// 集合演算の EXPLAIN 表記。
    let private explainSetOperationText =
        function
        | SetOperationKind.UnionAll -> "UnionAll"
        | SetOperationKind.Union -> "Union"
        | SetOperationKind.Intersect -> "Intersect"
        | SetOperationKind.Except -> "Except"

    /// `Plan` が EXISTS を ValueSet へ置き換えた印（`Membership.Id` の接頭辞）を含む式か。
    let private hasExistsInSetRewrite (e: Expr) =
        Expr.fold
            (fun found x ->
                found
                || match x with
                   | Expr.InSet(_, set, false) -> set.Id.StartsWith("exists:", System.StringComparison.Ordinal)
                   | _ -> false)
            false
            e

    /// 1ノードを EXPLAIN の行と子項目へ変換する。
    let private explainDescribe (memo: OutputSchemaMemo) (item: ExplainItem) =
        match item.Tree with
        | Logical.Scan(name, method) ->
            sprintf "Scan(%s)%s" (explainScanText name method) (explainFetchSuffix item name method), []
        | Logical.Values values ->
            if Array.isEmpty values then
                "Values", []
            else
                sprintf "Values(%s)" (explainValuesText values), []
        | Logical.Filter(predicate, child) ->
            let rewrite =
                if hasExistsInSetRewrite predicate then
                    " [EXISTS->IN-SET]"
                else
                    ""

            sprintf "Filter(%s)%s" (Expr.toDisplayString predicate) rewrite, [ explainChildOf item child item.Schema ]
        | Logical.Project(items, child) ->
            let text = items |> List.map explainItemText |> String.concat ", "
            sprintf "Project(%s)" text, [ explainChildOf item child item.Schema ]
        | Logical.Join(kind, name, on, left, right) -> explainJoinNode memo item kind name on left right
        | Logical.SemiJoin(on, left, right)
        | Logical.AntiJoin(on, left, right) -> explainSemiAntiNode memo item on left right
        | Logical.MarkJoin(name, whereOn, keyOn, nullKey, left, right) ->
            explainMarkNode memo item name whereOn keyOn nullKey left right
        | Logical.Aggregate(groupBy, aggs, child) ->
            let text =
                sprintf
                    "Aggregate(group by [%s], aggregates [%s])"
                    (groupBy |> List.map Expr.toDisplayString |> String.concat ", ")
                    (aggs |> List.map explainAggText |> String.concat ", ")

            text, [ explainChildOf item child item.Schema ]
        | Logical.Having(predicate, _, _, child) ->
            sprintf "Having(%s)" (Expr.toDisplayString predicate), [ explainChildOf item child item.Schema ]
        | Logical.Distinct child -> "Distinct", [ explainChildOf item child item.Schema ]
        | Logical.Sort(keys, child) ->
            let text = keys |> List.map explainSortText |> String.concat ", "
            sprintf "Sort(%s)" text, [ explainChildOf item child item.Schema ]
        | Logical.Limit(offset, limit, child) ->
            let text =
                if limit >= 0 then
                    sprintf "Limit(offset=%d, count=%d)" offset limit
                else
                    sprintf "Limit(offset=%d)" offset

            text, [ explainChildOf item child item.Schema ]
        | Logical.Derived plan -> "Derived", [ explainChildItem (item.Indent + 1) plan.Tree plan.Input plan.Context ]
        | Logical.SetOp(kind, plans) ->
            explainSetOperationText kind,
            plans
            |> List.map (fun plan -> explainChildItem (item.Indent + 1) plan.Tree plan.Input plan.Context)

    /// EXPLAIN の行を末尾再帰で組み立てる。
    [<TailCall>]
    let rec private explainEmit (actual: Logical -> int64 option) (memo: OutputSchemaMemo) (acc: string list) =
        function
        | [] -> List.rev acc
        | item :: rest ->
            let text, children = explainDescribe memo item

            let rowSuffix =
                if List.isEmpty item.Context.Catalog.Stats then
                    ""
                else
                    let statsOf = statsOfContext item.Context
                    let rows = Analyzer.estimateRowsWith statsOf item.Tree

                    let rowsText =
                        if System.Double.IsFinite rows then
                            sprintf " rows=%.0f" rows
                        elif System.Double.IsPositiveInfinity rows then
                            " rows=inf"
                        else
                            ""

                    let selectivityText =
                        match item.Tree with
                        | Logical.Join(_, _, on, _, _) ->
                            match Analyzer.joinSelectivity statsOf on with
                            | Some selectivity -> sprintf " sel=%.4g" selectivity
                            | None -> ""
                        | _ -> ""

                    rowsText + selectivityText

            let actualSuffix =
                actual item.Tree
                |> Option.map (fun rows -> sprintf " actual=%d" rows)
                |> Option.defaultValue ""

            let originSuffix =
                match item.Context.Origins.TryGetValue(box item.Tree) with
                | true, label -> sprintf " [%s]" label
                | false, _ -> ""

            let line =
                String.replicate item.Indent "  "
                + text
                + originSuffix
                + rowSuffix
                + actualSuffix

            explainEmit actual memo (line :: acc) (children @ rest)

    /// 論理木を EXPLAIN 用の行にする（実行しない）。
    /// `exec` と同じ規則で走査方法・結合アルゴリズムを選び、木を深さ優先で並べる。
    /// `actual` が Some を返したノードには実測行数（`EXPLAIN ANALYZE`）を添える。
    let explainWithCounts (actual: Logical -> int64 option) (ctx: ExecContext) (tree: Logical) (schema: Schema) =
        let memo = OutputSchemaMemo()

        let ctx =
            { ctx with
                ScanNeeds = scanNeedsMasks ctx schema memo tree
            }

        explainEmit actual memo [] [ explainChildItem 0 tree schema ctx ]

    /// 論理木を EXPLAIN 用の行にする（実行しない。実測行数は添えない）。
    let explain (ctx: ExecContext) (tree: Logical) (schema: Schema) =
        explainWithCounts (fun _ -> None) ctx tree schema

    /// 論理木の出力スキーマを求める。
    /// decorrelation（`Plan.Decorrelate`）が結合の左右のスキーマを決めるのに使う。
    let outputOfTree (ctx: ExecContext) (inSchema: Schema) (tree: Logical) = outputOf ctx inSchema tree
