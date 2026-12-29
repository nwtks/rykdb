// ===========================================================================
// PlanExplain — 論理計画のEXPLAIN出力（推定コスト・実測値の付加と行の組み立て）。
// 依存: CostRows / CostSelectivity / JoinPlan / Logical / PlanExplainNode / ScanNeeds
// ===========================================================================

namespace RykDb.Core

module internal PlanExplain =
    /// 推定コストの作業項目（明示スタック。「子を先に畳む後行評価」を末尾再帰で回す）。
    type private CostWork =
        /// ノードを展開する（キャッシュ済みなら値を積む）。
        | VisitCost of PlanExplainNode.ExplainItem
        /// 子のコストと自身の行数を合計し、キャッシュへ入れる（子の個数）。
        | FinishCost of PlanExplainNode.ExplainItem * int

    /// 推定コストを明示スタックで畳み込む。
    /// 子の合計を呼び出しではなく作業項目で受けるので自己再帰だけになり、
    /// すべての再帰呼び出しが末尾位置になる。
    /// 作業項目を末尾再帰で畳み、ノードごとの推定コストを求める。
    [<TailCall>]
    let rec private estimatedCostLoop (cache: System.Collections.Generic.Dictionary<obj, float>) (values: float list) =
        function
        | [] ->
            // 子の合計まで畳み終えた先頭が求めるコスト（空になることはない）。
            match values with
            | v :: _ -> v
            | [] -> 0.0
        | VisitCost item :: rest ->
            match cache.TryGetValue(box item.Tree) with
            | true, value -> estimatedCostLoop cache (value :: values) rest
            | false, _ ->
                let _, children = PlanExplainNode.explainDescribe (OutputSchemaMemo()) item

                let work =
                    (children |> List.map VisitCost) @ FinishCost(item, children.Length) :: rest

                estimatedCostLoop cache values work
        | FinishCost(item, count) :: rest ->
            let taken, remaining = List.splitAt count values
            let statsOf = JoinPlan.statsOfContext item.Context
            let rows = CostRows.estimateRowsWith statsOf item.Tree

            let childRows =
                match item.Tree with
                | Logical.Limit(offset, n, _) when n >= 0 -> min (List.sum taken) (float (offset + n))
                | _ -> List.sum taken

            let total = rows + childRows
            cache.[box item.Tree] <- total
            estimatedCostLoop cache (total :: remaining) rest

    /// サブツリーの推定コスト（子の出力行と自身の出力行の和）を求める。
    /// 結合順のDPと同じ「行訪問数」の考え方だが、表示用の単純な近似で、
    /// 結合のbuild/probeやスピルは加味しない。
    let private estimatedCostOf
        (cache: System.Collections.Generic.Dictionary<obj, float>)
        (item: PlanExplainNode.ExplainItem)
        =
        estimatedCostLoop cache [] [ VisitCost item ]

    /// 推定I/Oの作業項目（子を先に畳む後行評価）。
    type private IoWork =
        | VisitIo of PlanExplainNode.ExplainItem
        | FinishIo of PlanExplainNode.ExplainItem * PlanExplainNode.ExplainItem list

    /// 推定行数からブロック読み数を求める。
    let private blocksOf (rows: float) =
        if rows <= 0.0 || not (System.Double.IsFinite rows) then
            0.0
        else
            ceil (rows / CostModel.BlockEntries)

    /// スキーマの行幅（管理メモリ概算）。
    let private ioRowBytesOf (schema: Schema) =
        CostModel.rowBytesOfTypes (schema.Columns |> Seq.map _.DataType)

    /// ノード固有のI/O（子のI/Oは既に合計済み）。
    let private ioOfNode
        (statsOf: string -> TableStats option)
        (item: PlanExplainNode.ExplainItem)
        (children: PlanExplainNode.ExplainItem list)
        (childIo: float list)
        =
        match item.Tree with
        | Logical.Scan _ -> blocksOf (CostRows.estimateRowsWith statsOf item.Tree)
        | Logical.Join(_, name, on, left, right) when children.Length = 2 ->
            let leftRows = CostRows.estimateRowsWith statsOf left
            let rightRows = CostRows.estimateRowsWith statsOf right
            let leftSchema = children.[0].Schema
            let rightSchema = children.[1].Schema

            let rightTable =
                match OutputSchema.stripWrappers right with
                | Logical.Derived _
                | Logical.Join _ -> None
                | _ -> OutputSchema.tableOf item.Context name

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

            let rightIo = childIo.[1]

            match algorithm with
            | JoinAlgorithm.NestedLoop -> max 0.0 (leftRows - 1.0) * rightIo
            | JoinAlgorithm.IndexNestedLoop _ -> leftRows
            | JoinAlgorithm.HashJoin ->
                let buildRows = min leftRows rightRows

                let buildBytes =
                    if leftRows < rightRows then
                        ioRowBytesOf leftSchema
                    else
                        ioRowBytesOf rightSchema

                let work =
                    if item.Context.Budget.Work >= 0L then
                        float item.Context.Budget.Work
                    else
                        -1.0

                blocksOf (CostModel.spilledBuildRows buildRows buildBytes work * 2.0)
            | JoinAlgorithm.MergeJoin -> 0.0
        | _ -> 0.0

    /// 推定I/Oを明示スタックで畳み込む（末尾再帰）。
    [<TailCall>]
    let rec private estimatedIoLoop (cache: System.Collections.Generic.Dictionary<obj, float>) (values: float list) =
        function
        | [] ->
            match values with
            | v :: _ -> v
            | [] -> 0.0
        | VisitIo item :: rest ->
            match cache.TryGetValue(box item.Tree) with
            | true, value -> estimatedIoLoop cache (value :: values) rest
            | false, _ ->
                let _, children = PlanExplainNode.explainDescribe (OutputSchemaMemo()) item
                let work = (children |> List.map VisitIo) @ FinishIo(item, children) :: rest
                estimatedIoLoop cache values work
        | FinishIo(item, children) :: rest ->
            let taken, remaining = List.splitAt children.Length values
            let statsOf = JoinPlan.statsOfContext item.Context
            let total = List.sum taken + ioOfNode statsOf item children taken
            cache.[box item.Tree] <- total
            estimatedIoLoop cache (total :: remaining) rest

    /// サブツリーの推定ブロック読み数。
    let private estimatedIoOf
        (cache: System.Collections.Generic.Dictionary<obj, float>)
        (item: PlanExplainNode.ExplainItem)
        =
        estimatedIoLoop cache [] [ VisitIo item ]

    /// 推定行数の表示を作る。
    let private rowsTextOf (rows: float) =
        if System.Double.IsFinite rows then
            sprintf " rows=%.0f" rows
        elif System.Double.IsPositiveInfinity rows then
            " rows=inf"
        else
            ""

    /// 結合の選択性の表示を作る。
    /// 右がDerivedならONの内側別名を内側の文脈で解決する（推定と同じ規則）。
    let private selectivityTextOf (statsOf: string -> TableStats option) =
        function
        | Logical.Join(_, _, on, _, right) ->
            let statsOfOn = CostRowsContext.statsOfWithDerived statsOf right

            match CostJoin.joinSelectivity statsOfOn on with
            | Some selectivity -> sprintf " sel=%.4g" selectivity
            | None -> ""
        | _ -> ""

    /// 統計があるノードの推定行数・選択性の表示を組み立てる。
    let private explainRowSuffix (item: PlanExplainNode.ExplainItem) =
        if List.isEmpty item.Context.Catalog.Stats then
            ""
        else
            let statsOf = JoinPlan.statsOfContext item.Context
            let rows = CostRows.estimateRowsWith statsOf item.Tree
            rowsTextOf rows + selectivityTextOf statsOf item.Tree

    /// `Stopwatch` のタイマー値をミリ秒の表示へ変換する。
    let private elapsedTextOf (ticks: int64) =
        let milliseconds =
            float ticks * 1000.0 / float System.Diagnostics.Stopwatch.Frequency

        sprintf " elapsed=%.3fms" milliseconds

    /// 1行のEXPLAIN出力を組み立てる。
    let private explainLineOf
        (actual: Logical -> int64 option)
        (elapsed: Logical -> int64 option)
        (costCache: System.Collections.Generic.Dictionary<obj, float>)
        (ioCache: System.Collections.Generic.Dictionary<obj, float>)
        (item: PlanExplainNode.ExplainItem)
        (text: string)
        =
        let actualSuffix =
            actual item.Tree
            |> Option.map (fun rows -> sprintf " actual=%d" rows)
            |> Option.defaultValue ""

        let elapsedSuffix =
            match actual item.Tree with
            | Some _ -> elapsed item.Tree |> Option.map elapsedTextOf |> Option.defaultValue ""
            | None -> ""

        let costSuffix =
            if List.isEmpty item.Context.Catalog.Stats then
                ""
            else
                sprintf " cost=%.0f" (estimatedCostOf costCache item)

        let ioSuffix =
            if List.isEmpty item.Context.Catalog.Stats then
                ""
            else
                sprintf " io=%.0f" (estimatedIoOf ioCache item)

        let originSuffix =
            match item.Context.Origins.TryGetValue(box item.Tree) with
            | true, label -> sprintf " [%s]" label
            | false, _ -> ""

        String.replicate item.Indent "  "
        + text
        + originSuffix
        + explainRowSuffix item
        + costSuffix
        + ioSuffix
        + actualSuffix
        + elapsedSuffix

    /// EXPLAINの行を末尾再帰で組み立てる。
    [<TailCall>]
    let rec private explainEmit
        (actual: Logical -> int64 option)
        (elapsed: Logical -> int64 option)
        (costCache: System.Collections.Generic.Dictionary<obj, float>)
        (ioCache: System.Collections.Generic.Dictionary<obj, float>)
        (memo: OutputSchemaMemo)
        (acc: string list)
        =
        function
        | [] -> List.rev acc
        | item :: rest ->
            let text, children = PlanExplainNode.explainDescribe memo item
            let line = explainLineOf actual elapsed costCache ioCache item text
            explainEmit actual elapsed costCache ioCache memo (line :: acc) (children @ rest)

    /// ScanNeedsを求めた文脈を作る。
    let private scanNeedsCtx (ctx: ExecContext) (schema: Schema) (memo: OutputSchemaMemo) (tree: Logical) =
        { ctx with
            ScanNeeds = ScanNeeds.scanNeedsMasks ctx schema memo tree
        }

    /// 論理木をEXPLAIN用の行にする（実行しない）。
    /// `exec` と同じ規則で走査方法・結合アルゴリズムを選び、木を深さ優先で並べる。
    /// `actual` / `elapsed` がSomeを返したノードには実測行数・実測時間（`EXPLAIN ANALYZE`）を添える。
    let explainWithCounts
        (actual: Logical -> int64 option)
        (elapsed: Logical -> int64 option)
        (tree: Logical)
        (schema: Schema)
        (ctx: ExecContext)
        =
        let memo = OutputSchemaMemo()
        let ctx = scanNeedsCtx ctx schema memo tree

        let costCache =
            System.Collections.Generic.Dictionary<obj, float> HashIdentity.Reference

        let ioCache =
            System.Collections.Generic.Dictionary<obj, float> HashIdentity.Reference

        explainEmit actual elapsed costCache ioCache memo [] [ PlanExplainNode.explainChildItem 0 tree schema ctx ]

    /// 論理木をEXPLAIN用の行にする（実行しない。実測行数は添えない）。
    let explain = explainWithCounts (fun _ -> None) (fun _ -> None)
