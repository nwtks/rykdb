// ===========================================================================
// PlanExplainNodeJoin — EXPLAINのJOIN・セミ/アンチ結合・マーク結合のノード表記。
// 依存: CostModel / CostRows / Expr / JoinPlan / JoinStrategy / JoinStrategyKeys / Logical / OutputSchema / PlanExplainNodeTypes / Schema
// ===========================================================================

namespace RykDb.Core

module internal PlanExplainNodeJoin =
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
    let explainJoinNode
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

        let algorithm, _, _ =
            JoinStrategy.chooseJoinAlgorithmWith
                (JoinPlan.statsOfContext item.Context)
                (OutputSchema.tableOf item.Context)
                leftSchema
                rightSchema
                rightTable
                left
                right
                on

        let algorithmTextValue =
            match algorithm with
            | JoinAlgorithm.HashJoin ->
                explainHashJoinText
                    (JoinPlan.statsOfContext item.Context)
                    item.Context
                    kind
                    left
                    right
                    leftSchema
                    rightSchema
            | _ -> explainAlgorithmText algorithm

        let text = joinTextOf kind algorithmTextValue name on

        text,
        [
            ExplainItem.explainChildOf left leftSchema item
            ExplainItem.explainChildOf right rightSchema item
        ]

    /// セミ / アンチ結合のEXPLAIN表示と子項目を作る。
    let explainSemiAntiNode (memo: OutputSchemaMemo) (item: ExplainItem) (on: Expr) (left: Logical) (right: Logical) =
        let leftSchema = OutputSchema.outputOfMemo item.Context item.Schema memo left
        let rightSchema = OutputSchema.outputOfMemo item.Context item.Schema memo right
        let plan = JoinPlan.semiAntiPlan item.Context leftSchema rightSchema left right on

        let kindText =
            match item.Tree with
            | Logical.AntiJoin _ -> "AntiJoin"
            | _ -> "SemiJoin"

        let text =
            sprintf "%s(%s, on=%s)" kindText (explainAlgorithmText plan.Algorithm) (Expr.toDisplayString on)

        text,
        [
            ExplainItem.explainChildOf left leftSchema item
            ExplainItem.explainChildOf right rightSchema item
        ]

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
    let explainMarkNode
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

        text,
        [
            ExplainItem.explainChildOf left leftSchema item
            ExplainItem.explainChildOf right rightSchema item
        ]
