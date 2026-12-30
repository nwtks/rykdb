// ===========================================================================
// PlanExecPrepare — 実行前の文脈準備（列マスクと結合プランの収集）。
// 依存: ExecContext / Logical / OutputSchema / PlanExecJoinFrames / ScanNeeds / Schema
// ===========================================================================

namespace RykDb.Core

module internal PlanExecPrepare =
    /// 結合ノードを後順で集める作業項目。
    /// <remarks>
    /// 下へ渡すスキーマは常に「入力スキーマ」schemaのまま。
    /// outputOf child schemaは「childの出力スキーマ」であって、
    /// childを実行するときの入力スキーマではない。
    /// ここを間違えると、`SELECT SUM(age) FROM t` で
    /// 集約ノードが「集約後のヘッダ（`SUM(t.age)`）」を入力として受け取るため、
    /// 引数の `t.age` を評価できず `SUM` がNullになり、
    /// `GROUP BY` も別の列でグループ化してしまう。
    /// childSchemaは「そのノードが結果を読む側」だけが使う。
    /// </remarks>
    type private JoinPlanJob =
        | VisitNode of Logical * Schema
        | PutJoinPlan of Logical * Schema

    /// 子を1つだけ辿るノード（ラッパ・セミ/アンチ・マーク）の子を返す。
    let private singleChildOf (baseCtx: ExecContext) (memo: OutputSchemaMemo) (inSchema: Schema) =
        function
        | Logical.Filter(_, child)
        | Logical.Sort(_, child)
        | Logical.Limit(_, _, child)
        | Logical.Distinct child
        | Logical.Having(_, _, _, child)
        | Logical.Project(_, child)
        | Logical.Aggregate(_, _, child) -> Some(child, inSchema)
        | Logical.SemiJoin(_, left, _)
        | Logical.AntiJoin(_, left, _)
        | Logical.MarkJoin(_, _, _, _, left, _) -> Some(left, OutputSchema.outputOfMemo baseCtx inSchema memo left)
        | _ -> None

    /// 結合ノード1つ分の辞書エントリを作る。
    let private joinPlanEntryOf
        (baseCtx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (node: Logical)
        (kind: JoinKind)
        (name: string)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let frame, _ =
            PlanExecJoinFrames.buildJoinFrame baseCtx root memo inSchema node kind name on left right

        box node, box frame

    /// 結合ノード1つ分の実行プランを求めて辞書へ積む。
    /// `root` は実行するクエリの入力スキーマ（FROM順）。
    let private processJoinPlanJob
        (baseCtx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (acc: (obj * obj) list)
        (frames: JoinPlanJob list)
        =
        function
        | VisitNode(Logical.Join(_, _, _, left, right) as node, inSchema) ->
            let leftSchema = OutputSchema.outputOfMemo baseCtx inSchema memo left
            let rightSchema = OutputSchema.outputOfMemo baseCtx inSchema memo right

            acc,
            VisitNode(left, leftSchema)
            :: VisitNode(right, rightSchema)
            :: PutJoinPlan(node, inSchema)
            :: frames
        | VisitNode(node, inSchema) ->
            match singleChildOf baseCtx memo inSchema node with
            | Some(child, childSchema) -> acc, VisitNode(child, childSchema) :: frames
            | None -> acc, frames
        | PutJoinPlan(Logical.Join(kind, name, on, left, right) as node, inSchema) ->
            joinPlanEntryOf baseCtx root memo inSchema node kind name on left right :: acc, frames
        | PutJoinPlan(_, _) -> acc, frames

    /// 参照等価のキーで結合プラン辞書を作る。
    let private joinPlanDictionaryOf (acc: (obj * obj) list) =
        acc
        |> List.map (fun (k, v) -> System.Collections.Generic.KeyValuePair<obj, obj>(k, v))
        |> fun entries ->
            System.Collections.Immutable.ImmutableDictionary.CreateRange<obj, obj>(HashIdentity.Reference, entries)

    /// 結合ノードのプランを後順で集め、参照等価の辞書を作る。
    [<TailCall>]
    let rec private collectJoinPlan (ctx: ExecContext) (root: Schema) (memo: OutputSchemaMemo) (acc: (obj * obj) list) =
        function
        | [] -> joinPlanDictionaryOf acc
        | job :: rest ->
            let acc, next = processJoinPlanJob ctx root memo acc rest job
            collectJoinPlan ctx root memo acc next

    /// 結合ノードの実行プランを1パスで求める。
    let private collectJoinPlans (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) (tree: Logical) =
        collectJoinPlan ctx inSchema memo [] [ VisitNode(tree, inSchema) ]

    /// 結合プランを再計算するための空の文脈を作る。
    let private baseContextOf (ctx: ExecContext) =
        { ctx with
            JoinPlans = System.Collections.Immutable.ImmutableDictionary.Create()
        }

    /// 実行に必要なプラン情報（列マスクと結合プラン）を文脈へ埋める。
    /// 既に埋まっていれば再計算しない（計画時の1回分を再利用する）。
    let prepareContext (ctx: ExecContext) (inSchema: Schema) (tree: Logical) =
        if not ctx.ScanNeeds.IsEmpty && not ctx.JoinPlans.IsEmpty then
            ctx
        else
            let memo = OutputSchemaMemo()
            let baseCtx = baseContextOf ctx

            { ctx with
                ScanNeeds = ScanNeeds.scanNeedsMasks ctx inSchema memo tree
                JoinPlans = collectJoinPlans baseCtx inSchema memo tree
            }
