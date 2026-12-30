// ===========================================================================
// PlanExec — 論理代数をpull演算子へ変換して実行する。
// 依存: ExecContext / Logical / Op / OpsAggregate / OpsDistinct / OpsFilter / OpsProject / OpsSetOp / OpsSort / OutputSchema / PlanExecJoinBasic / PlanExecJoinCorrelated / PlanExecJoinFrames / PlanExecJoinIndexed / PlanExecJoinSemiMark / PlanExecMetrics / PlanExecOrder / PlanExecPrepare / PlanExecScan / Schema
// ===========================================================================

namespace RykDb.Core

module internal PlanExec =
    /// 評価待ちの処理。
    /// Resultを消費してから次へ進む処理をクロージャではなく値として積む。
    type private ExecFrame =
        | FilterFrame of Expr * Schema
        /// 集約。`Logical` はEXPLAIN ANALYZEの実測行数（グループ数）のキー。
        | AggregateFrame of Logical * Expr list * (AggFunc * bool * bool * Expr) list * Schema * bool
        | HavingFrame of Expr * (AggFunc * bool * bool * Expr) list * Expr list
        | DistinctFrame of bool
        | SortFrame of SortKey list * Schema * Expr list * (AggFunc * bool * bool * Expr) list * int option
        | LimitFrame of int * int
        /// 射影。第2・3要素は `*` の展開用（論理 = FROM順）と評価用（実際の行レイアウト）のスキーマ。
        | ProjectFrame of SelectItem list * Schema * Schema * Expr list
        /// 派生テーブルの内側を評価し終えた。外側の実行文脈へ戻す。
        | DerivedFrame of ExecContext * Schema
        /// 左部分木を評価し終えたJoin。次に右部分木を評価する。
        | JoinRightFrame of JoinFrame
        /// 左部分木を評価し終えたIndex Nested Loop。右部分木は評価しない。
        | JoinIndexLeftFrame of JoinFrame
        /// 右部分木も評価し終えたJoin。左Opを保持している。
        | JoinApplyFrame of JoinFrame * Op
        /// セミ/アンチ結合の左部分木を評価し終えた（右を評価する）。
        | SemiJoinRightFrame of SemiAntiFrame
        /// セミ/アンチ結合の右部分木も評価し終えた。左Opを保持している。
        | SemiJoinApplyFrame of SemiAntiFrame * Op
        /// マーク結合の左部分木を評価し終えた（右を評価する）。
        | MarkJoinRightFrame of MarkJoinFrame
        /// マーク結合の右部分木も評価し終えた。左Opを保持している。
        | MarkJoinApplyFrame of MarkJoinFrame * Op
        /// 集合演算の枝を評価中（演算の種類・外側の文脈・外側の入力スキーマ・完了した枝のOp（逆順）・残りの枝）。
        | SetOpFrame of SetOperationKind * ExecContext * Schema * Op list * PlannedQuery list

    /// オフセットと件数をInt32の範囲へクランプして足す。
    let private addClamp (a: int) (b: int) =
        if a > System.Int32.MaxValue - b then
            System.Int32.MaxValue
        else
            a + b

    /// 子へ渡す件数ヒントを求める。
    let private childLimitHint (offset: int) (count: int) (hint: int option) =
        if count = 0 then
            Some 0
        else
            match count with
            | c when c >= 0 ->
                let inner = addClamp offset c

                Some(
                    match hint with
                    | Some h -> min h inner
                    | None -> inner
                )
            | _ -> hint |> Option.map (fun h -> addClamp offset h)

    /// 外側のLIMITをtop-Nの件数として取り出す。
    /// SortとLIMITの間に射影だけがあるとき（行数を変えない）に限る。
    [<TailCall>]
    let rec private sortLimitOf =
        function
        | LimitFrame(offset, count) :: _ when count >= 0 -> Some(addClamp offset count)
        | ProjectFrame _ :: rest -> sortLimitOf rest
        | _ -> None

    /// 結合アルゴリズムから、左部分木評価後に積むフレームを選ぶ。
    let private joinEvalFrameOf (frame: JoinFrame) =
        match frame.Algorithm with
        | JoinAlgorithm.IndexNestedLoop _ -> JoinIndexLeftFrame frame
        | _ -> JoinRightFrame frame

    /// セミ/アンチのうちアンチかどうかを判定する。
    let private isAntiJoin =
        function
        | Logical.AntiJoin _ -> true
        | _ -> false

    /// 内側の計画へ外側の走査・計測設定を引き継ぐ。
    let private innerContextOf (ctx: ExecContext) (plan: PlannedQuery) =
        { plan.Context with
            ScanNeeds = ctx.ScanNeeds
            RowCounts = ctx.RowCounts
            RowTimes = ctx.RowTimes
        }

    /// ソートキーの相関サブクエリへ行の写しを挟む。
    let private adaptSortKeysOf (root: Schema) (childSchema: Schema) (keys: SortKey list) =
        keys
        |> List.map (fun k ->
            { k with
                Expression = PlanExecJoinCorrelated.adaptCorrelated root childSchema k.Expression
            })

    /// 射影項目の相関サブクエリへ行の写しを挟む。
    let private adaptProjectItemsOf (root: Schema) (childSchema: Schema) (items: SelectItem list) =
        items
        |> List.map (fun i ->
            { i with
                Expression = PlanExecJoinCorrelated.adaptCorrelated root childSchema i.Expression
            })

    /// OFFSET / LIMIT をOpへ適用する。
    let private applyLimit (offset: int) (limit: int) (op: Op) =
        let skipped = if offset > 0 then Op.skip offset op else op
        if limit >= 0 then Op.take limit skipped else skipped

    /// 完了した集合演算の枝を実行順へ戻す。
    let private completedBranchesOf (op: Op) (doneOps: Op list) = List.rev (op :: doneOps)

    /// 評価機の状態。
    /// 木を1つ降りるか、Opが上がってきたか。
    type private ExecStep =
        /// 第3要素はストレージへ降ろせる件数ヒント（Some 0は「0行」）。
        /// 第4要素は索引fetchの前に評価する述語（被覆列だけを参照）。
        | EvalNode of Logical * Schema * int option * Expr option
        | ApplyOp of Op

    /// 評価ステップを実行する（EvalNode / ApplyOp の振り分けだけ）。
    /// `root` は実行するクエリの入力スキーマ（FROM順）で、
    /// 相関サブクエリの外側行を詰め替えるときに使う。
    /// 継続はExecFrame listに積むので、ラッパの深さに依存せずスタックは一定。
    [<TailCall>]
    let rec private run (ctx: ExecContext) (root: Schema) (memo: OutputSchemaMemo) (frames: ExecFrame list) =
        function
        | EvalNode(node, inSchema, hint, preFilter) -> evalNode ctx root memo frames inSchema hint preFilter node
        | ApplyOp op ->
            match frames with
            | [] -> ret op
            | frame :: rest -> applyOp ctx root memo frame rest op

    /// 論理ノードを1つ評価し、次ステップを `run` へ渡す。
    and [<TailCall>] private evalNode
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (frames: ExecFrame list)
        (inSchema: Schema)
        (hint: int option)
        (preFilter: Expr option)
        (node: Logical)
        =
        match node with
        | Logical.Join(kind, name, on, lTree, rTree) ->
            let frame, leftSchema =
                PlanExecJoinFrames.buildJoinFrame ctx root memo inSchema node kind name on lTree rTree

            run ctx root memo (joinEvalFrameOf frame :: frames) (EvalNode(lTree, leftSchema, None, None))
        | Logical.SemiJoin(on, lTree, rTree)
        | Logical.AntiJoin(on, lTree, rTree) ->
            let isAnti = isAntiJoin node

            let frame, leftSchema =
                PlanExecJoinFrames.buildSemiAntiFrame ctx root memo inSchema node isAnti on lTree rTree

            run ctx root memo (SemiJoinRightFrame frame :: frames) (EvalNode(lTree, leftSchema, None, None))
        | Logical.MarkJoin(markerName, whereOn, keyOn, nullKey, lTree, rTree) ->
            let frame, leftSchema =
                PlanExecJoinFrames.buildMarkFrame
                    ctx
                    root
                    memo
                    inSchema
                    node
                    markerName
                    whereOn
                    keyOn
                    nullKey
                    lTree
                    rTree

            run ctx root memo (MarkJoinRightFrame frame :: frames) (EvalNode(lTree, leftSchema, None, None))
        | Logical.Values values -> run ctx root memo frames (ApplyOp(Op.ofRow values))
        | Logical.Derived plan ->
            run
                (innerContextOf ctx plan)
                plan.Input
                memo
                (DerivedFrame(ctx, root) :: frames)
                (EvalNode(plan.Tree, plan.Input, None, None))
        | Logical.SetOp(_, []) -> run ctx root memo frames (ApplyOp Op.Empty)
        | Logical.SetOp(kind, plan :: rest) ->
            run
                (innerContextOf ctx plan)
                plan.Input
                memo
                (SetOpFrame(kind, ctx, root, [], rest) :: frames)
                (EvalNode(plan.Tree, plan.Input, None, None))
        | Logical.Scan(name, method) ->
            match PlanExecScan.execScan node ctx name method preFilter hint with
            | Ok op -> run ctx root memo frames (ApplyOp(PlanExecMetrics.countOutput ctx node op))
            | Error e -> err e
        | Logical.Filter(p, child) ->
            let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child
            let preFilter, remainingExpr = PlanExecScan.filterInputsOf ctx childSchema child p

            match remainingExpr with
            | Some rest ->
                let rest = PlanExecJoinCorrelated.adaptCorrelated root childSchema rest

                run
                    ctx
                    root
                    memo
                    (FilterFrame(rest, childSchema) :: frames)
                    (EvalNode(child, inSchema, None, preFilter))
            | None -> run ctx root memo frames (EvalNode(child, inSchema, None, preFilter))
        | Logical.Aggregate(groupBy, aggs, child) ->
            let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child
            let ordered = PlanExecOrder.groupOrderCovers ctx inSchema memo child groupBy

            run
                ctx
                root
                memo
                (AggregateFrame(node, groupBy, aggs, childSchema, ordered) :: frames)
                (EvalNode(child, inSchema, None, None))
        | Logical.Having(h, aggs, groupBy, child) ->
            run ctx root memo (HavingFrame(h, aggs, groupBy) :: frames) (EvalNode(child, inSchema, None, None))
        | Logical.Distinct child ->
            let ordered = PlanExecOrder.distinctOrderCovers ctx inSchema memo child
            run ctx root memo (DistinctFrame ordered :: frames) (EvalNode(child, inSchema, None, None))
        | Logical.Sort(keys, child) ->
            let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child

            let groupBy, aggs =
                match PlanExecOrder.aggregateOf child with
                | Some(groupBy, aggs) -> groupBy, aggs
                | None -> [], []

            let keys = adaptSortKeysOf root childSchema keys
            let sortLimit = sortLimitOf frames

            run
                ctx
                root
                memo
                (SortFrame(keys, childSchema, groupBy, aggs, sortLimit) :: frames)
                (EvalNode(child, inSchema, None, None))
        | Logical.Limit(offset, limit, child) ->
            let childHint = childLimitHint offset limit hint
            run ctx root memo (LimitFrame(offset, limit) :: frames) (EvalNode(child, inSchema, childHint, None))
        | Logical.Project(items, child) ->
            let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child
            let groupBy = PlanExecOrder.groupByOf child
            let items = adaptProjectItemsOf root childSchema items

            run
                ctx
                root
                memo
                (ProjectFrame(items, inSchema, childSchema, groupBy) :: frames)
                (EvalNode(child, inSchema, hint, None))

    /// 上がってきたOpをフレームへ適用し、次ステップを `run` へ渡す。
    and [<TailCall>] private applyOp
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (frame: ExecFrame)
        (rest: ExecFrame list)
        (op: Op)
        =
        match frame with
        | DerivedFrame(outerCtx, outerRoot) -> run outerCtx outerRoot memo rest (ApplyOp op)
        | FilterFrame(p, childSchema) ->
            match OpsFilter.filter childSchema p op with
            | Ok filtered -> run ctx root memo rest (ApplyOp filtered)
            | Error e -> err e
        | AggregateFrame(node, groupBy, aggs, inSchema, ordered) ->
            let aggregated =
                if ordered then
                    OpsAggregate.aggregateOrdered ctx.Budget inSchema groupBy aggs op
                else
                    OpsAggregate.aggregate ctx.Budget inSchema groupBy aggs op

            match aggregated with
            | Ok aggregated -> run ctx root memo rest (ApplyOp(PlanExecMetrics.countOutput ctx node aggregated))
            | Error e -> err e
        | HavingFrame(h, aggs, groupBy) ->
            match OpsAggregate.havingFilter groupBy aggs h with
            | Ok p -> run ctx root memo rest (ApplyOp(Op.filter p op))
            | Error e -> err e
        | DistinctFrame ordered ->
            if ordered then
                run ctx root memo rest (ApplyOp(OpsDistinct.distinctOrdered op))
            else
                run ctx root memo rest (ApplyOp(OpsDistinct.distinct ctx.Budget op))
        | SortFrame(keys, childSchema, groupBy, aggs, sortLimit) ->
            match OpsSort.sortBy ctx.Budget childSchema groupBy aggs keys sortLimit op with
            | Ok sorted -> run ctx root memo rest (ApplyOp sorted)
            | Error e -> err e
        | LimitFrame(offset, limit) -> run ctx root memo rest (ApplyOp(applyLimit offset limit op))
        | ProjectFrame(items, expandSchema, evalSchema, groupBy) ->
            match OpsProject.project expandSchema evalSchema groupBy items op with
            | Ok projected -> run ctx root memo rest (ApplyOp projected)
            | Error e -> err e
        | JoinIndexLeftFrame frame ->
            match PlanExecJoinIndexed.execIndexJoin ctx frame op with
            | Ok joined -> run ctx root memo rest (ApplyOp(PlanExecMetrics.countOutput ctx frame.Node joined))
            | Error e -> err e
        | JoinRightFrame frame ->
            run ctx root memo (JoinApplyFrame(frame, op) :: rest) (EvalNode(frame.Right, frame.RightSchema, None, None))
        | JoinApplyFrame(frame, leftOp) ->
            match PlanExecJoinBasic.execJoin ctx frame leftOp op with
            | Ok joined -> run ctx root memo rest (ApplyOp(PlanExecMetrics.countOutput ctx frame.Node joined))
            | Error e -> err e
        | SemiJoinRightFrame frame ->
            run
                ctx
                root
                memo
                (SemiJoinApplyFrame(frame, op) :: rest)
                (EvalNode(frame.Right, frame.RightSchema, None, None))
        | SemiJoinApplyFrame(frame, leftOp) ->
            match PlanExecJoinSemiMark.execSemiAntiJoin ctx frame leftOp op with
            | Ok filtered -> run ctx root memo rest (ApplyOp(PlanExecMetrics.countOutput ctx frame.Node filtered))
            | Error e -> err e
        | MarkJoinRightFrame frame ->
            run
                ctx
                root
                memo
                (MarkJoinApplyFrame(frame, op) :: rest)
                (EvalNode(frame.Right, frame.RightSchema, None, None))
        | MarkJoinApplyFrame(frame, leftOp) ->
            match PlanExecJoinSemiMark.execMarkJoin ctx frame leftOp op with
            | Ok marked -> run ctx root memo rest (ApplyOp(PlanExecMetrics.countOutput ctx frame.Node marked))
            | Error e -> err e
        | SetOpFrame(kind, outerCtx, outerRoot, doneOps, []) ->
            let branches = completedBranchesOf op doneOps

            match OpsSetOp.combine outerCtx.Budget kind branches with
            | Ok combined -> run outerCtx outerRoot memo rest (ApplyOp combined)
            | Error e -> err e
        | SetOpFrame(kind, outer, outerRoot, doneOps, plan :: plans) ->
            run
                (innerContextOf outer plan)
                plan.Input
                memo
                (SetOpFrame(kind, outer, outerRoot, op :: doneOps, plans) :: rest)
                (EvalNode(plan.Tree, plan.Input, None, None))

    /// 論理木を実行してOpを返す（計画時に列マスクと結合プランを準備する）。
    let exec (ctx: ExecContext) (tree: Logical) (schema: Schema) =
        let memo = OutputSchemaMemo()
        let ctx = PlanExecPrepare.prepareContext ctx schema tree
        run ctx schema memo [] (EvalNode(tree, schema, None, None))

    /// 実行しながら、走査と結合の出力行数と実測時間を `counts` / `times` に数える。
    /// `EXPLAIN ANALYZE` 用で、通常の `exec` は計測しない。
    let execWithCounts
        (ctx: ExecContext)
        (counts: System.Collections.Generic.Dictionary<obj, int64>)
        (times: System.Collections.Generic.Dictionary<obj, int64>)
        (tree: Logical)
        (schema: Schema)
        =
        exec
            { ctx with
                RowCounts = Some counts
                RowTimes = Some times
            }
            tree
            schema
