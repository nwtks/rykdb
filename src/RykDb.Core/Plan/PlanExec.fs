// ===========================================================================
// PlanExec — 論理代数をpull演算子へ変換して実行する。
// 依存: Catalog / ExecContext / Logical / Op / OpsAggregate / OpsDistinct / OpsFilter / OpsProject / OpsSetOp / OpsSort / OutputSchema / PlanExecJoinFrames / PlanExecScan / Predicate / ScanMethod / ScanNeeds / ScanPlanner / Schema / TableSchema
// 例外: 論理木の評価フレームと実行ディスパッチを単一ファイルに残す（<=800行）。
// ===========================================================================

namespace RykDb.Core

/// 評価待ちの処理。
/// Resultを消費してから次へ進む処理をクロージャではなく値として積む。
type internal ExecFrame =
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

/// 評価機の状態。
/// 木を1つ降りるか、Opが上がってきたか。
type internal ExecStep =
    /// 第3要素はストレージへ降ろせる件数ヒント（Some 0は「0行」）。
    /// 第4要素は索引fetchの前に評価する述語（被覆列だけを参照）。
    | EvalNode of Logical * Schema * int option * Expr option
    | ApplyOp of Op

module internal PlanExec =
    /// ノードの出力行数を1増やす。
    let private bumpRowCount (counts: System.Collections.Generic.Dictionary<obj, int64>) (key: obj) =
        let current =
            match counts.TryGetValue key with
            | true, n -> n
            | false, _ -> 0L

        counts.[key] <- current + 1L

    /// ノードの実測時間を加算する。
    let private bumpRowTime (times: System.Collections.Generic.Dictionary<obj, int64>) (key: obj) (ticks: int64) =
        let current =
            match times.TryGetValue key with
            | true, n -> n
            | false, _ -> 0L

        times.[key] <- current + ticks

    /// 時間計測の設定（呼び出し中は不変）。
    type private TimeOutputConfig =
        {
            Times: System.Collections.Generic.Dictionary<obj, int64>
            Key: obj
        }

    /// ノードの `Op.next` 1回分の時間を積む共有ステップ。
    /// <remarks>
    /// 継続として自分自身を `Op.ofState` に渡すため `[<TailCall>]` は付けられない。
    /// </remarks>
    let rec private timeOutputStep (configObj: obj) (curObj: obj) =
        let config = unbox<TimeOutputConfig> configObj
        let cur = unbox<Op> curObj
        let start = System.Diagnostics.Stopwatch.GetTimestamp()
        let step = Op.next cur
        bumpRowTime config.Times config.Key (System.Diagnostics.Stopwatch.GetTimestamp() - start)

        match step with
        | OpStep.OpRow(row, next) -> OpStep.OpRow(row, Op.ofState configObj (box next) timeOutputStep)
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpError e -> OpStep.OpError e

    /// ノードの `Op.next` 1回分の時間を積むOpで包む。
    /// 親の時間は子の時間を含む（包括時間）。
    let private timeOutput (times: System.Collections.Generic.Dictionary<obj, int64>) (key: obj) (op: Op) =
        let config = { Times = times; Key = key }
        Op.ofState (box config) (box op) timeOutputStep

    /// EXPLAIN ANALYZE用に、ノードの出力行数と実測時間を数える。
    /// 計測しない設定（`RowCounts = None`）ではOpをそのまま返す。
    let private countOutput (ctx: ExecContext) (node: Logical) (op: Op) =
        match ctx.RowCounts with
        | Some counts ->
            let key = box node

            let counted =
                Op.map
                    (fun row ->
                        bumpRowCount counts key
                        DbOk row)
                    op

            match ctx.RowTimes with
            | Some times -> timeOutput times key counted
            | None -> counted
        | None -> op

    /// 集約ノードのGROUP BY式を拾う。
    let private groupByOf (tree: Logical) =
        match OutputSchema.stripWrappers tree with
        | Logical.Aggregate(groupBy, _, _) -> groupBy
        | _ -> []

    /// テーブル名からスキーマを引く（見つからなければNone）。
    let private tableOfContext (ctx: ExecContext) (name: string) =
        match ExecContext.schemaOf name ctx with
        | Ok schema ->
            Some
                { schema with
                    Indexes = Catalog.indexSchemasOf schema.Name ctx.Catalog
                }
        | Error _ -> None

    /// 列参照をスキーマの列名へ解決する（式ならNone）。
    let private columnNameOf (schema: Schema) (e: Expr) =
        Schema.tryAsColumnRef e
        |> Option.bind (fun c ->
            match Schema.resolve c schema with
            | Ok i -> Some schema.Columns.[i].Name
            | Error _ -> None)

    /// 名前の集合が走査順の先頭と一致するか（大小文字無視）。
    let private leadingSetMatches (names: string list) (order: string list) =
        let distinctNames = names |> List.distinctBy (fun n -> n.ToLowerInvariant())

        if List.isEmpty distinctNames || List.length order < List.length distinctNames then
            false
        else
            let lead =
                order
                |> List.truncate distinctNames.Length
                |> List.map (fun n -> n.ToLowerInvariant())
                |> List.sort

            let wanted = distinctNames |> List.map (fun n -> n.ToLowerInvariant()) |> List.sort
            lead = wanted

    /// GROUP BY列が走査順の先頭で揃うか。
    let private groupOrderCovers
        (ctx: ExecContext)
        (inSchema: Schema)
        (memo: OutputSchemaMemo)
        (child: Logical)
        (groupBy: Expr list)
        =
        if List.isEmpty groupBy then
            false
        else
            match ScanPlanner.scanOrder (tableOfContext ctx) child with
            | Some order ->
                let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child
                let names = groupBy |> List.map (columnNameOf childSchema)

                if names |> List.exists Option.isNone then
                    false
                else
                    leadingSetMatches (names |> List.choose id) order
            | None -> false

    /// DISTINCTの射影列が走査順の先頭で揃うか。
    let private distinctOrderCovers (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) =
        function
        | Logical.Project(items, inner) ->
            let innerSchema = OutputSchema.outputOfMemo ctx inSchema memo inner
            let names = items |> List.map (fun item -> columnNameOf innerSchema item.Expression)

            if names |> List.exists Option.isNone then
                false
            else
                match ScanPlanner.scanOrder (tableOfContext ctx) inner with
                | Some order -> leadingSetMatches (names |> List.choose id) order
                | None -> false
        | _ -> false

    /// 子（ラッパ越し）が集約ならGROUP BYと集約の一覧を返す。
    /// 集約後のORDER BYを、グループ値・集約値のスロット参照へ置き換えるために使う。
    let private aggregateOf (tree: Logical) =
        match OutputSchema.stripWrappers tree with
        | Logical.Aggregate(groupBy, aggs, _) -> Some(groupBy, aggs)
        | _ -> None

    /// 索引スキャンで追加の主キーlookupなしに読める列位置。
    /// `RowAccess.indexAccessMasks` と同じ「索引列 + 主キー」の規則を使う。
    let private coveredColumns (ctx: ExecContext) (name: string) (indexName: string) =
        match ExecContext.schemaOf name ctx with
        | Ok schema ->
            match schema.Indexes |> List.tryFind (fun i -> i.Name = indexName) with
            | Some idx ->
                (idx.Columns |> List.choose (TableSchema.indexOf schema)) @ schema.PrimaryKey
                |> Set.ofList
            | None -> Set.empty
        | Error _ -> Set.empty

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

    /// 子が索引走査なら、被覆列を求めるための表名と索引名を返す。
    let private coveredIndexNameOf =
        function
        | Logical.Scan(name, ScanMethod.IndexLookup(indexName, _))
        | Logical.Scan(name, ScanMethod.IndexInLookup(indexName, _))
        | Logical.Scan(name, ScanMethod.IndexRangeScan(indexName, _, _)) -> Some(name, indexName)
        | _ -> None

    /// 被覆列だけで評価できる述語と残りへ分割する。
    let private preFilterSplitOf (ctx: ExecContext) (childSchema: Schema) (child: Logical) (p: Expr) =
        match coveredIndexNameOf child with
        | Some(name, indexName) ->
            let covered = coveredColumns ctx name indexName

            Predicate.splitConjuncts p
            |> List.partition (fun conjunct ->
                ScanNeeds.scanRefsOf childSchema conjunct
                |> Set.forall (fun i -> Set.contains i covered))
        | None -> [], Predicate.splitConjuncts p

    /// 子へ渡す事前フィルタと、親で残す述語を求める。
    let private filterInputsOf (ctx: ExecContext) (childSchema: Schema) (child: Logical) (p: Expr) =
        let preConjuncts, remaining = preFilterSplitOf ctx childSchema child p
        Predicate.joinConjuncts preConjuncts, Predicate.joinConjuncts remaining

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

    /// 評価ステップを実行する（EvalNode / ApplyOp の振り分けだけ）。
    /// `root` は実行するクエリの入力スキーマ（FROM順）で、
    /// 相関サブクエリの外側行を詰め替えるときに使う。
    /// 継続はExecFrame listに積むので、ラッパの深さに依存せずスタックは一定。
    [<TailCall>]
    let rec private run (ctx: ExecContext) (root: Schema) (memo: OutputSchemaMemo) (frames: ExecFrame list) =
        function
        | EvalNode(node, inSchema, hint, preFilter) -> evalNode ctx root memo frames node inSchema hint preFilter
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
        (node: Logical)
        (inSchema: Schema)
        (hint: int option)
        (preFilter: Expr option)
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
            | Ok op -> run ctx root memo frames (ApplyOp(countOutput ctx node op))
            | Error e -> err e
        | Logical.Filter(p, child) ->
            let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child
            let preFilter, remainingExpr = filterInputsOf ctx childSchema child p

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
            let ordered = groupOrderCovers ctx inSchema memo child groupBy

            run
                ctx
                root
                memo
                (AggregateFrame(node, groupBy, aggs, childSchema, ordered) :: frames)
                (EvalNode(child, inSchema, None, None))
        | Logical.Having(h, aggs, groupBy, child) ->
            run ctx root memo (HavingFrame(h, aggs, groupBy) :: frames) (EvalNode(child, inSchema, None, None))
        | Logical.Distinct child ->
            let ordered = distinctOrderCovers ctx inSchema memo child
            run ctx root memo (DistinctFrame ordered :: frames) (EvalNode(child, inSchema, None, None))
        | Logical.Sort(keys, child) ->
            let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child

            let groupBy, aggs =
                match aggregateOf child with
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
            let groupBy = groupByOf child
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
            | Ok aggregated -> run ctx root memo rest (ApplyOp(countOutput ctx node aggregated))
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
            | Ok joined -> run ctx root memo rest (ApplyOp(countOutput ctx frame.Node joined))
            | Error e -> err e
        | JoinRightFrame frame ->
            run ctx root memo (JoinApplyFrame(frame, op) :: rest) (EvalNode(frame.Right, frame.RightSchema, None, None))
        | JoinApplyFrame(frame, leftOp) ->
            match PlanExecJoinBasic.execJoin ctx frame leftOp op with
            | Ok joined -> run ctx root memo rest (ApplyOp(countOutput ctx frame.Node joined))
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
            | Ok filtered -> run ctx root memo rest (ApplyOp(countOutput ctx frame.Node filtered))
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
            | Ok marked -> run ctx root memo rest (ApplyOp(countOutput ctx frame.Node marked))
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

    /// 論理代数をOpに変換する。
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

    /// 論理木を実行してOpを返す（計画時に列マスクと結合プランを準備する）。
    let exec (ctx: ExecContext) (tree: Logical) (schema: Schema) =
        let memo = OutputSchemaMemo()
        let ctx = prepareContext ctx schema tree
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
