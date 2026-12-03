// ===========================================================================
// PlanBuilderJoin — 区間計画の適用とFROM / JOINの積み上げ。
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilderJoin =
    /// 区間のスキーマを組み立てる。
    let private segmentSchemaOf (accSchema: Schema) (inner: (int * JoinClause) list) (input: SegmentInput) =
        inner
        |> List.fold (fun s (i, _) -> Schema.concat s (JoinPlanning.bindingSchema input.Bindings.[i])) accSchema

    /// 作業メモリ上限（負なら無制限）。
    let private workMemBytesOf (ctx: ExecContext) =
        if ctx.Budget.Work >= 0L then
            float ctx.Budget.Work
        else
            -1.0

    /// 区間の結合辺を求める。
    let private segmentEdgesOf (input: SegmentInput) (schema: Schema) qualifiedOns =
        PlanBuilderJoinOrder.segmentEdges
            schema
            (JoinPlanning.concatSchemas input.Bindings)
            qualifiedOns
            input.JoinPredicates
            input.EdgeSelectivity

    /// 区間の述語・依存関係・作業メモリをまとめる。
    let private segmentPlanOf (accSchema: Schema) (inner: (int * JoinClause) list) (input: SegmentInput) =
        let schema = segmentSchemaOf accSchema inner input
        let qualifiedOns = PlanBuilderJoinOrder.qualifyOns schema inner

        {
            Edges = segmentEdgesOf input schema qualifiedOns
            OnPredicates = PlanBuilderJoinOrder.movableOns qualifiedOns
            UnmovableOns = PlanBuilderJoinOrder.unmovableOnsOf qualifiedOns
            CanReorder = PlanBuilderJoinOrder.canReorderOns qualifiedOns
            WorkMemBytes = workMemBytesOf input.Ctx
        }

    /// `applyJoinOrder` に渡す入力を作る。
    let private orderInput (plan: SegmentPlan) (input: SegmentInput) (byName: Map<string, int>) =
        {
            Bindings = input.Bindings
            Scans = input.Scans
            JoinPredicates = input.JoinPredicates
            OnPredicates = plan.OnPredicates
            UnmovableOns = plan.UnmovableOns
            ByName = byName
        }

    /// 緩和順の先頭テーブルから結合の初期状態を作る。
    let private firstStateOf (input: SegmentInput) (firstIndex: int) =
        input.Scans.[firstIndex],
        JoinPlanning.bindingSchema input.Bindings.[firstIndex],
        Set.singleton (JoinPlanning.lowerName input.Bindings.[firstIndex])

    /// 先頭テーブルを緩めた順で区間を積む。
    let private applyRelaxedOrder
        (plan: SegmentPlan)
        (input: SegmentInput)
        (firstIndex: int)
        (order: string list)
        (byName: Map<string, int>)
        (used: Set<int>)
        =
        let acc, accSchema, joined = firstStateOf input firstIndex

        PlanBuilderJoinStep.applyJoinOrder
            (orderInput plan input byName)
            acc
            accSchema
            joined
            used
            Set.empty
            (List.tail order)

    /// FROM順（貪欲）で区間を積む。
    let private applyNormalOrder
        (plan: SegmentPlan)
        (input: SegmentInput)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (normalByName: Map<string, int>)
        (normalOrder: string list)
        =
        PlanBuilderJoinStep.applyJoinOrder
            (orderInput plan input normalByName)
            acc
            accSchema
            joined
            used
            Set.empty
            normalOrder

    /// 区間の名前 -> FROM位置。
    let private normalByNameOf (input: SegmentInput) (inner: (int * JoinClause) list) =
        inner
        |> List.map (fun (i, _) -> JoinPlanning.lowerName input.Bindings.[i], i)
        |> Map.ofList

    /// 既定の順序と名前 -> FROM位置を求める。
    let private normalOrderPairOf inner acc accSchema joined plan input =
        PlanBuilderJoinOrder.normalOrderOf inner acc accSchema joined plan.CanReorder plan.Edges plan.WorkMemBytes input,
        normalByNameOf input inner

    /// 緩和順序を優先して適用する。
    let private applyPreferredOrder plan input acc accSchema joined used normalByName normalOrder relaxedOrder =
        match relaxedOrder with
        | Some(firstIndex, order, byName) -> applyRelaxedOrder plan input firstIndex order byName used
        | None -> applyNormalOrder plan input acc accSchema joined used normalByName normalOrder

    /// 選んだ順序で区間を積む。
    let private applyChosenOrder
        (plan: SegmentPlan)
        (input: SegmentInput)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (inner: (int * JoinClause) list)
        (allowFirstRelax: bool)
        =
        let normalOrder, normalByName =
            normalOrderPairOf inner acc accSchema joined plan input

        let relaxedOrder =
            PlanBuilderJoinOrder.relaxedOrderOf inner plan.CanReorder plan.Edges plan.WorkMemBytes allowFirstRelax input

        applyPreferredOrder plan input acc accSchema joined used normalByName normalOrder relaxedOrder

    /// bushy計画を試す（適用条件を満たさなければNone）。
    let private bushyAppliedOf inner joined plan input =
        PlanBuilderJoinBushy.bushyResultOf
            inner
            joined
            plan.UnmovableOns
            plan.CanReorder
            plan.Edges
            plan.OnPredicates
            plan.WorkMemBytes
            input

    /// bushy結果がなければ選択順序を適用する。
    let private segmentResultOf plan input acc accSchema joined used inner allowFirstRelax bushyApplied =
        match bushyApplied with
        | Some result -> result
        | None -> applyChosenOrder plan input acc accSchema joined used inner allowFirstRelax

    /// INNER JOIN区間1つ分の計画を組み立てる。
    /// 戻り値は(木, スキーマ, 取り込んだWHERE述語の番号集合)。
    let private planInnerSegment
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (inner: (int * JoinClause) list)
        (allowFirstRelax: bool)
        (input: SegmentInput)
        =
        let plan = segmentPlanOf accSchema inner input
        let bushyApplied = bushyAppliedOf inner joined plan input
        segmentResultOf plan input acc accSchema joined used inner allowFirstRelax bushyApplied

    /// LEFT JOINを1つ積む。
    let private buildLeftStep
        (input: SegmentInput)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (index: int)
        (clause: JoinClause)
        =
        JoinPlanning.buildJoin input.Bindings input.Scans acc accSchema JoinKind.Left index [] clause.On
        |> Result.map (fun (node, schema) ->
            node, schema, Set.add (JoinPlanning.lowerName input.Bindings.[index]) joined, used)

    /// 区間で取り込んだテーブル名集合。
    let private innerNamesOf (input: SegmentInput) (inner: (int * JoinClause) list) =
        inner
        |> List.map (fun (i, _) -> JoinPlanning.lowerName input.Bindings.[i])
        |> Set.ofList

    /// FROMとJOINを左から順に積む（末尾再帰）。
    /// LEFT JOINは1つずつ、INNER JOINは区間ごとに結合順を解析して積む。
    [<TailCall>]
    let rec private buildSteps
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (steps: (int * JoinClause) list)
        (allowFirstRelax: bool)
        (input: SegmentInput)
        =
        match steps with
        | [] -> ret (acc, accSchema, used)
        | (index, clause: JoinClause) :: rest when clause.Kind = JoinKind.Left ->
            match buildLeftStep input acc accSchema joined used index clause with
            | Ok(node, schema, joined', used') -> buildSteps node schema joined' used' rest false input
            | Error e -> err e
        | _ ->
            let inner =
                steps
                |> List.takeWhile (fun (_, j) -> PlanBuilderJoinTypes.isReorderableJoin j.Kind)

            let restSteps =
                steps
                |> List.skipWhile (fun (_, j) -> PlanBuilderJoinTypes.isReorderableJoin j.Kind)

            match planInnerSegment acc accSchema joined used inner allowFirstRelax input with
            | Ok(node, schema, used') ->
                buildSteps node schema (Set.union joined (innerNamesOf input inner)) used' restSteps false input
            | Error e -> err e

    /// 区間解析の入力を作る。
    let private segmentInputOf
        (ctx: ExecContext)
        (bindings: SourceBinding list)
        (scans: Logical array)
        (estimates: float array)
        (statsOf: string -> TableStats option)
        (joinPredicates: (Set<string> * Expr) array)
        =
        {
            Ctx = ctx
            Bindings = bindings
            Scans = scans
            Estimates = estimates
            Estimate = CostModel.estimateRowsWith statsOf
            StatsOf = statsOf
            EdgeSelectivity = CostModel.equalitySelectivity statsOf
            JoinPredicates = joinPredicates
        }

    /// JOIN句を前倒し済みの手順へ変換する。
    let private joinStepsOf (bindings: SourceBinding list) (stmt: SelectStatement) =
        stmt.Joins
        |> List.indexed
        |> List.map (fun (i, j) -> i + 1, j)
        |> PlanBuilderJoinStep.hoistAcrossLeft bindings

    /// FROMの先頭から結合の初期状態を作る。
    let private initialJoinStateOf (scans: Logical array) (first: SourceBinding) =
        scans.[0], JoinPlanning.bindingSchema first, Set.singleton (JoinPlanning.lowerName first)

    /// 先頭テーブルを緩めてよいか（全てINNER / CROSSのとき）。
    let private allowFirstRelaxOf (stmt: SelectStatement) =
        stmt.Joins
        |> List.forall (fun j -> PlanBuilderJoinTypes.isReorderableJoin j.Kind)

    /// FROMとJOINを結合して初期の木を作る。
    /// 戻り値は(木, 取り込んだWHERE述語の番号集合)。
    let joinTree
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (scans: Logical array)
        (estimates: float array)
        (statsOf: string -> TableStats option)
        (joinPredicates: (Set<string> * Expr) array)
        =
        function
        | [] -> ret (Logical.Values [||], Set.empty)
        | first :: _ as bindings ->
            let input = segmentInputOf ctx bindings scans estimates statsOf joinPredicates
            let steps = joinStepsOf bindings stmt
            let allowFirstRelax = allowFirstRelaxOf stmt
            let acc, accSchema, joined = initialJoinStateOf scans first

            buildSteps acc accSchema joined Set.empty steps allowFirstRelax input
            |> Result.map (fun (tree, _, used) -> tree, used)
