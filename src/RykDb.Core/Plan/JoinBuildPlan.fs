// ===========================================================================
// JoinBuildPlan — 区間計画の適用とFROM / JOINの積み上げ。
// 依存: CostModel / CostRows / JoinBuild / JoinBuildBushy / JoinBuildOrder / JoinBuildStep / JoinBuildTypes / Logical / Schema
// ===========================================================================

namespace RykDb.Core

module internal JoinBuildPlan =
    /// 区間のスキーマを組み立てる。
    let private segmentSchemaOf (accSchema: Schema) (input: SegmentInput) (inner: (int * JoinClause) list) =
        inner
        |> List.fold (fun s (i, _) -> Schema.concat s (JoinItem.bindingSchema input.Bindings.[i])) accSchema

    /// 作業メモリ上限（負なら無制限）。
    let private workMemBytesOf (ctx: ExecContext) =
        if ctx.Budget.Work >= 0L then
            float ctx.Budget.Work
        else
            -1.0

    /// 区間の結合辺を求める。
    let private segmentEdgesOf
        (input: SegmentInput)
        (schema: Schema)
        (qualifiedOns: (int * JoinClause * Expr option) list)
        =
        JoinBuildOrder.segmentEdges
            input.EdgeSelectivity
            schema
            (JoinBuild.concatSchemas input.Bindings)
            qualifiedOns
            input.JoinPredicates

    /// INNER JOIN区間の結合順を決める材料（区間全体で1回だけ計算する）。
    type private SegmentPlan =
        {
            Edges: JoinOrderEdge list
            OnPredicates: (int * Set<string> * Expr) list
            UnmovableOns: (int * Expr) list
            CanReorder: bool
            WorkMemBytes: float
        }

    /// 区間の述語・依存関係・作業メモリをまとめる。
    let private segmentPlanOf (accSchema: Schema) (input: SegmentInput) (inner: (int * JoinClause) list) =
        let schema = segmentSchemaOf accSchema input inner
        let qualifiedOns = JoinBuildOrder.qualifyOns schema inner

        {
            Edges = segmentEdgesOf input schema qualifiedOns
            OnPredicates = JoinBuildOrder.movableOns qualifiedOns
            UnmovableOns = JoinBuildOrder.unmovableOnsOf qualifiedOns
            CanReorder = JoinBuildOrder.canReorderOns qualifiedOns
            WorkMemBytes = workMemBytesOf input.Ctx
        }

    /// `applyJoinOrder` に渡す入力を作る。
    let private orderInput (input: SegmentInput) (plan: SegmentPlan) (byName: Map<string, int>) =
        {
            Bindings = input.Bindings
            Scans = input.Scans
            JoinPredicates = input.JoinPredicates
            OnPredicates = plan.OnPredicates
            UnmovableOns = plan.UnmovableOns
            ByName = byName
        }

    /// 先頭テーブルを緩めた順で区間を積む。
    /// `order` は先頭テーブルの名前を含む非空の列（`relaxedOrderOf` が保証する）。
    let private applyRelaxedOrder
        (used: Set<int>)
        (input: SegmentInput)
        (plan: SegmentPlan)
        (firstIndex: int)
        (order: string list)
        (byName: Map<string, int>)
        =
        match order with
        | _ :: rest ->
            let acc = input.Scans.[firstIndex]
            let accSchema = JoinItem.bindingSchema input.Bindings.[firstIndex]
            let joined = Set.singleton (JoinBuild.lowerName input.Bindings.[firstIndex])

            JoinBuildStep.applyJoinOrder (orderInput input plan byName) acc accSchema joined used Set.empty rest
        | [] -> DbError.internalError "緩和結合順が空です" |> err

    /// 緩和順序を優先して適用する。
    let private applyPreferredOrder
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (input: SegmentInput)
        (plan: SegmentPlan)
        (normalByName: Map<string, int>)
        (normalOrder: string list)
        =
        function
        | Some(firstIndex, order, byName) -> applyRelaxedOrder used input plan firstIndex order byName
        | None ->
            JoinBuildStep.applyJoinOrder
                (orderInput input plan normalByName)
                acc
                accSchema
                joined
                used
                Set.empty
                normalOrder

    /// 区間の名前 -> FROM位置。
    let private normalByNameOf (input: SegmentInput) (inner: (int * JoinClause) list) =
        inner
        |> List.map (fun (i, _) -> JoinBuild.lowerName input.Bindings.[i], i)
        |> Map.ofList

    /// 選んだ順序で区間を積む。
    let private applyChosenOrder
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (allowFirstRelax: bool)
        (input: SegmentInput)
        (inner: (int * JoinClause) list)
        (plan: SegmentPlan)
        =
        let normalOrder =
            JoinBuildOrder.normalOrderOf input acc accSchema joined inner plan.CanReorder plan.Edges plan.WorkMemBytes

        let normalByName = normalByNameOf input inner

        JoinBuildOrder.relaxedOrderOf input allowFirstRelax inner plan.CanReorder plan.Edges plan.WorkMemBytes
        |> applyPreferredOrder acc accSchema joined used input plan normalByName normalOrder

    /// bushy結果がなければ選択順序を適用する。
    let private segmentResultOf
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (allowFirstRelax: bool)
        (input: SegmentInput)
        (inner: (int * JoinClause) list)
        (plan: SegmentPlan)
        =
        function
        | Some result -> result
        | None -> applyChosenOrder acc accSchema joined used allowFirstRelax input inner plan

    /// INNER JOIN区間1つ分の計画を組み立てる。
    /// 戻り値は(木, スキーマ, 取り込んだWHERE述語の番号集合)。
    let private planInnerSegment
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (allowFirstRelax: bool)
        (input: SegmentInput)
        (inner: (int * JoinClause) list)
        =
        let plan = segmentPlanOf accSchema input inner

        let bushyApplied =
            JoinBuildBushy.bushyResultOf
                input
                joined
                inner
                plan.UnmovableOns
                plan.CanReorder
                plan.Edges
                plan.OnPredicates
                plan.WorkMemBytes

        segmentResultOf acc accSchema joined used allowFirstRelax input inner plan bushyApplied

    /// LEFT JOINを1つ積む。
    let private buildLeftStep
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (input: SegmentInput)
        (index: int)
        (clause: JoinClause)
        =
        JoinBuild.buildJoin input.Bindings input.Scans acc accSchema JoinKind.Left index [] clause.On
        |> Result.map (fun (node, schema) ->
            node, schema, Set.add (JoinBuild.lowerName input.Bindings.[index]) joined, used)

    /// 区間で取り込んだテーブル名集合。
    let private innerNamesOf (input: SegmentInput) (inner: (int * JoinClause) list) =
        inner
        |> List.map (fun (i, _) -> JoinBuild.lowerName input.Bindings.[i])
        |> Set.ofList

    /// FROMとJOINを左から順に積む（末尾再帰）。
    /// LEFT JOINは1つずつ、INNER JOINは区間ごとに結合順を解析して積む。
    [<TailCall>]
    let rec private buildSteps
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (allowFirstRelax: bool)
        (input: SegmentInput)
        (steps: (int * JoinClause) list)
        =
        match steps with
        | [] -> ret (acc, accSchema, used)
        | (index, clause: JoinClause) :: rest when clause.Kind = JoinKind.Left ->
            match buildLeftStep acc accSchema joined used input index clause with
            | Ok(node, schema, joined', used') -> buildSteps node schema joined' used' false input rest
            | Error e -> err e
        | _ ->
            let inner =
                steps |> List.takeWhile (fun (_, j) -> JoinBuild.isReorderableJoin j.Kind)

            let restSteps =
                steps |> List.skipWhile (fun (_, j) -> JoinBuild.isReorderableJoin j.Kind)

            match planInnerSegment acc accSchema joined used allowFirstRelax input inner with
            | Ok(node, schema, used') ->
                buildSteps node schema (Set.union joined (innerNamesOf input inner)) used' false input restSteps
            | Error e -> err e

    /// 区間解析の入力を作る。
    let private segmentInputOf
        (statsOf: string -> TableStats option)
        (ctx: ExecContext)
        (bindings: SourceBinding list)
        (scans: Logical array)
        (estimates: float array)
        (joinPredicates: (Set<string> * Expr) array)
        =
        {
            Ctx = ctx
            Bindings = bindings
            Scans = scans
            Estimates = estimates
            Estimate = CostRows.estimateRowsWith statsOf
            StatsOf = statsOf
            EdgeSelectivity = CostModel.equalitySelectivity statsOf
            JoinPredicates = joinPredicates
        }

    /// JOIN句を前倒し済みの手順へ変換する。
    let private joinStepsOf (bindings: SourceBinding list) (stmt: SelectStatement) =
        stmt.Joins
        |> List.indexed
        |> List.map (fun (i, j) -> i + 1, j)
        |> JoinBuildStep.hoistAcrossLeft bindings

    /// FROMとJOINを結合して初期の木を作る。
    /// 戻り値は(木, 取り込んだWHERE述語の番号集合)。
    let joinTree
        (statsOf: string -> TableStats option)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (scans: Logical array)
        (estimates: float array)
        (joinPredicates: (Set<string> * Expr) array)
        =
        function
        | [] -> ret (Logical.Values [||], Set.empty)
        | first :: _ as bindings ->
            let input = segmentInputOf statsOf ctx bindings scans estimates joinPredicates
            let steps = joinStepsOf bindings stmt
            let accSchema = JoinItem.bindingSchema first
            let joined = Set.singleton (JoinBuild.lowerName first)

            buildSteps scans.[0] accSchema joined Set.empty true input steps
            |> Result.map (fun (tree, _, used) -> tree, used)
