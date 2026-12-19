// ===========================================================================
// JoinBuildBushy — bushy計画の試行と区間外述語の残し方。
// 依存: JoinBuild / JoinBuildTypes / JoinOrderBushy / Logical / Predicate
// ===========================================================================

namespace RykDb.Core

module internal JoinBuildBushy =
    /// bushy計画を使う条件を満たすか。
    let private bushyApplies
        (input: SegmentInput)
        (inner: (int * JoinClause) list)
        (joined: Set<string>)
        (unmovableOns: (int * Expr) list)
        (canReorder: bool)
        =
        input.Ctx.JoinOrder = JoinOrderStrategy.Bushy
        && joined = Set.singleton (JoinBuild.lowerName input.Bindings.[0])
        && not (List.isEmpty inner)
        && List.isEmpty unmovableOns
        && canReorder

    /// bushy木に取り込まれなかったON述語。
    let private leftoverOnOf
        (onPredicates: (int * Set<string> * Expr) array)
        (node: BushyNode)
        (segmentNames: Set<string>)
        =
        onPredicates
        |> Array.indexed
        |> Array.choose (fun (k, (_, refs, e)) ->
            if Set.contains k node.UsedOn then None
            elif Set.isSubset refs segmentNames then Some e
            else None)
        |> Array.toList

    /// bushy木に取り込まれなかったWHERE述語。
    let private leftoverWhereOf
        (joinPredicates: (Set<string> * Expr) array)
        (node: BushyNode)
        (segmentNames: Set<string>)
        =
        joinPredicates
        |> Array.indexed
        |> Array.choose (fun (k, (refs, p)) ->
            if Set.contains k node.UsedWhere then None
            elif Set.isSubset refs segmentNames then Some p
            else None)
        |> Array.toList

    /// bushy木に取り込まれなかったON / WHERE述語のうち、区間内のテーブルだけを参照するもの。
    let private bushyLeftoverPredicates
        (onPredicates: (int * Set<string> * Expr) array)
        (joinPredicates: (Set<string> * Expr) array)
        (node: BushyNode)
        (segmentNames: Set<string>)
        =
        leftoverOnOf onPredicates node segmentNames
        @ leftoverWhereOf joinPredicates node segmentNames

    /// 取りこぼした述語を木の上の `Filter` にまとめる。
    let private withLeftoverFilter (leftover: Expr list) (tree: Logical) =
        match Predicate.joinConjuncts leftover with
        | None -> tree
        | Some p -> Logical.Filter(p, tree)

    /// bushy折り込み用の環境を作る。
    let private bushyEnvOf
        (input: SegmentInput)
        (allByName: Map<string, int>)
        (onPredicatesArr: (int * Set<string> * Expr) array)
        =
        {
            Bindings = input.Bindings
            Scans = input.Scans
            ByName = allByName
            OnPredicates = onPredicatesArr
            JoinPredicates = input.JoinPredicates
        }

    /// 区間に含まれるテーブル名集合。
    let private segmentNamesOf = Map.toList >> List.map fst >> Set.ofList

    /// bushy折り込み結果から論理木の組を作る。
    let private bushyNodeResultOf
        (input: SegmentInput)
        (allByName: Map<string, int>)
        (onPredicatesArr: (int * Set<string> * Expr) array)
        (node: BushyNode)
        =
        let segmentNames = segmentNamesOf allByName

        let leftover =
            bushyLeftoverPredicates onPredicatesArr input.JoinPredicates node segmentNames

        Some(Ok(withLeftoverFilter leftover node.Tree, node.Schema, node.UsedWhere))

    /// bushy木を折り込んでleftoverを付けた結果を作る。
    let private bushyFoldOf
        (input: SegmentInput)
        (allByName: Map<string, int>)
        (onPredicatesArr: (int * Set<string> * Expr) array)
        (tree: JoinOrderTree)
        =
        let env = bushyEnvOf input allByName onPredicatesArr

        match JoinBuild.foldBushy env tree Set.empty Set.empty ret with
        | Error e -> Some(Error e)
        | Ok node -> bushyNodeResultOf input allByName onPredicatesArr node

    /// bushy計画の試行。
    /// 適用条件を満たすときだけ結果を返す。
    /// 戻り値は(木, スキーマ, 取り込んだWHERE述語の番号集合)。
    let bushyResultOf
        (inner: (int * JoinClause) list)
        (joined: Set<string>)
        (unmovableOns: (int * Expr) list)
        (canReorder: bool)
        (edges: JoinOrderEdge list)
        (onPredicates: (int * Set<string> * Expr) list)
        (workMemBytes: float)
        (input: SegmentInput)
        =
        if bushyApplies input inner joined unmovableOns canReorder then
            let allTables = JoinBuildTypes.allTablesOf inner
            let allByName = JoinBuildTypes.allByNameOf input allTables
            let allItems = JoinBuildTypes.allItemsOf input allTables

            match JoinOrderBushy.bushyPlan workMemBytes edges allItems with
            | None -> None
            | Some tree -> bushyFoldOf input allByName (onPredicates |> Array.ofList) tree
        else
            None
