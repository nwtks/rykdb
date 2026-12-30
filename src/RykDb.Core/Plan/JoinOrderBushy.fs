// ===========================================================================
// JoinOrderBushy — 1段の分割（bushy）結合順と左右の左深計画の比較。
// 依存: JoinOrder
// ===========================================================================

namespace RykDb.Core

module internal JoinOrderBushy =
    /// bushy計画を使える最小テーブル数。
    [<Literal>]
    let private BushyMinTables = 3

    /// bushy計画を使える最大テーブル数。
    [<Literal>]
    let private BushyMaxTables = 6

    /// 先頭テーブルから初期状態を作る。
    let private firstStateOf (f: int) (item: JoinOrderItem) : PlanState =
        {
            Cost = 0.0
            Rows = item.Rows
            RowBytes = item.RowBytes
            Ordered = item.NaturalOrder
            ScanInput = Option.isSome item.NaturalOrder
            Order = [ f ]
        }

    /// 先頭テーブル候補ごとに左深DPを回す（部分集合の最良計画を引くため）。
    let private leftDeepByFirst (itemArray: JoinOrderItem array) (edges: JoinOrderEdge list) (workMemBytes: float) =
        itemArray
        |> Array.mapi (fun f item ->
            f, JoinOrder.dpCore itemArray edges workMemBytes (Set.singleton item.Name) (1 <<< f) (firstStateOf f item))

    /// 左右にまたがる結合辺。
    let private crossingEdgesOf (edges: JoinOrderEdge list) (leftNames: Set<string>) (rightNames: Set<string>) =
        edges
        |> List.filter (fun e ->
            not (Set.isEmpty (Set.intersect e.Refs leftNames))
            && not (Set.isEmpty (Set.intersect e.Refs rightNames))
            && Set.isSubset e.Refs (Set.union leftNames rightNames))

    /// 分割後の行数を求める。
    let private splitRowsOf (crossing: JoinOrderEdge list) (lRows: float) (rRows: float) =
        JoinOrderCost.rowsAfterSelectivity (lRows * rRows) crossing

    /// ハッシュ結合の追加コスト。
    let private splitHashDeltaOf
        (workMemBytes: float)
        (lRows: float)
        (lRowBytes: float)
        (rRows: float)
        (rRowBytes: float)
        (newRows: float)
        =
        let buildRows = min lRows rRows
        let buildRowBytes = if lRows < rRows then lRowBytes else rRowBytes

        buildRows
        + max lRows rRows
        + newRows
        + JoinOrderCost.BuildProbeCostFactor * buildRows
        + JoinOrderCost.spillPenaltyOf buildRows buildRowBytes workMemBytes
        + JoinOrderCost.ioCostOf (
            JoinOrderCost.blocksOf buildRows
            + JoinOrderCost.blocksOf (max lRows rRows)
            + JoinOrderCost.spillBlocksOf buildRows buildRowBytes workMemBytes
        )

    /// 左右の部分木を結合したときの追加コストと行数を返す。
    let private splitCost
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (leftNames: Set<string>)
        (rightNames: Set<string>)
        (lRows: float)
        (lRowBytes: float)
        (rRows: float)
        (rRowBytes: float)
        =
        let crossing = crossingEdgesOf edges leftNames rightNames

        if List.isEmpty crossing then
            None
        else
            let newRows = splitRowsOf crossing lRows rRows

            if crossing |> List.forall (fun e -> not e.Hashable) then
                Some(lRows * rRows + newRows, newRows)
            else
                Some(splitHashDeltaOf workMemBytes lRows lRowBytes rRows rRowBytes newRows, newRows)

    /// テーブル集合 `mask` の名前集合。
    let private namesOf (mask: int) (itemArray: JoinOrderItem array) =
        itemArray
        |> Array.indexed
        |> Array.choose (fun (i, item) -> if mask &&& (1 <<< i) <> 0 then Some item.Name else None)
        |> Set.ofArray

    /// 左右の最良状態から分割候補を作る。
    let private splitCandidateOf
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (l: int)
        (r: int)
        (lBest: float * PlanState)
        (rBest: float * PlanState)
        =
        let lCost, lState = lBest
        let rCost, rState = rBest

        splitCost
            edges
            workMemBytes
            (namesOf l itemArray)
            (namesOf r itemArray)
            lState.Rows
            lState.RowBytes
            rState.Rows
            rState.RowBytes
        |> Option.map (fun (joinDelta, _) -> lCost + rCost + joinDelta, lState, rState)

    /// `mask` の最良状態（コスト最小）。
    let private bestState (mask: int) (states: Map<int, PlanState list>) =
        states
        |> Map.tryFind mask
        |> Option.bind (fun list -> list |> List.sortBy (fun s -> s.Cost) |> List.tryHead)

    /// 全開始点からmaskの最良状態を選ぶ。
    let private bestOf (perFirst: (int * Map<int, PlanState list>) array) (mask: int) =
        perFirst
        |> Array.choose (fun (_, states) -> bestState mask states |> Option.map (fun s -> s.Cost, s))
        |> Array.sortBy fst
        |> Array.tryHead

    /// 1つの2分割から候補を作る。
    let private bushySplitCandidateOf
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (perFirst: (int * Map<int, PlanState list>) array)
        (l: int)
        (full: int)
        =
        let r = full ^^^ l

        match bestOf perFirst l, bestOf perFirst r with
        | Some lBest, Some rBest -> splitCandidateOf itemArray edges workMemBytes l r lBest rBest
        | _ -> None

    /// 全2分割のうち最良の分割を返す。
    let private bestBushySplit
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (perFirst: (int * Map<int, PlanState list>) array)
        (full: int)
        =
        seq { 1 .. full - 1 }
        |> Seq.filter (fun l -> l < full ^^^ l)
        |> Seq.choose (fun l -> bushySplitCandidateOf itemArray edges workMemBytes perFirst l full)
        |> Seq.sortBy (fun (cost, _, _) -> cost)
        |> Seq.tryHead

    /// 左深の順序から木を組み立てる（順序が空なら木を作らない）。
    let private treeOfOrder (itemArray: JoinOrderItem array) (order: int list) =
        order
        |> List.map (fun i -> JoinOrderTree.Leaf itemArray.[i].Name)
        |> function
            | [] -> None
            | first :: rest ->
                rest
                |> List.fold (fun acc name -> JoinOrderTree.Branch(acc, name)) first
                |> Some

    /// 最良状態から木を作る。
    let private treeOfBestOf
        (itemArray: JoinOrderItem array)
        (perFirst: (int * Map<int, PlanState list>) array)
        (mask: int)
        =
        bestOf perFirst mask
        |> Option.bind (fun (_, state) -> treeOfOrder itemArray state.Order)

    /// 分割と左深のうち安い方の木を選ぶ。
    let private chooseBushyTree
        (itemArray: JoinOrderItem array)
        (perFirst: (int * Map<int, PlanState list>) array)
        (full: int)
        (split: (float * PlanState * PlanState) option)
        =
        match split with
        | Some(splitCostValue, lState, rState) ->
            match bestOf perFirst full with
            | Some(leftDeepCost, leftDeepState) when leftDeepCost <= splitCostValue ->
                treeOfOrder itemArray leftDeepState.Order
            | _ ->
                match treeOfOrder itemArray lState.Order, treeOfOrder itemArray rState.Order with
                | Some left, Some right -> Some(JoinOrderTree.Branch(left, right))
                | _ -> None
        | None -> treeOfBestOf itemArray perFirst full

    /// bushy計画を使える条件を満たすか（件数・有限コスト）。
    let private canUseBushy (itemArray: JoinOrderItem array) =
        let count = itemArray.Length

        count >= BushyMinTables
        && count <= BushyMaxTables
        && not (itemArray |> Array.exists (fun item -> not (System.Double.IsFinite item.Rows)))

    /// bushy計画（1段の分割。両側は左深）。
    /// 適用できないときはNone。
    let bushyPlan (workMemBytes: float) (edges: JoinOrderEdge list) (items: JoinOrderItem list) =
        let itemArray = Array.ofList items
        let full = (1 <<< itemArray.Length) - 1

        if not (canUseBushy itemArray) then
            None
        else
            let perFirst = leftDeepByFirst itemArray edges workMemBytes
            let split = bestBushySplit itemArray edges workMemBytes perFirst full
            chooseBushyTree itemArray perFirst full split
