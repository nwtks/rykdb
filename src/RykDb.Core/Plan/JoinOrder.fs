// ===========================================================================
// JoinOrder — INNER結合区間の結合順を決める（貪欲法とSelinger DP）。
// 依存: JoinOrderCost / JoinOrderTypes / SqlName
// ===========================================================================

namespace RykDb.Core

module internal JoinOrder =
    /// Selinger DPを使える最大テーブル数。
    /// 超えたら貪欲法へフォールバックする（EXPLAINが注記を出す）。
    [<Literal>]
    let SelingerMaxTables = 12

    /// 1つの部分集合（mask）で保持する出力順の上限。
    /// 同じテーブル集合でも出力順が違えば後続の結合コストが変わるため、
    /// コストの良い順を複数残す。上限を上げるほどDPの質は上がるが、
    /// 集合数 2^12 × 上限 のメモリを使う。
    [<Literal>]
    let private MaxOrdersPerMask = 16

    /// maskに含まれるテーブル名と初期集合の和集合を返す。
    let private joinedOf (itemArray: JoinOrderItem array) (initialJoined: Set<string>) (mask: int) =
        let names =
            itemArray
            |> Array.indexed
            |> Array.choose (fun (i, item) -> if mask &&& (1 <<< i) <> 0 then Some item.Name else None)
            |> Array.toList

        Set.union initialJoined (Set.ofList names)

    /// 出力順の同一性（列名の大文字小文字は区別しない）。
    let private sameOrder (a: string list option) (b: string list option) =
        match a, b with
        | None, None -> true
        | Some x, Some y -> List.length x = List.length y && List.forall2 SqlName.equal x y
        | _ -> false

    /// 状態の順序をFROM内の位置列へ変換する。
    let private positions (items: JoinOrderItem array) (state: PlanState) =
        state.Order |> List.map (fun i -> items.[i].Position)

    /// 同じ出力順の状態として候補を採用するか。
    /// コストが同じならFROMの位置順（辞書式）で決める。
    let private isBetter (items: JoinOrderItem array) (candidate: PlanState) =
        function
        | None -> true
        | Some old -> (candidate.Cost, positions items candidate) < (old.Cost, positions items old)

    /// 同一出力順の状態のうち最良を選ぶ。
    let private bestSameOrderOf (items: JoinOrderItem array) (candidate: PlanState) =
        function
        | [] -> candidate
        | existing :: _ ->
            if isBetter items candidate (Some existing) then
                candidate
            else
                existing

    /// 同一maskの状態リストへ候補を追加する。
    /// 出力順ごとに最良の1件を残し、コスト順に `maxOrders` 件まで保持する。
    let private insertState
        (items: JoinOrderItem array)
        (maxOrders: int)
        (candidate: PlanState)
        (current: PlanState list)
        =
        let replaced, others =
            current |> List.partition (fun s -> sameOrder s.Ordered candidate.Ordered)

        bestSameOrderOf items candidate replaced :: others
        |> List.sortBy (fun s -> s.Cost)
        |> List.truncate maxOrders

    /// 遷移先を状態表へ追加する。
    let private addCandidate
        (itemArray: JoinOrderItem array)
        (maxOrdersPerMask: int)
        (newMask: int)
        (candidate: PlanState)
        (states: Map<int, PlanState list>)
        =
        let current = states |> Map.tryFind newMask |> Option.defaultValue []

        states
        |> Map.add newMask (insertState itemArray maxOrdersPerMask candidate current)

    /// 追加テーブルから遷移先の状態を作る。
    let private candidateStateOf
        (state: PlanState)
        (newRows: float)
        (i: int)
        (item: JoinOrderItem)
        (delta: float)
        (outOrder: string list option)
        =
        {
            Cost = state.Cost + delta
            Rows = newRows
            RowBytes = state.RowBytes + item.RowBytes
            Ordered = outOrder
            ScanInput = false
            Order = state.Order @ [ i ]
        }

    /// 1つの遷移候補を状態表へ追加する。
    let private addTransitionOf
        (itemArray: JoinOrderItem array)
        (maxOrdersPerMask: int)
        (newMask: int)
        (state: PlanState)
        (newRows: float)
        (i: int)
        (item: JoinOrderItem)
        (states: Map<int, PlanState list>)
        (delta: float, outOrder: string list option)
        =
        addCandidate itemArray maxOrdersPerMask newMask (candidateStateOf state newRows i item delta outOrder) states

    /// 状態1つにテーブル1つを足した遷移を、状態表へ追加する。
    let private extendState
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (joined: Set<string>)
        (maxOrdersPerMask: int)
        (states: Map<int, PlanState list>)
        (mask: int)
        (state: PlanState)
        (i: int)
        (item: JoinOrderItem)
        =
        let bit = 1 <<< i

        if mask &&& bit <> 0 then
            states
        else
            let newMask = mask ||| bit
            let applicable = JoinOrderCost.applicableEdges edges joined item.Name
            let newRows = JoinOrderCost.nextRows edges joined state.Rows item

            JoinOrderCost.transitionVariants
                state.Rows
                state.RowBytes
                state.ScanInput
                state.Ordered
                workMemBytes
                applicable
                item
                newRows
            |> List.fold (addTransitionOf itemArray maxOrdersPerMask newMask state newRows i item) states

    /// 1つの状態へ全テーブルを足す。
    let private expandStateOf
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (joined: Set<string>)
        (maxOrdersPerMask: int)
        (states: Map<int, PlanState list>)
        (mask: int)
        (state: PlanState)
        =
        itemArray
        |> Array.indexed
        |> Array.fold
            (fun states (i, item) ->
                extendState itemArray edges workMemBytes joined maxOrdersPerMask states mask state i item)
            states

    /// 1つのmaskの状態リストから全テーブルを足して状態表を更新する。
    let private expandMask
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (initialJoined: Set<string>)
        (maxOrdersPerMask: int)
        (states: Map<int, PlanState list>)
        (mask: int)
        (stateList: PlanState list)
        =
        let joined = joinedOf itemArray initialJoined mask

        stateList
        |> List.fold
            (fun states state -> expandStateOf itemArray edges workMemBytes joined maxOrdersPerMask states mask state)
            states

    /// maskの状態があれば展開する。
    let private expandMaskIfPresent
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (initialJoined: Set<string>)
        (maxOrdersPerMask: int)
        (states: Map<int, PlanState list>)
        (mask: int)
        =
        match states |> Map.tryFind mask with
        | None -> states
        | Some stateList -> expandMask itemArray edges workMemBytes initialJoined maxOrdersPerMask states mask stateList

    /// 初期状態から部分集合ごとの状態リストを埋める（左深DPの本体）。
    let dpCore
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (initialJoined: Set<string>)
        (startMask: int)
        (initial: PlanState)
        =
        let fullMask = (1 <<< itemArray.Length) - 1

        seq { 0..fullMask }
        |> Seq.fold
            (expandMaskIfPresent itemArray edges workMemBytes initialJoined MaxOrdersPerMask)
            (Map.ofList [ (startMask, [ initial ]) ])

    /// Selinger DPを適用できるか。
    let private canUseSelinger (initialRows: float) (itemArray: JoinOrderItem array) =
        itemArray.Length <= SelingerMaxTables
        && System.Double.IsFinite initialRows
        && not (itemArray |> Array.exists (fun item -> not (System.Double.IsFinite item.Rows)))

    /// Selinger DPの初期状態。
    let private selingerInitialOf (initialRows: float) (initialRowBytes: float) (initialOrder: string list option) =
        {
            Cost = 0.0
            Rows = initialRows
            RowBytes = initialRowBytes
            Ordered = initialOrder
            ScanInput = Option.isSome initialOrder
            Order = []
        }

    /// 状態リストからJoinOrderPlanを作る。
    let private planOfStateList (itemArray: JoinOrderItem array) (stateList: PlanState list) =
        let best = stateList |> List.minBy (fun s -> s.Cost)

        {
            Order = best.Order |> List.map (fun i -> itemArray.[i].Name)
            Cost = best.Cost
        }

    /// Selinger DP（左深・先頭固定）。
    /// 適用できないときはNone（呼び出し側が貪欲へフォールバックする）。
    let selingerPlan
        (initialRows: float)
        (initialRowBytes: float)
        (initialJoined: Set<string>)
        (initialOrder: string list option)
        (workMemBytes: float)
        (edges: JoinOrderEdge list)
        (items: JoinOrderItem list)
        =
        let itemArray = Array.ofList items

        if not (canUseSelinger initialRows itemArray) then
            None
        else
            let fullMask = (1 <<< itemArray.Length) - 1
            let initial = selingerInitialOf initialRows initialRowBytes initialOrder

            dpCore itemArray edges workMemBytes initialJoined 0 initial
            |> Map.tryFind fullMask
            |> Option.map (planOfStateList itemArray)

    /// 次に追加するテーブル（推定行数、FROM位置の順）。
    let private nextGreedyItem
        (edges: JoinOrderEdge list)
        (joined: Set<string>)
        (joinedRows: float)
        (remaining: JoinOrderItem list)
        =
        remaining
        |> List.minBy (fun item -> JoinOrderCost.nextRows edges joined joinedRows item, item.Position)

    /// 選んだテーブルを残りから除く。
    let private withoutItem (name: string) (remaining: JoinOrderItem list) =
        remaining |> List.filter (fun x -> x.Name <> name)

    /// 貪欲法で結合順を選ぶ再帰ループ。
    [<TailCall>]
    let rec private greedyLoop
        (acc: string list)
        (joinedRows: float)
        (joined: Set<string>)
        (edges: JoinOrderEdge list)
        =
        function
        | [] -> List.rev acc
        | remaining ->
            let item = nextGreedyItem edges joined joinedRows remaining
            let rows = JoinOrderCost.nextRows edges joined joinedRows item
            greedyLoop (item.Name :: acc) rows (Set.add item.Name joined) edges (withoutItem item.Name remaining)

    /// 現行の貪欲法。先頭テーブルとLEFTの境界は呼び出し側が固定する。
    /// A/B・診断用に内部へ公開する。
    let greedy = greedyLoop []

    /// DPが使えればDP、使えなければ貪欲法。
    let choose
        (initialRows: float)
        (initialRowBytes: float)
        (initialJoined: Set<string>)
        (initialOrder: string list option)
        (workMemBytes: float)
        (edges: JoinOrderEdge list)
        (items: JoinOrderItem list)
        =
        selingerPlan initialRows initialRowBytes initialJoined initialOrder workMemBytes edges items
        |> Option.map _.Order
        |> Option.defaultWith (fun () -> greedy initialRows initialJoined edges items)
