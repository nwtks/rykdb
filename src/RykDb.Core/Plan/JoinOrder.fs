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

    /// maskのビットを高い位置から辿ってテーブル名を集める。
    [<TailCall>]
    let rec private maskNamesLoop (itemArray: JoinOrderItem array) (mask: int) (i: int) (acc: string list) =
        if i < 0 then
            acc
        else
            if mask &&& (1 <<< i) <> 0 then
                itemArray.[i].Name :: acc
            else
                acc
            |> maskNamesLoop itemArray mask (i - 1)

    /// maskに含まれるテーブル名と初期集合の和集合を返す。
    let private joinedOf (itemArray: JoinOrderItem array) (initialJoined: Set<string>) (mask: int) =
        let names = maskNamesLoop itemArray mask (itemArray.Length - 1) []
        Set.union initialJoined (Set.ofList names)

    /// 出力順の同一性（列名の大文字小文字は区別しない）。
    let private sameOrder (a: string list option) (b: string list option) =
        match a, b with
        | Some x, Some y -> List.length x = List.length y && List.forall2 SqlName.equal x y
        | None, None -> true
        | _ -> false

    /// 2つの順序をFROM内の位置列として辞書式比較する（リストを作らない）。
    [<TailCall>]
    let rec private compareOrderPositions (items: JoinOrderItem array) (a: int list) (b: int list) =
        match a, b with
        | [], [] -> 0
        | [], _ -> -1
        | _, [] -> 1
        | x :: xs, y :: ys ->
            let c = compare items.[x].Position items.[y].Position
            if c <> 0 then c else compareOrderPositions items xs ys

    /// 同じ出力順の状態として候補を採用するか。
    /// コストが同じならFROMの位置順（辞書式）で決める。
    let private isBetter (items: JoinOrderItem array) (candidate: PlanState) =
        function
        | Some old ->
            candidate.Cost < old.Cost
            || candidate.Cost = old.Cost
               && compareOrderPositions items candidate.Order old.Order < 0
        | None -> true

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
    let private insertState (items: JoinOrderItem array) (candidate: PlanState) (current: PlanState list) =
        let replaced, others =
            current |> List.partition (fun s -> sameOrder s.Ordered candidate.Ordered)

        bestSameOrderOf items candidate replaced :: others
        |> List.sortBy _.Cost
        |> List.truncate MaxOrdersPerMask

    /// 遷移先を状態表へ追加する。
    let private addCandidate
        (itemArray: JoinOrderItem array)
        (newMask: int)
        (candidate: PlanState)
        (states: Map<int, PlanState list>)
        =
        states
        |> Map.change newMask (Option.defaultValue [] >> insertState itemArray candidate >> Some)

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
        (newMask: int)
        (state: PlanState)
        (i: int)
        (item: JoinOrderItem)
        (newRows: float)
        (states: Map<int, PlanState list>)
        (delta: float, outOrder: string list option)
        =
        addCandidate itemArray newMask (candidateStateOf state newRows i item delta outOrder) states

    /// 状態1つにテーブル1つを足した遷移を、状態表へ追加する。
    let private extendState
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (mask: int)
        (joined: Set<string>)
        (states: Map<int, PlanState list>)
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
            |> List.fold (addTransitionOf itemArray newMask state i item newRows) states

    /// 1つの状態へ全テーブルを足す本体（添字で辿る）。
    [<TailCall>]
    let rec private expandStateLoop
        (i: int)
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (mask: int)
        (joined: Set<string>)
        (state: PlanState)
        (states: Map<int, PlanState list>)
        =
        if i >= itemArray.Length then
            states
        else
            extendState itemArray edges workMemBytes mask joined states state i itemArray.[i]
            |> expandStateLoop (i + 1) itemArray edges workMemBytes mask joined state

    /// 1つの状態へ全テーブルを足す。
    let private expandStateOf
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (mask: int)
        (joined: Set<string>)
        (states: Map<int, PlanState list>)
        (state: PlanState)
        =
        expandStateLoop 0 itemArray edges workMemBytes mask joined state states

    /// 1つのmaskの状態リストから全テーブルを足して状態表を更新する。
    let private expandMask
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (initialJoined: Set<string>)
        (mask: int)
        (states: Map<int, PlanState list>)
        (stateList: PlanState list)
        =
        let joined = joinedOf itemArray initialJoined mask

        stateList
        |> List.fold (expandStateOf itemArray edges workMemBytes mask joined) states

    /// maskの状態があれば展開する。
    let private expandMaskIfPresent
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (initialJoined: Set<string>)
        (mask: int)
        (states: Map<int, PlanState list>)
        =
        match states |> Map.tryFind mask with
        | Some stateList -> expandMask itemArray edges workMemBytes initialJoined mask states stateList
        | None -> states

    /// 先頭から最後のmaskまで展開するループ本体。
    [<TailCall>]
    let rec private dpMasksLoop
        (itemArray: JoinOrderItem array)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (initialJoined: Set<string>)
        (fullMask: int)
        (mask: int)
        (states: Map<int, PlanState list>)
        =
        if mask > fullMask then
            states
        else
            expandMaskIfPresent itemArray edges workMemBytes initialJoined mask states
            |> dpMasksLoop itemArray edges workMemBytes initialJoined fullMask (mask + 1)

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
        dpMasksLoop itemArray edges workMemBytes initialJoined fullMask 0 (Map.ofList [ (startMask, [ initial ]) ])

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
