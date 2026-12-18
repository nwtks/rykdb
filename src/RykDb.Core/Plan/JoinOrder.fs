// ===========================================================================
// JoinOrder — INNER結合区間の結合順を決める（貪欲法とSelinger DP）。
// ===========================================================================

namespace RykDb.Core

/// DPの結果（順序とコスト）。
type internal JoinOrderPlan = { Order: string list; Cost: float }

/// bushy計画の木（葉はテーブル名、節は結合）。
[<RequireQualifiedAccess>]
type internal JoinOrderTree =
    | Leaf of string
    | Branch of left: JoinOrderTree * right: JoinOrderTree

/// 結合順のINL候補索引。
type internal JoinOrderIndex =
    {
        IndexName: string
        IndexColumns: string list
        PrefixNDV: int64 list
        Unique: bool
    }

/// 結合順の候補。
/// `Rows` は走査の推定行数、`Position` はFROM内の位置。
type internal JoinOrderItem =
    {
        Name: string
        Rows: float
        Position: int
        /// このテーブルが持つ索引（INLの可否とコスト判定用）。
        Indexes: JoinOrderIndex list
        /// 1行あたりの管理メモリ概算（スピル判定用）。
        RowBytes: float
        /// 走査が自然に返す列順（マージ結合の可否判定用）。
        NaturalOrder: string list option
        /// 右部分木を索引で引ける形か（`Scan` か `Filter` の連なり）。
        /// 実行時のインデックス入れ子ループは右部分木を実行しないので、
        /// 実行しない形（派生テーブルなど）は `false` にしてINLを候補にしない。
        Lookupable: bool
    }

/// 結合述語1本。`Selectivity` がNoneなら既定の0.1を使う。
type internal JoinOrderEdge =
    {
        Refs: Set<string>
        Selectivity: float option
        /// テーブル名 -> その側の結合キー列（複合キーは別の辺に分かれる）。
        KeyColumns: Map<string, string>
        /// ハッシュ結合の等値キーにできるか（型違いの正規化キーを含む）。
        Hashable: bool
    }

module internal JoinOrder =
    /// スピル1行あたりの追加コスト。
    [<Literal>]
    let SpillPenaltyPerRow = 2.0

    /// スピル時のパーティション1つあたりの固定コスト。
    [<Literal>]
    let SpillPenaltyPerPartition = 8.0

    /// ハッシュ結合のbuild側にかかる追加コスト係数。
    [<Literal>]
    let BuildProbeCostFactor = 0.1

    /// 一意索引のprobe重み。
    [<Literal>]
    let UniqueProbeWeight = 0.5

    /// 非一意索引のprobe重み。
    [<Literal>]
    let NonUniqueProbeWeight = 0.8

    /// bushy計画を使える最小テーブル数。
    [<Literal>]
    let BushyMinTables = 3

    /// bushy計画を使える最大テーブル数。
    [<Literal>]
    let BushyMaxTables = 6

    /// Selinger DPを使える最大テーブル数。
    /// 超えたら貪欲法へフォールバックする（EXPLAINが注記を出す）。
    [<Literal>]
    let SelingerMaxTables = 12

    /// 1つの部分集合（mask）で保持する出力順の上限。
    /// 同じテーブル集合でも出力順が違えば後続の結合コストが変わるため、
    /// コストの良い順を複数残す。上限を上げるほどDPの質は上がるが、
    /// 集合数 2^12 × 上限 のメモリを使う。
    [<Literal>]
    let MaxOrdersPerMask = 16

    /// 主キー引きを表す疑似索引名（実索引ではなくJoinOrderIndexの印）。
    [<Literal>]
    let PrimaryKeyIndexName = "__pk"

    /// DPの状態。
    /// `Order` は `items` の添字を追加順に並べたもの。
    type private PlanState =
        {
            Cost: float
            Rows: float
            RowBytes: float
            /// 左深木の出力順（先頭走査の自然順を引き継ぐ）。
            /// 先頭が実際に走査のときだけ意味がある（マージ結合は左が `Scan` のときだけ実行される）。
            Ordered: string list option
            /// 左の入力が走査か（結合を重ねた後はfalse）。
            ScanInput: bool
            Order: int list
        }

    /// maskに含まれるテーブル名と初期集合の和集合を返す。
    let private joinedOf (itemArray: JoinOrderItem array) (initialJoined: Set<string>) (mask: int) =
        let names =
            itemArray
            |> Array.indexed
            |> Array.choose (fun (i, item) -> if mask &&& (1 <<< i) <> 0 then Some item.Name else None)
            |> Array.toList

        Set.union initialJoined (Set.ofList names)

    /// ハッシュ結合にできる辺があるか。
    let private hasHashableOf (applicable: JoinOrderEdge list) = applicable |> List.exists _.Hashable

    /// スピル量から追加コストを求める。
    let private spillPenaltyOf (buildRows: float) (buildRowBytes: float) (workMemBytes: float) =
        let spilled = CostModel.spilledBuildRows buildRows buildRowBytes workMemBytes

        if spilled <= 0.0 then
            0.0
        else
            spilled * SpillPenaltyPerRow
            + float SpillRun.Partitions * SpillPenaltyPerPartition

    /// ハッシュ結合のコスト（build/probeとスピル量）。
    let private hashTransitionCost
        (rows: float)
        (rowBytes: float)
        (workMemBytes: float)
        (item: JoinOrderItem)
        (newRows: float)
        =
        let buildRows = min rows item.Rows
        let probeRows = max rows item.Rows
        let buildRowBytes = if rows < item.Rows then rowBytes else item.RowBytes

        buildRows
        + probeRows
        + newRows
        + BuildProbeCostFactor * buildRows
        + spillPenaltyOf buildRows buildRowBytes workMemBytes

    /// 両側の自然順が結合キーで揃っているときの、結合後の出力順。
    let private mergeKeyOrder (ordered: string list option) (item: JoinOrderItem) (applicable: JoinOrderEdge list) =
        let keyPairs =
            applicable
            |> List.choose (fun e ->
                e.KeyColumns
                |> Map.tryFind item.Name
                |> Option.bind (fun rightCol ->
                    e.KeyColumns
                    |> Map.tryPick (fun name col -> if name <> item.Name then Some(col, rightCol) else None)))

        JoinStrategy.mergeKeyOrderFor ordered item.NaturalOrder keyPairs
        |> Option.map (fun aligned -> aligned.LeftKeys)

    /// マージ結合の候補（左が走査でキー順が揃うときだけ）。
    let private mergeTransitionVariant
        (rows: float)
        (ordered: string list option)
        (applicable: JoinOrderEdge list)
        (item: JoinOrderItem)
        (newRows: float)
        (leftIsScan: bool)
        =
        if leftIsScan then
            mergeKeyOrder ordered item applicable
            |> Option.map (fun keyOrder -> rows + item.Rows + newRows, Some keyOrder)
        else
            None

    /// 索引候補のLookup情報を作る。
    let private lookupCandidatesOf (item: JoinOrderItem) =
        item.Indexes
        |> List.map (fun index ->
            {
                Lookup =
                    if index.IndexName = PrimaryKeyIndexName then
                        JoinLookup.PrimaryKey
                    else
                        JoinLookup.Index index.IndexName
                Columns = index.IndexColumns
                PrefixNDV = index.PrefixNDV
            })

    /// 選んだLookupに対応する索引を引く。
    let private indexOfLookup (item: JoinOrderItem) (lookup: JoinLookup) =
        item.Indexes
        |> List.tryFind (fun index ->
            match lookup with
            | JoinLookup.PrimaryKey -> index.IndexName = PrimaryKeyIndexName
            | JoinLookup.Index n -> SqlName.equal index.IndexName n)

    /// 右テーブルを索引で引ける結合辺のうち、最も選択性の高い索引を選ぶ。
    let private bestIndexFor (item: JoinOrderItem) (applicable: JoinOrderEdge list) =
        let keyColumns =
            applicable |> List.choose (fun edge -> edge.KeyColumns |> Map.tryFind item.Name)

        if List.isEmpty keyColumns then
            None
        else
            JoinStrategy.joinLookupFor (lookupCandidatesOf item) keyColumns
            |> Option.bind (fun (lookup, _) -> indexOfLookup item lookup)

    /// 索引の一意性からprobe重みを返す。
    let private probeWeightOf (index: JoinOrderIndex) =
        if index.Unique then
            UniqueProbeWeight
        else
            NonUniqueProbeWeight

    /// 索引入れ子ループの候補（外側が小さく索引が引けるときだけ）。
    let private inlTransitionVariant
        (rows: float)
        (ordered: string list option)
        (applicable: JoinOrderEdge list)
        (item: JoinOrderItem)
        (newRows: float)
        =
        if item.Lookupable && rows <= JoinStrategy.InlMaxOuterRows then
            bestIndexFor item applicable
            |> Option.map (fun index -> rows * probeWeightOf index + newRows, ordered)
        else
            None

    /// 1テーブル追加時の(コスト, 結合後の出力順)の候補。
    /// ハッシュ・INL・マージはそれぞれ出力順が違うので、すべて候補にする。
    let private transitionVariants
        (rows: float)
        (rowBytes: float)
        (leftIsScan: bool)
        (ordered: string list option)
        (workMemBytes: float)
        (applicable: JoinOrderEdge list)
        (item: JoinOrderItem)
        (newRows: float)
        =
        if List.isEmpty applicable || not (hasHashableOf applicable) then
            [ (rows * item.Rows + newRows, None) ]
        else
            let hashDelta = hashTransitionCost rows rowBytes workMemBytes item newRows

            let mergeVariant =
                mergeTransitionVariant rows ordered applicable item newRows leftIsScan

            let inlVariant = inlTransitionVariant rows ordered applicable item newRows
            [ (hashDelta, None) ] @ Option.toList mergeVariant @ Option.toList inlVariant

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

    /// 追加するテーブルに接する結合述語（既に結合済みの側だけ数える）。
    let private applicableEdges (edges: JoinOrderEdge list) (joined: Set<string>) (name: string) =
        edges
        |> List.filter (fun e -> Set.contains name e.Refs && not (Set.isEmpty (Set.intersect e.Refs joined)))

    /// 辺の選択性（未設定は0.1）。
    let private selectivityOf (edge: JoinOrderEdge) =
        edge.Selectivity |> Option.defaultValue CostSelectivity.DefaultSelectivity

    /// 選択性を掛けて行数を求める（0行は0、それ以外は最低1行）。
    let private rowsAfterSelectivity (baseRows: float) (edges: JoinOrderEdge list) =
        let product = edges |> List.fold (fun acc e -> acc * selectivityOf e) baseRows
        if product <= 0.0 then 0.0 else max 1.0 product

    /// テーブルを1つ追加した後の中間行数。
    /// 選択性が分からない辺は0.1を使う。0行の入力は0のまま返す。
    let private nextRows (edges: JoinOrderEdge list) (joined: Set<string>) (joinedRows: float) (item: JoinOrderItem) =
        let applicable = applicableEdges edges joined item.Name

        if List.isEmpty applicable then
            joinedRows * item.Rows
        else
            rowsAfterSelectivity (joinedRows * item.Rows) applicable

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
            let applicable = applicableEdges edges joined item.Name
            let newRows = nextRows edges joined state.Rows item

            transitionVariants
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
    let private dpCore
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

    /// 先頭テーブルから初期状態を作る。
    let private firstStateOf (f: int) (item: JoinOrderItem) =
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
            f, dpCore itemArray edges workMemBytes (Set.singleton item.Name) (1 <<< f) (firstStateOf f item))

    /// 左右にまたがる結合辺。
    let private crossingEdgesOf (edges: JoinOrderEdge list) (leftNames: Set<string>) (rightNames: Set<string>) =
        edges
        |> List.filter (fun e ->
            not (Set.isEmpty (Set.intersect e.Refs leftNames))
            && not (Set.isEmpty (Set.intersect e.Refs rightNames))
            && Set.isSubset e.Refs (Set.union leftNames rightNames))

    /// 分割後の行数を求める。
    let private splitRowsOf (crossing: JoinOrderEdge list) (lRows: float) (rRows: float) =
        rowsAfterSelectivity (lRows * rRows) crossing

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
        + BuildProbeCostFactor * buildRows
        + spillPenaltyOf buildRows buildRowBytes workMemBytes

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

    /// 左深の順序から木を組み立てる。
    let private treeOfOrder (itemArray: JoinOrderItem array) (order: int list) =
        order
        |> List.map (fun i -> JoinOrderTree.Leaf itemArray.[i].Name)
        |> List.reduce (fun l r -> JoinOrderTree.Branch(l, r))

    /// 最良状態から木を作る。
    let private treeOfBestOf
        (itemArray: JoinOrderItem array)
        (perFirst: (int * Map<int, PlanState list>) array)
        (mask: int)
        =
        bestOf perFirst mask
        |> Option.map (fun (_, state) -> treeOfOrder itemArray state.Order)

    /// 分割と左深のうち安い方の木を選ぶ。
    let private chooseBushyTree
        (itemArray: JoinOrderItem array)
        (perFirst: (int * Map<int, PlanState list>) array)
        (full: int)
        =
        function
        | Some(splitCostValue, lState, rState) ->
            match bestOf perFirst full with
            | Some(leftDeepCost, leftDeepState) when leftDeepCost <= splitCostValue ->
                Some(treeOfOrder itemArray leftDeepState.Order)
            | _ -> Some(JoinOrderTree.Branch(treeOfOrder itemArray lState.Order, treeOfOrder itemArray rState.Order))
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
        |> List.minBy (fun item -> nextRows edges joined joinedRows item, item.Position)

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
            let rows = nextRows edges joined joinedRows item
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
