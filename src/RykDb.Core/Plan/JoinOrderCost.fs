// ===========================================================================
// JoinOrderCost — 結合順遷移のコスト・行数見積りと索引選択。
// 依存: CostModel / CostPredicate / JoinOrderTypes / JoinStrategy / Logical / SpillRun / SqlName
// ===========================================================================

namespace RykDb.Core

module internal JoinOrderCost =
    /// スピル1行あたりの追加コスト。
    [<Literal>]
    let private SpillPenaltyPerRow = 2.0

    /// スピル時のパーティション1つあたりの固定コスト。
    [<Literal>]
    let private SpillPenaltyPerPartition = 8.0

    /// ハッシュ結合のbuild側にかかる追加コスト係数。
    [<Literal>]
    let BuildProbeCostFactor = 0.1

    /// 一意索引のprobe重み。
    [<Literal>]
    let private UniqueProbeWeight = 0.5

    /// 非一意索引のprobe重み。
    [<Literal>]
    let private NonUniqueProbeWeight = 0.8

    /// ブロック読み1回あたりの行訪問換算係数（較正用のヒューリスティック）。
    [<Literal>]
    let private BlockReadCost = 0.5

    /// 1ブロックはキャッシュされるものとして、繰り返し読みから差し引くブロック数。
    [<Literal>]
    let private CachedBlocks = 1.0

    /// 主キー引きを表す疑似索引名（実索引ではなくJoinOrderIndexの印）。
    [<Literal>]
    let PrimaryKeyIndexName = "__pk"

    /// スピル量から追加コストを求める。
    let spillPenaltyOf (buildRows: float) (buildRowBytes: float) (workMemBytes: float) =
        let spilled = CostModel.spilledBuildRows buildRows buildRowBytes workMemBytes

        if spilled <= 0.0 then
            0.0
        else
            spilled * SpillPenaltyPerRow
            + float SpillPartition.Partitions * SpillPenaltyPerPartition

    /// 推定行数からブロック数を求める。
    let blocksOf (rows: float) =
        if rows <= 0.0 || not (System.Double.IsFinite rows) then
            0.0
        else
            ceil (rows / CostModel.BlockEntries)

    /// スピルの書き出し・読み直しのブロック数。
    let spillBlocksOf (buildRows: float) (buildRowBytes: float) (workMemBytes: float) =
        blocksOf (CostModel.spilledBuildRows buildRows buildRowBytes workMemBytes * 2.0)

    /// ブロック読みを行訪問換算のコストへ変える。
    let ioCostOf (blocks: float) = blocks * BlockReadCost

    /// ハッシュ結合にできる辺があるか。
    let private hasHashableOf (applicable: JoinOrderEdge list) = applicable |> List.exists _.Hashable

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
        + ioCostOf (
            blocksOf buildRows
            + blocksOf probeRows
            + spillBlocksOf buildRows buildRowBytes workMemBytes
        )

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

        JoinStrategyMerge.mergeKeyOrderFor ordered item.NaturalOrder keyPairs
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
            |> Option.map (fun keyOrder ->
                rows + item.Rows + newRows + ioCostOf (blocksOf rows + blocksOf item.Rows), Some keyOrder)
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
            JoinStrategyLookup.joinLookupFor (lookupCandidatesOf item) keyColumns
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
            |> Option.map (fun index -> rows * probeWeightOf index + newRows + ioCostOf (blocksOf rows), ordered)
        else
            None

    /// 1テーブル追加時の(コスト, 結合後の出力順)の候補。
    /// ハッシュ・INL・マージはそれぞれ出力順が違うので、すべて候補にする。
    let transitionVariants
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
            let repeated = max 0.0 (rows - 1.0) * max 0.0 (blocksOf item.Rows - CachedBlocks)
            [ (rows * item.Rows + newRows + ioCostOf repeated, None) ]
        else
            let hashDelta = hashTransitionCost rows rowBytes workMemBytes item newRows

            let mergeVariant =
                mergeTransitionVariant rows ordered applicable item newRows leftIsScan

            let inlVariant = inlTransitionVariant rows ordered applicable item newRows
            [ (hashDelta, None) ] @ Option.toList mergeVariant @ Option.toList inlVariant

    /// 追加するテーブルに接する結合述語（既に結合済みの側だけ数える）。
    let applicableEdges (edges: JoinOrderEdge list) (joined: Set<string>) (name: string) =
        edges
        |> List.filter (fun e -> Set.contains name e.Refs && not (Set.isEmpty (Set.intersect e.Refs joined)))

    /// 辺の選択性（未設定は0.1）。
    let private selectivityOf (edge: JoinOrderEdge) =
        edge.Selectivity |> Option.defaultValue CostPredicate.DefaultSelectivity

    /// 選択性を掛けて行数を求める（0行は0、それ以外は最低1行）。
    let rowsAfterSelectivity (baseRows: float) (edges: JoinOrderEdge list) =
        let product = edges |> List.fold (fun acc e -> acc * selectivityOf e) baseRows
        if product <= 0.0 then 0.0 else max 1.0 product

    /// テーブルを1つ追加した後の中間行数。
    /// 選択性が分からない辺は0.1を使う。0行の入力は0のまま返す。
    let nextRows (edges: JoinOrderEdge list) (joined: Set<string>) (joinedRows: float) (item: JoinOrderItem) =
        let applicable = applicableEdges edges joined item.Name

        if List.isEmpty applicable then
            joinedRows * item.Rows
        else
            rowsAfterSelectivity (joinedRows * item.Rows) applicable
