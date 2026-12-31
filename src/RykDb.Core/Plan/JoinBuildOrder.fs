// ===========================================================================
// JoinBuildOrder — 結合辺、ON述語の分類、結合順戦略、緩和計画。
// 依存: Binder / CostModel / JoinBuild / JoinBuildTypes / JoinOrder / JoinStrategy
// ===========================================================================

namespace RykDb.Core

module internal JoinBuildOrder =
    /// ONを修飾する（失敗したら元の式）。
    let private qualifyOnOf (segmentSchema: Schema) (i: int) (j: JoinClause) =
        match Binder.qualify segmentSchema j.On with
        | Ok e -> i, j, Some e
        | Error _ -> i, j, Some j.On

    /// INNER JOIN区間のONを区間スキーマで修飾する（失敗したら元の式のまま使う）。
    let qualifyOns (segmentSchema: Schema) (inner: (int * JoinClause) list) =
        List.map (fun (i, j) -> qualifyOnOf segmentSchema i j) inner

    /// 等値述語から結合辺を作る。
    /// 結合キーに使えない等値（型違いなど）は選択性も既定値に任せる。
    let private edgeOf
        (edgeSelectivity: Expr -> float option)
        (refs: Set<string>, conjunct: Expr, columns: Map<string, string>, hashable: bool)
        =
        {
            Refs = refs
            Selectivity =
                if Map.isEmpty columns && not hashable then
                    None
                else
                    edgeSelectivity conjunct
            KeyColumns = columns
            Hashable = hashable
        }

    /// ONの等値述語から結合辺を作る。
    let private onEdgesOf
        (edgeSelectivity: Expr -> float option)
        (segmentSchema: Schema)
        (qualifiedOns: (int * JoinClause * Expr option) list)
        =
        qualifiedOns
        |> List.collect (fun (_, _, q) ->
            match q with
            | Some e -> JoinBuild.equiLinks segmentSchema e |> List.map (edgeOf edgeSelectivity)
            | None -> [])

    /// 結合キー相等なら列写像を、そうでなければ空写像を返す。
    let private keyColumnsOf (keySchema: Schema) (p: Expr) =
        if CostModel.isJoinKeyEquality keySchema p then
            JoinBuild.equalityColumns p
        else
            Map.empty

    /// 複数テーブルを参照するWHERE述語から結合辺を作る。
    let private whereEdgesOf
        (edgeSelectivity: Expr -> float option)
        (keySchema: Schema)
        (joinPredicates: (Set<string> * Expr) array)
        =
        joinPredicates
        |> Array.toList
        |> List.map (fun (refs, p) ->
            {
                Refs = refs
                Selectivity = edgeSelectivity p
                KeyColumns = keyColumnsOf keySchema p
                Hashable = JoinStrategyKeys.isHashableEquality keySchema p
            })

    /// 区間の結合辺。
    /// ONの等値述語と、2つ以上のテーブルを参照するWHERE述語。
    let segmentEdges
        (edgeSelectivity: Expr -> float option)
        (segmentSchema: Schema)
        (keySchema: Schema)
        (qualifiedOns: (int * JoinClause * Expr option) list)
        (joinPredicates: (Set<string> * Expr) array)
        =
        onEdgesOf edgeSelectivity segmentSchema qualifiedOns
        @ whereEdgesOf edgeSelectivity keySchema joinPredicates

    /// 昇格できるON述語を取り出す。
    let private movableOnOf (i: int) (q: Expr option) =
        q
        |> Option.bind (fun e -> JoinBuild.referencedTables e |> Option.map (fun refs -> i, refs, e))

    /// 結合に昇格できるON述語（参照テーブルが全て判明しているもの）。
    let movableOns (qualifiedOns: (int * JoinClause * Expr option) list) =
        qualifiedOns |> List.choose (fun (i, _, q) -> movableOnOf i q)

    /// 昇格できないON述語を取り出す。
    let private unmovableOnOf (i: int) (q: Expr option) =
        match q with
        | Some e when (JoinBuild.referencedTables e).IsNone -> Some(i, e)
        | _ -> None

    /// どの結合にも昇格できないON述語（実行時に結合の上のFilterで評価する）。
    let unmovableOnsOf (qualifiedOns: (int * JoinClause * Expr option) list) =
        qualifiedOns |> List.choose (fun (i, _, q) -> unmovableOnOf i q)

    /// ONの参照先が判明しているか。
    let private canReorderOnOf (q: Expr option) =
        q |> Option.forall (JoinBuild.referencedTables >> Option.isSome)

    /// ONの参照先が全て判明しているか（未修飾列・相関・曖昧列が無いか）。
    /// 判明していればONを昇格できるので結合順を並べ替えても意味が変わらない。
    /// 判明しなければONは結合の上のFilterに残るためFROM順に固定する。
    let canReorderOns (qualifiedOns: (int * JoinClause * Expr option) list) =
        qualifiedOns |> List.forall (fun (_, _, q) -> canReorderOnOf q)

    /// 走査順から初期結合順を求める。
    let private initialOrderOf (input: SegmentInput) (acc: Logical) =
        match input.Bindings with
        | first :: _ ->
            JoinBuild.bindingTableSchema first
            |> Option.bind (fun schema -> JoinBuild.scanOrderOf schema acc)
        | [] -> None

    /// 区間の結合項目を作る。
    let private joinItemsOf (input: SegmentInput) (inner: (int * JoinClause) list) =
        inner
        |> List.map (fun (i, _) ->
            JoinItem.joinItem input.StatsOf i input.Scans.[i] input.Estimates.[i] input.Bindings.[i])

    /// 戦略に応じた結合順を選ぶ。
    let private orderForStrategyOf
        (input: SegmentInput)
        (joined: Set<string>)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (estimate: float)
        (initialRowBytes: float)
        (initialOrder: string list option)
        (items: JoinOrderItem list)
        =
        match input.Ctx.JoinOrder with
        | JoinOrderStrategy.Dp -> JoinOrder.choose estimate initialRowBytes joined initialOrder workMemBytes edges items
        | JoinOrderStrategy.Greedy -> JoinOrder.greedy estimate joined edges items
        | JoinOrderStrategy.Bushy ->
            JoinOrder.choose estimate initialRowBytes joined initialOrder workMemBytes edges items

    /// JoinOrder戦略に従って順序を選ぶ。
    let private chooseOrderOf
        (input: SegmentInput)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (inner: (int * JoinClause) list)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        =
        let estimate = input.Estimate acc
        let initialRowBytes = JoinBuild.initialRowBytesOf accSchema
        let initialOrder = initialOrderOf input acc
        let items = joinItemsOf input inner
        orderForStrategyOf input joined edges workMemBytes estimate initialRowBytes initialOrder items

    /// 既定の結合順。
    /// ONを昇格できるときはJoinOrder戦略に従い、それ以外はFROM順。
    let normalOrderOf
        (input: SegmentInput)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (inner: (int * JoinClause) list)
        (canReorder: bool)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        =
        if canReorder then
            chooseOrderOf input acc accSchema joined inner edges workMemBytes
        else
            inner |> List.map (fun (i, _) -> JoinBuild.lowerName input.Bindings.[i])

    /// 先頭テーブルを固定した緩和計画の候補を求める。
    let private candidateOf allItems (workMemBytes: float) (edges: JoinOrderEdge list) (firstItem: JoinOrderItem) =
        let rest = allItems |> List.filter (fun item -> item.Name <> firstItem.Name)

        JoinOrder.selingerPlan
            firstItem.Rows
            firstItem.RowBytes
            (Set.singleton firstItem.Name)
            firstItem.NaturalOrder
            workMemBytes
            edges
            rest
        |> Option.map (fun plan -> plan.Cost, firstItem.Name :: plan.Order)

    /// 先頭テーブルを変えた緩和計画の候補。
    let private relaxedCandidatesOf (allItems: JoinOrderItem list) (workMemBytes: float) (edges: JoinOrderEdge list) =
        allItems |> List.choose (candidateOf allItems workMemBytes edges)

    /// 最良の候補の順序を選ぶ。
    let private bestOrderOf =
        function
        | [] -> None
        | candidates -> candidates |> List.minBy fst |> snd |> Some

    /// 緩和候補から最良の順序を選ぶ。
    let private relaxedResultOf (candidates: (float * string list) list) (allByName: Map<string, int>) =
        bestOrderOf candidates
        |> Option.bind (fun order ->
            order
            |> List.tryHead
            |> Option.bind (fun first -> allByName |> Map.tryFind first)
            |> Option.map (fun firstIndex -> firstIndex, order, allByName))

    /// DPの先頭テーブル固定を外した緩和計画（全てINNERのときだけ試す）。
    /// 返すのは(先頭のFROM位置, 順序, 名前 -> FROM位置)。
    let relaxedOrderOf
        (input: SegmentInput)
        (allowFirstRelax: bool)
        (inner: (int * JoinClause) list)
        (canReorder: bool)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        =
        if allowFirstRelax && input.Ctx.JoinOrder = JoinOrderStrategy.Dp && canReorder then
            let allTables = JoinBuild.allTablesOf inner
            let allByName = JoinBuild.allByNameOf input allTables
            let allItems = JoinBuild.allItemsOf input allTables
            let candidates = relaxedCandidatesOf allItems workMemBytes edges
            relaxedResultOf candidates allByName
        else
            None
