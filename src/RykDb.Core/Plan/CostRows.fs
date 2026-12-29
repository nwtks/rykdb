// ===========================================================================
// CostRows — 統計からの論理木の行数見積り（作業スタックの畳み込みと公開入口）。
// 依存: CostJoin / CostModel / CostPredicate / CostRowsContext / CostRowsScan / CostSelectivity / ExecContext / Logical
// ===========================================================================

namespace RykDb.Core

module internal CostRows =
    /// セミ / アンチ結合の一致率の見積り。
    type private SemiJoinEstimate =
        /// 左行のうち一致する割合（等値結合の選択性）。
        | MatchedFraction of float option
        /// 1組の行ペアがONを満たす確率（内側の行数から少なくとも1回一致する確率へ変換する）。
        | PairProbability of float

    /// 見積りの作業項目（明示スタック。「深さ優先の後置評価」を末尾再帰で回す）。
    type private EstimateWork =
        | Visit of Logical
        /// 内側の文脈（派生テーブル・集合演算の枝）の統計で部分木を評価する。
        | VisitInContext of ExecContext * Logical
        /// 内側の文脈から外側の統計取得関数へ戻す。
        | RestoreContext of (string -> TableStats option)
        | ApplyFilter of Expr
        /// 結合の適用（結合の種類・等値選択性・等値キーを持つか）。
        /// 等値キーが無い結合は直積として `左 * 右` で見積る。
        | ApplyJoin of JoinKind * float option * bool
        /// セミ / アンチ結合の適用（アンチならtrue, 一致率の見積り）。
        | ApplySemiJoin of bool * SemiJoinEstimate
        /// 集合演算の適用（演算の種類・枝の数・枝ごとの異なり行数の上限）。
        | ApplySetOp of SetOperationKind * int * float option list
        /// GROUP BYの出力行数（子の行数からグループ数を見積る）。
        | ApplyGroupBy of Expr list
        /// DISTINCTの出力行数（子の行数から異なり行数を見積る）。
        | ApplyDistinct of Logical

    /// ONに異なるテーブルを参照する等値があるか。
    /// 無い場合は直積（または非等値の入れ子ループ）として見積る。
    let private hasJoinEquality (on: Expr) =
        not (List.isEmpty (CostJoin.joinGroupsOf on))

    /// JOINの子と選択性の作業項目。
    /// 等値キーが無いINNER / LEFTは行ペアの一致確率（非等値）で見積る。
    let private joinWorkOf
        (statsOf: string -> TableStats option)
        (kind: JoinKind)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let statsOfOn = CostRowsContext.statsOfWithDerived statsOf right

        let selectivity =
            match CostJoin.joinSelectivity statsOfOn on with
            | Some selectivity -> Some selectivity
            | None ->
                match kind with
                | JoinKind.Inner
                | JoinKind.Left -> CostJoin.pairSelectivityOf statsOfOn on
                | JoinKind.Cross -> None

        [ Visit left; Visit right; ApplyJoin(kind, selectivity, hasJoinEquality on) ]

    /// セミ/アンチの一致率見積り（等値 → 行ペア確率 → 不明）。
    let private semiEstimateOf (statsOf: string -> TableStats option) (on: Expr) =
        match CostJoin.joinSelectivity statsOf on with
        | Some selectivity -> MatchedFraction(Some selectivity)
        | None ->
            match CostJoin.pairSelectivityOf statsOf on with
            | Some probability -> PairProbability probability
            | None -> MatchedFraction None

    /// セミ/アンチ結合の子と選択性の作業項目。
    /// 等値キーがあれば一致率、無ければ行ペアの一致確率を使う。
    /// ONは外側の列と内側（Derived）の列を参照する。内側の別名は右部分木の文脈でしか
    /// 解決できないため、外側で見つからなければ内側の統計へ回す。
    let private semiJoinWorkOf
        (statsOf: string -> TableStats option)
        (isAnti: bool)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let statsOfOn = CostRowsContext.statsOfWithDerived statsOf right
        let estimate = semiEstimateOf statsOfOn on
        [ Visit left; Visit right; ApplySemiJoin(isAnti, estimate) ]

    /// 集合演算の枝と合計の作業項目。
    let private setOpWorkOf (kind: SetOperationKind) (branches: PlannedQuery list) =
        let bounds =
            branches
            |> List.map (fun (branch: PlannedQuery) ->
                CostModel.distinctBoundOf (fun name -> ExecContext.statsOf name branch.Context) branch.Tree)

        branches
        |> List.map (fun (branch: PlannedQuery) -> VisitInContext(branch.Context, branch.Tree))
        |> fun work -> work @ [ ApplySetOp(kind, branches.Length, bounds) ]

    /// 論理ノードを1段展開し、更新後の値スタックと追加する作業項目を返す。
    let private visitNode (statsOf: string -> TableStats option) (values: float list) =
        function
        | Logical.Filter(predicate, child) -> values, [ Visit child; ApplyFilter predicate ]
        | Logical.Limit(_, n, _) when n >= 0 -> float n :: values, []
        | Logical.Limit(_, _, child)
        | Logical.Project(_, child)
        | Logical.Sort(_, child)
        | Logical.Having(_, _, _, child) -> values, [ Visit child ]
        | Logical.Distinct child -> values, [ Visit child; ApplyDistinct child ]
        | Logical.Aggregate(groupBy, _, _) when List.isEmpty groupBy -> 1.0 :: values, []
        | Logical.Aggregate(groupBy, _, child) -> values, [ Visit child; ApplyGroupBy groupBy ]
        | Logical.Join(kind, _, on, left, right) -> values, joinWorkOf statsOf kind on left right
        | Logical.SemiJoin(on, left, right) -> values, semiJoinWorkOf statsOf false on left right
        | Logical.AntiJoin(on, left, right) -> values, semiJoinWorkOf statsOf true on left right
        | Logical.MarkJoin(_, _, _, _, left, _) -> values, [ Visit left ]
        | Logical.Derived plan -> values, [ VisitInContext(plan.Context, plan.Tree) ]
        | Logical.SetOp(kind, branches) -> values, setOpWorkOf kind branches
        | leaf -> CostRowsScan.estimateBaseRows statsOf leaf :: values, []

    /// フィルタの選択性を値スタックへ適用する（値が無ければ1を積む）。
    /// 非定数述語の選択性が0でも、入力が1行以上なら下限1行にする
    /// （標本統計の最大値より上の範囲などで0行を結合全体へ伝播させない）。
    let private applyFilterValues (statsOf: string -> TableStats option) (predicate: Expr) =
        function
        | v :: tail ->
            let selectivity = CostSelectivity.filterSelectivity statsOf predicate

            let filtered =
                if v <= 0.0 then
                    0.0
                elif selectivity > 0.0 then
                    max 1.0 (v * selectivity)
                else
                    match CostPredicate.constantTruthSelectivity predicate with
                    | Some _ -> 0.0
                    | None -> 1.0

            filtered :: tail
        | [] -> [ 1.0 ]

    /// 結合の行数を値スタックへ適用する（値が足りなければinfinity）。
    /// 等値選択性が無いINNER結合は直積、LEFTは左行以上（NULL拡張）として見積る。
    let private applyJoinValues (kind: JoinKind) (selectivity: float option) (hasEquality: bool) =
        function
        | r :: l :: tail ->
            let product = if l <= 0.0 || r <= 0.0 then 0.0 else l * r

            let innerRows =
                match selectivity with
                | Some sel when System.Double.IsFinite l && System.Double.IsFinite r ->
                    if l <= 0.0 || r <= 0.0 then 0.0 else max 1.0 (l * r * sel)
                | _ when not hasEquality -> product
                | _ -> min l r

            let joined =
                match kind with
                | JoinKind.Left ->
                    if System.Double.IsFinite l then
                        max l innerRows
                    else
                        innerRows
                | JoinKind.Cross -> product
                | JoinKind.Inner -> innerRows

            joined :: tail
        | values -> System.Double.PositiveInfinity :: values

    /// セミ / アンチ結合の行数を値スタックへ適用する（値が足りなければinfinity）。
    /// 一致率が不明なときは既定の一致率（0.1）を使い、アンチを0行にしない。
    /// 行ペアの一致確率は、内側の行数で「少なくとも1回一致する」確率へ変換する。
    let private applySemiJoinValues (isAnti: bool) (estimate: SemiJoinEstimate) =
        function
        | r :: l :: tail ->
            let matched =
                if System.Double.IsFinite l && System.Double.IsFinite r then
                    if l <= 0.0 || r <= 0.0 then
                        0.0
                    else
                        match estimate with
                        | MatchedFraction(Some sel) -> min l (max 0.0 (l * sel))
                        | MatchedFraction None -> l * CostPredicate.DefaultSelectivity
                        | PairProbability probability ->
                            let probability = max 0.0 (min 1.0 probability)
                            let matchedFraction = 1.0 - System.Math.Pow(1.0 - probability, r)
                            min l (max 0.0 (l * matchedFraction))
                elif System.Double.IsFinite l then
                    l * CostPredicate.DefaultSelectivity
                else
                    System.Double.PositiveInfinity

            let rows = if isAnti then max 0.0 (l - matched) else matched
            let rows = if isAnti && l > 0.0 then max 1.0 rows else rows
            rows :: tail
        | values -> System.Double.PositiveInfinity :: values

    /// 集合演算の行数（枝の行数と異なり上限から）。
    /// `effective` は呼び出し側で枝数ぶんに揃えている。空のときは0行とする。
    let private setOpRowsOf (kind: SetOperationKind) (n: int) (taken: float list) (effective: float list) =
        match kind with
        | SetOperationKind.UnionAll -> List.sum taken
        | SetOperationKind.Union -> min (List.sum taken) (List.sum effective)
        | SetOperationKind.Intersect ->
            match effective with
            | [] -> 0.0
            | _ -> List.min effective
        | SetOperationKind.Except ->
            match List.tryLast effective with
            | Some left ->
                let right = effective |> List.take (n - 1) |> List.sum
                max 0.0 (left - right)
            | None -> 0.0

    /// 集合演算の行数を値スタックへ適用する。
    /// UNION ALL は合計。UNION / INTERSECT / EXCEPT は枝ごとの異なり行数の上限で重複除去を見積る。
    let private applySetOpValues (kind: SetOperationKind) (n: int) (bounds: float option list) (values: float list) =
        if n <= 0 then
            0.0 :: values
        else
            let taken, remaining = List.splitAt n values

            if List.length taken <> n then
                System.Double.PositiveInfinity :: values
            else
                let effective =
                    if List.length bounds = n then
                        List.map2
                            (fun rows bound ->
                                match bound with
                                | Some b -> min rows b
                                | None -> rows)
                            taken
                            (List.rev bounds)
                    else
                        taken

                let rows = setOpRowsOf kind n taken effective
                rows :: remaining

    /// GROUP BYの出力行数を値スタックへ適用する。
    /// GROUP BY列のNDVが揃っているときだけ、子の行数をグループ数で上限化する。
    let private applyGroupByValues (statsOf: string -> TableStats option) (groupBy: Expr list) =
        function
        | v :: tail ->
            let rows =
                if v <= 0.0 then
                    0.0
                else
                    match CostModel.ndvProductOfExprs statsOf groupBy with
                    | Some groups -> max 1.0 (min v groups)
                    | None -> v

            rows :: tail
        | [] -> [ 1.0 ]

    /// DISTINCTの出力行数を値スタックへ適用する。
    /// 射影の式またはテーブル全列のNDVが揃っているときだけ上限化する。
    let private applyDistinctValues (statsOf: string -> TableStats option) (child: Logical) =
        function
        | v :: tail ->
            let rows =
                if v <= 0.0 then
                    0.0
                else
                    match CostModel.distinctBoundOfNode statsOf child with
                    | Some n -> max 1.0 (min v n)
                    | None -> v

            rows :: tail
        | [] -> [ 1.0 ]

    /// 値スタックの先頭を最終見積りとする。
    let private finalValueOf =
        function
        | v :: _ -> v
        | [] -> System.Double.PositiveInfinity

    /// 見積りの作業項目を末尾再帰で畳み込む。
    /// 派生テーブル・集合演算の枝は `VisitInContext` を積んで文脈を切り替える。
    /// 文脈の引き直しを呼び出しではなく作業項目にしたので自己再帰だけになり、
    /// すべての再帰呼び出しが末尾位置になる。
    /// 作業項目を末尾再帰で畳み、論理木の推定行数を求める。
    [<TailCall>]
    let rec private estimateRowsLoop (statsOf: string -> TableStats option) (values: float list) =
        function
        | [] -> finalValueOf values
        | Visit node :: rest ->
            let values, work = visitNode statsOf values node
            estimateRowsLoop statsOf values (work @ rest)
        | VisitInContext(ctx, tree) :: rest ->
            estimateRowsLoop (CostRowsContext.statsOfContext ctx) values (Visit tree :: RestoreContext statsOf :: rest)
        | RestoreContext outer :: rest -> estimateRowsLoop outer values rest
        | ApplyFilter predicate :: rest -> estimateRowsLoop statsOf (applyFilterValues statsOf predicate values) rest
        | ApplyJoin(kind, selectivity, hasEquality) :: rest ->
            estimateRowsLoop statsOf (applyJoinValues kind selectivity hasEquality values) rest
        | ApplySemiJoin(isAnti, estimate) :: rest ->
            estimateRowsLoop statsOf (applySemiJoinValues isAnti estimate values) rest
        | ApplySetOp(kind, n, bounds) :: rest -> estimateRowsLoop statsOf (applySetOpValues kind n bounds values) rest
        | ApplyGroupBy groupBy :: rest -> estimateRowsLoop statsOf (applyGroupByValues statsOf groupBy values) rest
        | ApplyDistinct child :: rest -> estimateRowsLoop statsOf (applyDistinctValues statsOf child values) rest

    /// 統計から論理木の出力行数を見積る。
    let estimateRowsWith (statsOf: string -> TableStats option) (tree: Logical) =
        estimateRowsLoop statsOf [] [ Visit tree ]
