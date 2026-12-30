// ===========================================================================
// JoinStrategy — 結合キーと結合アルゴリズムの選択（公開入口とアルゴリズム選択）。
// 依存: CostRows / Expr / JoinStrategyInl / JoinStrategyKeys / JoinStrategyLookup / JoinStrategyMerge / Logical / Predicate / Schema / TableSchema / TableStats
// ===========================================================================

namespace RykDb.Core

module internal JoinStrategy =
    /// インデックス入れ子ループを選ぶ外側推定行数の上限。
    /// 計画側（JoinOrder / JoinPlan）と実行側で同じ値を使う。
    [<Literal>]
    let InlMaxOuterRows = 32.0

    /// INLが使えないときのマージ/ハッシュ選択。
    let private joinFallbackOf
        (tableOf: string -> TableSchema option)
        (leftTree: Logical)
        (rightTree: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (keys: JoinKeys)
        =
        match JoinStrategyMerge.joinMergeKeys tableOf leftTree rightTree leftSchema rightSchema keys with
        | Some aligned -> JoinAlgorithm.MergeJoin, Some aligned, None
        | None -> JoinAlgorithm.HashJoin, Some keys, None

    /// 結合アルゴリズムを選ぶ共通処理。
    /// `mixed` がtrueなら型が違っても比較可能な等値キーを認め、ハッシュ結合だけにする
    /// （索引キーは型タグ付きで符号化するのでINLには使えない）。
    let private chooseJoinAlgorithmCore
        (mixed: bool)
        (statsOf: string -> TableStats option)
        (tableOf: string -> TableSchema option)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (rightTable: TableSchema option)
        (leftTree: Logical)
        (rightTree: Logical)
        (on: Expr)
        =
        let keyPairs =
            if mixed then
                JoinStrategyKeys.joinKeyPairsComparable leftSchema rightSchema on
            else
                JoinStrategyKeys.joinKeyPairs leftSchema rightSchema on

        match keyPairs with
        | Some keys when mixed -> JoinAlgorithm.HashJoin, Some keys, None
        | Some keys ->
            match JoinStrategyInl.inlLookupOf statsOf rightSchema rightTable rightTree keys with
            | Some(target, leftIndices, rightPreds) when CostRows.estimateRowsWith statsOf leftTree <= InlMaxOuterRows ->
                let residual = Option.toList keys.Residual @ rightPreds |> Predicate.joinConjuncts
                JoinAlgorithm.IndexNestedLoop target, Some { keys with Residual = residual }, Some leftIndices
            | _ -> joinFallbackOf tableOf leftTree rightTree leftSchema rightSchema keys
        | None ->
            if mixed then
                JoinAlgorithm.NestedLoop, None, None
            else
                match JoinStrategyKeys.joinKeyPairsHashNormalized leftSchema rightSchema on with
                | Some keys -> JoinAlgorithm.HashJoin, Some keys, None
                | None -> JoinAlgorithm.NestedLoop, None, None

    /// 結合アルゴリズムを選ぶ。
    /// - 等値キーなし: 入れ子ループ
    /// - 左が小さい（上限32行）かつ右を主キー / 索引の前置で引ける: インデックス入れ子ループ
    ///   （右の `Filter` の述語と、走査が吸収した等値をresidualとして評価する）
    /// - 両入力が結合キー順に走査できる: マージ結合
    /// - それ以外の等値結合: ハッシュ結合
    let chooseJoinAlgorithmWith = chooseJoinAlgorithmCore false

    /// セミ/アンチ結合のアルゴリズムを選ぶ。
    /// 型が違っても比較可能な等値ならキーにする（キーの等値は `keyNormalize` で判定する）。
    let chooseSemiAntiAlgorithmWith = chooseJoinAlgorithmCore true
