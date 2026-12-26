// ===========================================================================
// CostRows — 統計からの行数見積り（走査・論理木の畳み込み）。
// 依存: CostModel / CostSelectivity / ExecContext / Logical / ScanMethod / SqlLiteral / SqlName / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal CostRows =
    /// 統計が無い索引引きの基本行数。
    [<Literal>]
    let private IndexLookupBaseRows = 2.0

    /// 統計が無い範囲走査の基本行数。
    [<Literal>]
    let private RangeScanBaseRows = 100.0

    /// 統計が無い全表走査の基本行数。
    [<Literal>]
    let private SeqScanBaseRows = 1000.0

    /// 統計がある索引引きで使う行数の除数。
    [<Literal>]
    let private IndexLookupRowsDivisor = 10.0

    /// 統計付きの列NDV。
    let private ndvOfName (stats: TableStats) (name: string) =
        stats.Columns
        |> List.tryFind (fun c -> SqlName.equal c.Name name)
        |> Option.map _.NDV

    /// 索引のprefix NDVから選択性を求める。
    let private estimateIndexSelectivity (stats: TableStats) (indexName: string) (count: int) =
        stats.Indexes
        |> List.tryFind (fun index -> SqlName.equal index.Name indexName)
        |> Option.bind (fun index ->
            if count <= 0 || count > index.Columns.Length then
                None
            else
                match index.PrefixNDV |> List.tryItem (count - 1) with
                | Some ndv when ndv > 0L -> Some(1.0 / float ndv)
                | _ ->
                    let prefix = List.truncate count index.Columns
                    let selectivities = prefix |> List.map (ndvOfName stats)

                    if selectivities |> List.exists Option.isNone then
                        None
                    else
                        selectivities
                        |> List.choose id
                        |> List.fold (fun acc n -> if n > 0L then acc * (1.0 / float n) else acc) 1.0
                        |> Some)

    /// 行数の見積り。
    /// 選択性を行数へ適用する（下限1行）。
    /// 統計が無ければ従来の定数だけを使う。
    /// 結合順の決定（`PlanBuilder`）とインデックス入れ子ループの判断（`chooseJoinAlgorithm`）で同じ値を使う。
    /// 上限なし・未知は `infinity`。
    /// <remarks>
    /// 基本値は走査方法だけで決め、`Filter` は述語の選択性、`Limit` は件数で見積もる。
    /// 統計があるときは走査の基数を実測行数にし、等値結合を `1 / max(NDV_l, NDV_r)` で見積もる。
    /// 等値選択性が不明な等値結合は左右の小さい方、等値キーが無い結合は直積として見積もる。
    /// </remarks>
    let private scaledRows (rows: float) (selectivity: float) =
        if rows <= 0.0 then 0.0 else max 1.0 (rows * selectivity)

    /// 索引先頭列のMCVから行数を引く（単一値の等値だけ）。
    let private indexMcvRowsOf (stats: TableStats) (indexName: string) (values: SqlValue array) =
        if values.Length <> 1 then
            None
        else
            stats.Indexes
            |> List.tryFind (fun index -> SqlName.equal index.Name indexName)
            |> Option.bind (fun index -> index.Columns |> List.tryHead)
            |> Option.bind (fun name -> stats.Columns |> List.tryFind (fun column -> SqlName.equal column.Name name))
            |> Option.bind (fun column ->
                column.Mcv
                |> List.tryFind (fun (value, _) -> value = SqlLiteral.toSqlLiteral values.[0])
                |> Option.map (snd >> float))

    /// 統計がある索引引きの行数（単一列の等値はMCVを優先する）。
    let private indexLookupRowsOf (rows: float) (stats: TableStats) (indexName: string) (values: SqlValue array) =
        if rows <= 0.0 then
            0.0
        else
            let ndvRows =
                match estimateIndexSelectivity stats indexName values.Length with
                | Some selectivity -> scaledRows rows selectivity
                | None -> max 1.0 (rows / IndexLookupRowsDivisor)

            let mcvRows = indexMcvRowsOf stats indexName values

            match mcvRows with
            | Some n when n > 0.0 -> max 1.0 (min rows n)
            | _ -> ndvRows

    /// 複合主キーの前置等値の行数。
    /// `ANALYZE` が主キーprefix NDVを保存していればそれを使い、
    /// 無ければ前置列の NDV の積で割る（統計が欠けた列は 1/10 で穴埋めする）。
    let pkPrefixRowsOf (rows: float) (stats: TableStats) (columns: string list) =
        if rows <= 0.0 || List.isEmpty columns then
            0.0
        else
            match stats.PrimaryKeyPrefixNDV |> List.tryItem (columns.Length - 1) with
            | Some ndv when ndv > 0L -> max 1.0 (rows / float ndv)
            | _ ->
                let selectivity =
                    columns
                    |> List.fold
                        (fun acc name ->
                            match stats.Columns |> List.tryFind (fun c -> SqlName.equal c.Name name) with
                            | Some column when column.NDV > 0L -> acc / float column.NDV
                            | _ -> acc * CostSelectivity.DefaultSelectivity)
                        1.0

                max 1.0 (rows * selectivity)

    /// 前置部分（範囲列より前）の行数。前置が空なら全体の行数。
    let private prefixRowsOf (rows: float) (stats: TableStats) (columns: string list) =
        let prefix = List.take (max 0 (columns.Length - 1)) columns

        if List.isEmpty prefix then
            rows
        else
            pkPrefixRowsOf rows stats prefix

    /// 前置範囲の境界値を数値として取り出す。
    /// 配列長が列数と一致しない（前置だけの上限など）場合はNone。
    let private boundNumeric (width: int) (values: SqlValue array) =
        if values.Length = width then
            SqlValueCompare.asNumeric values.[values.Length - 1] |> Option.map float
        else
            None

    /// 上下界から生の範囲割合を求める（ヒストグラム優先、無ければmin/max線形補間）。
    let private rawRangeFractionOf (stats: TableStats) (column: ColumnStats) (lo: float option) (hi: float option) =
        match lo, hi with
        | Some l, Some h ->
            match CostSelectivity.histogramCdf stats column h, CostSelectivity.histogramCdf stats column l with
            | Some hc, Some lc -> hc - lc
            | _ ->
                match column.Min, column.Max with
                | Some mn, Some mx when mx > mn -> (h - l) / (mx - mn)
                | _ -> CostSelectivity.RangeSelectivity
        | Some l, None ->
            match CostSelectivity.histogramCdf stats column l with
            | Some lc -> 1.0 - lc
            | None ->
                match column.Min, column.Max with
                | Some mn, Some mx when mx > mn -> (mx - l) / (mx - mn)
                | _ -> CostSelectivity.RangeSelectivity
        | None, Some h ->
            match CostSelectivity.histogramCdf stats column h with
            | Some hc -> hc
            | None ->
                match column.Min, column.Max with
                | Some mn, Some mx when mx > mn -> (h - mn) / (mx - mn)
                | _ -> CostSelectivity.RangeSelectivity
        | None, None -> 1.0

    /// 範囲列の値が [lo, hi] に入る割合。
    /// ヒストグラム → min/max 線形補間 → 既定値（1/3）の順で見積もり、0にはしない。
    let private rangeFractionOf (stats: TableStats) (column: ColumnStats) (lo: float option) (hi: float option) =
        let raw = rawRangeFractionOf stats column lo hi
        let floor = if column.NDV > 0L then 1.0 / float column.NDV else 0.0
        max 0.0 (min 1.0 (raw + floor))

    /// 複合主キーの前置範囲の行数（前置部分の行数 × 範囲列の割合）。
    let private pkPrefixRangeRowsOf
        (rows: float)
        (stats: TableStats)
        (columns: string list)
        (lower: SqlValue array)
        (upper: SqlValue array option)
        =
        let prefixRows = prefixRowsOf rows stats columns

        let fraction =
            match List.tryLast columns with
            | Some name ->
                match stats.Columns |> List.tryFind (fun c -> SqlName.equal c.Name name) with
                | Some column ->
                    rangeFractionOf
                        stats
                        column
                        (boundNumeric columns.Length lower)
                        (upper |> Option.bind (boundNumeric columns.Length))
                | None -> CostSelectivity.RangeSelectivity
            | None -> CostSelectivity.RangeSelectivity

        max 1.0 (prefixRows * fraction)

    /// 統計がある走査の基本行数。
    let private scanRowsWithStatsOf (stats: TableStats) =
        let rows = float stats.RowCount

        function
        | ScanMethod.PkLookup _ -> 1.0
        | ScanMethod.PkPrefixScan(columns, _) -> pkPrefixRowsOf rows stats columns
        | ScanMethod.PkPrefixRangeScan(columns, lower, upper) -> pkPrefixRangeRowsOf rows stats columns lower upper
        | ScanMethod.PkPrefixInLookup(columns, keys) ->
            let prefixRows = prefixRowsOf rows stats columns
            let perKey = pkPrefixRowsOf rows stats columns
            min prefixRows (max 1.0 (float keys.Length * perKey))
        | ScanMethod.PkInLookup keys ->
            if rows <= 0.0 then
                0.0
            else
                min rows (max 1.0 (float keys.Length))
        | ScanMethod.IndexLookup(indexName, values) -> indexLookupRowsOf rows stats indexName values
        | ScanMethod.IndexInLookup(indexName, keys) ->
            if rows <= 0.0 then
                0.0
            else
                keys
                |> Array.sumBy (fun values -> indexLookupRowsOf rows stats indexName values)
                |> min rows
        | ScanMethod.RangeScan _
        | ScanMethod.RangeScanDesc _
        | ScanMethod.IndexRangeScan _
        | ScanMethod.IndexRangeScanDesc _ -> rows
        | ScanMethod.SeqScan -> rows

    /// 統計が無い走査の基本行数。
    let private scanRowsWithoutStatsOf =
        function
        | ScanMethod.PkLookup _ -> 1.0
        | ScanMethod.PkPrefixScan(columns, _) -> max 1.0 (SeqScanBaseRows / float (pown 10 columns.Length))
        | ScanMethod.PkPrefixRangeScan(columns, _, _) ->
            if columns.Length <= 1 then
                RangeScanBaseRows
            else
                max 1.0 (SeqScanBaseRows / float (pown 10 (columns.Length - 1)))
        | ScanMethod.PkPrefixInLookup(columns, keys) ->
            let prefixRows =
                if columns.Length <= 1 then
                    SeqScanBaseRows
                else
                    max 1.0 (SeqScanBaseRows / float (pown 10 (columns.Length - 1)))

            max 1.0 (float keys.Length * prefixRows / 10.0)
        | ScanMethod.PkInLookup keys -> max 1.0 (float keys.Length)
        | ScanMethod.IndexLookup _ -> IndexLookupBaseRows
        | ScanMethod.IndexInLookup(_, keys) -> max 1.0 (float keys.Length * IndexLookupBaseRows)
        | ScanMethod.RangeScan _
        | ScanMethod.RangeScanDesc _
        | ScanMethod.IndexRangeScan _
        | ScanMethod.IndexRangeScanDesc _ -> RangeScanBaseRows
        | ScanMethod.SeqScan -> SeqScanBaseRows

    /// 走査ノードの基本行数を求める。
    let private estimateBaseRows (statsOf: string -> TableStats option) =
        function
        | Logical.Scan(name, method) ->
            match statsOf name with
            | Some stats -> scanRowsWithStatsOf stats method
            | None -> scanRowsWithoutStatsOf method
        | Logical.Values _ -> 1.0
        | _ -> System.Double.PositiveInfinity

    /// ONに異なるテーブルを参照する等値があるか。
    /// 無い場合は直積（または非等値の入れ子ループ）として見積る。
    let private hasJoinEquality (on: Expr) =
        not (List.isEmpty (CostSelectivity.joinGroupsOf on))

    /// 実行に影響しないラッパを剥がして走査元テーブルを探す（末尾再帰）。
    [<TailCall>]
    let rec private baseScanTableOf =
        function
        | Logical.Scan(name, _) -> Some name
        | Logical.Project(_, child)
        | Logical.Filter(_, child)
        | Logical.Sort(_, child)
        | Logical.Distinct child
        | Logical.Having(_, _, _, child)
        | Logical.Limit(_, _, child) -> baseScanTableOf child
        | _ -> None

    /// 派生テーブルの列の統計。
    /// 内側の別名（例: `d`）はどの文脈にも登録されないため、
    /// 派生計画の走査元テーブルの統計で代用する（射影が同名の列なら一致する）。
    let private derivedStatsOf (plan: PlannedQuery) (name: string) =
        match ExecContext.statsOf name plan.Context with
        | Some stats -> Some stats
        | None ->
            match baseScanTableOf plan.Tree with
            | Some baseName -> ExecContext.statsOf baseName plan.Context
            | None -> None

    /// ONを評価する統計取得関数（内側Derivedの文脈をfallbackに）。
    /// ONは外側の列と内側の列を参照するが、内側の別名は右部分木の文脈でしか
    /// 解決できないため、外側で見つからなければ内側の統計へ回す。
    let statsOfWithDerived (statsOf: string -> TableStats option) =
        function
        | Logical.Derived plan ->
            fun name ->
                match statsOf name with
                | Some stats -> Some stats
                | None -> derivedStatsOf plan name
        | _ -> statsOf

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

    /// JOINの子と選択性の作業項目。
    /// 等値キーが無いINNER / LEFTは行ペアの一致確率（非等値）で見積る。
    let private joinWorkOf
        (statsOf: string -> TableStats option)
        (kind: JoinKind)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let statsOfOn = statsOfWithDerived statsOf right

        let selectivity =
            match CostSelectivity.joinSelectivity statsOfOn on with
            | Some selectivity -> Some selectivity
            | None ->
                match kind with
                | JoinKind.Inner
                | JoinKind.Left -> CostSelectivity.pairSelectivityOf statsOfOn on
                | JoinKind.Cross -> None

        [ Visit left; Visit right; ApplyJoin(kind, selectivity, hasJoinEquality on) ]

    /// セミ/アンチの一致率見積り（等値 → 行ペア確率 → 不明）。
    let private semiEstimateOf (statsOf: string -> TableStats option) (on: Expr) =
        match CostSelectivity.joinSelectivity statsOf on with
        | Some selectivity -> MatchedFraction(Some selectivity)
        | None ->
            match CostSelectivity.pairSelectivityOf statsOf on with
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
        let statsOfOn = statsOfWithDerived statsOf right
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
        | leaf -> estimateBaseRows statsOf leaf :: values, []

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
                    match CostSelectivity.constantTruthSelectivity predicate with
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
                        | MatchedFraction None -> l * CostSelectivity.DefaultSelectivity
                        | PairProbability probability ->
                            let probability = max 0.0 (min 1.0 probability)
                            let matchedFraction = 1.0 - System.Math.Pow(1.0 - probability, r)
                            min l (max 0.0 (l * matchedFraction))
                elif System.Double.IsFinite l then
                    l * CostSelectivity.DefaultSelectivity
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
            | None -> 0.0
            | Some left ->
                let right = effective |> List.take (n - 1) |> List.sum
                max 0.0 (left - right)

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
                    let distinctRows = CostModel.distinctBoundOfNode statsOf child

                    match distinctRows with
                    | Some n -> max 1.0 (min v n)
                    | None -> v

            rows :: tail
        | [] -> [ 1.0 ]

    /// 値スタックの先頭を最終見積りとする。
    let private finalValueOf =
        function
        | v :: _ -> v
        | [] -> System.Double.PositiveInfinity

    /// 実行文脈から統計取得関数を作る。
    let private statsOfContext (ctx: ExecContext) (name: string) = ExecContext.statsOf name ctx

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
            estimateRowsLoop (statsOfContext ctx) values (Visit tree :: RestoreContext statsOf :: rest)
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
