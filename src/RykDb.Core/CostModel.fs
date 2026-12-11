// ===========================================================================
// CostModel — 統計からの選択性・行数・行幅・スピル量の見積り。
// ===========================================================================

namespace RykDb.Core

module internal CostModel =
    /// 統計が無いときの既定の選択性。
    [<Literal>]
    let DefaultSelectivity = 0.1

    /// 範囲比較の既定の選択性（1/3）。
    [<Literal>]
    let private RangeSelectivity = 1.0 / 3.0

    /// 行ヘッダの管理メモリ概算（バイト）。
    [<Literal>]
    let private RowHeaderBytes = 24.0

    /// 型が不明な列の管理メモリ概算（バイト）。
    [<Literal>]
    let private UnknownTypeBytes = 16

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

    /// 統計がある範囲走査で使う行数の除数。
    [<Literal>]
    let private RangeScanRowsDivisor = 3.0

    /// LIKEパターンが末尾%だけのときの選択性。
    [<Literal>]
    let private LikePrefixSelectivity = 0.1

    /// その他のLIKEパターンの選択性。
    [<Literal>]
    let private LikeTextSelectivity = 0.2

    /// 見積りの作業項目（明示スタック。「深さ優先の後置評価」を末尾再帰で回す）。
    type internal EstimateWork =
        | Visit of Logical
        /// 内側の文脈（派生テーブル・集合演算の枝）の統計で部分木を評価する。
        | VisitInContext of ExecContext * Logical
        | ApplyFilter of Expr
        | ApplyJoin of float option
        /// セミ / アンチ結合の適用（アンチならtrue, 結合の選択性）。
        | ApplySemiJoin of bool * float option
        /// 直近のn個の値を合計して1つに置き換える（集合演算の枝の合計）。
        | ApplySum of int

    /// 修飾付き列の異なり値数。
    /// 統計が無い・未修飾ならNone。
    /// 列参照から "テーブル統計 × 列統計" を引く。
    let private columnWithStatsOf (statsOf: string -> TableStats option) (expr: Expr) =
        match Schema.tryAsColumnRef expr with
        | Some(r: ColumnRef) ->
            r.Qualifier
            |> Option.bind (
                statsOf
                >> Option.bind (fun stats ->
                    stats.Columns
                    |> List.tryFind (fun c -> SqlName.equal c.Name r.Name)
                    |> Option.map (fun c -> stats, c))
            )
        | None -> None

    /// リテラル（負号付きを含む）の値。
    let literalOf =
        function
        | Expr.Literal l -> Some l.ToSqlValue
        | Expr.Unary(UnaryOp.Neg, Expr.Literal l) ->
            match l.ToSqlValue with
            | SqlValue.Int i -> Some(SqlValue.Int -i)
            | SqlValue.Real f -> Some(SqlValue.vReal -f)
            | _ -> None
        | Expr.Value v -> Some v
        | Expr.Unary(UnaryOp.Neg, Expr.Value v) ->
            match v with
            | SqlValue.Int i -> Some(SqlValue.Int -i)
            | SqlValue.Real f -> Some(SqlValue.vReal -f)
            | _ -> None
        | _ -> None

    /// 結合キーに使える等値か（両側が同じ型の列参照）。
    /// 実行時の `chooseJoinAlgorithmWith` が結合キーにする条件（`tryPair`）と同じで、
    /// 型が違う等値は結合キーにせずresidualとしてだけ評価する（入れ子ループ）。
    /// 結合順のコスト見積りはこの判定を通った辺だけをINL / マージ / ハッシュの候補にする。
    let isJoinKeyEquality (schema: Schema) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match Schema.tryAsColumnRef a, Schema.tryAsColumnRef b with
            | Some ca, Some cb ->
                match Schema.resolve ca schema, Schema.resolve cb schema with
                | Ok ia, Ok ib ->
                    match schema.Columns.[ia].DataType, schema.Columns.[ib].DataType with
                    | Some lt, Some rt -> lt = rt
                    | _ -> false
                | Error _, _
                | _, Error _ -> false
            | _ -> false
        | _ -> false

    /// ハッシュ結合のbuild側が作業メモリを超えるときに、ディスクへ退避する行数。
    /// 実際の退避はパーティション単位なので、はみ出した割合で近似する。
    /// `workMemBytes < 0` は無制限。
    /// 退避量は結合順のコストと `EXPLAIN` の `spill=` で同じ値を使う。
    let spilledBuildRows (buildRows: float) (buildRowBytes: float) (workMemBytes: float) =
        let buildBytes = buildRows * buildRowBytes

        if workMemBytes < 0.0 || buildBytes <= workMemBytes then
            0.0
        else
            buildRows * (1.0 - workMemBytes / buildBytes)

    /// 式の修飾子（列参照でなければNone）。
    let private qualifierOf (expr: Expr) =
        match Schema.tryAsColumnRef expr with
        | Some(r: ColumnRef) -> r.Qualifier
        | None -> None

    /// NULLの割合。
    let private nullRate (stats: TableStats) (column: ColumnStats) =
        if stats.RowCount <= 0L then
            0.0
        else
            float column.Nulls / float stats.RowCount

    /// 1本の等値述語の結合選択性。
    /// 両側の列にNDV統計があるときだけ `Some` を返す。
    /// 等値比較はNULL同士を一致させないため、NULL率を掛けて除く。
    let equalitySelectivity (statsOf: string -> TableStats option) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match qualifierOf a, qualifierOf b with
            | Some qa, Some qb when not (SqlName.equal qa qb) ->
                match columnWithStatsOf statsOf a, columnWithStatsOf statsOf b with
                | Some(sa, ca), Some(sb, cb) when ca.NDV > 0L && cb.NDV > 0L ->
                    Some((1.0 - nullRate sa ca) * (1.0 - nullRate sb cb) / float (max ca.NDV cb.NDV))
                | _ -> None
            | _ -> None
        | _ -> None

    /// 型ごとの管理メモリ概算（バイト）。
    let private dataTypeBytes =
        function
        | DataType.Boolean -> 1
        | DataType.Integer -> 8
        | DataType.Real -> 8
        | DataType.Decimal -> 16
        | DataType.Date -> 4
        | DataType.Timestamp -> 8
        | DataType.Uuid -> 16
        | DataType.Text -> 32
        | DataType.Blob -> 32
        | DataType.Null -> 0

    /// 1行の管理メモリ概算（行ヘッダ + 列の型別サイズ）。型が不明な列は16バイト。
    let rowBytesOfTypes (types: DataType option seq) =
        RowHeaderBytes
        + (types
           |> Seq.sumBy (fun dt -> float (dt |> Option.map dataTypeBytes |> Option.defaultValue UnknownTypeBytes)))

    /// 修飾名からテーブル統計と列統計を引く。
    let private joinStatsFor (statsOf: string -> TableStats option) (table: string) (name: string) =
        statsOf table
        |> Option.bind (fun stats ->
            stats.Columns
            |> List.tryFind (fun c -> SqlName.equal c.Name name)
            |> Option.map (fun c -> stats, c))

    /// 結合する列の非NULL率の積（統計が揃わなければNone）。
    let private joinNullFactor
        (statsOf: string -> TableStats option)
        (leftTable, rightTable)
        (leftNames: string list)
        (rightNames: string list)
        =
        let factors =
            (leftNames
             |> List.choose (fun name ->
                 joinStatsFor statsOf leftTable name
                 |> Option.map (fun (stats, column) -> 1.0 - nullRate stats column)))
            @ (rightNames
               |> List.choose (fun name ->
                   joinStatsFor statsOf rightTable name
                   |> Option.map (fun (stats, column) -> 1.0 - nullRate stats column)))

        if List.length factors = List.length leftNames + List.length rightNames then
            Some(factors |> List.fold (*) 1.0)
        else
            None

    /// 同じ名前の集合か（大文字小文字を区別しない）。
    let private sameNameSet (a: string list) (b: string list) =
        List.length a = List.length b
        && a |> List.forall (fun x -> b |> List.exists (SqlName.equal x))

    /// 索引の先頭prefixに対するNDVを引く。
    let private joinPrefixNdv (statsOf: string -> TableStats option) (table: string) (names: string list) =
        statsOf table
        |> Option.bind (fun stats ->
            stats.Indexes
            |> List.tryPick (fun index ->
                let prefix = List.truncate names.Length index.Columns

                if List.length prefix = names.Length && sameNameSet prefix names then
                    index.PrefixNDV |> List.tryItem (names.Length - 1)
                else
                    None))

    /// 左右の索引prefix NDVのうち大きい方。
    let private joinIndexNdv
        (statsOf: string -> TableStats option)
        (leftTable, rightTable)
        (leftNames: string list)
        (rightNames: string list)
        =
        [
            joinPrefixNdv statsOf leftTable leftNames
            joinPrefixNdv statsOf rightTable rightNames
        ]
        |> List.choose id
        |> List.sortDescending
        |> List.tryHead

    /// 列ごとのNDVから選択性を求め、統計が欠けた列は0.1で穴埋めする。
    let private joinPerColumnSelectivity
        (statsOf: string -> TableStats option)
        (leftTable, rightTable)
        (leftNames: string list)
        (rightNames: string list)
        =
        let perColumn =
            List.zip leftNames rightNames
            |> List.map (fun (leftName, rightName) ->
                match joinStatsFor statsOf leftTable leftName, joinStatsFor statsOf rightTable rightName with
                | Some(sa, ca), Some(sb, cb) when ca.NDV > 0L && cb.NDV > 0L ->
                    Some((1.0 - nullRate sa ca) * (1.0 - nullRate sb cb) / float (max ca.NDV cb.NDV))
                | _ -> None)

        if perColumn |> List.forall Option.isSome then
            Some(perColumn |> List.choose id |> List.fold (*) 1.0)
        else
            let known = perColumn |> List.choose id
            let unknown = perColumn |> List.filter Option.isNone |> List.length

            if List.isEmpty known then
                None
            else
                Some((known |> List.fold (*) 1.0) * DefaultSelectivity ** float unknown)

    /// 同じテーブル対の複合等値1グループの選択性。
    let private joinGroupSelectivity
        (statsOf: string -> TableStats option)
        (leftTable, rightTable)
        (items: (string * string) list)
        =
        let leftNames = items |> List.map fst
        let rightNames = items |> List.map snd

        match
            joinNullFactor statsOf (leftTable, rightTable) leftNames rightNames,
            joinIndexNdv statsOf (leftTable, rightTable) leftNames rightNames
        with
        | Some nullFactor, Some ndv when ndv > 0L -> Some(nullFactor / float ndv)
        | _ -> joinPerColumnSelectivity statsOf (leftTable, rightTable) leftNames rightNames

    /// グループごとの選択性を掛け合わせる（全部NoneならNone）。
    let private combinedSelectivityOf
        (statsOf: string -> TableStats option)
        (groups: ((string * string) * (string * string) list) list)
        =
        let estimated =
            groups
            |> List.map (fun (pair, items) -> joinGroupSelectivity statsOf pair items)

        if estimated |> List.forall Option.isNone then
            None
        else
            estimated
            |> List.map (Option.defaultValue DefaultSelectivity)
            |> List.fold (*) 1.0
            |> Some

    /// 異なるテーブルを参照する等値述語だけを残す。
    let private crossTableEqualityOf =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) as conjunct ->
            match qualifierOf a, qualifierOf b with
            | Some qa, Some qb when not (SqlName.equal qa qb) -> Some conjunct
            | _ -> None
        | _ -> None

    /// 等値述語から（テーブル対, 列名対）を取り出す。
    let private joinGroupKeyOf =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match Schema.tryAsColumnRef a, Schema.tryAsColumnRef b with
            | Some ca, Some cb ->
                match ca.Qualifier, cb.Qualifier with
                | Some qa, Some qb when not (SqlName.equal qa qb) ->
                    Some((qa.ToLowerInvariant(), qb.ToLowerInvariant()), (ca.Name, cb.Name))
                | _ -> None
            | _ -> None
        | _ -> None

    /// WHEREからテーブル対ごとの等値列対を集める。
    let private joinGroupsOf =
        Predicate.splitConjuncts
        >> List.choose crossTableEqualityOf
        >> List.choose joinGroupKeyOf
        >> List.groupBy fst
        >> List.map (fun (pair, items) -> pair, items |> List.map snd)

    /// 等値結合の選択性。
    /// 統計が欠けている等値は既定の0.1で穴埋めする。
    /// 同じテーブル対の複合等値は、索引prefix NDVがあればそれを使う。
    /// `Some` は「その結合でどれだけ行が減るか」、`None` は統計なし。
    let joinSelectivity (statsOf: string -> TableStats option) (on: Expr) =
        let groups = joinGroupsOf on

        if List.isEmpty groups then
            None
        else
            combinedSelectivityOf statsOf groups

    /// 同じ列を指す等値か。
    let private sameColumnOf (a: Expr) (b: Expr) =
        match Schema.tryAsColumnRef a, Schema.tryAsColumnRef b with
        | Some ca, Some cb ->
            SqlName.equal ca.Name cb.Name
            && match ca.Qualifier, cb.Qualifier with
               | Some qa, Some qb -> SqlName.equal qa qb
               | None, None -> true
               | _ -> false
        | _ -> false

    /// 両側が列で統計があるときの等値選択性。
    let private columnPairSelectivityOf (statsOf: string -> TableStats option) (a: Expr) (b: Expr) =
        match columnWithStatsOf statsOf a, columnWithStatsOf statsOf b with
        | Some(sa, ca), Some(sb, cb) when ca.NDV > 0L && cb.NDV > 0L ->
            Some((1.0 - nullRate sa ca) * (1.0 - nullRate sb cb) / float (max ca.NDV cb.NDV))
        | _ -> None

    /// 列とリテラルの等値選択性（MCVを優先する）。
    let private eqToLiteralWithStats
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (columnExpr: Expr)
        (literal: SqlValue)
        =
        match columnWithStatsOf statsOf columnExpr with
        | Some(stats, column) when column.NDV > 0L ->
            if SqlValue.isNull literal then
                nullRate stats column
            elif stats.RowCount <= 0L then
                defaultSelectivity
            else
                let total = float stats.RowCount
                let key = SqlLiteral.toSqlLiteral literal

                match column.Mcv |> List.tryFind (fun (value, _) -> value = key) with
                | Some(_, rows) -> min 1.0 (float rows / total)
                | None ->
                    let nulls = float column.Nulls / total
                    let mcvShare = column.Mcv |> List.sumBy (snd >> float) |> fun rows -> rows / total
                    let rest = max 0.0 (min 1.0 (1.0 - nulls - mcvShare))
                    rest / float (max 1L (column.NDV - int64 column.Mcv.Length))
        | _ -> defaultSelectivity

    /// 片側がリテラルの等値選択性。
    let private literalEqualitySelectivityOf
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (a: Expr)
        (b: Expr)
        =
        match literalOf b with
        | Some literal -> eqToLiteralWithStats statsOf defaultSelectivity a literal
        | None ->
            match literalOf a with
            | Some literal -> eqToLiteralWithStats statsOf defaultSelectivity b literal
            | None -> defaultSelectivity

    /// 等値述語の選択性（列同士 → 列とリテラル → 既定値の順）。
    let private equalityPredicateSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (a: Expr)
        (b: Expr)
        =
        if sameColumnOf a b then
            match columnWithStatsOf statsOf a with
            | Some(stats, column) -> 1.0 - nullRate stats column
            | None -> 1.0
        else
            match columnPairSelectivityOf statsOf a b with
            | Some selectivity -> selectivity
            | None -> literalEqualitySelectivityOf statsOf defaultSelectivity a b

    /// ヒストグラムの累積分布を返す（未収集ならNone）。
    let private histogramCdf (histogram: 'a list) (v: 'a) =
        if List.isEmpty histogram then
            None
        else
            let below = histogram |> List.filter (fun x -> x <= v) |> List.length
            Some(float below / float histogram.Length)

    /// ヒストグラムの累積分布から範囲選択性を求める。
    let private cdfSelectivityOf (op: BinaryOp) (cdf: float) (rangeSelectivity: float) =
        match op with
        | BinaryOp.Gt
        | BinaryOp.Ge -> 1.0 - cdf
        | BinaryOp.Lt
        | BinaryOp.Le -> cdf
        | _ -> rangeSelectivity

    /// min/maxの線形補間から範囲選択性を求める。
    let private minMaxSelectivityOf (op: BinaryOp) (lo: float) (hi: float) (v: float) (rangeSelectivity: float) =
        if hi <= lo then
            rangeSelectivity
        else
            let selectivity =
                match op with
                | BinaryOp.Gt
                | BinaryOp.Ge -> (hi - v) / (hi - lo)
                | BinaryOp.Lt
                | BinaryOp.Le -> (v - lo) / (hi - lo)
                | _ -> rangeSelectivity

            max 0.0 (min 1.0 selectivity)

    /// 列とリテラルの範囲選択性。
    let private rangeToLiteralWithStats
        (statsOf: string -> TableStats option)
        (rangeSelectivity: float)
        (columnExpr: Expr)
        (literal: SqlValue)
        (op: BinaryOp)
        =
        match columnWithStatsOf statsOf columnExpr, SqlValueCompare.asNumeric literal with
        | Some(_, column), Some n ->
            let v = float n

            match histogramCdf column.Histogram v with
            | Some cdf -> cdfSelectivityOf op cdf rangeSelectivity
            | None ->
                match column.Min, column.Max with
                | Some lo, Some hi -> minMaxSelectivityOf op lo hi v rangeSelectivity
                | _ -> rangeSelectivity
        | _ -> rangeSelectivity

    /// 比較演算子を左右反転する。
    let private flipComparison =
        function
        | BinaryOp.Gt -> BinaryOp.Lt
        | BinaryOp.Ge -> BinaryOp.Le
        | BinaryOp.Lt -> BinaryOp.Gt
        | BinaryOp.Le -> BinaryOp.Ge
        | other -> other

    /// 範囲比較の選択性（リテラル側を左辺へ寄せる）。
    let private rangeComparisonSelectivity
        (statsOf: string -> TableStats option)
        (rangeSelectivity: float)
        (defaultSelectivity: float)
        (op: BinaryOp)
        (a: Expr)
        (b: Expr)
        =
        match literalOf b with
        | Some literal -> rangeToLiteralWithStats statsOf rangeSelectivity a literal op
        | None ->
            match literalOf a with
            | Some literal -> rangeToLiteralWithStats statsOf rangeSelectivity b literal (flipComparison op)
            | None -> defaultSelectivity

    /// 否定述語の選択性を反転する。
    let private selectivityWithNegation (neg: bool) (value: float) =
        if neg then max 0.0 (1.0 - value) else value

    /// 数値リテラル。
    let private numericLiteral =
        literalOf >> Option.bind (SqlValueCompare.asNumeric >> Option.map float)

    /// BETWEENの選択性（ヒストグラム優先、無ければmin/maxの線形補間）。
    let private betweenSelectivity
        (statsOf: string -> TableStats option)
        (rangeSelectivity: float)
        (x: Expr)
        (low: Expr)
        (high: Expr)
        (neg: bool)
        =
        let selectivity =
            match columnWithStatsOf statsOf x, numericLiteral low, numericLiteral high with
            | Some(_, column), Some lo, Some hi ->
                match histogramCdf column.Histogram hi, histogramCdf column.Histogram lo with
                | Some highCdf, Some lowCdf -> max 0.0 (min 1.0 (highCdf - lowCdf))
                | _ ->
                    match column.Min, column.Max with
                    | Some minValue, Some maxValue when maxValue > minValue ->
                        max 0.0 (min 1.0 ((hi - lo) / (maxValue - minValue)))
                    | _ -> rangeSelectivity
            | _ -> rangeSelectivity

        selectivityWithNegation neg selectivity

    /// INリストの選択性（先頭要素の等値選択性 × 要素数）。
    let private inListSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (x: Expr)
        (values: Expr list)
        (neg: bool)
        =
        let perValue =
            values
            |> List.tryHead
            |> Option.map (fun v ->
                literalOf v
                |> Option.map (eqToLiteralWithStats statsOf defaultSelectivity x)
                |> Option.defaultValue defaultSelectivity)
            |> Option.defaultValue defaultSelectivity

        selectivityWithNegation neg (min 1.0 (float (List.length values) * perValue))

    /// LIKEの選択性（前方一致 / 部分一致 / その他の既定値）。
    let private likeSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (x: Expr)
        (pattern: Expr)
        (neg: bool)
        =
        let selectivity =
            let baseSelectivity =
                match literalOf pattern with
                | Some(SqlValue.Text text) when text.EndsWith("%", System.StringComparison.Ordinal) ->
                    if text.Length <= 1 then 1.0 else LikePrefixSelectivity
                | Some(SqlValue.Text _) -> LikeTextSelectivity
                | _ -> defaultSelectivity

            match columnWithStatsOf statsOf x with
            | Some(stats, column) -> baseSelectivity * (1.0 - nullRate stats column)
            | None -> baseSelectivity

        selectivityWithNegation neg selectivity

    /// IS [NOT] NULLの選択性（NULL率）。
    let private isNullSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (x: Expr)
        (neg: bool)
        =
        let selectivity =
            match columnWithStatsOf statsOf x with
            | Some(stats, column) -> nullRate stats column
            | None -> defaultSelectivity

        selectivityWithNegation neg selectivity

    /// 1本の述語の選択性（統計が無ければ既定値）。
    let private filterConjunctSelectivity (statsOf: string -> TableStats option) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) -> equalityPredicateSelectivity statsOf DefaultSelectivity a b
        | Expr.Binary(BinaryOp.Ne, a, b) -> max 0.0 (1.0 - equalityPredicateSelectivity statsOf DefaultSelectivity a b)
        | Expr.Binary(BinaryOp.Gt | BinaryOp.Ge | BinaryOp.Lt | BinaryOp.Le as op, a, b) ->
            rangeComparisonSelectivity statsOf RangeSelectivity DefaultSelectivity op a b
        | Expr.Between(x, low, high, neg) -> betweenSelectivity statsOf RangeSelectivity x low high neg
        | Expr.InList(x, values, neg) -> inListSelectivity statsOf DefaultSelectivity x values neg
        | Expr.Like(x, pattern, neg, _) -> likeSelectivity statsOf DefaultSelectivity x pattern neg
        | Expr.IsNull(x, neg) -> isNullSelectivity statsOf DefaultSelectivity x neg
        | _ -> DefaultSelectivity

    /// WHEREの連言から選択性を推定する。
    let private filterSelectivity (statsOf: string -> TableStats option) =
        Predicate.splitConjuncts
        >> List.map (filterConjunctSelectivity statsOf)
        >> List.fold (*) 1.0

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
    /// 基本値は走査方法だけで決め、`Filter` 1段ごとに0.1倍（下限1）、`Limit` は件数。
    /// 統計があるときは走査の基数を実測行数にし、等値結合を `1 / max(NDV_l, NDV_r)` で見積もる。
    /// 統計が無い結合は従来どおり左右の小さい方（外側の行数は内側で絞られる）。
    /// </remarks>
    let private scaledRows (rows: float) (selectivity: float) =
        if rows <= 0.0 then 0.0 else max 1.0 (rows * selectivity)

    /// 統計がある索引引きの行数。
    let private indexLookupRowsOf (rows: float) (stats: TableStats) (indexName: string) (values: int) =
        match estimateIndexSelectivity stats indexName values with
        | Some selectivity -> scaledRows rows selectivity
        | None ->
            if rows <= 0.0 then
                0.0
            else
                max 1.0 (rows / IndexLookupRowsDivisor)

    /// 統計がある範囲走査の行数。
    let private rangeScanRowsOf (rows: float) =
        if rows <= 0.0 then
            0.0
        else
            max 1.0 (rows / RangeScanRowsDivisor)

    /// 統計がある走査の基本行数。
    let private scanRowsWithStatsOf (stats: TableStats) =
        function
        | ScanMethod.PkLookup _ -> 1.0
        | ScanMethod.IndexLookup(indexName, values) ->
            indexLookupRowsOf (float stats.RowCount) stats indexName values.Length
        | ScanMethod.RangeScan _
        | ScanMethod.IndexRangeScan _ -> rangeScanRowsOf (float stats.RowCount)
        | ScanMethod.SeqScan -> float stats.RowCount

    /// 統計が無い走査の基本行数。
    let private scanRowsWithoutStatsOf =
        function
        | ScanMethod.PkLookup _ -> 1.0
        | ScanMethod.IndexLookup _ -> IndexLookupBaseRows
        | ScanMethod.RangeScan _
        | ScanMethod.IndexRangeScan _ -> RangeScanBaseRows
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

    /// JOINの子と選択性の作業項目。
    let private joinWorkOf (statsOf: string -> TableStats option) (on: Expr) (left: Logical) (right: Logical) =
        [ Visit left; Visit right; ApplyJoin(joinSelectivity statsOf on) ]

    /// セミ/アンチ結合の子と選択性の作業項目。
    let private semiJoinWorkOf
        (statsOf: string -> TableStats option)
        (isAnti: bool)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        [ Visit left; Visit right; ApplySemiJoin(isAnti, joinSelectivity statsOf on) ]

    /// 集合演算の枝と合計の作業項目。
    let private setOpWorkOf (branches: PlannedQuery list) =
        branches
        |> List.map (fun (branch: PlannedQuery) -> VisitInContext(branch.Context, branch.Tree))
        |> fun work -> work @ [ ApplySum branches.Length ]

    /// 論理ノードを1段展開し、更新後の値スタックと追加する作業項目を返す。
    let private visitNode (statsOf: string -> TableStats option) (values: float list) =
        function
        | Logical.Filter(predicate, child) -> values, [ Visit child; ApplyFilter predicate ]
        | Logical.Limit(_, n, _) when n >= 0 -> float n :: values, []
        | Logical.Limit(_, _, child)
        | Logical.Project(_, child)
        | Logical.Sort(_, child)
        | Logical.Distinct child
        | Logical.Having(_, _, _, child) -> values, [ Visit child ]
        | Logical.Aggregate(groupBy, _, _) when List.isEmpty groupBy -> 1.0 :: values, []
        | Logical.Aggregate(_, _, child) -> values, [ Visit child ]
        | Logical.Join(_, _, on, left, right) -> values, joinWorkOf statsOf on left right
        | Logical.SemiJoin(on, left, right) -> values, semiJoinWorkOf statsOf false on left right
        | Logical.AntiJoin(on, left, right) -> values, semiJoinWorkOf statsOf true on left right
        | Logical.MarkJoin(_, _, _, _, left, _) -> values, [ Visit left ]
        | Logical.Derived plan -> values, [ VisitInContext(plan.Context, plan.Tree) ]
        | Logical.SetOp(_, branches) -> values, setOpWorkOf branches
        | leaf -> estimateBaseRows statsOf leaf :: values, []

    /// フィルタの選択性を値スタックへ適用する（値が無ければ1を積む）。
    let private applyFilterValues (statsOf: string -> TableStats option) (predicate: Expr) =
        function
        | v :: tail ->
            let selectivity = filterSelectivity statsOf predicate
            let filtered = if v <= 0.0 then 0.0 else max 1.0 (v * selectivity)
            filtered :: tail
        | [] -> [ 1.0 ]

    /// 結合の行数を値スタックへ適用する（値が足りなければinfinity）。
    let private applyJoinValues (selectivity: float option) =
        function
        | r :: l :: tail ->
            let joined =
                match selectivity with
                | Some sel when System.Double.IsFinite l && System.Double.IsFinite r ->
                    if l <= 0.0 || r <= 0.0 then 0.0 else max 1.0 (l * r * sel)
                | _ -> min l r

            joined :: tail
        | values -> System.Double.PositiveInfinity :: values

    /// セミ / アンチ結合の行数を値スタックへ適用する（値が足りなければinfinity）。
    let private applySemiJoinValues (isAnti: bool) (selectivity: float option) =
        function
        | r :: l :: tail ->
            let matched =
                match selectivity with
                | Some sel when System.Double.IsFinite l && System.Double.IsFinite r ->
                    if l <= 0.0 || r <= 0.0 then
                        0.0
                    else
                        min l (max 0.0 (l * sel))
                | _ when System.Double.IsFinite l -> l
                | _ -> System.Double.PositiveInfinity

            let rows = if isAnti then max 0.0 (l - matched) else matched
            rows :: tail
        | values -> System.Double.PositiveInfinity :: values

    /// 直近n個の値を合計して1つに置き換える（値が足りなければinfinity）。
    /// nが0以下なら0を積む。
    let private applySumValues (n: int) (values: float list) =
        if n <= 0 then
            0.0 :: values
        else
            let taken, remaining = List.splitAt n values

            if List.length taken = n then
                List.sum taken :: remaining
            else
                System.Double.PositiveInfinity :: values

    /// 値スタックの先頭を最終見積りとする。
    let private finalValueOf =
        function
        | v :: _ -> v
        | [] -> System.Double.PositiveInfinity

    /// 実行文脈から統計取得関数を作る。
    let private statsOfContext (ctx: ExecContext) (name: string) = ExecContext.statsOf name ctx

    /// 見積りの作業項目を末尾再帰で畳み込む。
    // 派生テーブル・集合演算の枝は `VisitInContext` を積んで文脈を切り替える。
    // 文脈の引き直しを呼び出しではなく作業項目にしたので自己再帰だけになり、
    // すべての再帰呼び出しが末尾位置になる。
    [<TailCall>]
    let rec private estimateRowsLoop (statsOf: string -> TableStats option) (values: float list) =
        function
        | [] -> finalValueOf values
        | Visit node :: rest ->
            let values, work = visitNode statsOf values node
            estimateRowsLoop statsOf values (work @ rest)
        | VisitInContext(ctx, tree) :: rest -> estimateRowsLoop (statsOfContext ctx) values (Visit tree :: rest)
        | ApplyFilter predicate :: rest -> estimateRowsLoop statsOf (applyFilterValues statsOf predicate values) rest
        | ApplyJoin selectivity :: rest -> estimateRowsLoop statsOf (applyJoinValues selectivity values) rest
        | ApplySemiJoin(isAnti, selectivity) :: rest ->
            estimateRowsLoop statsOf (applySemiJoinValues isAnti selectivity values) rest
        | ApplySum n :: rest -> estimateRowsLoop statsOf (applySumValues n values) rest

    /// 統計から論理木の出力行数を見積る。
    let estimateRowsWith (statsOf: string -> TableStats option) (tree: Logical) =
        estimateRowsLoop statsOf [] [ Visit tree ]
