// ===========================================================================
// CostPredicate — 単一述語の選択性推定。
// 依存: CostModel / Expr / Schema / SqlLiteral / SqlName / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal CostPredicate =
    /// 統計が無いときの既定の選択性。
    [<Literal>]
    let DefaultSelectivity = 0.1

    /// 範囲比較の既定の選択性（1/3）。
    [<Literal>]
    let RangeSelectivity = 1.0 / 3.0

    /// LIKEパターンが末尾%だけのときの選択性。
    [<Literal>]
    let private LikePrefixSelectivity = 0.1

    /// その他のLIKEパターンの選択性。
    [<Literal>]
    let private LikeTextSelectivity = 0.2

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
        match CostModel.columnWithStatsOf statsOf a, CostModel.columnWithStatsOf statsOf b with
        | Some(sa, ca), Some(sb, cb) when ca.NDV > 0L && cb.NDV > 0L ->
            Some(
                (1.0 - CostModel.nullRate sa ca) * (1.0 - CostModel.nullRate sb cb)
                / float (max ca.NDV cb.NDV)
            )
        | _ -> None

    /// MCVに載っていない値の選択性（NULLとMCVの分を除いた残りをNDVで割る）。
    let private nonMcvSelectivityOf (stats: TableStats) (column: ColumnStats) =
        let total = float stats.RowCount
        let nulls = float column.Nulls / total
        let mcvShare = column.Mcv |> List.sumBy (snd >> float) |> fun rows -> rows / total
        let rest = max 0.0 (min 1.0 (1.0 - nulls - mcvShare))
        rest / float (max 1L (column.NDV - int64 column.Mcv.Length))

    /// 列とリテラルの等値選択性（MCVを優先する）。
    let private eqToLiteralWithStats
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (columnExpr: Expr)
        (literal: SqlValue)
        =
        match CostModel.columnWithStatsOf statsOf columnExpr with
        | Some(stats, column) when column.NDV > 0L ->
            if SqlValue.isNull literal then
                CostModel.nullRate stats column
            elif stats.RowCount <= 0L then
                defaultSelectivity
            else
                let total = float stats.RowCount
                let key = SqlLiteral.toSqlLiteral literal

                match column.Mcv |> List.tryFind (fun (value, _) -> value = key) with
                | Some(_, rows) -> min 1.0 (float rows / total)
                | None -> nonMcvSelectivityOf stats column
        | _ -> defaultSelectivity

    /// 片側がリテラルの等値選択性。
    let private literalEqualitySelectivityOf
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (a: Expr)
        (b: Expr)
        =
        match CostModel.literalOf b with
        | Some literal -> eqToLiteralWithStats statsOf defaultSelectivity a literal
        | None ->
            match CostModel.literalOf a with
            | Some literal -> eqToLiteralWithStats statsOf defaultSelectivity b literal
            | None -> defaultSelectivity

    /// 等値述語の選択性（列同士 → 列とリテラル → 既定値の順）。
    let equalityPredicateSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (a: Expr)
        (b: Expr)
        =
        if sameColumnOf a b then
            match CostModel.columnWithStatsOf statsOf a with
            | Some(stats, column) -> 1.0 - CostModel.nullRate stats column
            | None -> 1.0
        else
            match columnPairSelectivityOf statsOf a b with
            | Some selectivity -> selectivity
            | None -> literalEqualitySelectivityOf statsOf defaultSelectivity a b

    /// ヒストグラムの境界から、`v` 以下の最後の境界位置を後ろ向きに探す。
    /// 境界は昇順（`StatsCollector` がソート済みの標本から作る）なので、
    /// `v` より大きい境界を飛ばした位置が `v` の属するバケットになる。
    [<TailCall>]
    let rec private histogramIndexBelow (values: float array) (v: float) (i: int) =
        if i > 0 && values.[i] > v then
            histogramIndexBelow values v (i - 1)
        else
            i

    /// 標本統計の裾の選択性（全件解析ならNone）。
    /// 標本の最小/最大の外側は0/1ではなく、1標本分を未観測の裾として残す。
    let private sampledTailOf (stats: TableStats) =
        if stats.SampleRows > 0L && stats.SampleRows < stats.RowCount then
            Some(1.0 / float (stats.SampleRows + 1L))
        else
            None

    /// ヒストグラムの境界配列から v の累積分布を線形補間する。
    let private interpolatedCdfOf (values: float array) (v: float) =
        let last = values.Length - 1
        let i = histogramIndexBelow values v (last - 1)
        let span = values.[i + 1] - values.[i]
        let fraction = if span <= 0.0 then 0.0 else (v - values.[i]) / span
        (float i + fraction) / float last

    /// 区間 [lo, hi] のうち v が何割の位置にあるか（範囲外は0/1に丸める）。
    let private fractionWithin (v: float) (lo: float) (hi: float) =
        let span = hi - lo

        if span <= 0.0 then
            0.0
        else
            max 0.0 (min 1.0 ((v - lo) / span))

    /// ヒストグラムの累積分布を返す（未収集ならNone）。
    /// 等頻度ヒストグラムの境界は `バケット数 + 1` 個ある。
    /// 境界の間は線形補間する（区分一定だと狭い範囲が同じバケットに落ちたとき0になり、
    /// 0行の推定が結合全体へ伝播する）。
    /// 標本の最小/最大は真の最小/最大より内側にあるため、最初と最後のバケットは
    /// 列のMin/Maxを錨にして線形に割り当てる（`v < 100`が1行になるのを防ぐ）。
    /// 標本統計では最小/最大の外側を完全な0/1にしない。
    let histogramCdf (stats: TableStats) (column: ColumnStats) (v: float) =
        let tail = sampledTailOf stats |> Option.defaultValue 0.0

        match column.Histogram with
        | [] -> None
        | [ single ] -> Some(if v < single then tail else 1.0 - tail)
        | _ ->
            let values = Array.ofList column.Histogram
            let last = values.Length - 1
            let bucket = 1.0 / float last

            if last = 1 then
                match column.Min, column.Max with
                | Some minValue, Some maxValue when maxValue > minValue -> Some(fractionWithin v minValue maxValue)
                | _ -> Some(if v < values.[1] then tail else 1.0 - tail)
            elif v <= values.[1] then
                match column.Min with
                | Some minValue when minValue < values.[1] -> Some(fractionWithin v minValue values.[1] * bucket)
                | _ when v <= values.[0] -> Some tail
                | _ -> Some(interpolatedCdfOf values v)
            elif v >= values.[last - 1] then
                match column.Max with
                | Some maxValue when maxValue > values.[last - 1] ->
                    Some(1.0 - bucket + fractionWithin v values.[last - 1] maxValue * bucket)
                | _ when v >= values.[last] -> Some(1.0 - tail)
                | _ -> Some(interpolatedCdfOf values v)
            else
                Some(interpolatedCdfOf values v)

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
    let rangeToLiteralWithStats
        (statsOf: string -> TableStats option)
        (rangeSelectivity: float)
        (columnExpr: Expr)
        (literal: SqlValue)
        (op: BinaryOp)
        =
        match CostModel.columnWithStatsOf statsOf columnExpr, SqlValueCompare.asNumeric literal with
        | Some(stats, column), Some n ->
            let v = float n

            let selectivity =
                match histogramCdf stats column v with
                | Some cdf -> cdfSelectivityOf op cdf rangeSelectivity
                | None ->
                    match column.Min, column.Max with
                    | Some lo, Some hi -> minMaxSelectivityOf op lo hi v rangeSelectivity
                    | _ -> rangeSelectivity

            match sampledTailOf stats with
            | Some tail when selectivity <= 0.0 -> tail
            | _ -> selectivity
        | _ -> rangeSelectivity

    /// 比較演算子を左右反転する。
    let flipComparison =
        function
        | BinaryOp.Gt -> BinaryOp.Lt
        | BinaryOp.Ge -> BinaryOp.Le
        | BinaryOp.Lt -> BinaryOp.Gt
        | BinaryOp.Le -> BinaryOp.Ge
        | other -> other

    /// 範囲比較の選択性（リテラル側を左辺へ寄せる）。
    let rangeComparisonSelectivity
        (statsOf: string -> TableStats option)
        (rangeSelectivity: float)
        (defaultSelectivity: float)
        (op: BinaryOp)
        (a: Expr)
        (b: Expr)
        =
        match CostModel.literalOf b with
        | Some literal -> rangeToLiteralWithStats statsOf rangeSelectivity a literal op
        | None ->
            match CostModel.literalOf a with
            | Some literal -> rangeToLiteralWithStats statsOf rangeSelectivity b literal (flipComparison op)
            | None -> defaultSelectivity

    /// 否定述語の選択性を反転する。
    let private selectivityWithNegation (neg: bool) (value: float) =
        if neg then max 0.0 (1.0 - value) else value

    /// BETWEENの選択性（ヒストグラム優先、無ければmin/maxの線形補間）。
    let betweenSelectivity
        (statsOf: string -> TableStats option)
        (rangeSelectivity: float)
        (x: Expr)
        (low: Expr)
        (high: Expr)
        (neg: bool)
        =
        let selectivity, tail =
            match
                CostModel.columnWithStatsOf statsOf x, CostModel.numericLiteral low, CostModel.numericLiteral high
            with
            | Some(stats, column), Some lo, Some hi ->
                let value =
                    match histogramCdf stats column hi, histogramCdf stats column lo with
                    | Some highCdf, Some lowCdf -> max 0.0 (min 1.0 (highCdf - lowCdf))
                    | _ ->
                        match column.Min, column.Max with
                        | Some minValue, Some maxValue when maxValue > minValue ->
                            max 0.0 (min 1.0 ((hi - lo) / (maxValue - minValue)))
                        | _ -> rangeSelectivity

                value, sampledTailOf stats
            | _ -> rangeSelectivity, None

        let selectivity =
            match tail with
            | Some tail when selectivity <= 0.0 -> tail
            | _ -> selectivity

        selectivityWithNegation neg selectivity

    /// INリストの選択性（各値の等値選択性の和）。
    /// 先頭の値だけを見ると、MCVが先頭に来たときに過大評価するため、全値を足す。
    let inListSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (x: Expr)
        (values: Expr list)
        (neg: bool)
        =
        if List.isEmpty values then
            0.0
        else
            let total =
                values
                |> List.sumBy (fun v ->
                    CostModel.literalOf v
                    |> Option.map (eqToLiteralWithStats statsOf defaultSelectivity x)
                    |> Option.defaultValue defaultSelectivity)

            selectivityWithNegation neg (min 1.0 total)

    /// INサブクエリ（値集合）の選択性。
    /// 集合の値の個数を外側の列NDVで割る。`NOT IN`は内側にNULLがあるとTRUEが無い。
    let inSetSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (x: Expr)
        (set: Membership)
        (neg: bool)
        =
        let selectivity =
            match CostModel.columnWithStatsOf statsOf x with
            | Some(stats, column) when column.NDV > 0L ->
                let nonNull = 1.0 - CostModel.nullRate stats column
                let fraction = min 1.0 (float set.Count / float column.NDV)

                if neg then
                    if set.HasNull then 0.0 else nonNull * (1.0 - fraction)
                else
                    nonNull * fraction
            | _ ->
                if neg then
                    if set.HasNull then 0.0 else 1.0 - defaultSelectivity
                else
                    defaultSelectivity

        max 0.0 (min 1.0 selectivity)

    /// テキスト標本の前方一致の割合（標本が無ければNone）。
    /// 標本で0件でも0にせず、1標本分の下限を残す。
    let private textPrefixFractionOf (stats: TableStats) (columnName: string) (prefix: string) =
        stats.TextSamples
        |> List.tryFind (fun (name, values) -> not (List.isEmpty values) && SqlName.equal name columnName)
        |> Option.map (fun (_, values) ->
            let matches =
                values
                |> List.filter (fun v -> v.StartsWith(prefix, System.StringComparison.Ordinal))
                |> List.length

            max (1.0 / float (values.Length + 1)) (float matches / float values.Length))

    /// LIKEの選択性（前方一致 / 部分一致 / その他の既定値）。
    let likeSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (x: Expr)
        (pattern: Expr)
        (neg: bool)
        =
        let selectivity =
            match CostModel.literalOf pattern with
            | Some(SqlValue.Text text) when text.IndexOf('%') < 0 && text.IndexOf('_') < 0 ->
                eqToLiteralWithStats statsOf defaultSelectivity x (SqlValue.Text text)
            | Some(SqlValue.Text text) when
                text.Length > 1
                && text.EndsWith("%", System.StringComparison.Ordinal)
                && text.IndexOf('%') = text.Length - 1
                && text.IndexOf('_') < 0
                ->
                let prefix = text.Substring(0, text.Length - 1)

                match CostModel.columnWithStatsOf statsOf x with
                | Some(stats, column) ->
                    let nonNull = 1.0 - CostModel.nullRate stats column

                    match textPrefixFractionOf stats column.Name prefix with
                    | Some fraction -> nonNull * fraction
                    | None -> nonNull * LikePrefixSelectivity
                | None -> LikePrefixSelectivity
            | literal ->
                let baseSelectivity =
                    match literal with
                    | Some(SqlValue.Text text) when text.EndsWith("%", System.StringComparison.Ordinal) ->
                        if text.Length <= 1 then 1.0 else LikePrefixSelectivity
                    | Some(SqlValue.Text _) -> LikeTextSelectivity
                    | _ -> defaultSelectivity

                match CostModel.columnWithStatsOf statsOf x with
                | Some(stats, column) -> baseSelectivity * (1.0 - CostModel.nullRate stats column)
                | None -> baseSelectivity

        selectivityWithNegation neg selectivity

    /// IS [NOT] NULLの選択性（NULL率）。
    let isNullSelectivity (statsOf: string -> TableStats option) (defaultSelectivity: float) (x: Expr) (neg: bool) =
        let selectivity =
            match CostModel.columnWithStatsOf statsOf x with
            | Some(stats, column) -> CostModel.nullRate stats column
            | None -> defaultSelectivity

        selectivityWithNegation neg selectivity

    /// 真偽値のリテラルから選択性を求める（真=1、偽/NULL=0）。
    let constantTruthSelectivity =
        function
        | Expr.Literal(Literal.Bool true) -> Some 1.0
        | Expr.Literal(Literal.Int i) when i <> 0L -> Some 1.0
        | Expr.Literal(Literal.Bool false) -> Some 0.0
        | Expr.Literal Literal.Null -> Some 0.0
        | Expr.Literal(Literal.Int 0L) -> Some 0.0
        | Expr.Value(SqlValue.Bool true) -> Some 1.0
        | Expr.Value(SqlValue.Int i) when i <> 0L -> Some 1.0
        | Expr.Value(SqlValue.Bool false) -> Some 0.0
        | Expr.Value SqlValue.Null -> Some 0.0
        | Expr.Value(SqlValue.Int 0L) -> Some 0.0
        | _ -> None
