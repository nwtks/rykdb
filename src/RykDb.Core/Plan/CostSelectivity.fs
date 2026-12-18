// ===========================================================================
// CostSelectivity — 結合・述語・WHEREの選択性推定。
// ===========================================================================

namespace RykDb.Core

module internal CostSelectivity =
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
                 |> Option.map (fun (stats, column) -> 1.0 - CostModel.nullRate stats column)))
            @ (rightNames
               |> List.choose (fun name ->
                   joinStatsFor statsOf rightTable name
                   |> Option.map (fun (stats, column) -> 1.0 - CostModel.nullRate stats column)))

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

    /// 2列の組み合わせNDV（無ければNone）。
    let private pairNdvOf
        (statsOf: string -> TableStats option)
        (table: string)
        (leftName: string)
        (rightName: string)
        =
        statsOf table
        |> Option.bind (fun stats ->
            stats.ColumnPairs
            |> List.tryPick (fun pair ->
                if
                    SqlName.equal pair.Left leftName && SqlName.equal pair.Right rightName
                    || SqlName.equal pair.Left rightName && SqlName.equal pair.Right leftName
                then
                    Some pair.NDV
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

    /// 1列組の結合選択性（両側統計・片側統計・なしの順）。
    let private perColumnSelectivityOf
        (statsOf: string -> TableStats option)
        (leftTable, rightTable)
        (leftName: string)
        (rightName: string)
        =
        match joinStatsFor statsOf leftTable leftName, joinStatsFor statsOf rightTable rightName with
        | Some(sa, ca), Some(sb, cb) when ca.NDV > 0L && cb.NDV > 0L ->
            Some(
                (1.0 - CostModel.nullRate sa ca) * (1.0 - CostModel.nullRate sb cb)
                / float (max ca.NDV cb.NDV)
            )
        | Some(sa, ca), _ when ca.NDV > 0L -> Some((1.0 - CostModel.nullRate sa ca) / float ca.NDV * DefaultSelectivity)
        | _, Some(sb, cb) when cb.NDV > 0L -> Some((1.0 - CostModel.nullRate sb cb) / float cb.NDV * DefaultSelectivity)
        | _ -> None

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
                perColumnSelectivityOf statsOf (leftTable, rightTable) leftName rightName)

        if perColumn |> List.forall Option.isSome then
            Some(perColumn |> List.choose id |> List.fold (*) 1.0)
        else
            let known = perColumn |> List.choose id
            let unknown = perColumn |> List.filter Option.isNone |> List.length

            if List.isEmpty known then
                None
            else
                Some((known |> List.fold (*) 1.0) * DefaultSelectivity ** float unknown)

    /// 複合等値（2列）の列ペアNDV（左右のうち大きい方）。
    let private groupPairNdvOf
        (statsOf: string -> TableStats option)
        (leftTable, rightTable)
        (items: (string * string) list)
        =
        match items with
        | [ leftA, rightA; leftB, rightB ] ->
            [
                pairNdvOf statsOf leftTable leftA leftB
                pairNdvOf statsOf rightTable rightA rightB
            ]
            |> List.choose id
            |> List.sortDescending
            |> List.tryHead
        | _ -> None

    /// 同じテーブル対の複合等値1グループの選択性。
    let private joinGroupSelectivity
        (statsOf: string -> TableStats option)
        (leftTable, rightTable)
        (items: (string * string) list)
        =
        let leftNames = items |> List.map fst
        let rightNames = items |> List.map snd
        let pairNdv = groupPairNdvOf statsOf (leftTable, rightTable) items

        match
            joinNullFactor statsOf (leftTable, rightTable) leftNames rightNames,
            joinIndexNdv statsOf (leftTable, rightTable) leftNames rightNames
            |> Option.orElse pairNdv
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
            match CostModel.qualifierOf a, CostModel.qualifierOf b with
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
    let joinGroupsOf =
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
    let private equalityPredicateSelectivity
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
    let private rangeToLiteralWithStats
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
        match CostModel.literalOf b with
        | Some literal -> rangeToLiteralWithStats statsOf rangeSelectivity a literal op
        | None ->
            match CostModel.literalOf a with
            | Some literal -> rangeToLiteralWithStats statsOf rangeSelectivity b literal (flipComparison op)
            | None -> defaultSelectivity

    /// 列の数値範囲と非NULL率（統計が無い・数値でなければNone）。
    let private rangeOfExpr (statsOf: string -> TableStats option) (expr: Expr) =
        match CostModel.columnWithStatsOf statsOf expr with
        | Some(stats, column) ->
            match column.Min, column.Max with
            | Some lo, Some hi -> Some(1.0 - CostModel.nullRate stats column, lo, hi)
            | _ -> None
        | None -> None

    /// 2つの一様分布の範囲が重なるときの A > B 確率。
    let private overlappingGreaterProbability
        (aMin: float)
        (aMax: float)
        (widthA: float)
        (bMin: float)
        (bMax: float)
        (widthB: float)
        =
        let lower = max aMin bMin
        let upper = min aMax bMax

        let middle =
            if upper > lower then
                ((upper - aMin) ** 2.0 - (lower - aMin) ** 2.0) / (2.0 * widthA)
            else
                0.0

        let certain = max 0.0 (bMax - max bMin aMax)
        max 0.0 (min 1.0 ((middle + certain) / widthB))

    /// 一様分布の2範囲について、A > B となる確率。
    let private greaterProbability (aMin: float) (aMax: float) (bMin: float) (bMax: float) =
        let widthA = aMax - aMin
        let widthB = bMax - bMin

        if widthA <= 0.0 && widthB <= 0.0 then
            if aMin > bMin then 1.0 else 0.0
        elif widthA <= 0.0 then
            max 0.0 (min 1.0 ((aMin - bMin) / widthB))
        elif widthB <= 0.0 then
            max 0.0 (min 1.0 ((aMax - bMin) / widthA))
        else
            overlappingGreaterProbability aMin aMax widthA bMin bMax widthB

    /// 2列の範囲比較が1組の行ペアで成立する確率（min/maxの一様分布から見積る）。
    /// 非数値・統計なしならNone。
    let private rangePairProbability (statsOf: string -> TableStats option) (op: BinaryOp) (a: Expr) (b: Expr) =
        match rangeOfExpr statsOf a, rangeOfExpr statsOf b with
        | Some(nullA, aMin, aMax), Some(nullB, bMin, bMax) ->
            let probability =
                match op with
                | BinaryOp.Gt
                | BinaryOp.Ge -> greaterProbability aMin aMax bMin bMax
                | BinaryOp.Lt
                | BinaryOp.Le -> 1.0 - greaterProbability bMin bMax aMin aMax
                | _ -> DefaultSelectivity

            Some(nullA * nullB * probability)
        | _ -> None

    /// 結合のONが1組の行ペアで成立する確率。
    /// 等値はNDV、異なるテーブルの範囲比較はmin/maxの一様分布、リテラル比較は範囲選択性で見積る。
    /// 見積れない連言は既定の0.1で穴埋めする（全部見積れなければNone）。
    let pairSelectivityOf (statsOf: string -> TableStats option) (on: Expr) =
        let estimates =
            Predicate.splitConjuncts on
            |> List.map (function
                | Expr.Binary(BinaryOp.Eq, _, _) as conjunct -> CostModel.equalitySelectivity statsOf conjunct
                | Expr.Binary(BinaryOp.Gt | BinaryOp.Ge | BinaryOp.Lt | BinaryOp.Le as op, a, b) ->
                    match CostModel.qualifierOf a, CostModel.qualifierOf b with
                    | Some qa, Some qb when not (SqlName.equal qa qb) -> rangePairProbability statsOf op a b
                    | _ -> Some(rangeComparisonSelectivity statsOf RangeSelectivity DefaultSelectivity op a b)
                | _ -> None)

        if estimates |> List.forall Option.isNone then
            None
        else
            estimates
            |> List.map (Option.defaultValue DefaultSelectivity)
            |> List.fold (*) 1.0
            |> Some

    /// 否定述語の選択性を反転する。
    let private selectivityWithNegation (neg: bool) (value: float) =
        if neg then max 0.0 (1.0 - value) else value

    /// BETWEENの選択性（ヒストグラム優先、無ければmin/maxの線形補間）。
    let private betweenSelectivity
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
    let private inListSelectivity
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
    let private inSetSelectivity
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
    let private likeSelectivity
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
    let private isNullSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (x: Expr)
        (neg: bool)
        =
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

    /// 選択性の作業項目（明示スタック。「述語木の後置評価」を末尾再帰で回す）。
    type private SelectivityWork =
        | VisitConjunct of Expr
        /// 直前の2つの選択性を掛ける（AND）。
        | ApplyAnd
        /// 直前の2つの選択性をORで合成する（`左 + 右 - 左 * 右`）。
        | ApplyOr
        /// 直前の選択性を否定する（NOT、`1 - v`）。
        | ApplyNot

    /// 値スタックの先頭2つを掛ける（値が足りなければ何もしない）。
    let private applyAndValues =
        function
        | r :: l :: tail -> l * r :: tail
        | values -> values

    /// 値スタックの先頭2つをORで合成する。
    let private applyOrValues =
        function
        | r :: l :: tail -> max 0.0 (min 1.0 (l + r - l * r)) :: tail
        | values -> values

    /// 値スタックの先頭を否定する。
    let private applyNotValues =
        function
        | v :: tail -> max 0.0 (min 1.0 (1.0 - v)) :: tail
        | values -> values

    /// 述語1本を展開し、更新後の値スタックと追加する作業項目を返す。
    /// AND / OR / NOTは子を `VisitConjunct` として積み、呼び出しでは再帰しない。
    let private visitConjunct (statsOf: string -> TableStats option) (acc: float list) (e: Expr) =
        match constantTruthSelectivity e with
        | Some selectivity -> selectivity :: acc, []
        | None ->
            match e with
            | Expr.Binary(BinaryOp.Eq, a, b) -> equalityPredicateSelectivity statsOf DefaultSelectivity a b :: acc, []
            | Expr.Binary(BinaryOp.Ne, a, b) ->
                max 0.0 (1.0 - equalityPredicateSelectivity statsOf DefaultSelectivity a b)
                :: acc,
                []
            | Expr.Binary(BinaryOp.Gt | BinaryOp.Ge | BinaryOp.Lt | BinaryOp.Le as op, a, b) ->
                rangeComparisonSelectivity statsOf RangeSelectivity DefaultSelectivity op a b
                :: acc,
                []
            | Expr.Binary(BinaryOp.And, a, b) -> acc, [ VisitConjunct a; VisitConjunct b; ApplyAnd ]
            | Expr.Binary(BinaryOp.Or, a, b) -> acc, [ VisitConjunct a; VisitConjunct b; ApplyOr ]
            | Expr.Unary(UnaryOp.Not, x) -> acc, [ VisitConjunct x; ApplyNot ]
            | Expr.Between(x, low, high, neg) -> betweenSelectivity statsOf RangeSelectivity x low high neg :: acc, []
            | Expr.InList(x, items, neg) -> inListSelectivity statsOf DefaultSelectivity x items neg :: acc, []
            | Expr.InSet(x, set, neg) -> inSetSelectivity statsOf DefaultSelectivity x set neg :: acc, []
            | Expr.Like(x, pattern, neg, _) -> likeSelectivity statsOf DefaultSelectivity x pattern neg :: acc, []
            | Expr.IsNull(x, neg) -> isNullSelectivity statsOf DefaultSelectivity x neg :: acc, []
            | Expr.FuncCall("COALESCE", [ Expr.InSet(x, set, neg); Expr.Literal(Literal.Bool false) ])
            | Expr.FuncCall("COALESCE", [ Expr.Literal(Literal.Bool false); Expr.InSet(x, set, neg) ]) ->
                inSetSelectivity statsOf DefaultSelectivity x set neg :: acc, []
            | _ -> DefaultSelectivity :: acc, []

    /// 値スタックの先頭を最終選択性とする（空なら空積の1）。
    let private finalSelectivityOf =
        function
        | v :: _ -> v
        | [] -> 1.0

    /// 述語の選択性を明示スタックで畳み込む。
    // 子の処理を呼び出しではなく作業項目にしたので自己再帰だけになり、
    // すべての再帰呼び出しが末尾位置になる。
    [<TailCall>]
    let rec private selectivityLoop (statsOf: string -> TableStats option) (values: float list) =
        function
        | [] -> finalSelectivityOf values
        | VisitConjunct e :: rest ->
            let values, newWork = visitConjunct statsOf values e
            selectivityLoop statsOf values (newWork @ rest)
        | ApplyAnd :: rest -> selectivityLoop statsOf (applyAndValues values) rest
        | ApplyOr :: rest -> selectivityLoop statsOf (applyOrValues values) rest
        | ApplyNot :: rest -> selectivityLoop statsOf (applyNotValues values) rest

    /// 片側が修飾付き列参照、もう片側が非NULLリテラルの等値を分解する。
    let private columnLiteralOf (x: Expr) (y: Expr) =
        match Schema.tryAsColumnRef x with
        | Some(c: ColumnRef) when c.Qualifier.IsSome ->
            match CostModel.literalOf y with
            | Some v when not (SqlValue.isNull v) -> Some(c, v)
            | _ -> None
        | _ -> None

    /// 等値述語（列 = 非NULLリテラル）を列参照と値に分解する。
    let private equalityLiteralOf =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match columnLiteralOf a b with
            | Some item -> Some item
            | None -> columnLiteralOf b a
        | _ -> None

    /// 同じテーブルの複合等値の選択性。
    /// 索引prefix NDV（全列が一致するとき）または列ペアNDVを使う。
    let private groupedEqualitySelectivity
        (statsOf: string -> TableStats option)
        (table: string)
        (items: (ColumnRef * SqlValue) list)
        =
        let names = items |> List.map (fun (c, _) -> c.Name)
        let distinctNames = names |> List.distinctBy _.ToLowerInvariant()

        if distinctNames.Length <> names.Length || distinctNames.Length < 2 then
            None
        else
            let nullFactors =
                items
                |> List.map (fun (c, _) ->
                    joinStatsFor statsOf table c.Name
                    |> Option.map (fun (stats, column) -> 1.0 - CostModel.nullRate stats column))

            let nullFactor =
                if nullFactors |> List.forall Option.isSome then
                    Some(nullFactors |> List.choose id |> List.fold (*) 1.0)
                else
                    None

            let indexNdv =
                statsOf table
                |> Option.bind (fun stats ->
                    stats.Indexes
                    |> List.filter (fun index ->
                        index.Columns.Length = distinctNames.Length
                        && sameNameSet index.Columns distinctNames)
                    |> List.choose (fun index -> index.PrefixNDV |> List.tryItem (distinctNames.Length - 1))
                    |> List.sortDescending
                    |> List.tryHead)

            let pairNdv =
                match distinctNames with
                | [ left; right ] -> pairNdvOf statsOf table left right
                | _ -> None

            match nullFactor, indexNdv |> Option.orElse pairNdv with
            | Some nullFactor, Some ndv when ndv > 0L -> Some(nullFactor / float ndv)
            | _ -> None

    /// 同一列への範囲比較の下限/上限。`strict`は `<` / `>` の境界を表す。
    type private ColumnRangeBound =
        | RangeLower of value: SqlValue * strict: bool
        | RangeUpper of value: SqlValue * strict: bool

    /// 比較演算子と値から範囲境界を作る（Gt/Geは下限、Lt/Leは上限）。
    let private boundOf (op: BinaryOp) (value: SqlValue) =
        if op = BinaryOp.Gt || op = BinaryOp.Ge then
            RangeLower(value, op = BinaryOp.Gt)
        else
            RangeUpper(value, op = BinaryOp.Lt)

    /// 連言が列とリテラルの範囲比較なら (列, 下限/上限) を返す。
    /// BETWEENは1つの連言から下限と上限の両方を返す（NOT BETWEENは対象外）。
    let private rangeBoundsOf =
        function
        | Expr.Binary(op, a, b) when op = BinaryOp.Gt || op = BinaryOp.Ge || op = BinaryOp.Lt || op = BinaryOp.Le ->
            match Schema.tryAsColumnRef a, CostModel.literalOf b with
            | Some column, Some value -> Some(column, [ boundOf op value ])
            | _ ->
                match CostModel.literalOf a, Schema.tryAsColumnRef b with
                | Some value, Some column -> Some(column, [ boundOf (flipComparison op) value ])
                | _ -> None
        | Expr.Between(x, low, high, false) ->
            match Schema.tryAsColumnRef x, CostModel.literalOf low, CostModel.literalOf high with
            | Some column, Some lo, Some hi -> Some(column, [ RangeLower(lo, false); RangeUpper(hi, false) ])
            | _ -> None
        | _ -> None

    /// 2つの値の比較（比較できなければNone）。
    let private compareRangeValues (a: SqlValue) (b: SqlValue) =
        match SqlValueCompare.compareValuesV a b with
        | DbOk n -> Some n
        | DbErr _ -> None

    /// 現在の下限/上限へ新しい境界を畳み込む（比較不能ならNone）。
    let private tightenRangeBoundOf (acc: (SqlValue option * SqlValue option) option) (bound: ColumnRangeBound) =
        match acc with
        | None -> None
        | Some(lo, hi) ->
            match bound with
            | RangeLower(value, _) ->
                match lo with
                | None -> Some(Some value, hi)
                | Some current ->
                    compareRangeValues value current
                    |> Option.map (fun n -> Some(if n > 0 then value else current), hi)
            | RangeUpper(value, _) ->
                match hi with
                | None -> Some(lo, Some value)
                | Some current ->
                    compareRangeValues value current
                    |> Option.map (fun n -> lo, Some(if n < 0 then value else current))

    /// 同一列の複数の範囲比較を、最も狭い下限/上限の交差1回で見積る。
    /// 下限が上限を超えるなら0。比較できない値はNone（連言の積に任せる）。
    let private groupedRangeSelectivity
        (statsOf: string -> TableStats option)
        (columnExpr: Expr)
        (bounds: ColumnRangeBound list)
        =
        let tightened = bounds |> List.fold tightenRangeBoundOf (Some(None, None))

        match tightened with
        | None -> None
        | Some(Some lo, Some hi) ->
            match compareRangeValues lo hi with
            | Some n when n > 0 -> Some 0.0
            | Some _ ->
                Some(betweenSelectivity statsOf RangeSelectivity columnExpr (Expr.Value lo) (Expr.Value hi) false)
            | None -> None
        | Some(Some lo, None) -> Some(rangeToLiteralWithStats statsOf RangeSelectivity columnExpr lo BinaryOp.Ge)
        | Some(None, Some hi) -> Some(rangeToLiteralWithStats statsOf RangeSelectivity columnExpr hi BinaryOp.Le)
        | Some(None, None) -> None

    /// 連言の選択性を左から順に掛ける（明示スタックの後置評価）。
    let private computeConjunctSelectivity (statsOf: string -> TableStats option) =
        function
        | [] -> 1.0
        | first :: rest ->
            let work =
                rest
                |> List.fold (fun acc conjunct -> ApplyAnd :: VisitConjunct conjunct :: acc) [ VisitConjunct first ]
                |> List.rev

            selectivityLoop statsOf [] work

    /// 同一テーブルの等値リテラルを（位置, テーブル, 列, 値）で集める。
    let private equalityGroupsOf (conjuncts: Expr list) =
        conjuncts
        |> List.indexed
        |> List.choose (fun (i, conjunct) ->
            equalityLiteralOf conjunct
            |> Option.bind (fun (column, value) ->
                column.Qualifier
                |> Option.map (fun table -> i, table.ToLowerInvariant(), column, value)))
        |> List.groupBy (fun (_, table, _, _) -> table)

    /// 等値グループから選択性と使った連言位置を求める。
    let private equalityFactorsOf
        (statsOf: string -> TableStats option)
        (groups: (string * (int * string * ColumnRef * SqlValue) list) list)
        =
        groups
        |> List.fold
            (fun (matched: Set<int>, factors: float list) (table, items) ->
                let items = items |> List.map (fun (i, _, column, value) -> i, column, value)

                match groupedEqualitySelectivity statsOf table (items |> List.map (fun (_, c, v) -> c, v)) with
                | Some selectivity ->
                    let indices = items |> List.map (fun (i, _, _) -> i) |> Set.ofList
                    Set.union matched indices, selectivity :: factors
                | None -> matched, factors)
            (Set.empty, [])

    /// 同一列の範囲境界を（位置, 列, 境界リスト）で集める（除外位置は飛ばす）。
    let private rangeGroupsOf (conjuncts: Expr list) (excluded: Set<int>) =
        conjuncts
        |> List.indexed
        |> List.filter (fun (i, _) -> not (Set.contains i excluded))
        |> List.choose (fun (i, conjunct) ->
            rangeBoundsOf conjunct |> Option.map (fun (column, bounds) -> i, column, bounds))
        |> List.groupBy (fun (_, column, _) ->
            column.Qualifier |> Option.map _.ToLowerInvariant(), column.Name.ToLowerInvariant())

    /// 範囲グループから選択性と使った連言位置を求める（1件のグループは積に任せる）。
    let private rangeFactorsOf
        (statsOf: string -> TableStats option)
        (matched: Set<int>)
        (equalityFactors: float list)
        (groups: ((string option * string) * (int * ColumnRef * ColumnRangeBound list) list) list)
        =
        groups
        |> List.fold
            (fun (matched: Set<int>, factors: float list) (_, items) ->
                if List.length items < 2 then
                    matched, factors
                else
                    let column = items |> List.head |> fun (_, c, _) -> c
                    let bounds = items |> List.collect (fun (_, _, b) -> b)

                    match groupedRangeSelectivity statsOf (Expr.Column column) bounds with
                    | Some selectivity ->
                        let indices = items |> List.map (fun (i, _, _) -> i) |> Set.ofList
                        Set.union matched indices, selectivity :: factors
                    | None -> matched, factors)
            (matched, equalityFactors)

    /// 単一列の等値で固定された列の値（列キー → 等値の位置と値）。
    let private equalityValuesOf (groups: (string * (int * string * ColumnRef * SqlValue) list) list) =
        groups
        |> List.collect snd
        |> List.groupBy (fun (_, _, column, _) ->
            column.Qualifier |> Option.map _.ToLowerInvariant(), column.Name.ToLowerInvariant())
        |> List.choose (fun (key, items) ->
            match items with
            | [ i, _, _, value ] -> Some(key, (i, value))
            | _ -> None)
        |> Map.ofList

    /// 範囲境界を等値の値で評価する（比較できなければNone）。
    let private boundHoldsOf (value: SqlValue) =
        function
        | RangeLower(lo, strict) ->
            compareRangeValues value lo
            |> Option.map (fun n -> if strict then n > 0 else n >= 0)
        | RangeUpper(hi, strict) ->
            compareRangeValues value hi
            |> Option.map (fun n -> if strict then n < 0 else n <= 0)

    /// 等値で固定された列の範囲グループを判定する。
    /// 戻り値は (矛盾, 等値に吸収する位置集合, 残す範囲グループ)。
    /// 範囲を満たす境界は等値の含意なので選択性へ掛けない。
    let private splitRangesByEquality
        (equalities: Map<(string option * string), int * SqlValue>)
        (groups: ((string option * string) * (int * ColumnRef * ColumnRangeBound list) list) list)
        =
        groups
        |> List.fold
            (fun (conflict: bool, absorbed: Set<int>, remaining) ((key, items) as group) ->
                match equalities.TryFind key with
                | None -> conflict, absorbed, group :: remaining
                | Some(_, value) ->
                    let indices = items |> List.map (fun (i, _, _) -> i) |> Set.ofList
                    let bounds = items |> List.collect (fun (_, _, b) -> b)
                    let results = bounds |> List.map (boundHoldsOf value)

                    if results |> List.exists (fun r -> r = Some false) then
                        true, Set.union absorbed indices, remaining
                    elif results |> List.forall Option.isSome then
                        conflict, Set.union absorbed indices, remaining
                    else
                        conflict, absorbed, group :: remaining)
            (false, Set.empty, [])

    /// WHEREの連言から選択性を推定する。
    /// 同じ列への範囲比較が2つ以上あるときは、独立積ではなく下限/上限の交差で見積る。
    /// 同じ列の等値があるときは、範囲を等値の値で判定する（`w = 0 AND w > 0` は0行）。
    let filterSelectivity (statsOf: string -> TableStats option) (e: Expr) =
        let conjuncts = Predicate.splitConjuncts e
        let equalityGroups = equalityGroupsOf conjuncts
        let equalityMatched, equalityFactors = equalityFactorsOf statsOf equalityGroups

        let conflicted, absorbed, remaining =
            rangeGroupsOf conjuncts equalityMatched
            |> splitRangesByEquality (equalityValuesOf equalityGroups)

        if conflicted then
            0.0
        else
            let matched, factors =
                rangeFactorsOf statsOf (Set.union equalityMatched absorbed) equalityFactors remaining

            if Set.isEmpty matched then
                computeConjunctSelectivity statsOf conjuncts
            else
                let residual =
                    conjuncts
                    |> List.indexed
                    |> List.filter (fun (i, _) -> not (Set.contains i matched))
                    |> List.map (fun (_, conjunct) -> selectivityLoop statsOf [] [ VisitConjunct conjunct ])

                factors @ residual |> List.fold (*) 1.0
