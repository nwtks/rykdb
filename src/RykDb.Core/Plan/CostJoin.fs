// ===========================================================================
// CostJoin — 結合・結合ONの選択性推定。
// 依存: CostModel / CostPredicate / SqlName
// ===========================================================================

namespace RykDb.Core

module internal CostJoin =
    /// 修飾名からテーブル統計と列統計を引く。
    let joinStatsFor (statsOf: string -> TableStats option) (table: string) (name: string) =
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
             |> List.choose (
                 joinStatsFor statsOf leftTable
                 >> Option.map (fun (stats, column) -> 1.0 - CostModel.nullRate stats column)
             ))
            @ (rightNames
               |> List.choose (
                   joinStatsFor statsOf rightTable
                   >> Option.map (fun (stats, column) -> 1.0 - CostModel.nullRate stats column)
               ))

        if List.length factors = List.length leftNames + List.length rightNames then
            Some(factors |> List.fold (*) 1.0)
        else
            None

    /// 同じ名前の集合か（大文字小文字を区別しない）。
    let sameNameSet (a: string list) (b: string list) =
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
    let pairNdvOf (statsOf: string -> TableStats option) (table: string) (leftName: string) (rightName: string) =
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
            (1.0 - CostModel.nullRate sa ca) * (1.0 - CostModel.nullRate sb cb)
            / float (max ca.NDV cb.NDV)
            |> Some
        | Some(sa, ca), _ when ca.NDV > 0L ->
            (1.0 - CostModel.nullRate sa ca) / float ca.NDV
            * CostPredicate.DefaultSelectivity
            |> Some
        | _, Some(sb, cb) when cb.NDV > 0L ->
            (1.0 - CostModel.nullRate sb cb) / float cb.NDV
            * CostPredicate.DefaultSelectivity
            |> Some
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
                Some((known |> List.fold (*) 1.0) * CostPredicate.DefaultSelectivity ** float unknown)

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
            |> List.map (Option.defaultValue CostPredicate.DefaultSelectivity)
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
                | _ -> CostPredicate.DefaultSelectivity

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
                    | _ ->
                        CostPredicate.rangeComparisonSelectivity
                            statsOf
                            CostPredicate.RangeSelectivity
                            CostPredicate.DefaultSelectivity
                            op
                            a
                            b
                        |> Some
                | _ -> None)

        if estimates |> List.forall Option.isNone then
            None
        else
            estimates
            |> List.map (Option.defaultValue CostPredicate.DefaultSelectivity)
            |> List.fold (*) 1.0
            |> Some
