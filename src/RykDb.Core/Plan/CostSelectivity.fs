// ===========================================================================
// CostSelectivity — 結合・述語・WHEREの選択性推定。
// 依存: CostJoin / CostModel / CostPredicate / Expr / Schema / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal CostSelectivity =
    open CostPredicate
    open CostJoin

    /// 統計が無いときの既定の選択性。
    [<Literal>]
    let DefaultSelectivity = CostPredicate.DefaultSelectivity

    /// 範囲比較の既定の選択性（1/3）。
    [<Literal>]
    let RangeSelectivity = CostPredicate.RangeSelectivity

    /// WHEREからテーブル対ごとの等値列対を集める。
    let joinGroupsOf = CostJoin.joinGroupsOf

    /// 等値結合の選択性。
    /// 統計が欠けている等値は既定の0.1で穴埋めする。
    /// 同じテーブル対の複合等値は、索引prefix NDVがあればそれを使う。
    /// `Some` は「その結合でどれだけ行が減るか」、`None` は統計なし。
    let joinSelectivity = CostJoin.joinSelectivity

    /// ヒストグラムの累積分布を返す（未収集ならNone）。
    /// 等頻度ヒストグラムの境界は `バケット数 + 1` 個ある。
    /// 境界の間は線形補間する（区分一定だと狭い範囲が同じバケットに落ちたとき0になり、
    /// 0行の推定が結合全体へ伝播する）。
    /// 標本の最小/最大は真の最小/最大より内側にあるため、最初と最後のバケットは
    /// 列のMin/Maxを錨にして線形に割り当てる（`v < 100`が1行になるのを防ぐ）。
    /// 標本統計では最小/最大の外側を完全な0/1にしない。
    let histogramCdf = CostPredicate.histogramCdf

    /// 結合のONが1組の行ペアで成立する確率。
    /// 等値はNDV、異なるテーブルの範囲比較はmin/maxの一様分布、リテラル比較は範囲選択性で見積る。
    /// 見積れない連言は既定の0.1で穴埋めする（全部見積れなければNone）。
    let pairSelectivityOf = CostJoin.pairSelectivityOf

    /// 真偽値のリテラルから選択性を求める（真=1、偽/NULL=0）。
    let constantTruthSelectivity = CostPredicate.constantTruthSelectivity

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
