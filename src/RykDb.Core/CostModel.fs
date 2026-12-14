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

    /// LIKEパターンが末尾%だけのときの選択性。
    [<Literal>]
    let private LikePrefixSelectivity = 0.1

    /// その他のLIKEパターンの選択性。
    [<Literal>]
    let private LikeTextSelectivity = 0.2

    /// セミ / アンチ結合の一致率の見積り。
    type internal SemiJoinEstimate =
        /// 左行のうち一致する割合（等値結合の選択性）。
        | MatchedFraction of float option
        /// 1組の行ペアがONを満たす確率（内側の行数から少なくとも1回一致する確率へ変換する）。
        | PairProbability of float

    /// 見積りの作業項目（明示スタック。「深さ優先の後置評価」を末尾再帰で回す）。
    type internal EstimateWork =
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

    /// 数値リテラル。
    let private numericLiteral =
        literalOf >> Option.bind (SqlValueCompare.asNumeric >> Option.map float)

    /// 上限へ値を畳み込む（既存の上限より小さければ更新）。
    let private tightenBound (bound: float option) (value: float) =
        match bound with
        | Some b -> min b value
        | None -> value
        |> Some

    /// 算術式を剥がしながらNDVの上限を積む（末尾再帰）。
    /// `x % k` は k 以下、`x + c` / `x - c` / `x * c` / `x / k` は x のNDV以下。
    [<TailCall>]
    let rec private ndvBoundLoop (bound: float option) (statsOf: string -> TableStats option) (expr: Expr) =
        match columnWithStatsOf statsOf expr with
        | Some(_, column) when column.NDV > 0L -> tightenBound bound (float column.NDV)
        | _ ->
            match expr with
            | Expr.Binary(BinaryOp.Mod, x, divisor) ->
                match numericLiteral divisor with
                | Some k when k <> 0.0 -> ndvBoundLoop (tightenBound bound (abs k)) statsOf x
                | _ -> None
            | Expr.Binary((BinaryOp.Add | BinaryOp.Sub | BinaryOp.Mul), x, _) -> ndvBoundLoop bound statsOf x
            | Expr.Binary(BinaryOp.Div, x, divisor) ->
                match numericLiteral divisor with
                | Some k when k <> 0.0 ->
                    let next =
                        match columnWithStatsOf statsOf x with
                        | Some(_, column) ->
                            match column.Min, column.Max with
                            | Some lo, Some hi -> tightenBound bound (System.Math.Ceiling((hi - lo) / abs k) + 1.0)
                            | _ -> bound
                        | None -> bound

                    ndvBoundLoop next statsOf x
                | _ -> None
            | _ -> None

    /// 列参照と単純な算術式のNDV（統計が無ければNone）。
    let private ndvOfExpr = ndvBoundLoop None

    /// 式の並びが作る組の異なり数（全列にNDVがあるときだけ）。
    let private ndvProductOfExprs (statsOf: string -> TableStats option) (exprs: Expr list) =
        if List.isEmpty exprs then
            None
        else
            let ndvs = exprs |> List.map (ndvOfExpr statsOf)

            if ndvs |> List.exists Option.isNone then
                None
            else
                ndvs |> List.choose id |> List.fold (*) 1.0 |> Some

    /// テーブル全列のNDVの積（DISTINCTの上限見積り用）。
    let private ndvProductOfStats (stats: TableStats) =
        if List.isEmpty stats.Columns then
            None
        elif stats.Columns |> List.exists (fun c -> c.NDV <= 0L) then
            None
        else
            stats.Columns |> List.map (fun c -> float c.NDV) |> List.fold (*) 1.0 |> Some

    /// ノードの出力異なり行数の上限（Projectの式またはScanの全列NDV）。
    let private distinctBoundOfNode (statsOf: string -> TableStats option) =
        function
        | Logical.Project(items, _) -> ndvProductOfExprs statsOf (items |> List.map _.Expression)
        | Logical.Scan(name, _) -> statsOf name |> Option.bind ndvProductOfStats
        | _ -> None

    /// 枝の出力行数の上限（出力列のNDVの積）。
    /// ソート・上限・フィルタは透過する。集約など他のノードはNone。
    [<TailCall>]
    let rec private distinctBoundOf (statsOf: string -> TableStats option) =
        function
        | Logical.Project _
        | Logical.Scan _ as node -> distinctBoundOfNode statsOf node
        | Logical.Sort(_, child)
        | Logical.Limit(_, _, child)
        | Logical.Filter(_, child) -> distinctBoundOf statsOf child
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
            Some((1.0 - nullRate sa ca) * (1.0 - nullRate sb cb) / float (max ca.NDV cb.NDV))
        | Some(sa, ca), _ when ca.NDV > 0L -> Some((1.0 - nullRate sa ca) / float ca.NDV * DefaultSelectivity)
        | _, Some(sb, cb) when cb.NDV > 0L -> Some((1.0 - nullRate sb cb) / float cb.NDV * DefaultSelectivity)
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
                | None -> nonMcvSelectivityOf stats column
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

    /// ヒストグラムの累積分布を返す（未収集ならNone）。
    /// 等頻度ヒストグラムの境界は `バケット数 + 1` 個ある。
    /// 境界の間は線形補間する（区分一定だと狭い範囲が同じバケットに落ちたとき0になり、
    /// 0行の推定が結合全体へ伝播する）。
    /// 標本統計では最小/最大の外側を完全な0/1にしない。
    let private histogramCdf (stats: TableStats) (histogram: float list) (v: float) =
        let tail = sampledTailOf stats |> Option.defaultValue 0.0

        match histogram with
        | [] -> None
        | [ single ] -> Some(if v < single then tail else 1.0 - tail)
        | _ ->
            let values = Array.ofList histogram
            let last = values.Length - 1

            if v <= values.[0] then Some tail
            elif v >= values.[last] then Some(1.0 - tail)
            else Some(interpolatedCdfOf values v)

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
        | Some(stats, column), Some n ->
            let v = float n

            let selectivity =
                match histogramCdf stats column.Histogram v with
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
        match literalOf b with
        | Some literal -> rangeToLiteralWithStats statsOf rangeSelectivity a literal op
        | None ->
            match literalOf a with
            | Some literal -> rangeToLiteralWithStats statsOf rangeSelectivity b literal (flipComparison op)
            | None -> defaultSelectivity

    /// 列の数値範囲と非NULL率（統計が無い・数値でなければNone）。
    let private rangeOfExpr (statsOf: string -> TableStats option) (expr: Expr) =
        match columnWithStatsOf statsOf expr with
        | Some(stats, column) ->
            match column.Min, column.Max with
            | Some lo, Some hi -> Some(1.0 - nullRate stats column, lo, hi)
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
    let private pairSelectivityOf (statsOf: string -> TableStats option) (on: Expr) =
        let estimates =
            Predicate.splitConjuncts on
            |> List.map (function
                | Expr.Binary(BinaryOp.Eq, _, _) as conjunct -> equalitySelectivity statsOf conjunct
                | Expr.Binary(BinaryOp.Gt | BinaryOp.Ge | BinaryOp.Lt | BinaryOp.Le as op, a, b) ->
                    match qualifierOf a, qualifierOf b with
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
            match columnWithStatsOf statsOf x, numericLiteral low, numericLiteral high with
            | Some(stats, column), Some lo, Some hi ->
                let value =
                    match histogramCdf stats column.Histogram hi, histogramCdf stats column.Histogram lo with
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
                    literalOf v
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
            match columnWithStatsOf statsOf x with
            | Some(stats, column) when column.NDV > 0L ->
                let nonNull = 1.0 - nullRate stats column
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

    /// LIKEの選択性（前方一致 / 部分一致 / その他の既定値）。
    let private likeSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (x: Expr)
        (pattern: Expr)
        (neg: bool)
        =
        let selectivity =
            match literalOf pattern with
            | Some(SqlValue.Text text) when text.IndexOf('%') < 0 && text.IndexOf('_') < 0 ->
                eqToLiteralWithStats statsOf defaultSelectivity x (SqlValue.Text text)
            | literal ->
                let baseSelectivity =
                    match literal with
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

    /// 真偽値のリテラルから選択性を求める（真=1、偽/NULL=0）。
    let private constantTruthSelectivity =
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
            match literalOf y with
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
                    |> Option.map (fun (stats, column) -> 1.0 - nullRate stats column))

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

    /// 同一列への範囲比較の下限/上限。
    type private ColumnRangeBound =
        | RangeLower of SqlValue
        | RangeUpper of SqlValue

    /// 比較演算子と値から範囲境界を作る（Gt/Geは下限、Lt/Leは上限）。
    let private boundOf (op: BinaryOp) (value: SqlValue) =
        if op = BinaryOp.Gt || op = BinaryOp.Ge then
            RangeLower value
        else
            RangeUpper value

    /// 連言が列とリテラルの範囲比較なら (列, 下限/上限) を返す。
    /// BETWEENは1つの連言から下限と上限の両方を返す（NOT BETWEENは対象外）。
    let private rangeBoundsOf =
        function
        | Expr.Binary(op, a, b) when op = BinaryOp.Gt || op = BinaryOp.Ge || op = BinaryOp.Lt || op = BinaryOp.Le ->
            match Schema.tryAsColumnRef a, literalOf b with
            | Some column, Some value -> Some(column, [ boundOf op value ])
            | _ ->
                match literalOf a, Schema.tryAsColumnRef b with
                | Some value, Some column -> Some(column, [ boundOf (flipComparison op) value ])
                | _ -> None
        | Expr.Between(x, low, high, false) ->
            match Schema.tryAsColumnRef x, literalOf low, literalOf high with
            | Some column, Some lo, Some hi -> Some(column, [ RangeLower lo; RangeUpper hi ])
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
            | RangeLower value ->
                match lo with
                | None -> Some(Some value, hi)
                | Some current ->
                    compareRangeValues value current
                    |> Option.map (fun n -> Some(if n > 0 then value else current), hi)
            | RangeUpper value ->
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

    /// WHEREの連言から選択性を推定する。
    /// 同じ列への範囲比較が2つ以上あるときは、独立積ではなく下限/上限の交差で見積る。
    let private filterSelectivity (statsOf: string -> TableStats option) (e: Expr) =
        let conjuncts = Predicate.splitConjuncts e

        let equalityMatched, equalityFactors =
            equalityGroupsOf conjuncts |> equalityFactorsOf statsOf

        let matched, factors =
            rangeGroupsOf conjuncts equalityMatched
            |> rangeFactorsOf statsOf equalityMatched equalityFactors

        if Set.isEmpty matched then
            computeConjunctSelectivity statsOf conjuncts
        else
            let residual =
                conjuncts
                |> List.indexed
                |> List.filter (fun (i, _) -> not (Set.contains i matched))
                |> List.map (fun (_, conjunct) -> selectivityLoop statsOf [] [ VisitConjunct conjunct ])

            factors @ residual |> List.fold (*) 1.0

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
                            | _ -> acc * DefaultSelectivity)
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
            match histogramCdf stats column.Histogram h, histogramCdf stats column.Histogram l with
            | Some hc, Some lc -> hc - lc
            | _ ->
                match column.Min, column.Max with
                | Some mn, Some mx when mx > mn -> (h - l) / (mx - mn)
                | _ -> RangeSelectivity
        | Some l, None ->
            match histogramCdf stats column.Histogram l with
            | Some lc -> 1.0 - lc
            | None ->
                match column.Min, column.Max with
                | Some mn, Some mx when mx > mn -> (mx - l) / (mx - mn)
                | _ -> RangeSelectivity
        | None, Some h ->
            match histogramCdf stats column.Histogram h with
            | Some hc -> hc
            | None ->
                match column.Min, column.Max with
                | Some mn, Some mx when mx > mn -> (h - mn) / (mx - mn)
                | _ -> RangeSelectivity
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
                | None -> RangeSelectivity
            | None -> RangeSelectivity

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
    let private hasJoinEquality (on: Expr) = not (List.isEmpty (joinGroupsOf on))

    /// JOINの子と選択性の作業項目。
    let private joinWorkOf
        (statsOf: string -> TableStats option)
        (kind: JoinKind)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        [
            Visit left
            Visit right
            ApplyJoin(kind, joinSelectivity statsOf on, hasJoinEquality on)
        ]

    /// セミ/アンチのONを評価する統計取得関数（内側Derivedの文脈をfallbackに）。
    let private semiStatsOfOn (statsOf: string -> TableStats option) =
        function
        | Logical.Derived plan ->
            fun name ->
                match statsOf name with
                | Some stats -> Some stats
                | None -> ExecContext.statsOf name plan.Context
        | _ -> statsOf

    /// セミ/アンチの一致率見積り（等値 → 行ペア確率 → 不明）。
    let private semiEstimateOf (statsOf: string -> TableStats option) (on: Expr) =
        match joinSelectivity statsOf on with
        | Some selectivity -> MatchedFraction(Some selectivity)
        | None ->
            match pairSelectivityOf statsOf on with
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
        let statsOfOn = semiStatsOfOn statsOf right
        let estimate = semiEstimateOf statsOfOn on
        [ Visit left; Visit right; ApplySemiJoin(isAnti, estimate) ]

    /// 集合演算の枝と合計の作業項目。
    let private setOpWorkOf (kind: SetOperationKind) (branches: PlannedQuery list) =
        let bounds =
            branches
            |> List.map (fun (branch: PlannedQuery) ->
                distinctBoundOf (fun name -> ExecContext.statsOf name branch.Context) branch.Tree)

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
            let selectivity = filterSelectivity statsOf predicate

            let filtered =
                if v <= 0.0 then
                    0.0
                elif selectivity > 0.0 then
                    max 1.0 (v * selectivity)
                else
                    match constantTruthSelectivity predicate with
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
                        | MatchedFraction None -> l * DefaultSelectivity
                        | PairProbability probability ->
                            let probability = max 0.0 (min 1.0 probability)
                            let matchedFraction = 1.0 - System.Math.Pow(1.0 - probability, r)
                            min l (max 0.0 (l * matchedFraction))
                elif System.Double.IsFinite l then
                    l * DefaultSelectivity
                else
                    System.Double.PositiveInfinity

            let rows = if isAnti then max 0.0 (l - matched) else matched
            let rows = if isAnti && l > 0.0 then max 1.0 rows else rows
            rows :: tail
        | values -> System.Double.PositiveInfinity :: values

    /// 集合演算の行数（枝の行数と異なり上限から）。
    let private setOpRowsOf (kind: SetOperationKind) (n: int) (taken: float list) (effective: float list) =
        match kind with
        | SetOperationKind.UnionAll -> List.sum taken
        | SetOperationKind.Union -> min (List.sum taken) (List.sum effective)
        | SetOperationKind.Intersect -> List.min effective
        | SetOperationKind.Except ->
            let left = List.last effective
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
                    match ndvProductOfExprs statsOf groupBy with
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
                    let distinctRows = distinctBoundOfNode statsOf child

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
