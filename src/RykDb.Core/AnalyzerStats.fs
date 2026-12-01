// ===========================================================================
// AnalyzerStats — 選択性・行数見積り・行幅の統計処理。
// ===========================================================================

namespace RykDb.Core

module internal AnalyzerStats =
    /// テーブル参照を解決してバインディングを作る。
    let bindTable (ctx: ExecContext) (r: TableRef) =
        let realName = r.Name

        ExecContext.schemaOf realName ctx
        |> Result.map (fun schema ->
            {
                Ref = r
                RealName = realName
                Schema = schema
            })

    /// テーブル参照の解決名（別名があれば別名）。
    let refName (b: TableBinding) = defaultArg b.Ref.Alias b.RealName

    /// テーブルの出力スキーマ。
    let schemaOf (b: TableBinding) =
        Schema.ofTable b.RealName b.Ref.Alias b.Schema

    /// 走査結果が昇順で並ぶ列名（主キー / 索引の列）。
    /// 単一行しか返さない走査は空リスト（任意の順序でよい）。
    /// 並び順が保証されない木は None。
    /// <remarks>
    /// マージ結合は「両入力が結合キーで昇順」の場合にだけ使える。
    /// LSM の走査はキーのバイト順 = 主キー / 索引列の SQL 順なので、主キー走査・索引走査はこの並びを返す。
    /// `Filter` / `Limit` は順序を変えない。
    /// </remarks>
    /// 主キー列の並びを返す（主キーが無ければ None）。
    let internal primaryKeyOrder (t: TableSchema) =
        match TableSchema.primaryKeyColumns t |> Array.toList with
        | [] -> None
        | keys -> Some keys

    /// 走査順が保証される列名を木から辿る。
    [<TailCall>]
    let rec internal scanOrderGo (tableOf: string -> TableSchema option) =
        function
        | Logical.Scan(name, ScanMethod.SeqScan)
        | Logical.Scan(name, ScanMethod.RangeScan _) -> tableOf name |> Option.bind primaryKeyOrder
        | Logical.Scan(name, ScanMethod.IndexLookup(indexName, _))
        | Logical.Scan(name, ScanMethod.IndexRangeScan(indexName, _, _)) ->
            tableOf name
            |> Option.bind (fun (t: TableSchema) ->
                t.Indexes
                |> List.tryFind (fun (i: IndexSchema) -> Catalog.eqName i.Name indexName)
                |> Option.map (fun i -> i.Columns))
        | Logical.Scan(_, ScanMethod.PkLookup _) -> Some []
        | Logical.Filter(_, child)
        | Logical.Limit(_, _, child) -> scanOrderGo tableOf child
        | Logical.Values _ -> Some []
        | _ -> None

    /// 走査が出力する列順（昇順）。
    /// 順序を保証できなければ None。
    let scanOrder (tableOf: string -> TableSchema option) = scanOrderGo tableOf

    /// 列名を未使用の結合キー位置へ順に対応付ける。
    [<TailCall>]
    let rec internal alignJoinKeysPick (schema: Schema) (indices: int array) (used: int list) (acc: int list) =
        function
        | [] -> Some(List.rev acc)
        | n :: rest ->
            let hit =
                indices
                |> Array.indexed
                |> Array.tryFind (fun (_, i) -> not (List.contains i used) && SqlName.equal schema.Columns.[i].Name n)

            match hit with
            | Some(_, i) -> alignJoinKeysPick schema indices (i :: used) (i :: acc) rest
            | None -> None

    /// 対応付いた列位置を配列へ整える。
    let internal alignJoinKeysReorder (schema: Schema) (indices: int array) =
        alignJoinKeysPick schema indices [] [] >> Option.map List.toArray

    /// Filter を剥がしながら Scan と述語を探す。
    [<TailCall>]
    let rec internal unwrapScanPreds (preds: Expr list) =
        function
        | Logical.Scan(name, method) -> Some(name, method, preds)
        | Logical.Filter(p, child) -> unwrapScanPreds (p :: preds) child
        | _ -> None

    /// 右部分木の `Scan`（`Filter` を重ねてもよい）から、走査名・走査方法・residual の述語を返す。
    /// インデックス入れ子ループは右部分木を実行しないため、`Filter` の述語は residual として結合時に評価する
    /// （捨てると WHERE の pushdown が消えて結果が変わる）。
    let internal scanOfRight = unwrapScanPreds []

    /// 右部分木を索引で引ける形か（`Scan` か `Filter` の連なり）。
    /// インデックス入れ子ループは右部分木を実行しないため、`Filter` は residual に回して評価する。
    /// 結合順のコスト見積りが実行時と同じ条件で INL を選ぶために使う。
    let canScanJoinRight = scanOfRight >> Option.isSome

    /// 走査名で修飾した列参照を作る。
    let internal absorbedColumn (rightName: string) (name: string) =
        Expr.Column
            {
                Qualifier = Some rightName
                Name = name
            }

    /// 吸収済み等値の述語を再構成する。
    let internal absorbedEquality (rightName: string) (name: string) (value: SqlValue) =
        Expr.Binary(BinaryOp.Eq, absorbedColumn rightName name, Expr.Value value)

    /// 走査方法が吸収した等値述語を `Expr` に再構成する。
    /// `Analyzer.impliedByScan` は `PkLookup` / `IndexLookup` が保証する等値を`Filter` から除くため、
    /// INL では residual に戻さないと結果が変わる。
    /// 索引が見つからない・値の数が合わないなど再構成できないときは None を返し、INL にしない。
    let internal absorbedPredicates (rightTable: TableSchema) (rightName: string) =
        function
        | ScanMethod.PkLookup values ->
            let pkNames =
                rightTable.PrimaryKey
                |> List.choose (fun i -> rightTable.Columns |> List.tryItem i |> Option.map _.Name)

            if pkNames.Length = values.Length then
                Some(List.map2 (absorbedEquality rightName) pkNames (List.ofArray values))
            else
                None
        | ScanMethod.IndexLookup(indexName, values) ->
            rightTable.Indexes
            |> List.tryFind (fun i -> Catalog.eqName i.Name indexName)
            |> Option.bind (fun idx ->
                if values.Length <= idx.Columns.Length then
                    Some(
                        List.map2
                            (absorbedEquality rightName)
                            (List.truncate values.Length idx.Columns)
                            (List.ofArray values)
                    )
                else
                    None)
        | _ -> Some []

    /// 見積りの作業項目（明示スタック。「深さ優先の後置評価」を末尾再帰で回す）。
    type internal EstimateWork =
        | Visit of Logical
        /// 内側の文脈（派生テーブル・集合演算の枝）の統計で部分木を評価する。
        | VisitInContext of ExecContext * Logical
        | ApplyFilter of Expr
        | ApplyJoin of float option
        /// セミ / アンチ結合の適用（アンチなら true, 結合の選択性）。
        | ApplySemiJoin of bool * float option
        /// 直近の n 個の値を合計して 1 つに置き換える（集合演算の枝の合計）。
        | ApplySum of int

    /// 修飾付き列の異なり値数。
    /// 統計が無い・未修飾なら None。
    /// 列参照から "テーブル統計 × 列統計" を引く。
    let internal columnWithStatsOf (statsOf: string -> TableStats option) (expr: Expr) =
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

    /// 式の修飾子（列参照でなければ None）。
    let internal qualifierOf (expr: Expr) =
        match Schema.tryAsColumnRef expr with
        | Some(r: ColumnRef) -> r.Qualifier
        | None -> None

    /// NULL の割合。
    let internal nullRate (stats: TableStats) (column: ColumnStats) =
        if stats.RowCount <= 0L then
            0.0
        else
            float column.Nulls / float stats.RowCount

    /// 結合キーに使える等値か（両側が同じ型の列参照）。
    /// 実行時の `chooseJoinAlgorithmWith` が結合キーにする条件（`tryPair`）と同じで、
    /// 型が違う等値は結合キーにせず residual としてだけ評価する（入れ子ループ）。
    /// 結合順のコスト見積りはこの判定を通った辺だけを INL / マージ / ハッシュの候補にする。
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

    /// 1本の等値述語の結合選択性。
    /// 両側の列に NDV 統計があるときだけ `Some` を返す。
    /// 等値比較は NULL 同士を一致させないため、NULL 率を掛けて除く。
    let equalitySelectivity (statsOf: string -> TableStats option) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match qualifierOf a, qualifierOf b with
            | Some qa, Some qb when not (Catalog.eqName qa qb) ->
                match columnWithStatsOf statsOf a, columnWithStatsOf statsOf b with
                | Some(sa, ca), Some(sb, cb) when ca.NDV > 0L && cb.NDV > 0L ->
                    Some((1.0 - nullRate sa ca) * (1.0 - nullRate sb cb) / float (max ca.NDV cb.NDV))
                | _ -> None
            | _ -> None
        | _ -> None

    /// 型ごとの管理メモリ概算（バイト）。
    let dataTypeBytes =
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

    /// 1行の管理メモリ概算（行ヘッダ + 列の型別サイズ）。型が不明な列は 16 バイト。
    let rowBytesOfTypes (types: DataType option seq) =
        24.0
        + (types
           |> Seq.sumBy (fun dt -> float (dt |> Option.map dataTypeBytes |> Option.defaultValue 16)))

    /// ハッシュ結合の build 側が作業メモリを超えるときに、ディスクへ退避する行数。
    /// 実際の退避はパーティション単位なので、はみ出した割合で近似する。
    /// `workMemBytes < 0` は無制限。
    /// 退避量は結合順のコストと `EXPLAIN` の `spill=` で同じ値を使う。
    let spilledBuildRows (buildRows: float) (buildRowBytes: float) (workMemBytes: float) =
        let buildBytes = buildRows * buildRowBytes

        if workMemBytes < 0.0 || buildBytes <= workMemBytes then
            0.0
        else
            buildRows * (1.0 - workMemBytes / buildBytes)

    /// 同じ名前の集合か（大文字小文字を区別しない）。
    let internal sameNameSet (a: string list) (b: string list) =
        List.length a = List.length b
        && a |> List.forall (fun x -> b |> List.exists (SqlName.equal x))

    /// 修飾名からテーブル統計と列統計を引く。
    let internal joinStatsFor (statsOf: string -> TableStats option) (table: string) (name: string) =
        statsOf table
        |> Option.bind (fun stats ->
            stats.Columns
            |> List.tryFind (fun c -> SqlName.equal c.Name name)
            |> Option.map (fun c -> stats, c))

    /// 索引の先頭 prefix に対する NDV を引く。
    let internal joinPrefixNdv (statsOf: string -> TableStats option) (table: string) (names: string list) =
        statsOf table
        |> Option.bind (fun stats ->
            stats.Indexes
            |> List.tryPick (fun index ->
                let prefix = List.truncate names.Length index.Columns

                if List.length prefix = names.Length && sameNameSet prefix names then
                    index.PrefixNDV |> List.tryItem (names.Length - 1)
                else
                    None))

    /// 結合する列の非 NULL 率の積（統計が揃わなければ None）。
    let internal joinNullFactor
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

    /// 左右の索引 prefix NDV のうち大きい方。
    let internal joinIndexNdv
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

    /// 列ごとの NDV から選択性を求め、統計が欠けた列は 0.1 で穴埋めする。
    let internal joinPerColumnSelectivity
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
                Some((known |> List.fold (*) 1.0) * 0.1 ** float unknown)

    /// 同じテーブル対の複合等値 1グループの選択性。
    let internal joinGroupSelectivity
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

    /// 等値結合の選択性。
    /// 統計が欠けている等値は既定の 0.1 で穴埋めする。
    /// 同じテーブル対の複合等値は、索引 prefix NDV があればそれを使う。
    /// `Some` は「その結合でどれだけ行が減るか」、`None` は統計なし。
    let joinSelectivity (statsOf: string -> TableStats option) (on: Expr) =
        let groups =
            Predicate.splitConjuncts on
            |> List.choose (fun conjunct ->
                match conjunct with
                | Expr.Binary(BinaryOp.Eq, a, b) ->
                    match qualifierOf a, qualifierOf b with
                    | Some qa, Some qb when not (Catalog.eqName qa qb) -> Some conjunct
                    | _ -> None
                | _ -> None)
            |> List.choose (fun conjunct ->
                match conjunct with
                | Expr.Binary(BinaryOp.Eq, a, b) ->
                    match Schema.tryAsColumnRef a, Schema.tryAsColumnRef b with
                    | Some ca, Some cb ->
                        match ca.Qualifier, cb.Qualifier with
                        | Some qa, Some qb when not (Catalog.eqName qa qb) ->
                            Some((qa.ToLowerInvariant(), qb.ToLowerInvariant()), (ca.Name, cb.Name))
                        | _ -> None
                    | _ -> None
                | _ -> None)
            |> List.groupBy fst
            |> List.map (fun (pair, items) -> pair, items |> List.map snd)

        if List.isEmpty groups then
            None
        else
            let estimated =
                groups
                |> List.map (fun (pair, items) -> joinGroupSelectivity statsOf pair items)

            if estimated |> List.forall Option.isNone then
                None
            else
                estimated |> List.map (Option.defaultValue 0.1) |> List.fold (*) 1.0 |> Some

    /// リテラル（負号付きを含む）の値。
    let internal literalOf =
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

    /// 統計付きの列 NDV。
    let internal ndvOfName (stats: TableStats) (name: string) =
        stats.Columns
        |> List.tryFind (fun c -> SqlName.equal c.Name name)
        |> Option.map _.NDV

    /// 数値リテラル。
    let internal numericLiteral =
        literalOf >> Option.bind (SqlValue.asNumeric >> Option.map float)

    /// 否定述語の選択性を反転する。
    let internal selectivityWithNegation (neg: bool) (value: float) =
        if neg then max 0.0 (1.0 - value) else value

    /// 列とリテラルの等値選択性（MCV を優先する）。
    let internal eqToLiteralWithStats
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

    /// ヒストグラムの累積分布を返す（未収集なら None）。
    let internal histogramCdf (histogram: 'a list) (v: 'a) =
        if List.isEmpty histogram then
            None
        else
            let below = histogram |> List.filter (fun x -> x <= v) |> List.length
            Some(float below / float histogram.Length)

    /// 列とリテラルの範囲選択性。
    let internal rangeToLiteralWithStats
        (statsOf: string -> TableStats option)
        (rangeSelectivity: float)
        (columnExpr: Expr)
        (literal: SqlValue)
        (op: BinaryOp)
        =
        match columnWithStatsOf statsOf columnExpr, SqlValue.asNumeric literal with
        | Some(_, column), Some n ->
            let v = float n

            match histogramCdf column.Histogram v with
            | Some cdf ->
                match op with
                | BinaryOp.Gt
                | BinaryOp.Ge -> 1.0 - cdf
                | BinaryOp.Lt
                | BinaryOp.Le -> cdf
                | _ -> rangeSelectivity
            | None ->
                match column.Min, column.Max with
                | Some lo, Some hi when hi > lo ->
                    let selectivity =
                        match op with
                        | BinaryOp.Gt
                        | BinaryOp.Ge -> (hi - v) / (hi - lo)
                        | BinaryOp.Lt
                        | BinaryOp.Le -> (v - lo) / (hi - lo)
                        | _ -> rangeSelectivity

                    max 0.0 (min 1.0 selectivity)
                | _ -> rangeSelectivity
        | _ -> rangeSelectivity

    /// 比較演算子を左右反転する。
    let internal flipComparison =
        function
        | BinaryOp.Gt -> BinaryOp.Lt
        | BinaryOp.Ge -> BinaryOp.Le
        | BinaryOp.Lt -> BinaryOp.Gt
        | BinaryOp.Le -> BinaryOp.Ge
        | other -> other

    /// 等値述語の選択性（列同士 → 列とリテラル → 既定値の順）。
    let internal equalityPredicateSelectivity
        (statsOf: string -> TableStats option)
        (defaultSelectivity: float)
        (a: Expr)
        (b: Expr)
        =
        let sameColumn =
            match Schema.tryAsColumnRef a, Schema.tryAsColumnRef b with
            | Some ca, Some cb ->
                SqlName.equal ca.Name cb.Name
                && match ca.Qualifier, cb.Qualifier with
                   | Some qa, Some qb -> SqlName.equal qa qb
                   | None, None -> true
                   | _ -> false
            | _ -> false

        if sameColumn then
            match columnWithStatsOf statsOf a with
            | Some(stats, column) -> 1.0 - nullRate stats column
            | None -> 1.0
        else
            match columnWithStatsOf statsOf a, columnWithStatsOf statsOf b with
            | Some(sa, ca), Some(sb, cb) when ca.NDV > 0L && cb.NDV > 0L ->
                (1.0 - nullRate sa ca) * (1.0 - nullRate sb cb) / float (max ca.NDV cb.NDV)
            | _ ->
                match literalOf b with
                | Some literal -> eqToLiteralWithStats statsOf defaultSelectivity a literal
                | None ->
                    match literalOf a with
                    | Some literal -> eqToLiteralWithStats statsOf defaultSelectivity b literal
                    | None -> defaultSelectivity

    /// 範囲比較の選択性（リテラル側を左辺へ寄せる）。
    let internal rangeComparisonSelectivity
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

    /// BETWEEN の選択性（ヒストグラム優先、無ければ min/max の線形補間）。
    let internal betweenSelectivity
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

    /// IN リストの選択性（先頭要素の等値選択性 × 要素数）。
    let internal inListSelectivity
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

    /// LIKE の選択性（前方一致 / 部分一致 / その他の既定値）。
    let internal likeSelectivity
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
                    if text.Length <= 1 then 1.0 else 0.1
                | Some(SqlValue.Text _) -> 0.2
                | _ -> defaultSelectivity

            match columnWithStatsOf statsOf x with
            | Some(stats, column) -> baseSelectivity * (1.0 - nullRate stats column)
            | None -> baseSelectivity

        selectivityWithNegation neg selectivity

    /// IS [NOT] NULL の選択性（NULL 率）。
    let internal isNullSelectivity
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
    let internal filterConjunctSelectivity (statsOf: string -> TableStats option) (conjunct: Expr) =
        let defaultSelectivity = 0.1
        let rangeSelectivity = 1.0 / 3.0

        match conjunct with
        | Expr.Binary(BinaryOp.Eq, a, b) -> equalityPredicateSelectivity statsOf defaultSelectivity a b
        | Expr.Binary(BinaryOp.Ne, a, b) -> max 0.0 (1.0 - equalityPredicateSelectivity statsOf defaultSelectivity a b)
        | Expr.Binary(BinaryOp.Gt | BinaryOp.Ge | BinaryOp.Lt | BinaryOp.Le as op, a, b) ->
            rangeComparisonSelectivity statsOf rangeSelectivity defaultSelectivity op a b
        | Expr.Between(x, low, high, neg) -> betweenSelectivity statsOf rangeSelectivity x low high neg
        | Expr.InList(x, values, neg) -> inListSelectivity statsOf defaultSelectivity x values neg
        | Expr.Like(x, pattern, neg, _) -> likeSelectivity statsOf defaultSelectivity x pattern neg
        | Expr.IsNull(x, neg) -> isNullSelectivity statsOf defaultSelectivity x neg
        | _ -> defaultSelectivity

    /// WHERE の連言から選択性を推定する。
    let internal filterSelectivity (statsOf: string -> TableStats option) =
        Predicate.splitConjuncts
        >> List.map (filterConjunctSelectivity statsOf)
        >> List.fold (*) 1.0

    /// 行数の見積り。
    /// 選択性を行数へ適用する（下限 1行）。
    /// 統計が無ければ従来の定数だけを使う。
    /// 結合順の決定（`PlanBuilder`）とインデックス入れ子ループの判断（`chooseJoinAlgorithm`）で同じ値を使う。
    /// 上限なし・未知は `infinity`。
    /// <remarks>
    /// 基本値は走査方法だけで決め、`Filter` 1段ごとに 0.1倍（下限 1）、`Limit` は件数。
    /// 統計があるときは走査の基数を実測行数にし、等値結合を `1 / max(NDV_l, NDV_r)` で見積もる。
    /// 統計が無い結合は従来どおり左右の小さい方（外側の行数は内側で絞られる）。
    /// </remarks>
    let internal scaledRows (rows: float) (selectivity: float) =
        if rows <= 0.0 then 0.0 else max 1.0 (rows * selectivity)

    /// 索引の prefix NDV から選択性を求める。
    let internal estimateIndexSelectivity (stats: TableStats) (indexName: string) (count: int) =
        stats.Indexes
        |> List.tryFind (fun index -> Catalog.eqName index.Name indexName)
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

    /// 走査ノードの基本行数を求める。
    let internal estimateBaseRows (statsOf: string -> TableStats option) =
        function
        | Logical.Scan(name, method) ->
            match statsOf name with
            | Some stats ->
                let rows = float stats.RowCount

                match method with
                | ScanMethod.PkLookup _ -> 1.0
                | ScanMethod.IndexLookup(indexName, values) ->
                    match estimateIndexSelectivity stats indexName values.Length with
                    | Some selectivity -> scaledRows rows selectivity
                    | None -> if rows <= 0.0 then 0.0 else max 1.0 (rows / 10.0)
                | ScanMethod.RangeScan _
                | ScanMethod.IndexRangeScan _ -> if rows <= 0.0 then 0.0 else max 1.0 (rows / 3.0)
                | ScanMethod.SeqScan -> rows
            | None ->
                match method with
                | ScanMethod.PkLookup _ -> 1.0
                | ScanMethod.IndexLookup _ -> 2.0
                | ScanMethod.RangeScan _
                | ScanMethod.IndexRangeScan _ -> 100.0
                | ScanMethod.SeqScan -> 1000.0
        | Logical.Values _ -> 1.0
        | _ -> System.Double.PositiveInfinity

    /// 見積りの作業項目を末尾再帰で畳み込む。
    // 派生テーブル・集合演算の枝は `VisitInContext` を積んで文脈を切り替える。
    // 文脈の引き直しを呼び出しではなく作業項目にしたので自己再帰だけになり、
    // すべての再帰呼び出しが末尾位置になる。
    [<TailCall>]
    let rec internal estimateRowsGo (statsOf: string -> TableStats option) (values: float list) =
        function
        | [] ->
            match values with
            | v :: _ -> v
            | [] -> System.Double.PositiveInfinity
        | Visit node :: rest ->
            match node with
            | Logical.Filter(predicate, child) ->
                estimateRowsGo statsOf values (Visit child :: ApplyFilter predicate :: rest)
            | Logical.Limit(_, n, _) when n >= 0 -> estimateRowsGo statsOf (float n :: values) rest
            | Logical.Limit(_, _, child)
            | Logical.Project(_, child)
            | Logical.Sort(_, child)
            | Logical.Distinct child
            | Logical.Having(_, _, _, child) -> estimateRowsGo statsOf values (Visit child :: rest)
            | Logical.Aggregate(groupBy, _, _) when List.isEmpty groupBy -> estimateRowsGo statsOf (1.0 :: values) rest
            | Logical.Aggregate(_, _, child) -> estimateRowsGo statsOf values (Visit child :: rest)
            | Logical.Join(_, _, on, left, right) ->
                estimateRowsGo
                    statsOf
                    values
                    (Visit left :: Visit right :: ApplyJoin(joinSelectivity statsOf on) :: rest)
            | Logical.SemiJoin(on, left, right) ->
                estimateRowsGo
                    statsOf
                    values
                    (Visit left
                     :: Visit right
                     :: ApplySemiJoin(false, joinSelectivity statsOf on)
                     :: rest)
            | Logical.AntiJoin(on, left, right) ->
                estimateRowsGo
                    statsOf
                    values
                    (Visit left
                     :: Visit right
                     :: ApplySemiJoin(true, joinSelectivity statsOf on)
                     :: rest)
            | Logical.MarkJoin(_, _, _, _, left, _) -> estimateRowsGo statsOf values (Visit left :: rest)
            | Logical.Derived plan -> estimateRowsGo statsOf values (VisitInContext(plan.Context, plan.Tree) :: rest)
            | Logical.SetOp(_, branches) ->
                let work =
                    branches
                    |> List.map (fun (branch: PlannedQuery) -> VisitInContext(branch.Context, branch.Tree))

                estimateRowsGo statsOf values (work @ (ApplySum branches.Length :: rest))
            | leaf -> estimateRowsGo statsOf (estimateBaseRows statsOf leaf :: values) rest
        | VisitInContext(ctx, tree) :: rest ->
            estimateRowsGo (fun name -> ExecContext.statsOf name ctx) values (Visit tree :: rest)
        | ApplyFilter predicate :: rest ->
            match values with
            | v :: tail ->
                let selectivity = filterSelectivity statsOf predicate
                let filtered = if v <= 0.0 then 0.0 else max 1.0 (v * selectivity)
                estimateRowsGo statsOf (filtered :: tail) rest
            | [] -> estimateRowsGo statsOf (1.0 :: values) rest
        | ApplyJoin selectivity :: rest ->
            match values with
            | r :: l :: tail ->
                let joined =
                    match selectivity with
                    | Some sel when System.Double.IsFinite l && System.Double.IsFinite r ->
                        if l <= 0.0 || r <= 0.0 then 0.0 else max 1.0 (l * r * sel)
                    | _ -> min l r

                estimateRowsGo statsOf (joined :: tail) rest
            | _ -> estimateRowsGo statsOf (System.Double.PositiveInfinity :: values) rest
        | ApplySemiJoin(isAnti, selectivity) :: rest ->
            match values with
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
                estimateRowsGo statsOf (rows :: tail) rest
            | _ -> estimateRowsGo statsOf (System.Double.PositiveInfinity :: values) rest
        | ApplySum n :: rest when n <= 0 -> estimateRowsGo statsOf (0.0 :: values) rest
        | ApplySum n :: rest ->
            let taken, remaining = List.splitAt n values

            if List.length taken = n then
                estimateRowsGo statsOf (List.sum taken :: remaining) rest
            else
                estimateRowsGo statsOf (System.Double.PositiveInfinity :: values) rest

    /// 統計から論理木の出力行数を見積る。
    let estimateRowsWith (statsOf: string -> TableStats option) (tree: Logical) =
        estimateRowsGo statsOf [] [ Visit tree ]
