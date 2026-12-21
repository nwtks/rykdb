// ===========================================================================
// CostModel — 見積りで共有する定数・型・プリミティブ。
// 依存: Expr / Schema / SqlName / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal CostModel =
    /// 行ヘッダの管理メモリ概算（バイト）。
    [<Literal>]
    let private RowHeaderBytes = 24.0

    /// SSTableの1ブロックあたりエントリ数（書き出し時の目安）。
    [<Literal>]
    let BlockEntries = 128.0

    /// 型が不明な列の管理メモリ概算（バイト）。
    [<Literal>]
    let private UnknownTypeBytes = 16

    /// 修飾付き列の異なり値数。
    /// 統計が無い・未修飾ならNone。
    /// 列参照から "テーブル統計 × 列統計" を引く。
    let columnWithStatsOf (statsOf: string -> TableStats option) (expr: Expr) =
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
    let numericLiteral =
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
    let ndvProductOfExprs (statsOf: string -> TableStats option) (exprs: Expr list) =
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
    let distinctBoundOfNode (statsOf: string -> TableStats option) =
        function
        | Logical.Project(items, _) -> ndvProductOfExprs statsOf (items |> List.map _.Expression)
        | Logical.Scan(name, _) -> statsOf name |> Option.bind ndvProductOfStats
        | _ -> None

    /// 枝の出力行数の上限（出力列のNDVの積）。
    /// ソート・上限・フィルタは透過する。集約など他のノードはNone。
    [<TailCall>]
    let rec distinctBoundOf (statsOf: string -> TableStats option) =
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
    let qualifierOf (expr: Expr) =
        match Schema.tryAsColumnRef expr with
        | Some(r: ColumnRef) -> r.Qualifier
        | None -> None

    /// NULLの割合。
    let nullRate (stats: TableStats) (column: ColumnStats) =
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
