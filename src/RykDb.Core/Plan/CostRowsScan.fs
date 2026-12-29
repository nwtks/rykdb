// ===========================================================================
// CostRowsScan — 走査方法ごとの基本行数見積り（統計・索引・主キーprefix・範囲）。
// 依存: CostPredicate / Logical / ScanMethod / SqlLiteral / SqlName / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal CostRowsScan =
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
                    let selectivities = List.truncate count index.Columns |> List.map (ndvOfName stats)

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
            match indexMcvRowsOf stats indexName values with
            | Some n when n > 0.0 -> max 1.0 (min rows n)
            | _ ->
                match estimateIndexSelectivity stats indexName values.Length with
                | Some selectivity -> scaledRows rows selectivity
                | None -> max 1.0 (rows / IndexLookupRowsDivisor)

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
                            | _ -> acc * CostPredicate.DefaultSelectivity)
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
            match CostPredicate.histogramCdf stats column h, CostPredicate.histogramCdf stats column l with
            | Some hc, Some lc -> hc - lc
            | _ ->
                match column.Min, column.Max with
                | Some mn, Some mx when mx > mn -> (h - l) / (mx - mn)
                | _ -> CostPredicate.RangeSelectivity
        | Some l, None ->
            match CostPredicate.histogramCdf stats column l with
            | Some lc -> 1.0 - lc
            | None ->
                match column.Min, column.Max with
                | Some mn, Some mx when mx > mn -> (mx - l) / (mx - mn)
                | _ -> CostPredicate.RangeSelectivity
        | None, Some h ->
            match CostPredicate.histogramCdf stats column h with
            | Some hc -> hc
            | None ->
                match column.Min, column.Max with
                | Some mn, Some mx when mx > mn -> (h - mn) / (mx - mn)
                | _ -> CostPredicate.RangeSelectivity
        | _ -> 1.0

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
                | None -> CostPredicate.RangeSelectivity
            | None -> CostPredicate.RangeSelectivity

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
    let estimateBaseRows (statsOf: string -> TableStats option) =
        function
        | Logical.Scan(name, method) ->
            match statsOf name with
            | Some stats -> scanRowsWithStatsOf stats method
            | None -> scanRowsWithoutStatsOf method
        | Logical.Values _ -> 1.0
        | _ -> System.Double.PositiveInfinity
