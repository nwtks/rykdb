// ===========================================================================
// StatsCollector — テーブル統計の収集（ANALYZE）と集計結果の組み立て。
// 依存: Catalog / DataType / DbError / RowStore / SqlLiteral / SqlValue / StatsMath / StatsSampling
// ===========================================================================

namespace RykDb.Core

module internal StatsCollector =
    /// ヒストグラムの標本数。
    [<Literal>]
    let private HistogramSamples = 1024

    /// ヒストグラムのバケット数。
    [<Literal>]
    let private HistogramBuckets = 32

    /// テキスト標本の最大件数。
    [<Literal>]
    let private TextSampleLimit = 128

    /// 標本1行あたりの管理メモリ（標本が無ければ0）。
    let private sampleRowBytesOf (sampleSize: int64) (rowBytesTotal: float) =
        if sampleSize <= 0L then
            0.0
        else
            rowBytesTotal / float sampleSize

    /// 1列の統計を組み立てる。
    let private columnStatsOf
        (histogramBuckets: int)
        (mcvLimit: int)
        (totalRows: int64)
        (sampleSize: int64)
        (acc: StatsAccumulators)
        (i: int)
        (col: ColumnDefinition)
        =
        let nulls =
            match acc.NullCounts.TryGetValue i with
            | true, n -> n
            | _ -> 0L

        let minValue, maxValue =
            match acc.MinMax.TryGetValue i with
            | true, struct (lo, hi) -> Some lo, Some hi
            | _ -> None, None

        let histogram =
            match acc.NumericSamples.TryGetValue i with
            | true, samples -> StatsMath.equiDepthHistogram histogramBuckets samples
            | _ -> []

        {
            Name = col.Name
            NDV = StatsMath.estimateNdv totalRows sampleSize acc.ColumnSets.[i]
            Nulls = StatsMath.scaleNulls totalRows sampleSize nulls
            Min = minValue
            Max = maxValue
            Histogram = histogram
            Mcv = StatsMath.frequentValues mcvLimit totalRows sampleSize acc.ColumnSets.[i]
        }

    /// 列ごとの統計を組み立てる。
    let private buildColumnStats
        (schemaColumns: ColumnDefinition array)
        (acc: StatsAccumulators)
        (totalRows: int64)
        (sampleSize: int64)
        (histogramBuckets: int)
        =
        let mcvLimit = 32

        schemaColumns
        |> Array.indexed
        |> Array.map (fun (i, col) -> columnStatsOf histogramBuckets mcvLimit totalRows sampleSize acc i col)
        |> List.ofArray

    /// 1つの索引のprefix NDVを組み立てる（標本なら全体へスケールする）。
    let private indexStatsOf
        (totalRows: int64)
        (sampleSize: int64)
        (index: IndexDefinition, _, sets: System.Collections.Generic.Dictionary<string, int64> array)
        =
        {
            Name = index.IndexName
            Columns = index.Columns
            PrefixNDV =
                sets
                |> Array.map (fun set -> StatsMath.estimateNdv totalRows sampleSize set)
                |> List.ofArray
        }

    /// 索引ごとのprefix NDVを組み立てる。
    let private buildIndexStats (totalRows: int64) (sampleSize: int64) =
        List.map (indexStatsOf totalRows sampleSize)

    /// 列ペアのキー（長さ付きの2値を連結）。
    let private pairKeyOf (left: SqlValue) (right: SqlValue) =
        let leftText = SqlLiteral.toSqlLiteral left
        let rightText = SqlLiteral.toSqlLiteral right

        string leftText.Length
        + ":"
        + leftText
        + "|"
        + string rightText.Length
        + ":"
        + rightText

    /// 1組の列位置の非NULL値の組を数える。
    let private pairCountsOf (rows: Row array) (leftPos: int) (rightPos: int) =
        let counts = System.Collections.Generic.Dictionary<string, int64>()

        for row in rows do
            if leftPos < row.Length && rightPos < row.Length then
                let left = row.[leftPos]
                let right = row.[rightPos]

                if not (SqlValue.isNull left) && not (SqlValue.isNull right) then
                    StatsSampling.bumpCount counts (pairKeyOf left right)

        counts

    /// 列位置のNULL率（範囲外なら0）。
    let private nullRateOf (columns: ColumnStats array) (totalRows: int64) (position: int) =
        if position < columns.Length && totalRows > 0L then
            float columns.[position].Nulls / float totalRows
        else
            0.0

    /// 1組の列ペア統計を組み立てる（NDVが1以下ならNone）。
    let private columnPairOf
        (schemaColumns: ColumnDefinition array)
        (columnArray: ColumnStats array)
        (totalRows: int64)
        (leftPos: int)
        (rightPos: int)
        (counts: System.Collections.Generic.Dictionary<string, int64>)
        =
        let nonNull = counts.Values |> Seq.sum

        if nonNull > 0L then
            let nonNullRows =
                max
                    1L
                    (int64 (
                        float totalRows
                        * (1.0 - nullRateOf columnArray totalRows leftPos)
                        * (1.0 - nullRateOf columnArray totalRows rightPos)
                    ))

            let ndv = StatsMath.estimateNdv nonNullRows nonNull counts

            if ndv > 1L then
                Some
                    {
                        Left = schemaColumns.[leftPos].Name
                        Right = schemaColumns.[rightPos].Name
                        NDV = ndv
                    }
            else
                None
        else
            None

    /// 列ペアNDVを組み立てる（reservoir標本から全体へスケールする）。
    let private buildColumnPairs
        (schemaColumns: ColumnDefinition array)
        (columns: ColumnStats list)
        (totalRows: int64)
        (acc: StatsAccumulators)
        (pairCount: int)
        =
        let positions = acc.PairPositions

        if pairCount < 2 || positions.Length < 2 || totalRows <= 0L then
            []
        else
            let rows = Array.sub acc.PairSamples 0 pairCount
            let columnArray = Array.ofList columns

            [
                for a in 0 .. positions.Length - 2 do
                    for b in a + 1 .. positions.Length - 1 do
                        let leftPos = positions.[a]
                        let rightPos = positions.[b]
                        let counts = pairCountsOf rows leftPos rightPos

                        match columnPairOf schemaColumns columnArray totalRows leftPos rightPos counts with
                        | Some pair -> yield pair
                        | None -> ()
            ]

    /// 主キーprefixごとのNDV。
    let private primaryKeyPrefixNdvOf (totalRows: int64) (sampleSize: int64) =
        function
        | Some(_, sets) -> sets |> Array.map (StatsMath.estimateNdv totalRows sampleSize) |> List.ofArray
        | None -> []

    /// SQLリテラル表記の引用符を外す（'' は ' に戻す）。
    let private unquoteLiteral (literal: string) =
        if literal.Length >= 2 && literal.[0] = '\'' && literal.[literal.Length - 1] = '\'' then
            literal.Substring(1, literal.Length - 2).Replace("''", "'")
        else
            literal

    /// テキスト列の前方一致見積り用に、異なる値を並び順のまま等間隔で間引く。
    /// 列の集合キーはSQLリテラル表記（`'...'`）なので、引用符を外して保存する。
    let private buildTextSamples (schemaColumns: ColumnDefinition array) (acc: StatsAccumulators) =
        schemaColumns
        |> Array.indexed
        |> Array.choose (fun (i, col) ->
            if col.DataType <> DataType.Text then
                None
            else
                let values = acc.ColumnSets.[i].Keys |> Seq.sort |> Seq.toArray

                if values.Length = 0 then
                    None
                else
                    let take = min TextSampleLimit values.Length
                    let step = max 1 (values.Length / take)

                    let samples =
                        [
                            for k in 0 .. take - 1 -> values.[min (values.Length - 1) (k * step)] |> unquoteLiteral
                        ]

                    Some(col.Name, samples))
        |> List.ofArray

    /// 収集結果のレコードを組み立てる。
    let private statsOf
        (schema: TableSchema)
        (totalRows: int64)
        (sampleRows: int64)
        (primaryKeyPrefixNdv: int64 list)
        (columns: ColumnStats list)
        (indexes: IndexStats list)
        (columnPairs: ColumnPairStats list)
        (textSamples: (string * string list) list)
        (rowBytes: float)
        =
        {
            Table = schema.Name
            RowCount = totalRows
            SampleRows = sampleRows
            PrimaryKeyPrefixNDV = primaryKeyPrefixNdv
            Columns = columns
            Indexes = indexes
            ColumnPairs = columnPairs
            TextSamples = textSamples
            AnalyzedAt = Some System.DateTimeOffset.UtcNow
            Changes = 0L
            RowBytes = rowBytes
        }

    /// テーブルの行数、列NDV・NULL数・数値範囲、索引prefix NDVを収集する。
    /// `sample` がSome nならreservoir samplingでn行だけを標本にする。
    let private collectStats
        (defn: TableDefinition)
        (state: ExecState)
        (sample: int option)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        =
        progress |> Option.iter (fun report -> report (defn.Name, 0L))

        result {
            let! schema = Catalog.toTableSchema defn
            let acc = StatsSampling.createStatsAccumulators schema state
            let histogramSamples = HistogramSamples
            let histogramBuckets = HistogramBuckets
            let! scan = RowStoreScan.scan schema.Storage [||] 0 state.Store
            let accumulate = StatsSampling.accumulateRow acc histogramSamples
            let initialPairState = StatsSampling.InitialPairReservoirState

            let! totalRows, sampleSize, rowBytesTotal, pairState =
                StatsSampling.collectScanTotals accumulate scan defn.Name cancel progress sample initialPairState

            let rowBytes = sampleRowBytesOf sampleSize rowBytesTotal

            let columns =
                buildColumnStats (schema.Columns |> Array.ofList) acc totalRows sampleSize histogramBuckets

            let indexes = buildIndexStats totalRows sampleSize acc.Indexes

            let columnPairs =
                buildColumnPairs (schema.Columns |> Array.ofList) columns totalRows acc pairState.Count

            let primaryKeyPrefixNdv = primaryKeyPrefixNdvOf totalRows sampleSize acc.PrimaryKey
            progress |> Option.iter (fun report -> report (defn.Name, totalRows))
            let textSamples = buildTextSamples (schema.Columns |> Array.ofList) acc

            return
                statsOf schema totalRows sampleSize primaryKeyPrefixNdv columns indexes columnPairs textSamples rowBytes
        }

    /// 収集対象のテーブル定義を返す（名前がNoneなら全テーブル）。
    let private tablesToCollect (table: string option) (state: ExecState) =
        match table with
        | Some name ->
            match Catalog.findTable name state.Catalog with
            | Some defn -> ret [ defn ]
            | None -> sprintf "テーブル%sが存在しません" name |> DbError.notFound |> err
        | None -> ret state.Catalog.Tables

    /// 統計を収集する（保存しない）。
    /// 名前がNoneなら全テーブル。
    let collect
        (table: string option)
        (sample: int option)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (state: ExecState)
        =
        result {
            let! defns = tablesToCollect table state

            return!
                defns
                |> List.map (fun defn -> collectStats defn state sample cancel progress)
                |> all
        }
