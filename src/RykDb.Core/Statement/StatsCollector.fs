// ===========================================================================
// StatsCollector — テーブル統計の収集と適用（ANALYZE）。
// ===========================================================================

namespace RykDb.Core

module internal StatsCollector =
    /// 走査の進捗報告とキャンセル確認の間隔（行数）。
    [<Literal>]
    let private ProgressIntervalRows = 8192L

    /// 線形合同法の乗数（reservoir sampling用）。
    [<Literal>]
    let private LcgMultiplier = 6364136223846793005L

    /// 線形合同法の加数。
    [<Literal>]
    let private LcgIncrement = 1442695040888963407L

    /// ANALYZEの標本数の上限。
    [<Literal>]
    let private MaxSampleRows = 100_000

    /// 列ペアNDV用の行reservoir（全体の先頭ではなく一様標本）。
    /// ANALYZEの所要時間を抑えるため、列NDVの標本より小さくする。
    [<Literal>]
    let private PairSampleRows = 4096

    /// 列ペアNDVを取る列数の上限（8列なら28組）。
    [<Literal>]
    let private PairMaxColumns = 8

    /// ヒストグラムの標本数。
    [<Literal>]
    let private HistogramSamples = 1024

    /// ヒストグラムのバケット数。
    [<Literal>]
    let private HistogramBuckets = 32

    /// テキスト標本の最大件数。
    [<Literal>]
    let private TextSampleLimit = 128

    /// 等頻度の境界位置を選ぶ。
    let private histogramBoundaries (buckets: int) (values: float array) =
        let last = values.Length - 1

        [
            for k in 0..buckets -> values.[int (System.Math.Round(float k * float last / float buckets))]
        ]

    /// 標本から等頻度ヒストグラムの境界を選ぶ（`buckets + 1` 個）。
    /// 値の分布が偏っていても、境界が同じ割合の行を区切るのでCDFの推定がぶれにくい。
    /// 標本が少ないときは全標本をそのまま返す。
    let private equiDepthHistogram (buckets: int) (samples: float list) =
        match samples |> List.sort with
        | [] -> []
        | sorted ->
            let values = Array.ofList sorted

            if values.Length <= buckets then
                List.ofArray values
            else
                histogramBoundaries buckets values

    /// 線形合同法の次の乱数（reservoir sampling用）。
    let private nextRandom (state: int64) = state * LcgMultiplier + LcgIncrement

    /// 標本の件数を全体の件数へスケールする。
    let private scaleCount (sampleSize: int64) (totalRows: int64) (n: int64) =
        if sampleSize <= 0L then
            n
        else
            (n * totalRows + sampleSize / 2L) / sampleSize

    /// reservoirの置換位置を求める。
    /// LCGの状態をそのまま `% bound` に使うと下位ビットの周期が短く、
    /// 置換されるスロットが偏る（昇順の主キーでヒストグラムが低値側に寄る）。
    /// `Hashing.mix` で攪拌してから剰余を取る。
    let private randomIndex (state: int64) (bound: int64) =
        int (Hashing.mix (uint64 state) % uint64 bound)

    /// 2回以上現れた値を多い順に最大mcvLimit個返す（件数は標本→全体へスケール）。
    let private frequentValues
        (mcvLimit: int)
        (totalRows: int64)
        (sampleSize: int64)
        (counts: System.Collections.Generic.Dictionary<string, int64>)
        =
        counts
        |> Seq.filter (fun kv -> kv.Value >= 2L)
        |> Seq.map (fun kv -> kv.Key, scaleCount sampleSize totalRows kv.Value)
        |> Seq.sortByDescending (fun (value, rows) -> rows, value)
        |> Seq.truncate mcvLimit
        |> List.ofSeq

    /// 標本のNULL件数を全体の件数へスケールする（標本が空なら0）。
    let private scaleNulls (totalRows: int64) (sampleSize: int64) (nulls: int64) =
        if sampleSize <= 0L then
            0L
        else
            (nulls * totalRows + sampleSize / 2L) / sampleSize

    /// 標本の1回値・2回値の数を数える。
    let private singletonDoubletonOf (counts: System.Collections.Generic.Dictionary<string, int64>) =
        counts
        |> Seq.fold
            (fun (f1: int64, f2: int64) kv ->
                if kv.Value = 1L then f1 + 1L, f2
                elif kv.Value = 2L then f1, f2 + 1L
                else f1, f2)
            (0L, 0L)

    /// Chao1推定量（重複があれば補正、全値が1回なら線形スケール）。
    let private ndvEstimateOf
        (sampled: int64)
        (singletons: int64)
        (doubletons: int64)
        (totalRows: int64)
        (sampleSize: int64)
        =
        if doubletons > 0L then
            float sampled + float singletons * float singletons / (2.0 * float doubletons)
        elif singletons = sampled then
            float sampled * float totalRows / float sampleSize
        else
            float sampled + float singletons * float (singletons - 1L) / 2.0

    /// 標本の異なり値数を全体へ推定する。
    /// 単純な線形スケール（観測NDV × 全体行数 ÷ 標本行数）は、
    /// 観測NDVが標本サイズに近い列（重複の多い列）で大きく過大評価する。
    /// 重複があればChao1推定量、全値が1回ずつなら線形スケールを使う。
    /// 結果は観測値以上・全体の行数以下に収める。
    let estimateNdv
        (totalRows: int64)
        (sampleSize: int64)
        (counts: System.Collections.Generic.Dictionary<string, int64>)
        =
        let sampled = int64 counts.Count

        if sampleSize <= 0L || sampleSize >= totalRows || sampled <= 0L then
            sampled
        else
            let singletons, doubletons = singletonDoubletonOf counts
            let estimate = ndvEstimateOf sampled singletons doubletons totalRows sampleSize
            let rounded = int64 (System.Math.Round estimate)
            min totalRows (max sampled rounded)

    /// 列ペアreservoirの状態（reservoir内件数・走査件数・乱数状態）。
    /// 走査ループから値として引き回す（共有の可変状態を持たない）。
    [<Struct>]
    type private PairReservoirState = { Count: int; Seen: int64; Rng: int64 }

    /// 統計収集で共有する可変のアキュムレータ一式。
    /// 1回のANALYZEの間だけ使う（モジュールスコープには置かない）。
    type private StatsAccumulators =
        {
            /// 列ごとの値（SQLリテラル表記）と出現数。
            ColumnSets: System.Collections.Generic.Dictionary<string, int64> array
            /// 列位置ごとのNULL数。
            NullCounts: System.Collections.Generic.Dictionary<int, int64>
            /// 列位置ごとの数値の最小・最大。
            MinMax: System.Collections.Generic.Dictionary<int, struct (float * float)>
            /// ヒストグラム用のreservoir標本。
            NumericSamples: System.Collections.Generic.Dictionary<int, float list>
            /// 標本に数えた数値の件数。
            NumericSeen: System.Collections.Generic.Dictionary<int, int64>
            /// reservoirの乱数状態。
            NumericRng: System.Collections.Generic.Dictionary<int, int64>
            /// 索引・索引列の位置・prefixごとのキー集合。
            Indexes: (IndexDefinition * int array * System.Collections.Generic.Dictionary<string, int64> array) list
            /// 主キー列の位置とprefixごとのキー集合。
            PrimaryKey: (int array * System.Collections.Generic.Dictionary<string, int64> array) option
            /// 列ペアNDV用に選んだ列位置（最大8列）。
            PairPositions: int array
            /// 列ペアNDV用の行reservoir。
            PairSamples: Row array
        }

    /// 索引ごとの列位置とprefixキー集合を作る（解決できない索引は除外）。
    let private indexAccumulatorsOf (schemaColumns: ColumnDefinition array) (schema: TableSchema) (state: ExecState) =
        Catalog.indexesOf schema.Name state.Catalog
        |> List.choose (fun index ->
            let positions =
                index.Columns
                |> List.map (fun name -> schemaColumns |> Array.tryFindIndex (fun col -> SqlName.equal col.Name name))

            if positions |> List.exists Option.isNone then
                None
            else
                Some(
                    index,
                    positions |> List.choose id |> Array.ofList,
                    Array.init index.Columns.Length (fun _ -> System.Collections.Generic.Dictionary<string, int64>())
                ))

    /// 主キー列の位置とprefixキー集合を作る。
    let private primaryKeyAccumulatorOf (schemaColumns: ColumnDefinition array) (schema: TableSchema) =
        let positions = schema.PrimaryKey |> Array.ofList

        if Array.isEmpty positions then
            None
        else
            let columns = positions |> Array.map (fun i -> schemaColumns.[i].Name)
            Some(positions, Array.init columns.Length (fun _ -> System.Collections.Generic.Dictionary<string, int64>()))

    /// 列ペアNDVを取る列位置（主キー・索引列を優先し、最大8列）。
    let private pairPositionsOf (schemaColumns: ColumnDefinition array) (schema: TableSchema) (state: ExecState) =
        let positionOf name =
            schemaColumns |> Array.tryFindIndex (fun c -> SqlName.equal c.Name name)

        let preferred =
            schema.PrimaryKey
            @ (Catalog.indexesOf schema.Name state.Catalog
               |> List.collect (fun i -> i.Columns |> List.choose positionOf))

        let rest = [ 0 .. schemaColumns.Length - 1 ]

        preferred @ rest
        |> List.distinct
        |> List.truncate PairMaxColumns
        |> Array.ofList

    /// テーブルの列と索引からアキュムレータを作る。
    let private createStatsAccumulators (schema: TableSchema) (state: ExecState) =
        let schemaColumns = schema.Columns |> Array.ofList
        let indexes = indexAccumulatorsOf schemaColumns schema state

        {
            ColumnSets =
                Array.init schemaColumns.Length (fun _ -> System.Collections.Generic.Dictionary<string, int64>())
            NullCounts = System.Collections.Generic.Dictionary<int, int64>()
            MinMax = System.Collections.Generic.Dictionary<int, struct (float * float)>()
            NumericSamples = System.Collections.Generic.Dictionary<int, float list>()
            NumericSeen = System.Collections.Generic.Dictionary<int, int64>()
            NumericRng = System.Collections.Generic.Dictionary<int, int64>()
            Indexes = indexes
            PrimaryKey = primaryKeyAccumulatorOf schemaColumns schema
            PairPositions = pairPositionsOf schemaColumns schema state
            PairSamples = Array.zeroCreate PairSampleRows
        }

    /// 文字列キーの出現数を1増やす（なければ1）。
    let private bumpCount (counts: System.Collections.Generic.Dictionary<string, int64>) (key: string) =
        match counts.TryGetValue key with
        | true, n -> counts.[key] <- n + 1L
        | _ -> counts.[key] <- 1L

    /// 列位置ごとの件数を1増やす（なければ1）。
    let private bumpPosition (counts: System.Collections.Generic.Dictionary<int, int64>) (position: int) =
        match counts.TryGetValue position with
        | true, n -> counts.[position] <- n + 1L
        | _ -> counts.[position] <- 1L

    /// 数値列の最小・最大を更新する。
    let private updateMinMax
        (minMax: System.Collections.Generic.Dictionary<int, struct (float * float)>)
        (position: int)
        (v: float)
        =
        match minMax.TryGetValue position with
        | true, struct (lo, hi) -> minMax.[position] <- struct (min lo v, max hi v)
        | _ -> minMax.[position] <- struct (v, v)

    /// reservoirの乱数状態を取り出す（無ければ1）。
    let private sampleStateOf (rng: System.Collections.Generic.Dictionary<int, int64>) (position: int) =
        match rng.TryGetValue position with
        | true, s -> s
        | _ -> 1L

    /// reservoirの1スロットを新しい値で置き換える。
    let private replaceSample
        (samples: System.Collections.Generic.Dictionary<int, float list>)
        (position: int)
        (j: int)
        (v: float)
        =
        samples.[position] <-
            samples.[position]
            |> List.mapi (fun k existing -> if k = j then v else existing)

    /// reservoir標本へ1件加える（`seen` は加算後の件数）。
    let private addSample
        (samples: System.Collections.Generic.Dictionary<int, float list>)
        (rng: System.Collections.Generic.Dictionary<int, int64>)
        (limit: int)
        (position: int)
        (seen: int64)
        (v: float)
        =
        let current =
            match samples.TryGetValue position with
            | true, xs -> xs
            | _ -> []

        if List.length current < limit then
            samples.[position] <- v :: current
        else
            let state = nextRandom (sampleStateOf rng position)
            rng.[position] <- state
            let j = randomIndex state seen

            if j < limit then
                replaceSample samples position j v

    /// 列値1つ分（NULL以外）の統計を加算する。
    let private accumulateValue (acc: StatsAccumulators) (histogramSamples: int) (position: int) (value: SqlValue) =
        bumpCount acc.ColumnSets.[position] (SqlLiteral.toSqlLiteral value)

        match SqlValueCompare.asNumeric value with
        | Some d ->
            let v = float d
            updateMinMax acc.MinMax position v
            bumpPosition acc.NumericSeen position
            addSample acc.NumericSamples acc.NumericRng histogramSamples position acc.NumericSeen.[position] v
        | None -> ()

    /// 索引キーの1列分を集合へ加え、アキュムレータを進める。
    let private addIndexKeyPart
        (sets: System.Collections.Generic.Dictionary<string, int64> array)
        (row: Row)
        (key: string, k: int)
        (pos: int)
        =
        if pos < row.Length then
            let part = SqlLiteral.toSqlLiteral row.[pos]
            let next = key + string part.Length + ":" + part
            bumpCount sets.[k] next
            next, k + 1
        else
            key, k + 1

    /// 索引1本分のキー集合へ行の値を加える。
    let private accumulateIndexKeys
        (positions: int array)
        (sets: System.Collections.Generic.Dictionary<string, int64> array)
        (row: Row)
        =
        positions |> Array.fold (addIndexKeyPart sets row) ("", 0) |> ignore

    /// 行の各列を統計へ加算する。
    let private accumulateColumns (acc: StatsAccumulators) (histogramSamples: int) (row: Row) =
        row
        |> Array.iteri (fun i value ->
            if i < acc.ColumnSets.Length then
                if SqlValue.isNull value then
                    bumpPosition acc.NullCounts i
                else
                    accumulateValue acc histogramSamples i value)

    /// 列ペアNDV用のreservoirへ1行加える（状態は値として返す）。
    let private accumulatePairSample (samples: Row array) (state: PairReservoirState) (row: Row) =
        let seen = state.Seen + 1L

        if state.Count < samples.Length then
            samples.[state.Count] <- row

            { state with
                Count = state.Count + 1
                Seen = seen
            }
        else
            let rng = nextRandom state.Rng
            let j = randomIndex rng seen

            if j < samples.Length then
                samples.[j] <- row

            { state with Seen = seen; Rng = rng }

    /// 1行を統計の辞書へ加算する（列ペアreservoirの状態を更新して返す）。
    let private accumulateRow (acc: StatsAccumulators) (histogramSamples: int) (state: PairReservoirState) (row: Row) =
        accumulateColumns acc histogramSamples row
        let state = accumulatePairSample acc.PairSamples state row

        for _, positions, sets in acc.Indexes do
            accumulateIndexKeys positions sets row

        match acc.PrimaryKey with
        | Some(positions, sets) -> accumulateIndexKeys positions sets row
        | None -> ()

        state

    /// 進捗間隔でキャンセルが要求されたか。
    let private cancelledAt (cancel: System.Threading.CancellationToken) (count: int64) =
        count % ProgressIntervalRows = 0L && cancel.IsCancellationRequested

    /// 進捗間隔なら報告する。
    let private reportProgress (progress: (string * int64 -> unit) option) (tableName: string) (count: int64) =
        if count % ProgressIntervalRows = 0L then
            progress |> Option.iter (fun report -> report (tableName, count))

    /// 走査を全件消費して統計を加算する（末尾再帰）。
    /// reservoirの状態は引数と戻り値で引き回す（共有の可変状態を使わない）。
    [<TailCall>]
    let rec private consumeScan
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (tableName: string)
        (accumulate: PairReservoirState -> Row -> PairReservoirState)
        (totalBytes: float)
        (count: int64)
        (state: PairReservoirState)
        (scan: SstScan)
        =
        if cancelledAt cancel count then
            SstScan.dispose scan
            err (DbError.cancelled "ANALYZEはキャンセルされました")
        else
            reportProgress progress tableName count

            match SstScan.next scan with
            | Error e ->
                SstScan.dispose scan
                err e
            | Ok None -> ret (count, totalBytes, state)
            | Ok(Some(entry, rest)) ->
                let state, totalBytes =
                    match SstEntry.value entry with
                    | Some row -> accumulate state row, totalBytes + float (ValueCodec.managedRowBytes row)
                    | None -> state, totalBytes

                consumeScan cancel progress tableName accumulate totalBytes (count + 1L) state rest

    /// reservoir samplingで標本を集める（末尾再帰）。
    /// 標本は固定長配列に保持し、置換は O(1) で行う
    /// （リストの作り直しは標本数に比例するため、大きな `SAMPLE n` で O(N×n) になる）。
    [<TailCall>]
    let rec private sampleScan
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (tableName: string)
        (reservoir: Row array)
        (count: int64)
        (sampleCount: int)
        (rng: int64)
        (scan: SstScan)
        =
        if cancelledAt cancel count then
            SstScan.dispose scan
            err (DbError.cancelled "ANALYZEはキャンセルされました")
        else
            reportProgress progress tableName count

            match SstScan.next scan with
            | Error e ->
                SstScan.dispose scan
                err e
            | Ok None -> ret (count, sampleCount)
            | Ok(Some(entry, rest)) ->
                match SstEntry.value entry with
                | None -> sampleScan cancel progress tableName reservoir count sampleCount rng rest
                | Some row ->
                    let rng = nextRandom rng
                    let count = count + 1L
                    let capacity = reservoir.Length

                    if sampleCount < capacity then
                        reservoir.[sampleCount] <- row
                        sampleScan cancel progress tableName reservoir count (sampleCount + 1) rng rest
                    else
                        let j = randomIndex rng count

                        if j < capacity then
                            reservoir.[j] <- row

                        sampleScan cancel progress tableName reservoir count sampleCount rng rest

    /// 標本走査から (全体行数, 標本数, 行バイト合計, reservoir状態) を求める。
    let private sampledTotalsOf
        (tableName: string)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (n: int)
        (accumulate: PairReservoirState -> Row -> PairReservoirState)
        (initialState: PairReservoirState)
        (scan: SstScan)
        =
        let reservoir: Row array = Array.zeroCreate n

        sampleScan cancel progress tableName reservoir 0L 0 1L scan
        |> Result.map (fun (count, sampleCount) ->
            let state =
                Seq.init sampleCount (fun i -> reservoir.[i])
                |> Seq.fold accumulate initialState

            let bytes =
                Seq.init sampleCount (fun i -> reservoir.[i])
                |> Seq.sumBy (fun row -> float (ValueCodec.managedRowBytes row))

            count, int64 sampleCount, bytes, state)

    /// サンプルの有無に応じて走査を回し、(全体行数, 標本数, 行バイト合計, reservoir状態) を返す。
    let private collectScanTotals
        (tableName: string)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (sample: int option)
        (accumulate: PairReservoirState -> Row -> PairReservoirState)
        (initialState: PairReservoirState)
        (scan: SstScan)
        =
        match sample |> Option.map (min MaxSampleRows) with
        | None ->
            result {
                let! count, bytes, state =
                    consumeScan cancel progress tableName accumulate 0.0 0L initialState scan

                return count, count, bytes, state
            }
        | Some n -> sampledTotalsOf tableName cancel progress n accumulate initialState scan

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
            | true, samples -> equiDepthHistogram histogramBuckets samples
            | _ -> []

        {
            Name = col.Name
            NDV = estimateNdv totalRows sampleSize acc.ColumnSets.[i]
            Nulls = scaleNulls totalRows sampleSize nulls
            Min = minValue
            Max = maxValue
            Histogram = histogram
            Mcv = frequentValues mcvLimit totalRows sampleSize acc.ColumnSets.[i]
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
                |> Array.map (fun set -> estimateNdv totalRows sampleSize set)
                |> List.ofArray
        }

    /// 索引ごとのprefix NDVを組み立てる。
    let private buildIndexStats (totalRows: int64) (sampleSize: int64) =
        List.map (indexStatsOf totalRows sampleSize)

    /// 列位置のNULL率（範囲外なら0）。
    let private nullRateOf (columns: ColumnStats array) (totalRows: int64) (position: int) =
        if position < columns.Length && totalRows > 0L then
            float columns.[position].Nulls / float totalRows
        else
            0.0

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
                    bumpCount counts (pairKeyOf left right)

        counts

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

            let ndv = estimateNdv nonNullRows nonNull counts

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

    /// 標本1行あたりの管理メモリ（標本が無ければ0）。
    let private sampleRowBytesOf (sampleSize: int64) (rowBytesTotal: float) =
        if sampleSize <= 0L then
            0.0
        else
            rowBytesTotal / float sampleSize

    /// 主キーprefixごとのNDV。
    let private primaryKeyPrefixNdvOf (totalRows: int64) (sampleSize: int64) =
        function
        | Some(_, sets) -> sets |> Array.map (estimateNdv totalRows sampleSize) |> List.ofArray
        | None -> []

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
            let! schema = Catalog.toSchema defn
            let acc = createStatsAccumulators schema state
            let histogramSamples = HistogramSamples
            let histogramBuckets = HistogramBuckets
            let! scan = RowStore.scan schema.Storage [||] 0 state.Store
            let accumulate = accumulateRow acc histogramSamples
            let initialPairState = { Count = 0; Seen = 0L; Rng = 1L }

            let! totalRows, sampleSize, rowBytesTotal, pairState =
                collectScanTotals defn.Name cancel progress sample accumulate initialPairState scan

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

    /// テーブルの列名が収集時と一致するか（大文字小文字は区別しない）。
    let private sameColumns (stats: TableStats) (defn: TableDefinition) =
        let current = defn.Columns |> List.map _.Name.ToLowerInvariant()
        let analyzed = stats.Columns |> List.map _.Name.ToLowerInvariant()
        current = analyzed

    /// 収集開始時点の統計の増分を返す（無ければ0）。
    let private changesAtCollect (table: string) (c: Catalog) =
        Catalog.findStats table c |> Option.map _.Changes |> Option.defaultValue 0L

    /// 収集開始後の変更行数を求める（現在値が前回より小さければ現在値）。
    let private changesSinceCollectOf (table: string) (baseline: Catalog) (current: Catalog) =
        let now = changesAtCollect table current
        let before = changesAtCollect table baseline
        if now < before then now else now - before

    /// 現在のカタログに適用できる統計だけを残す。
    let private applicableStatsOf (baseline: Catalog) (stats: TableStats list) (state: ExecState) =
        stats
        |> List.choose (fun s ->
            match Catalog.findTable s.Table state.Catalog with
            | Some defn when sameColumns s defn ->
                let liveIndexes =
                    Catalog.indexesOf s.Table state.Catalog |> List.map _.IndexName |> Set.ofList

                Some
                    { s with
                        Changes = changesSinceCollectOf s.Table baseline state.Catalog
                        Indexes = s.Indexes |> List.filter (fun i -> Set.contains i.Name liveIndexes)
                    }
            | _ -> None)

    /// 適用可能な統計をカタログへ畳み込む。
    let private catalogWithStats (stats: TableStats list) (catalog: Catalog) =
        stats |> List.fold (fun c s -> Catalog.addStats s c) catalog

    /// 収集済みの統計を最新のカタログへ適用して保存する（短いwriteGateの内側で実行する）。
    /// <remarks>
    /// 収集のあいだにDDLが入り得る。テーブルが消えた場合と、
    /// 列が変わった場合（ALTER）は、その統計を破棄する
    /// （古い列名の統計を残すと、最適化が誤った列を参照する）。
    /// `Changes` は収集開始後のcommit分だけを残す
    /// （`baseline` は収集を始めた時点のカタログ。収集前の古い行数は0に戻る）。
    /// </remarks>
    let apply (baseline: Catalog) (stats: TableStats list) (state: ExecState) =
        let applicable = applicableStatsOf baseline stats state
        let nextCatalog = catalogWithStats applicable state.Catalog

        ExecState.saved nextCatalog state
        |> Result.map (ExecState.clearStatsDeltas (applicable |> List.map _.Table))

    /// 収集対象のテーブル定義を返す（名前がNoneなら全テーブル）。
    let private tablesToCollect (table: string option) (state: ExecState) =
        match table with
        | Some name ->
            match Catalog.findTable name state.Catalog with
            | Some defn -> ret [ defn ]
            | None -> err (sprintf "テーブル%sが存在しません" name |> DbError.notFound)
        | None -> ret state.Catalog.Tables

    /// 統計を収集する（保存しない）。名前がNoneなら全テーブル。
    let collect
        (table: string option)
        (sample: int option)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (state: ExecState)
        =
        tablesToCollect table state
        >>= fun defns ->
            defns
            |> List.map (fun defn -> collectStats defn state sample cancel progress)
            |> all

module internal AnalyzeResult =
    /// ANALYZEの結果の見出し。
    let private columns =
        [|
            "table"
            "rows"
            "columns"
            "ndv"
            "nulls"
            "ranges"
            "indexes"
            "histograms"
            "mcv"
            "pairs"
            "row_bytes"
            "analyzed_at"
        |]

    /// 列ごとのNDVを `名前=値` の並びにする。
    let private columnNdvText (s: TableStats) =
        s.Columns
        |> List.map (fun c -> sprintf "%s=%d" c.Name c.NDV)
        |> String.concat ","

    /// 列ごとのNULL数を `名前=値` の並びにする。
    let private columnNullsText (s: TableStats) =
        s.Columns
        |> List.map (fun c -> sprintf "%s=%d" c.Name c.Nulls)
        |> String.concat ","

    /// 列の数値範囲を表示用文字列にする。
    let private columnRangeText (c: ColumnStats) =
        match c.Min, c.Max with
        | Some lo, Some hi -> sprintf "%s=[%g,%g]" c.Name lo hi
        | _ -> ""

    /// 列の数値範囲を並べる。
    let private columnRangesText (s: TableStats) =
        s.Columns
        |> List.map columnRangeText
        |> List.filter ((<>) "")
        |> String.concat ","

    /// 索引ごとのprefix NDVを並べる。
    let private indexPrefixText (s: TableStats) =
        s.Indexes
        |> List.map (fun i -> sprintf "%s=%A" i.Name i.PrefixNDV)
        |> String.concat ","

    /// ヒストグラムを持つ列の件数を並べる。
    let private histogramText (s: TableStats) =
        s.Columns
        |> List.filter (fun c -> not (List.isEmpty c.Histogram))
        |> List.map (fun c -> sprintf "%s:%d" c.Name (List.length c.Histogram))
        |> String.concat ","

    /// MCVを持つ列の件数を並べる。
    let private mcvText (s: TableStats) =
        s.Columns
        |> List.filter (fun c -> not (List.isEmpty c.Mcv))
        |> List.map (fun c -> sprintf "%s:%d" c.Name (List.length c.Mcv))
        |> String.concat ","

    /// 列ペアのNDVを `左,右=NDV` の並びにする。
    let private pairNdvText (s: TableStats) =
        s.ColumnPairs
        |> List.map (fun p -> sprintf "%s,%s=%d" p.Left p.Right p.NDV)
        |> String.concat ";"

    /// 解析時刻をISO 8601で表す。
    let private analyzedAtText (s: TableStats) =
        match s.AnalyzedAt with
        | Some t -> t.UtcDateTime.ToString("o", System.Globalization.CultureInfo.InvariantCulture)
        | None -> ""

    /// ANALYZEの結果1行。
    let private row (s: TableStats) =
        [|
            SqlValue.Text s.Table
            SqlValue.Int s.RowCount
            SqlValue.Int(int64 s.Columns.Length)
            SqlValue.Text(columnNdvText s)
            SqlValue.Text(columnNullsText s)
            SqlValue.Text(columnRangesText s)
            SqlValue.Text(indexPrefixText s)
            SqlValue.Text(histogramText s)
            SqlValue.Text(mcvText s)
            SqlValue.Text(pairNdvText s)
            SqlValue.Int(int64 (System.Math.Round s.RowBytes))
            SqlValue.Text(analyzedAtText s)
        |]

    /// ANALYZEの結果（見出しと1テーブル1行）を作る。
    let rows = List.map row >> Array.ofList >> StatementResult.ofRows 0 columns
