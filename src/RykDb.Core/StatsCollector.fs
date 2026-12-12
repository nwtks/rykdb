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

    /// ヒストグラムの標本数。
    [<Literal>]
    let private HistogramSamples = 1024

    /// ヒストグラムのバケット数。
    [<Literal>]
    let private HistogramBuckets = 32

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
            let singletons, doubletons =
                counts
                |> Seq.fold
                    (fun (f1: int64, f2: int64) kv ->
                        if kv.Value = 1L then f1 + 1L, f2
                        elif kv.Value = 2L then f1, f2 + 1L
                        else f1, f2)
                    (0L, 0L)

            let estimate =
                if doubletons > 0L then
                    float sampled + float singletons * float singletons / (2.0 * float doubletons)
                elif singletons = sampled then
                    float sampled * float totalRows / float sampleSize
                else
                    float sampled + float singletons * float (singletons - 1L) / 2.0

            let rounded = int64 (System.Math.Round estimate)
            min totalRows (max sampled rounded)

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

    /// 1行を統計の辞書へ加算する。
    let private accumulateRow (acc: StatsAccumulators) (histogramSamples: int) (row: Row) =
        accumulateColumns acc histogramSamples row

        for _, positions, sets in acc.Indexes do
            accumulateIndexKeys positions sets row

        match acc.PrimaryKey with
        | Some(positions, sets) -> accumulateIndexKeys positions sets row
        | None -> ()

    /// 走査を全件消費して統計を加算する（末尾再帰）。
    [<TailCall>]
    let rec private consumeScan
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (tableName: string)
        (accumulate: Row -> unit)
        (totalBytes: float)
        (count: int64)
        (scan: SstScan)
        =
        if count % ProgressIntervalRows = 0L && cancel.IsCancellationRequested then
            SstScan.dispose scan
            err (DbError.cancelled "ANALYZEはキャンセルされました")
        else
            if count % ProgressIntervalRows = 0L then
                progress |> Option.iter (fun report -> report (tableName, count))

            match SstScan.next scan with
            | Error e ->
                SstScan.dispose scan
                err e
            | Ok None -> ret (count, totalBytes)
            | Ok(Some(entry, rest)) ->
                SstEntry.value entry |> Option.iter accumulate

                let totalBytes =
                    match SstEntry.value entry with
                    | Some row -> totalBytes + float (ValueCodec.managedRowBytes row)
                    | None -> totalBytes

                consumeScan cancel progress tableName accumulate totalBytes (count + 1L) rest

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
        if count % ProgressIntervalRows = 0L && cancel.IsCancellationRequested then
            SstScan.dispose scan
            err (DbError.cancelled "ANALYZEはキャンセルされました")
        else
            if count % ProgressIntervalRows = 0L then
                progress |> Option.iter (fun report -> report (tableName, count))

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

    /// サンプルの有無に応じて走査を回し、(全体行数, 標本数, 行バイト合計) を返す。
    let private collectScanTotals
        (tableName: string)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (sample: int option)
        (accumulate: Row -> unit)
        (scan: SstScan)
        =
        match sample |> Option.map (min MaxSampleRows) with
        | None ->
            result {
                let! count, bytes = consumeScan cancel progress tableName accumulate 0.0 0L scan
                return count, count, bytes
            }
        | Some n ->
            let reservoir: Row array = Array.zeroCreate n

            sampleScan cancel progress tableName reservoir 0L 0 1L scan
            |> Result.map (fun (count, sampleCount) ->
                for i in 0 .. sampleCount - 1 do
                    accumulate reservoir.[i]

                let bytes =
                    if sampleCount <= 0 then
                        0.0
                    else
                        let mutable total = 0.0

                        for i in 0 .. sampleCount - 1 do
                            total <- total + float (ValueCodec.managedRowBytes reservoir.[i])

                        total

                count, sampleCount, bytes)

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

    /// 収集結果のレコードを組み立てる。
    let private statsOf
        (schema: TableSchema)
        (totalRows: int64)
        (sampleRows: int64)
        (primaryKeyPrefixNdv: int64 list)
        (columns: ColumnStats list)
        (indexes: IndexStats list)
        (rowBytes: float)
        =
        {
            Table = schema.Name
            RowCount = totalRows
            SampleRows = sampleRows
            PrimaryKeyPrefixNDV = primaryKeyPrefixNdv
            Columns = columns
            Indexes = indexes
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
            let! schema = Catalog.toSchema defn
            let acc = createStatsAccumulators schema state
            let histogramSamples = HistogramSamples
            let histogramBuckets = HistogramBuckets
            let! scan = RowStore.scan schema.Storage [||] 0 state.Store
            let accumulate = accumulateRow acc histogramSamples

            let! totalRows, sampleSize, rowBytesTotal =
                collectScanTotals defn.Name cancel progress sample accumulate scan

            let rowBytes =
                if sampleSize <= 0L then
                    0.0
                else
                    rowBytesTotal / float sampleSize

            let columns =
                buildColumnStats (schema.Columns |> Array.ofList) acc totalRows sampleSize histogramBuckets

            let indexes = buildIndexStats totalRows sampleSize acc.Indexes

            let primaryKeyPrefixNdv =
                match acc.PrimaryKey with
                | Some(_, sets) ->
                    sets
                    |> Array.map (fun set -> estimateNdv totalRows sampleSize set)
                    |> List.ofArray
                | None -> []

            progress |> Option.iter (fun report -> report (defn.Name, totalRows))
            return statsOf schema totalRows sampleSize primaryKeyPrefixNdv columns indexes rowBytes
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
            SqlValue.Int(int64 (System.Math.Round s.RowBytes))
            SqlValue.Text(analyzedAtText s)
        |]

    /// ANALYZEの結果（見出しと1テーブル1行）を作る。
    let rows = List.map row >> Array.ofList >> StatementResult.ofRows 0 columns
