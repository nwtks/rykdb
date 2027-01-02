// ===========================================================================
// StatsSampling — ANALYZEの走査・アキュムレータ・reservoir標本。
// 依存: Catalog / DbError / SqlLiteral / SqlName / SqlValue / SqlValueCompare / SstEntry / SstScan / StatsMath / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// 列ペアreservoirの状態（reservoir内件数・走査件数・乱数状態）。
/// 走査ループから値として引き回す（共有の可変状態を持たない）。
[<Struct>]
type internal PairReservoirState = { Count: int; Seen: int64; Rng: int64 }

/// 統計収集で共有する可変のアキュムレータ一式。
/// 1回のANALYZEの間だけ使う（モジュールスコープには置かない）。
type internal StatsAccumulators =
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

module internal StatsSampling =
    /// 走査の進捗報告とキャンセル確認の間隔（行数）。
    [<Literal>]
    let private ProgressIntervalRows = 8192L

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

    /// 列ペアreservoirの初期状態。
    let InitialPairReservoirState = { Count = 0; Seen = 0L; Rng = 1L }

    /// 文字列キーの出現数を1増やす（なければ1）。
    let bumpCount (counts: System.Collections.Generic.Dictionary<string, int64>) (key: string) =
        match counts.TryGetValue key with
        | true, n -> counts.[key] <- n + 1L
        | _ -> counts.[key] <- 1L

    /// 索引1件の列位置とprefixキー集合を作る（列を解決できなければNone）。
    let private indexAccumulatorOf (schemaColumns: ColumnDefinition array) (index: IndexDefinition) =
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
            )

    /// 索引ごとの列位置とprefixキー集合を作る（解決できない索引は除外）。
    let private indexAccumulatorsOf (schemaColumns: ColumnDefinition array) (schema: TableSchema) (state: ExecState) =
        Catalog.indexesOf schema.Name state.Catalog
        |> List.choose (indexAccumulatorOf schemaColumns)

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
    let createStatsAccumulators (schema: TableSchema) (state: ExecState) =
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

    /// 数値列の最小・最大を更新する。
    let private updateMinMax
        (minMax: System.Collections.Generic.Dictionary<int, struct (float * float)>)
        (position: int)
        (v: float)
        =
        match minMax.TryGetValue position with
        | true, struct (lo, hi) -> minMax.[position] <- struct (min lo v, max hi v)
        | _ -> minMax.[position] <- struct (v, v)

    /// 列位置ごとの件数を1増やす（なければ1）。
    let private bumpPosition (counts: System.Collections.Generic.Dictionary<int, int64>) (position: int) =
        match counts.TryGetValue position with
        | true, n -> counts.[position] <- n + 1L
        | _ -> counts.[position] <- 1L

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
            let state = StatsMath.nextRandom (sampleStateOf rng position)
            rng.[position] <- state
            let j = StatsMath.randomIndex state seen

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
            let rng = StatsMath.nextRandom state.Rng
            let j = StatsMath.randomIndex rng seen

            if j < samples.Length then
                samples.[j] <- row

            { state with Seen = seen; Rng = rng }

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

    /// 1行を統計の辞書へ加算する（列ペアreservoirの状態を更新して返す）。
    let accumulateRow (acc: StatsAccumulators) (histogramSamples: int) (state: PairReservoirState) (row: Row) =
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

    /// 1エントリをreservoirへ取り込み、更新後の行数・標本数・乱数状態を返す。
    let private sampleEntry (reservoir: Row array) (count: int64) (sampleCount: int) (rng: int64) (entry: SstEntry) =
        match SstEntry.value entry with
        | ValueSome row ->
            let rng = StatsMath.nextRandom rng
            let count = count + 1L
            let capacity = reservoir.Length

            if sampleCount < capacity then
                reservoir.[sampleCount] <- row
                count, sampleCount + 1, rng
            else
                let j = StatsMath.randomIndex rng count

                if j < capacity then
                    reservoir.[j] <- row

                count, sampleCount, rng
        | ValueNone -> count, sampleCount, rng

    /// チャンクのエントリを標本へ取り込む。
    [<TailCall>]
    let rec private sampleChunk
        (tableName: string)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (reservoir: Row array)
        (entries: SstEntry array)
        (i: int)
        (stop: int)
        (count: int64)
        (sampleCount: int)
        (rng: int64)
        =
        if i >= stop then
            ret (count, sampleCount, rng)
        elif cancelledAt cancel count then
            DbError.cancelled "ANALYZEはキャンセルされました" |> err
        else
            reportProgress progress tableName count

            let count, sampleCount, rng =
                sampleEntry reservoir count sampleCount rng entries.[i]

            sampleChunk tableName cancel progress reservoir entries (i + 1) stop count sampleCount rng

    /// reservoir samplingで標本を集める。
    /// 標本は固定長配列に保持し、置換は O(1) で行う
    /// （リストの作り直しは標本数に比例するため、大きな `SAMPLE n` で O(N×n) になる）。
    [<TailCall>]
    let rec private sampleScan
        (tableName: string)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (reservoir: Row array)
        (scan: SstScan)
        (count: int64)
        (sampleCount: int)
        (rng: int64)
        =
        if cancelledAt cancel count then
            SstScan.dispose scan
            DbError.cancelled "ANALYZEはキャンセルされました" |> err
        else
            reportProgress progress tableName count

            match SstScan.nextStep scan with
            | SstStepEntries(entries, start, stop, rest) ->
                match sampleChunk tableName cancel progress reservoir entries start stop count sampleCount rng with
                | Ok(count2, sampleCount2, rng2) ->
                    sampleScan tableName cancel progress reservoir rest count2 sampleCount2 rng2
                | Error e ->
                    SstScan.dispose scan
                    err e
            | SstStepDone -> ret (count, sampleCount)
            | SstStepError e ->
                SstScan.dispose scan
                err e

    /// reservoirの標本から行バイト合計と集計状態を求める。
    let private reservoirSummary
        (accumulate: PairReservoirState -> Row -> PairReservoirState)
        (initialState: PairReservoirState)
        (reservoir: Row array)
        (sampleCount: int)
        =
        let state =
            Seq.init sampleCount (fun i -> reservoir.[i])
            |> Seq.fold accumulate initialState

        let bytes =
            Seq.init sampleCount (fun i -> reservoir.[i])
            |> Seq.sumBy (fun row -> float (ValueCodec.managedRowBytes row))

        bytes, state

    /// 標本走査から (全体行数, 標本数, 行バイト合計, reservoir状態) を求める。
    let private sampledTotalsOf
        (accumulate: PairReservoirState -> Row -> PairReservoirState)
        (scan: SstScan)
        (tableName: string)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (initialState: PairReservoirState)
        (n: int)
        =
        result {
            let reservoir: Row array = Array.zeroCreate n
            let! count, sampleCount = sampleScan tableName cancel progress reservoir scan 0L 0 1L
            let bytes, state = reservoirSummary accumulate initialState reservoir sampleCount
            return count, int64 sampleCount, bytes, state
        }

    /// 1エントリの行をアキュムレータへ加算し、消費バイトを更新する。
    let private consumeEntry
        (accumulate: PairReservoirState -> Row -> PairReservoirState)
        (totalBytes: float)
        (state: PairReservoirState)
        (entry: SstEntry)
        =
        match SstEntry.value entry with
        | ValueSome row -> accumulate state row, totalBytes + float (ValueCodec.managedRowBytes row)
        | ValueNone -> state, totalBytes

    /// チャンクのエントリを統計へ加算する。
    [<TailCall>]
    let rec private consumeChunk
        (accumulate: PairReservoirState -> Row -> PairReservoirState)
        (tableName: string)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (entries: SstEntry array)
        (i: int)
        (stop: int)
        (state: PairReservoirState)
        (totalBytes: float)
        (count: int64)
        =
        if i >= stop then
            ret (state, totalBytes, count)
        elif cancelledAt cancel count then
            DbError.cancelled "ANALYZEはキャンセルされました" |> err
        else
            reportProgress progress tableName count
            let state, totalBytes = consumeEntry accumulate totalBytes state entries.[i]
            consumeChunk accumulate tableName cancel progress entries (i + 1) stop state totalBytes (count + 1L)

    /// 走査を全件消費して統計を加算する。
    /// reservoirの状態は引数と戻り値で引き回す（共有の可変状態を使わない）。
    [<TailCall>]
    let rec private consumeScan
        (accumulate: PairReservoirState -> Row -> PairReservoirState)
        (tableName: string)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (scan: SstScan)
        (state: PairReservoirState)
        (totalBytes: float)
        (count: int64)
        =
        if cancelledAt cancel count then
            SstScan.dispose scan
            DbError.cancelled "ANALYZEはキャンセルされました" |> err
        else
            reportProgress progress tableName count

            match SstScan.nextStep scan with
            | SstStepEntries(entries, start, stop, rest) ->
                match consumeChunk accumulate tableName cancel progress entries start stop state totalBytes count with
                | Ok(state2, totalBytes2, count2) ->
                    consumeScan accumulate tableName cancel progress rest state2 totalBytes2 count2
                | Error e ->
                    SstScan.dispose scan
                    err e
            | SstStepDone -> ret (count, totalBytes, state)
            | SstStepError e ->
                SstScan.dispose scan
                err e

    /// サンプルの有無に応じて走査を回し、(全体行数, 標本数, 行バイト合計, reservoir状態) を返す。
    let collectScanTotals
        (accumulate: PairReservoirState -> Row -> PairReservoirState)
        (scan: SstScan)
        (tableName: string)
        (cancel: System.Threading.CancellationToken)
        (progress: (string * int64 -> unit) option)
        (sample: int option)
        (initialState: PairReservoirState)
        =
        result {
            match sample |> Option.map (min MaxSampleRows) with
            | Some n -> return! sampledTotalsOf accumulate scan tableName cancel progress initialState n
            | None ->
                let! count, bytes, state =
                    consumeScan accumulate tableName cancel progress scan initialState 0.0 0L

                return count, count, bytes, state
        }
