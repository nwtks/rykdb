// ===========================================================================
// OpsAggregateSpill — グループ表のパーティション退避と状態サイズの見積り。
// 依存: AggregateBucket / AggregateState / DbError / DbResult / ExtSort / KeyBuilder / MemoryBudget / Op / SpillGroup / SpillPartition / SqlValue / ValueCodec
// ===========================================================================

namespace RykDb.Core

module internal OpsAggregateSpill =
    /// バケット1件（`Acc`）あたりの上乗せ（レコード・Mapノード・リスト参照）。
    [<Literal>]
    let private AccOverheadBytes = 96L

    /// `SeenRuns` のrun 1件あたりの上乗せ（リストセル + パス文字列）。
    [<Literal>]
    let private SeenRunOverheadBytes = 64L

    /// バケット辞書エントリ1件あたりの上乗せ（バケット + ノード）。
    [<Literal>]
    let private BucketEntryOverheadBytes = 64L

    /// 集約の退避書き込み失敗時にライターを破棄する。
    let private aggAbandon (writer: PartitionWriter) (e: DbError) =
        writer.Abandon()
        err e

    /// 既存バケットの増分バイト数。
    let aggGrownBytesOf
        (ctx: AggregateState.AggContext)
        (bucket: AggregateState.Acc list)
        (next: AggregateState.Acc list)
        =
        max 0L (ctx.SeenBytes next - ctx.SeenBytes bucket)

    /// 退避行に連番を付ける。
    let private aggFrame (s: int64) = Array.append [| SqlValue.Int s |]

    /// グループ表をパーティションへ書き出す。
    let private aggWriteExternal
        (ctx: AggregateState.AggContext)
        (writer: PartitionWriter)
        (startSeq: int64)
        (start: Op)
        =
        SpillPartition.fillPartitions
            writer
            (AggregateBucket.aggKeyOf ctx.Resolve ctx.GroupBy ctx.NormalizeKey)
            aggFrame
            startSeq
            start

    /// 退避ライターを閉じる（失敗時は破棄）。
    let private aggCloseWriter (writer: PartitionWriter) =
        match writer.Close() with
        | Ok() -> ret ()
        | Error e -> aggAbandon writer e

    /// 既存バケットをパーティションの初期状態へ変換する。
    let private aggSeedsOf (ctx: AggregateState.AggContext) =
        ctx.Buckets
        |> Seq.map (fun kv ->
            KeyBuilder.ofValues kv.Key
            |> Result.map (fun encoded -> encoded, struct (ctx.OutputKeys.[kv.Key], kv.Value, ctx.FirstSeen.[kv.Key])))
        |> all

    /// 退避行からGROUP BYキー部分を取り出す。
    let private aggFrameRowOf (f: SqlValue array) = Array.sub f 1 (f.Length - 1)

    /// 退避行から連番とGROUP BYキー部分を取り出す。
    let private aggFramePartsOf (f: Row) =
        match f.[0] with
        | SqlValue.Int s -> Ok(s, aggFrameRowOf f)
        | _ -> DbError.internalError "GROUP BYの退避行が不正です" |> err

    /// 退避行からGROUP BYキーを復元する。
    let private aggKeyOfFrame
        (resolve: Prepared)
        (groupBy: Expr list)
        (normalizeKey: SqlValue array -> SqlValue array)
        (f: SqlValue array)
        =
        aggFramePartsOf f
        >>= fun (_, row) -> AggregateBucket.aggKeyOf resolve groupBy normalizeKey row

    /// パーティション畳み込みの初期状態を作る。
    let private aggSeed (aggs: (AggFunc * bool * bool * Expr) list) =
        struct (Array.empty<SqlValue>, AggregateBucket.aggNewBucket aggs, System.Int64.MaxValue)

    /// 退避行1つをパーティション状態へ畳み込む。
    let private aggAddFrameRow
        (resolve: Prepared)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (budget: MemoryBudget)
        (accs: AggregateState.Acc list)
        (first: int64)
        (s: int64)
        (r: SqlValue array)
        =
        match AggregateBucket.aggKeyOfRow resolve groupBy r with
        | DbOk k ->
            match AggregateBucket.aggAddToBucket aggs resolve budget accs r with
            | DbOk next -> ret struct (k, next, min first s)
            | DbErr e -> err e
        | DbErr e -> err e

    /// 退避行をパーティション状態へ畳み込む。
    let private aggAddFrame
        (resolve: Prepared)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (budget: MemoryBudget)
        struct (_, accs: AggregateState.Acc list, first: int64)
        (f: Row)
        =
        aggFramePartsOf f
        >>= fun (s, row) -> aggAddFrameRow resolve groupBy aggs budget accs first s row

    /// SeenRunsのバイト数を見積もる。
    let private aggSeenRunBytes (bucket: AggregateState.Acc list) =
        bucket
        |> List.sumBy (fun a -> int64 (List.length a.SeenRuns) * SeenRunOverheadBytes)

    /// バケットの使用バイト数を見積もる。
    let aggBucketBytes
        (seenBytes: AggregateState.Acc list -> int64)
        (key: SqlValue array)
        (bucket: AggregateState.Acc list)
        =
        int64 (ValueCodec.managedRowBytes key)
        + AccOverheadBytes * int64 bucket.Length
        + seenBytes bucket
        + aggSeenRunBytes bucket
        + BucketEntryOverheadBytes

    /// パーティション状態のバイト数。
    let private aggStateBytes
        (seenBytes: AggregateState.Acc list -> int64)
        struct (key: SqlValue array, bucket: AggregateState.Acc list, _)
        =
        aggBucketBytes seenBytes key bucket

    /// 退避グループの出力行を作る。
    let private aggGroupRowOf (key: SqlValue array) (first: int64) (finalAccs: AggregateState.Acc list) =
        Array.append
            [| SqlValue.Int first |]
            (Array.append key (finalAccs |> List.map AggregateState.aggFinishAcc |> List.toArray))

    /// パーティション状態を出力行へ変換する。
    let private aggEmitGroup
        (budget: MemoryBudget)
        struct (key: SqlValue array, accs: AggregateState.Acc list, first: int64)
        =
        AggregateBucket.aggFinalizeBucket budget accs
        |> Result.map (fun finalAccs -> Some(aggGroupRowOf key first finalAccs))

    /// 退避パーティションを畳み込む。
    let private aggGroupExternal (ctx: AggregateState.AggContext) (stamp: string) (writer: PartitionWriter) seeds =
        SpillGroup.groupPartitions
            ctx.Budget
            stamp
            (aggKeyOfFrame ctx.Resolve ctx.GroupBy ctx.NormalizeKey)
            (fun () -> aggSeed ctx.Aggs)
            (aggAddFrame ctx.Resolve ctx.GroupBy ctx.Aggs ctx.Budget)
            (aggStateBytes ctx.SeenBytes)
            (aggEmitGroup ctx.Budget)
            seeds
            (writer.Paths |> Array.toList)

    /// 退避行の連番を比較する。
    let private aggCompareFirst (a: SqlValue array) (b: SqlValue array) =
        match a.[0], b.[0] with
        | SqlValue.Int x, SqlValue.Int y -> compare x y
        | _ -> 0

    /// 退避結果を最初の出現順へ並べ、連番列を落とす。
    let private aggSortExternal (ctx: AggregateState.AggContext) (rows: Op) =
        ExtSort.sortRowsWithLimit ctx.Budget () (fun () _ -> DbOk()) aggCompareFirst None rows
        |> Result.map (Op.map (fun f -> DbOk(aggFrameRowOf f)))

    /// グループ表をパーティションへ書き出してライターを閉じる。
    let private aggWriteAndCloseOf
        (ctx: AggregateState.AggContext)
        (writer: PartitionWriter)
        (startSeq: int64)
        (start: Op)
        =
        match aggWriteExternal ctx writer startSeq start with
        | Ok _ -> aggCloseWriter writer
        | Error e -> aggAbandon writer e

    /// グループ表をパーティションへ退避し、マージ済みの遅延Opを返す。
    let aggExternalize (ctx: AggregateState.AggContext) (startSeq: int64) (start: Op) =
        let stamp = System.Guid.NewGuid().ToString "N"

        SpillPartition.openPartitions ctx.Budget.Directory stamp 0 SpillPartition.Partitions
        >>= fun writer ->
            aggWriteAndCloseOf ctx writer startSeq start
            >>= fun () ->
                aggSeedsOf ctx
                >>= fun seeds -> aggGroupExternal ctx stamp writer seeds >>= aggSortExternal ctx
