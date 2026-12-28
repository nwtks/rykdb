// ===========================================================================
// OpsAggregate — GROUP BY / HAVING集約の実行、パーティション退避とストリーミング集約。
// 依存: AggExpr / AggregateState / Bytes / DbError / Eval / EvalPrepare / ExtSort / KeyBuilder / MemoryBudget / Op / SpillGroup / SpillRun / SqlValue / SqlValueCompare / ValueCodec
// ===========================================================================

namespace RykDb.Core

module internal OpsAggregate =
    /// HAVINGを張る。
    /// 集約値・グループ値をスロット参照へ置き換えた述語を計画時に1回だけ作り、
    /// 行ごとの評価では列位置を引くだけにする。
    /// 置換後に残った列参照はスロットのスキーマで解決できずNameErrorになる。
    let havingFilter (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) (predicate: Expr) =
        match AggExpr.prepareAggExprs groupBy aggs [ predicate ] with
        | Ok(resolve, [ p ]) -> ret (fun row -> Eval.matchesWithV resolve row p)
        | Ok _ -> err (DbError.internalError "HAVINGの置換結果が不正です")
        | Error e -> err e

    /// 既存バケットの増分バイト数。
    let private aggGrownBytesOf
        (ctx: AggregateState.AggContext)
        (bucket: AggregateState.Acc list)
        (next: AggregateState.Acc list)
        =
        max 0L (ctx.SeenBytes next - ctx.SeenBytes bucket)

    /// 使用量が上限を超えるか。
    let private aggExceededOf (ctx: AggregateState.AggContext) (used: int64) (size: int64) =
        MemoryBudget.exceeded (ctx.Budget.Work, used + size)

    /// GROUP BY式1つを評価してキー配列へ詰める。
    let private aggFillOne (resolve: Prepared) (row: Row) (keys: SqlValue array) (i: int) (e: Expr) =
        match Eval.evalWithV resolve row e with
        | DbErr er -> DbErr er
        | DbOk v ->
            keys.[i] <- v
            DbOk()

    /// GROUP BY式を評価してキー配列へ詰める再帰本体。
    [<TailCall>]
    let rec private aggFillKeys (resolve: Prepared) (row: Row) (keys: SqlValue array) (i: int) =
        function
        | [] -> DbOk keys
        | e :: tail ->
            match aggFillOne resolve row keys i e with
            | DbOk() -> aggFillKeys resolve row keys (i + 1) tail
            | DbErr er -> DbErr er

    /// 入力行からGROUP BYキーを作る。
    let private aggKeyOfRow (resolve: Prepared) (groupBy: Expr list) (row: Row) =
        match groupBy with
        | [] -> DbOk Array.empty<SqlValue>
        | _ ->
            let keys = Array.zeroCreate<SqlValue> groupBy.Length
            aggFillKeys resolve row keys 0 groupBy

    /// GROUP BYキーを符号化する。
    let private aggKeyOf
        (resolve: Prepared)
        (groupBy: Expr list)
        (normalizeKey: SqlValue array -> SqlValue array)
        (r: SqlValue array)
        =
        match groupBy with
        | [] -> ret Array.empty<byte>
        | _ ->
            match aggKeyOfRow resolve groupBy r with
            | DbOk k -> KeyBuilder.ofValues (normalizeKey k)
            | DbErr e -> err e

    /// 退避行に連番を付ける。
    let private aggFrame (s: int64) = Array.append [| SqlValue.Int s |]

    /// グループ表をパーティションへ書き出す。
    let private aggWriteExternal
        (ctx: AggregateState.AggContext)
        (writer: PartitionWriter)
        (startSeq: int64)
        (start: Op)
        =
        SpillPartition.fillPartitions writer (aggKeyOf ctx.Resolve ctx.GroupBy ctx.NormalizeKey) aggFrame startSeq start

    /// 退避ライターを閉じる（失敗時は破棄）。
    let private aggCloseWriter (writer: PartitionWriter) =
        match writer.Close() with
        | Ok() -> ret ()
        | Error e -> AggregateState.aggAbandon writer e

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
        | _ -> err (DbError.internalError "GROUP BYの退避行が不正です")

    /// 退避行からGROUP BYキーを復元する。
    let private aggKeyOfFrame
        (resolve: Prepared)
        (groupBy: Expr list)
        (normalizeKey: SqlValue array -> SqlValue array)
        (f: SqlValue array)
        =
        aggFramePartsOf f >>= fun (_, row) -> aggKeyOf resolve groupBy normalizeKey row

    /// 空のバケットを作る。
    let private aggNewBucket =
        List.map (fun (f, _, _, _) -> AggregateState.aggEmptyAcc f)

    /// パーティション畳み込みの初期状態を作る。
    let private aggSeed (aggs: (AggFunc * bool * bool * Expr) list) =
        struct (Array.empty<SqlValue>, aggNewBucket aggs, System.Int64.MaxValue)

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
        match aggKeyOfRow resolve groupBy r with
        | DbOk k ->
            match AggregateState.aggAddToBucket aggs resolve budget accs r with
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
        |> List.sumBy (fun a -> int64 (List.length a.SeenRuns) * AggregateState.SeenRunOverheadBytes)

    /// バケットの使用バイト数を見積もる。
    let private aggBucketBytes seenBytes (key: SqlValue array) (bucket: AggregateState.Acc list) =
        int64 (ValueCodec.managedRowBytes key)
        + AggregateState.AccOverheadBytes * int64 bucket.Length
        + seenBytes bucket
        + aggSeenRunBytes bucket
        + AggregateState.BucketEntryOverheadBytes

    /// パーティション状態のバイト数。
    let private aggStateBytes
        (seenBytes: AggregateState.Acc list -> int64)
        struct (key: SqlValue array, accs: AggregateState.Acc list, _)
        =
        aggBucketBytes seenBytes key accs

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
        AggregateState.aggFinalizeBucket budget accs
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
        | Ok _ ->
            match aggCloseWriter writer with
            | Ok() -> ret ()
            | Error e -> err e
        | Error e -> AggregateState.aggAbandon writer e

    /// グループ表をパーティションへ退避し、マージ済みの遅延Opを返す。
    let private aggExternalize (ctx: AggregateState.AggContext) (startSeq: int64) (start: Op) =
        let stamp = System.Guid.NewGuid().ToString "N"

        SpillPartition.openPartitions ctx.Budget.Directory stamp 0 SpillPartition.Partitions
        >>= fun writer ->
            aggWriteAndCloseOf ctx writer startSeq start
            >>= fun () ->
                aggSeedsOf ctx
                >>= fun seeds -> aggGroupExternal ctx stamp writer seeds >>= aggSortExternal ctx

    /// 既存バケットへ1行を畳み込む。
    let private aggAddExistingOf (ctx: AggregateState.AggContext) (bucket: AggregateState.Acc list) (row: Row) =
        AggregateState.aggAddToBucket ctx.Aggs ctx.Resolve ctx.Budget bucket row

    /// 新規バケットを登録する。
    let private aggRegisterNewOf
        (ctx: AggregateState.AggContext)
        (key: SqlValue array)
        (k: SqlValue array)
        (bucket: AggregateState.Acc list)
        (seq: int64)
        =
        ctx.Buckets.[key] <- bucket
        ctx.OutputKeys.[key] <- k
        ctx.FirstSeen.[key] <- seq

    /// 入力行をグループ表へ畳み込む（末尾再帰）。上限超過時は退避する。
    [<TailCall>]
    let rec private aggConsume (ctx: AggregateState.AggContext) (order: Row list) (used: int64) (seq: int64) (cur: Op) =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> AggregateState.aggFinish ctx order
        | OpStep.OpRow(row, nxt) ->
            match aggKeyOfRow ctx.Resolve ctx.GroupBy row with
            | DbOk k ->
                let key = ctx.NormalizeKey k

                match ctx.Buckets.TryGetValue key with
                | true, bucket ->
                    match aggAddExistingOf ctx bucket row with
                    | DbOk next ->
                        ctx.Buckets.[key] <- next
                        let grown = aggGrownBytesOf ctx bucket next

                        if aggExceededOf ctx used grown then
                            aggExternalize ctx (seq + 1L) nxt
                        else
                            aggConsume ctx order (used + grown) (seq + 1L) nxt
                    | DbErr e -> err e
                | _ ->
                    let size = aggBucketBytes ctx.SeenBytes key (aggNewBucket ctx.Aggs)

                    if aggExceededOf ctx used size then
                        aggExternalize ctx seq (Op.emit row nxt)
                    else
                        let bucket = aggNewBucket ctx.Aggs

                        match aggAddExistingOf ctx bucket row with
                        | DbOk next ->
                            aggRegisterNewOf ctx key k next seq
                            aggConsume ctx (key :: order) (used + size) (seq + 1L) nxt
                        | DbErr e -> err e
            | DbErr e -> err e

    /// 準備済みの評価器を検査してから入力を畳み込む。
    let private aggRun (ctx: AggregateState.AggContext) (src: Op) =
        EvalPrepare.checkPrepared ctx.Resolve >>= fun () -> aggConsume ctx [] 0L 0L src

    /// 集約式の評価器を準備する。
    let private aggResolveOf (schema: Schema) (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) =
        EvalPrepare.prepare schema (groupBy @ (aggs |> List.map (fun (_, _, _, e) -> e)))

    /// GROUP BYキーの正規化関数。
    let private aggNormalizeKeyOf = Array.map SqlValueCompare.keyNormalize

    /// Seenのバイト数を見積もる。
    let private aggSeenBytesOf (bucket: AggregateState.Acc list) =
        bucket |> List.sumBy (fun a -> int64 a.SeenCount * ValueCodec.RowOverheadBytes)

    /// 構造等価な辞書を作る。
    let private aggDictionaryOf<'T> () =
        System.Collections.Generic.Dictionary<SqlValue array, 'T>(
            HashIdentity.Structural: System.Collections.Generic.IEqualityComparer<SqlValue array>
        )

    /// 集約の作業領域（辞書・正規化・見積り）を作る。
    let private aggContextOf
        (budget: MemoryBudget)
        (schema: Schema)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        : AggregateState.AggContext =
        {
            Budget = budget
            Resolve = aggResolveOf schema groupBy aggs
            GroupBy = groupBy
            Aggs = aggs
            NormalizeKey = if List.isEmpty groupBy then id else aggNormalizeKeyOf
            SeenBytes = aggSeenBytesOf
            Buckets = aggDictionaryOf<AggregateState.Acc list>()
            OutputKeys = aggDictionaryOf<SqlValue array>()
            FirstSeen = aggDictionaryOf<int64>()
        }

    /// GROUP BYなしのCOUNT(*)用の行数カウント（末尾再帰）。
    [<TailCall>]
    let rec private countStarLoop (cur: Op) (count: int64) =
        match Op.next cur with
        | OpStep.OpDone -> DbOk count
        | OpStep.OpError e -> DbErr e
        | OpStep.OpRow(_, nxt) -> countStarLoop nxt (count + 1L)

    /// GROUP BYなしのCOUNT(*)集約の1ステップ（`Op.ofState` 用）。
    let private countStarStep (_: obj) (srcObj: obj) =
        match countStarLoop (unbox<Op> srcObj) 0L with
        | DbOk count -> OpStep.OpRow([| SqlValue.Int count |], Op.Empty)
        | DbErr e -> OpStep.OpError e

    /// GROUP BYなしのCOUNT(*)だけをストリーミングで数える。
    /// 行ごとのグループ表・アキュムレータ更新を行わない。
    let private countStarStream (src: Op) =
        Op.ofState (box ()) (box src) countStarStep

    /// GROUP BY + 集約。
    /// groupByが空でも集約があれば1グループだけ出す
    /// （`SELECT COUNT(*) FROM空のテーブル` が1行を返すSQLの挙動）。
    /// <remarks>
    /// 入力行は抱え込まない。
    /// メモリは「グループ数 × アキュムレータ」に比例し、行数には比例しない。
    /// グループ数が上限を超えたら以降の行をグループキーでパーティションへ退避し、
    /// パーティションごとに畳み込んでから最初の出現順に並べ直す（`CapacityError` にせず完走する）。
    /// </remarks>
    let aggregate
        (budget: MemoryBudget)
        (schema: Schema)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (src: Op)
        =
        match groupBy, aggs with
        | [], [ AggFunc.Count, true, false, _ ] -> ret (countStarStream src)
        | _ -> aggRun (aggContextOf budget schema groupBy aggs) src

    /// バケットを確定して出力行を作る（順序付き集約で共有）。
    let private aggOrderedOutputOf
        (ctx: AggregateState.AggContext)
        (outKey: SqlValue array)
        (bucket: AggregateState.Acc list)
        =
        AggregateState.aggFinalizeBucket ctx.Budget bucket
        |> Result.map (fun finalAccs ->
            Array.append outKey (finalAccs |> List.map AggregateState.aggFinishAcc |> List.toArray))

    /// 順序付き集約の固定設定。
    type private AggOrderedConfig = { Context: AggregateState.AggContext }

    /// 順序付き集約の状態。
    type private AggOrderedState =
        {
            Previous: byte array option
            OutKey: SqlValue array
            Bucket: AggregateState.Acc list
            Cur: Op
        }

    /// 順序付き集約の状態を作る。
    let private aggOrderedStateOf
        (previous: byte array option)
        (outKey: SqlValue array)
        (bucket: AggregateState.Acc list)
        (cur: Op)
        =
        {
            Previous = previous
            OutKey = outKey
            Bucket = bucket
            Cur = cur
        }

    /// 入力がグループキー順に並んでいるときのストリーミング集約1ステップ。
    /// 隣接行の符号化キーが変わったら前のグループを確定して出す。
    /// <remarks>
    /// 継続として自分自身を `Op.ofState` に渡すため `[<TailCall>]` は付けられない。
    /// 同じグループの行の読み飛ばしは末尾再帰で行う。
    /// </remarks>
    let rec private aggOrderedStep (configObj: obj) (stateObj: obj) =
        let config = unbox<AggOrderedConfig> configObj
        let state = unbox<AggOrderedState> stateObj
        let ctx = config.Context

        match Op.next state.Cur with
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpDone ->
            match state.Previous with
            | Some _ ->
                match aggOrderedOutputOf ctx state.OutKey state.Bucket with
                | Ok outRow -> OpStep.OpRow(outRow, Op.Empty)
                | Error e -> OpStep.OpError e
            | None ->
                if List.isEmpty ctx.GroupBy then
                    OpStep.OpRow(AggregateState.aggEmptyResult ctx.Aggs, Op.Empty)
                else
                    OpStep.OpDone
        | OpStep.OpRow(row, nxt) ->
            match aggKeyOfRow ctx.Resolve ctx.GroupBy row with
            | DbOk k ->
                let normalized = ctx.NormalizeKey k

                match KeyBuilder.ofValues normalized with
                | Ok bytes ->
                    match state.Previous with
                    | Some p when Bytes.compare p bytes = 0 ->
                        match aggAddExistingOf ctx state.Bucket row with
                        | DbOk next ->
                            aggOrderedStep configObj (box (aggOrderedStateOf (Some bytes) state.OutKey next nxt))
                        | DbErr e -> OpStep.OpError e
                    | Some _ ->
                        match aggOrderedOutputOf ctx state.OutKey state.Bucket with
                        | Ok outRow ->
                            let nextBucket = aggNewBucket ctx.Aggs

                            match aggAddExistingOf ctx nextBucket row with
                            | DbOk next ->
                                OpStep.OpRow(
                                    outRow,
                                    Op.ofState
                                        configObj
                                        (box (aggOrderedStateOf (Some bytes) k next nxt))
                                        aggOrderedStep
                                )
                            | DbErr e -> OpStep.OpError e
                        | Error e -> OpStep.OpError e
                    | None ->
                        let firstBucket = aggNewBucket ctx.Aggs

                        match aggAddExistingOf ctx firstBucket row with
                        | DbOk next -> aggOrderedStep configObj (box (aggOrderedStateOf (Some bytes) k next nxt))
                        | DbErr e -> OpStep.OpError e
                | Error e -> OpStep.OpError e
            | DbErr e -> OpStep.OpError e

    /// 入力がグループキー順に並んでいるときの集約（GROUP BYの索引順利用）。
    /// キー順が崩れているとグループが分かれるため、呼び出し側が順序を保証すること。
    let aggregateOrdered
        (budget: MemoryBudget)
        (schema: Schema)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (src: Op)
        =
        let ctx = aggContextOf budget schema groupBy aggs

        EvalPrepare.checkPrepared ctx.Resolve
        |> Result.map (fun () ->
            let config: AggOrderedConfig = { Context = ctx }
            let state = aggOrderedStateOf None [||] [] src
            Op.ofState (box config) (box state) aggOrderedStep)
