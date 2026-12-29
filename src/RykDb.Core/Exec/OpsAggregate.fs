// ===========================================================================
// OpsAggregate — GROUP BY / HAVING集約の公開入口、メモリ内集約、ストリーミング集約。
// 依存: AggExpr / AggregateBucket / AggregateState / Bytes / DbError / DbResult / Eval / EvalPrepare / KeyBuilder / MemoryBudget / OpsAggregateSpill / Op / SqlValue / SqlValueCompare / ValueCodec
// ===========================================================================

namespace RykDb.Core

module internal OpsAggregate =
    /// HAVINGを張る。
    /// 集約値・グループ値をスロット参照へ置き換えた述語を計画時に1回だけ作り、
    /// 行ごとの評価では列位置を引くだけにする。
    /// 置換後に残った列参照はスロットのスキーマで解決できずNameErrorになる。
    let havingFilter (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) (predicate: Expr) =
        AggExpr.prepareAggExprs groupBy aggs [ predicate ]
        >>= function
            | resolve, [ p ] -> ret (fun row -> Eval.matchesWithV resolve row p)
            | _ -> DbError.internalError "HAVINGの置換結果が不正です" |> err

    /// 既存バケットへ1行を畳み込む。
    let private aggAddExistingOf (ctx: AggregateState.AggContext) (bucket: AggregateState.Acc list) (row: Row) =
        AggregateBucket.aggAddToBucket ctx.Aggs ctx.Resolve ctx.Budget bucket row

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
        | OpStep.OpDone -> AggregateBucket.aggFinish ctx order
        | OpStep.OpRow(row, nxt) ->
            match AggregateBucket.aggKeyOfRow ctx.Resolve ctx.GroupBy row with
            | DbOk k ->
                let key = ctx.NormalizeKey k

                match ctx.Buckets.TryGetValue key with
                | true, bucket ->
                    match aggAddExistingOf ctx bucket row with
                    | DbOk next ->
                        ctx.Buckets.[key] <- next
                        let grown = OpsAggregateSpill.aggGrownBytesOf ctx bucket next

                        if MemoryBudget.exceeded (ctx.Budget.Work, used + grown) then
                            OpsAggregateSpill.aggExternalize ctx (seq + 1L) nxt
                        else
                            aggConsume ctx order (used + grown) (seq + 1L) nxt
                    | DbErr e -> err e
                | _ ->
                    let size =
                        OpsAggregateSpill.aggBucketBytes ctx.SeenBytes key (AggregateBucket.aggNewBucket ctx.Aggs)

                    if MemoryBudget.exceeded (ctx.Budget.Work, used + size) then
                        OpsAggregateSpill.aggExternalize ctx seq (Op.emit row nxt)
                    else
                        let bucket = AggregateBucket.aggNewBucket ctx.Aggs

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
        AggregateBucket.aggFinalizeBucket ctx.Budget bucket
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
            match AggregateBucket.aggKeyOfRow ctx.Resolve ctx.GroupBy row with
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
                            let nextBucket = AggregateBucket.aggNewBucket ctx.Aggs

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
                        let firstBucket = AggregateBucket.aggNewBucket ctx.Aggs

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
