// ===========================================================================
// OpsJoinHash — ハッシュ結合（ハッシュ表・メモリprobe・公開入口と左build）。
// 依存: EvalPrepare / JoinKeyCodec / MemoryBudget / Op / OpsJoinHashFallback / OpsJoinHashSpill / OpsJoinHashTypes / OpsJoinProbe / Schema / SpillSpool / SpillRun
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinHash =
    /// ハッシュ表（キー → 一致行）。1段構築のためResizeArrayをそのまま保持する。
    type private HashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>

    /// ハッシュ表からキーのバケットを引く（無ければNone）。
    let private lookupHash (table: HashTable) (key: byte array) =
        match table.TryGetValue key with
        | true, bucket -> Some bucket
        | _ -> None

    /// ハッシュ表からキーの行を遅延Opとして引く（失敗しない）。
    let private lookupHashOp (table: HashTable) (key: byte array) =
        match lookupHash table key with
        | Some bucket -> Op.ofResizeArray bucket
        | None -> Op.Empty

    /// ハッシュ表の1バケットへ行を追加する。
    let private hashAdd (table: HashTable) (key: byte array) (rrow: Row) =
        match table.TryGetValue key with
        | true, bucket -> bucket.Add rrow
        | _ ->
            let bucket = ResizeArray<Row>()
            bucket.Add rrow
            table.[key] <- bucket

    /// 右行1つをハッシュ表へ登録する（NULLキーは登録しない）。
    let private addRightRowOf (table: HashTable) (plan: JoinKeyPlan) (rrow: Row) =
        JoinKeyCodec.encodeHashKeyOrNone plan rrow
        >>= function
            | Some key ->
                hashAdd table key rrow
                OkUnit
            | None -> OkUnit

    /// 右側のハッシュ表を作る（NULLキーは登録しない）。
    /// キーは順序保持符号化のバイト列（`JoinKeyCodec.encodeHashKey` / `encodeExprKey`）なので、
    /// `SqlValue` の構造的等価とSQLの比較が食い違う値（NaNなど）も正しく一致する。
    /// バケットは右入力の順序を保つ（マージ結合と同じ出力順にするため）。
    let private buildHashTable (plan: JoinKeyPlan) (rightRows: Row array) =
        let table =
            System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>> HashIdentity.Structural

        rightRows
        |> foldOk (fun () rrow -> addRightRowOf table plan rrow) ()
        |> Result.map (fun () -> table)

    /// メモリ上の右行でハッシュprobeする。
    let private probeMemoryRightOf (run: HashJoinRun) (rightRows: Row array) =
        buildHashTable run.RightKey rightRows
        >>= fun table ->
            let leftKeyMaybeNull =
                if run.LeftKey.HasExpressions then
                    Some(fun row -> JoinKeyCodec.encodeExprKey run.LeftKey row)
                else
                    None

            OpsJoinProbe.joinProbe
                {
                    IsLeft = run.IsLeft
                    LeftSchema = run.Context.LeftSchema
                    Left = run.Context.Left
                    LeftKeys = run.Context.LeftKeys
                    RightSchema = run.Context.RightSchema
                    Residual = run.Context.Residual
                    KeyFor = fun row -> JoinKeyCodec.encodeHashKey row run.Context.LeftKeys run.Context.FloatKeys
                    LookupRows = fun key -> ret (lookupHashOp table key)
                    LookupBatch = None
                    BatchSize = 0
                    LeftKeyMaybeNull = leftKeyMaybeNull
                }
            |> ret

    /// 右をハッシュ表にして左をprobeする。
    let private probeHashOf (run: HashJoinRun) (rightRows: Row array) (lspool: RowSpool) (rspool: RowSpool) =
        buildHashTable run.RightKey rightRows
        >>= fun table ->
            SpillSpool.forgetSpool run.Context.Budget.Scope rspool
            SpillSpool.deleteSpool rspool

            SpillSpool.reopen run.Context.Budget.Scope lspool
            >>= fun l ->
                let leftKeyMaybeNull =
                    if run.LeftKey.HasExpressions then
                        Some(fun row -> JoinKeyCodec.encodeExprKey run.LeftKey row)
                    else
                        None

                OpsJoinProbe.joinProbe
                    {
                        IsLeft = run.IsLeft
                        LeftSchema = run.Context.LeftSchema
                        Left = l
                        LeftKeys = run.Context.LeftKeys
                        RightSchema = run.Context.RightSchema
                        Residual = run.Context.Residual
                        KeyFor = fun row -> JoinKeyCodec.encodeHashKey row run.Context.LeftKeys run.Context.FloatKeys
                        LookupRows = fun key -> ret (lookupHashOp table key)
                        LookupBatch = None
                        BatchSize = 0
                        LeftKeyMaybeNull = leftKeyMaybeNull
                    }
                |> HashJoinEmit
                |> ret

    /// パーティション1組を処理する。
    /// メモリに載ればハッシュ表を作ってprobeし、超過なら再分割、深さ上限ならマージ結合へ落とす。
    let private hashJoinStep
        (run: HashJoinRun)
        (depth: int)
        (salt: uint64)
        (canSplit: bool)
        (lspool: RowSpool)
        (rspool: RowSpool)
        =
        let rightCount = SpillSpool.spoolCount rspool

        if rightCount = 0 then
            probeHashOf run [||] lspool rspool
        elif
            canSplit
            && rightCount > 1
            && MemoryBudget.exceeded (run.Context.Budget.Work, SpillSpool.spoolBytes rspool)
        then
            OpsJoinHashSpill.hashSplitBoth run salt depth lspool rspool
        else
            SpillSpool.loadSpoolLimited run.Context.Budget.Work rspool
            >>= function
                | Some rightRows -> probeHashOf run rightRows lspool rspool
                | None when canSplit -> OpsJoinHashSpill.hashSplitBoth run salt depth lspool rspool
                | None -> OpsJoinHashFallback.mergeFallbackOf run lspool rspool

    /// パーティション処理の固定設定。
    type private HashJoinWorkConfig = { Run: HashJoinRun }

    /// パーティション処理の状態。
    type private HashJoinWorkState =
        /// 次に処理するパーティション対（分割回数付き）。
        | Work of int * (int * uint64 * RowSpool * RowSpool) list
        /// 1パーティションの結果Opを流し終えたら残りの作業へ進む。
        | Emit of int * (int * uint64 * RowSpool * RowSpool) list * Op

    /// パーティションを1つずつ遅延処理するステップ本体。
    let rec private hashJoinWorkStep (configObj: obj) (stateObj: obj) =
        let config = unbox<HashJoinWorkConfig> configObj
        let state = unbox<HashJoinWorkState> stateObj

        match state with
        | Emit(splits, rest, cur) ->
            match Op.next cur with
            | OpStep.OpDone -> hashJoinWorkStep configObj (box (Work(splits, rest)))
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(row, nxt) ->
                OpStep.OpRow(row, Op.ofState configObj (box (Emit(splits, rest, nxt))) hashJoinWorkStep)
        | Work(splits, work) ->
            match work with
            | [] -> OpStep.OpDone
            | (depth, salt, lspool, rspool) :: rest ->
                let canSplit = OpsJoinHashSpill.canSplitOf depth splits

                match hashJoinStep config.Run depth salt canSplit lspool rspool with
                | Ok(HashJoinEmit op)
                | Ok(HashJoinMergeFallback op)
                | Ok(HashJoinNestedFallback op) -> hashJoinWorkStep configObj (box (Emit(splits, rest, op)))
                | Ok(HashJoinSplit children) -> hashJoinWorkStep configObj (box (Work(splits + 1, children @ rest)))
                | Error e -> OpStep.OpError e

    /// パーティションを1つずつ遅延処理するOpを作る。
    /// 先頭の1行を返す前に全パーティションのハッシュ表を作らない
    /// （LIMITや早期終了で残りを構築しない）。
    let private hashJoinWorkOp (run: HashJoinRun) (splits: int) (work: (int * uint64 * RowSpool * RowSpool) list) =
        let config = { Run = run }
        Op.ofState (box config) (box (Work(splits, work))) hashJoinWorkStep

    /// 退避spoolをすべて忘れて削除する。
    /// 初期パーティション対を作る。
    /// INNER結合では左右どちらかが空の対を、LEFT結合では左が空の対を落とす。
    let private initialWorkOf (isLeft: bool) (lparts: RowSpool array) (rparts: RowSpool array) =
        Array.map2 (fun l r -> 0, 1UL, l, r) lparts rparts
        |> Array.filter (fun (_, _, l, r) -> SpillSpool.spoolCount l > 0 && (isLeft || SpillSpool.spoolCount r > 0))
        |> Array.toList

    /// 終端時に後始末を呼ぶOpの固定設定。
    type private ExhaustedConfig = { Cleanup: unit -> unit }

    /// 終端時に後始末を呼ぶOpの1ステップ（`Op.ofState` 用）。
    let rec private onExhaustedStep (configObj: obj) (curObj: obj) =
        let config = unbox<ExhaustedConfig> configObj
        let cur = unbox<Op> curObj

        match Op.next cur with
        | OpStep.OpDone ->
            config.Cleanup()
            OpStep.OpDone
        | OpStep.OpError e ->
            config.Cleanup()
            OpStep.OpError e
        | OpStep.OpRow(row, nxt) -> OpStep.OpRow(row, Op.ofState configObj (box nxt) onExhaustedStep)

    /// 結合結果が尽きたら `cleanup` を呼ぶ（退避したファイルを確実に消す）。
    /// 行ごとにクロージャを作らず、状態だけを差し替えて進む。
    let private onExhausted (cleanup: unit -> unit) (cur: Op) =
        let config = { Cleanup = cleanup }
        Op.ofState (box config) (box cur) onExhaustedStep

    /// 実行中に作った退避spoolを台帳から外して削除する後始末を作る。
    let private cleanupSpoolsOf (run: HashJoinRun) =
        fun () ->
            for sp in run.Spools do
                SpillSpool.forgetSpool run.Context.Budget.Scope sp
                SpillSpool.deleteSpool sp

    /// ハッシュ結合の外部版。
    /// 両側を結合キーで `SpillPartition.Partitions` 本に分割し、
    /// 各パーティションの右をハッシュ表にして左をprobeする。
    /// 上限を超えるパーティションはsaltを変えて再分割し、
    /// 深さ上限でマージ結合へフォールバックする。
    /// <remarks>
    /// 出力順はパーティション順（ORDER BYが無い限りSQLは順序を保証しない）。
    /// 一時ファイルは `SpillSpool.registerSpool` で `ScanScope` に登録する。
    /// `joinWork` は明示スタックで1パーティションずつ処理する。
    /// </remarks>
    let private hashJoinPartitioned (run: HashJoinRun) =
        OpsJoinHashSpill.hashPartitionLeft run run.Context.Left
        >>= fun lparts ->
            OpsJoinHashSpill.hashPartitionSide run SpillPartition.Partitions run.RightKey run.Context.Right
            >>= fun rparts ->
                hashJoinWorkOp run 0 (initialWorkOf run.IsLeft lparts rparts)
                |> onExhausted (cleanupSpoolsOf run)
                |> ret

    /// 退避した右行を外部ハッシュ結合で処理する。
    let private probeSpilledRightOf (run: HashJoinRun) (spool: RowSpool) =
        SpillSpool.forgetSpool run.Context.Budget.Scope spool

        SpillSpool.reopen run.Context.Budget.Scope spool
        >>= fun rightRows ->
            hashJoinPartitioned
                { run with
                    Context = { run.Context with Right = rightRows }
                }

    /// ハッシュ結合の共通本体。`isLeft` だけがINNER / LEFTの差。
    let private hashJoinWith (isLeft: bool) (ctx: HashJoinContext) =
        JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual
        >>= fun () ->
            let run: HashJoinRun =
                {
                    IsLeft = isLeft
                    Context = ctx
                    LeftKey = JoinKeyCodec.keyPlanOf ctx.LeftSchema ctx.LeftKeys ctx.LeftExprs ctx.FloatKeys
                    RightKey = JoinKeyCodec.keyPlanOf ctx.RightSchema ctx.RightKeys ctx.RightExprs ctx.FloatKeys
                    Spools = System.Collections.Generic.List<RowSpool>()
                    Stamp = System.Guid.NewGuid().ToString "N"
                }

            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> probeMemoryRightOf run rightRows
                | spool -> probeSpilledRightOf run spool

    /// INNER JOIN（ハッシュ結合）。右側をハッシュ表にする。
    let innerJoinHash = hashJoinWith false

    /// LEFT JOIN（ハッシュ結合）。
    let leftJoinHash = hashJoinWith true

    /// 左build版ハッシュ結合の不変設定。
    type private BuildLeftConfig =
        {
            Context: HashJoinContext
            RightKey: JoinKeyPlan
            Table: HashTable
            Resolve: Prepared
        }

    /// 左build版ハッシュ結合の状態（右入力の残り / 1右行の一致候補の残り）。
    type private BuildLeftState =
        | Probe of Op
        | Emit of Row * Op * Op

    /// 左build版ハッシュ結合のステップ本体。
    /// 右行のキー評価と一致行の走査を1つの状態機械で回し、
    /// 行ごとに `Op.pull` / `Op.compute` のクロージャを作らない。
    [<TailCall>]
    let rec private buildLeftStep (configObj: obj) (stateObj: obj) =
        let config = unbox<BuildLeftConfig> configObj
        let state = unbox<BuildLeftState> stateObj
        let ctx = config.Context
        let table = config.Table
        let resolve = config.Resolve

        let resume s =
            Op.ofState configObj (box s) buildLeftStep

        match state with
        | Probe cur ->
            match Op.next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(rrow, rnext) ->
                match JoinKeyCodec.encodeHashKeyOrNone config.RightKey rrow with
                | Ok(Some key) ->
                    match lookupHash table key with
                    | Some bucket ->
                        if bucket.Count = 0 then
                            buildLeftStep configObj (box (Probe rnext))
                        else
                            buildLeftStep configObj (box (Emit(rrow, rnext, Op.ofResizeArray bucket)))
                    | None -> buildLeftStep configObj (box (Probe rnext))
                | Ok None -> buildLeftStep configObj (box (Probe rnext))
                | Error e -> OpStep.OpError e
        | Emit(rrow, rnext, rows) ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> buildLeftStep configObj (box (Probe rnext))
            | OpStep.OpRow(lrow, rest) ->
                match JoinKeyCodec.residualMatches resolve lrow rrow ctx.Residual with
                | DbOk true -> OpStep.OpRow(Array.append lrow rrow, resume (Emit(rrow, rnext, rest)))
                | DbOk false -> buildLeftStep configObj (box (Emit(rrow, rnext, rest)))
                | DbErr e -> OpStep.OpError e

    /// 左をハッシュ表にしたINNERハッシュ結合のprobe。
    /// 右行ごとに左の一致行を引き、`左行 ++ 右行` の順で返す（列順は通常のJOINと同じ）。
    let private joinProbeBuildLeft (ctx: HashJoinContext) (rightKey: JoinKeyPlan) (table: HashTable) =
        let resolve =
            EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (JoinKeyCodec.residualExprs ctx.Residual)

        let config =
            {
                Context = ctx
                RightKey = rightKey
                Table = table
                Resolve = resolve
            }

        Op.ofState (box config) (box (Probe ctx.Right)) buildLeftStep

    /// INNER JOIN（ハッシュ結合）。左側をハッシュ表にし、右を1回だけ流す。
    /// 左が小さい場合のメモリ使用量を右のサイズから切り離す。
    /// 左が上限を超えて退避したときは、右をbuildする通常の経路へフォールバックする。
    let innerJoinHashBuildLeft (ctx: HashJoinContext) =
        JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual
        >>= fun () ->
            let leftKey =
                JoinKeyCodec.keyPlanOf ctx.LeftSchema ctx.LeftKeys ctx.LeftExprs ctx.FloatKeys

            let rightKey =
                JoinKeyCodec.keyPlanOf ctx.RightSchema ctx.RightKeys ctx.RightExprs ctx.FloatKeys

            SpillSpool.spool ctx.Budget ctx.Left
            >>= function
                | RowSpool.Memory leftRows ->
                    buildHashTable leftKey leftRows
                    >>= fun table -> ret (joinProbeBuildLeft ctx rightKey table)
                | spool ->
                    SpillSpool.forgetSpool ctx.Budget.Scope spool

                    SpillSpool.reopen ctx.Budget.Scope spool
                    >>= fun leftRows -> innerJoinHash { ctx with Left = leftRows }
