// ===========================================================================
// HostDdl — DDLの待機バリア・実行とANALYZEの二相実行。
// 依存: HostRuntime / HostSnapshot / HostTypes / AnalyzeResult / StatsApply / StatsCollector / ExecState
// ===========================================================================

namespace RykDb.Core

module internal HostDdl =
    /// DDL / ANALYZEの実行結果を観測へ記録する。
    let private observeStatement<'T>
        (runtime: HostRuntime)
        (kind: OperationKind)
        (successMessage: string)
        (failureMessage: string)
        (elapsedMs: float)
        (result: Result<'T, DbError>)
        =
        match result with
        | Ok _ ->
            Observability.recordDuration kind elapsedMs
            Observability.info kind successMessage [ ("elapsedMs", box elapsedMs) ] runtime.Observability
        | Error e ->
            Observability.error
                kind
                failureMessage
                [ "code", box e.Code; "message", box e.Message ]
                runtime.Observability

    /// 読み取りsnapshot上で統計を収集し、leaseを必ず解放する。
    let private collectStatsOnSnapshot
        (table: string option)
        (sample: int option)
        (limits: ResultLimits)
        (readState: Committed)
        (lease: System.IDisposable)
        =
        try
            StatsCollector.collect table sample limits.Cancel limits.Progress (ExecState.ofCommitted readState)
        finally
            lease.Dispose()

    /// 収集した統計を最新カタログへ適用し、確定状態を公開する。
    let private applyStatsResult
        (runtime: HostRuntime)
        (readState: Committed)
        (local: TxnState)
        (stats: TableStats list)
        (result: StatementResult)
        (current: Committed)
        =
        StatsApply.apply readState.Catalog stats (HostRuntime.execStateOf current local)
        >>= fun next ->
            HostRuntime.publish next.Committed runtime
            ret (next.Committed, (next.Txn, result))

    /// StateGate内でDDL待機の次のステップを判定する（必要なら待機する）。
    let private ddlWaitStepOf (runtime: HostRuntime) (deadline: int64 option) =
        lock runtime.StateGate (fun () ->
            match runtime.Lifecycle with
            | HostLifecycle.Closed _ -> DdlWaitStep.Closed
            | HostLifecycle.Running current ->
                let current = HostRuntime.reclaimAbandoned current runtime

                if Map.isEmpty current.Manager.Active then
                    DdlWaitStep.Done
                else
                    let expired =
                        match deadline with
                        | Some d -> System.Diagnostics.Stopwatch.GetTimestamp() >= d
                        | None -> false

                    if expired then
                        DdlWaitStep.Timeout
                    else
                        let waitMs =
                            match deadline with
                            | None -> 50
                            | Some d ->
                                let remaining = d - System.Diagnostics.Stopwatch.GetTimestamp()
                                let ms = remaining * 1000L / System.Diagnostics.Stopwatch.Frequency
                                int (max 1L (min 50L ms))

                        System.Threading.Monitor.Wait(runtime.StateGate, waitMs) |> ignore
                        DdlWaitStep.Wait)

    /// DDLの受け入れ待ちをキャンセル・期限付きで繰り返す。
    [<TailCall>]
    let rec private awaitDrainDdl (runtime: HostRuntime) (limits: ResultLimits) (deadline: int64 option) =
        if limits.Cancel.IsCancellationRequested then
            DbError.create ErrorKind.Cancelled "DDLの待機がキャンセルされました" |> err
        else
            let step = ddlWaitStepOf runtime deadline

            match step with
            | DdlWaitStep.Done -> ret ()
            | DdlWaitStep.Closed -> HostRuntime.closedError () |> err
            | DdlWaitStep.Timeout -> HostRuntime.timeoutError () |> err
            | DdlWaitStep.Wait -> awaitDrainDdl runtime limits deadline

    /// StateGate内でDDLの受け入れを判定し、受け入れた場合はDdlPendingを立てる。
    let private admitDdl (runtime: HostRuntime) (timeoutMs: int64) =
        lock runtime.StateGate (fun () ->
            match runtime.Lifecycle with
            | HostLifecycle.Closed _ -> HostRuntime.closedError () |> err
            | HostLifecycle.Running current ->
                let current = HostRuntime.reclaimAbandoned current runtime

                if not (Map.isEmpty current.Manager.Active) && timeoutMs = 0L then
                    HostRuntime.busyError () |> err
                else
                    let willWait = not (Map.isEmpty current.Manager.Active)
                    runtime.DdlPending <- true
                    ret willWait)

    /// 受け入れ済みのDDLをdrainしてから実行する（必ずDdlPendingを下ろす）。
    let private runAdmittedDdl
        (local: TxnState)
        (limits: ResultLimits)
        (stmt: Statement)
        (timeoutMs: int64)
        (willWait: bool)
        (runtime: HostRuntime)
        =
        try
            if willWait then
                System.Threading.Interlocked.Increment(&runtime.DdlWaitCount) |> ignore

            let deadline =
                if timeoutMs > 0L then
                    Some(
                        System.Diagnostics.Stopwatch.GetTimestamp()
                        + timeoutMs * (System.Diagnostics.Stopwatch.Frequency / 1000L)
                    )
                else
                    None

            awaitDrainDdl runtime limits deadline
            >>= fun () ->
                HostRuntime.serialized
                    (fun current -> HostRuntime.executeStatementResultOf local limits stmt current runtime)
                    runtime
                >>= HostRuntime.failOnDurability
        finally
            lock runtime.StateGate (fun () ->
                runtime.DdlPending <- false
                System.Threading.Monitor.PulseAll runtime.StateGate)

    /// DDLを待機バリア付きで実行する。
    /// <remarks>
    /// - `timeoutMs = 0` なら、書き込みtransactionが残っているときは待たずに`ConflictError`。
    /// - 正なら、残っている書き込みtransactionが終わるまで最大`timeoutMs`ミリ秒待つ。
    /// - 負なら、キャンセルされるまで待つ。
    /// 待機はホストの`WriteGate`を取る前に行う（書き込みtransactionのcommitを止めないため）。
    /// `DdlPending`中は新しい書き込みtransactionの開始を拒否し、既存transactionのdrain後に
    /// `WriteGate`を取ってDDLを実行する。
    /// </remarks>
    let executeDdl
        (local: TxnState)
        (limits: ResultLimits)
        (stmt: Statement)
        (timeoutMs: int64)
        (runtime: HostRuntime)
        =
        HostRuntime.waitForWritePressure runtime
        let started = System.Diagnostics.Stopwatch.StartNew()

        let result =
            lock runtime.DdlGate (fun () ->
                match admitDdl runtime timeoutMs with
                | Ok willWait -> runAdmittedDdl local limits stmt timeoutMs willWait runtime
                | Error e -> err e)

        observeStatement runtime OperationKind.Ddl "DDLを実行しました" "DDLに失敗しました" started.Elapsed.TotalMilliseconds result
        result

    /// 読み取りsnapshot上で統計を収集し、最新カタログへ適用する。
    let private analyzeOnSnapshot
        (local: TxnState)
        (limits: ResultLimits)
        (table: string option)
        (sample: int option)
        (runtime: HostRuntime)
        =
        HostSnapshot.acquire None runtime
        >>= fun (readState, _, lease) ->
            collectStatsOnSnapshot table sample limits readState lease
            >>= fun stats ->
                AnalyzeResult.rows stats
                >>= fun result ->
                    HostRuntime.serialized (applyStatsResult runtime readState local stats result) runtime
                    >>= HostRuntime.failOnDurability

    /// ANALYZEを二相で実行する。
    /// <remarks>
    /// 1. 読み取りsnapshot上で統計を収集する（ホストの `WriteGate` を取らない）。
    ///    書き込みとDDLは並行できる。
    /// 2. 最新のカタログへ統計を適用する（短い `WriteGate`）。
    ///    収集の間にテーブルが消えた、または列が変わった統計は適用しない。
    /// </remarks>
    let analyze
        (local: TxnState)
        (limits: ResultLimits)
        (table: string option)
        (sample: int option)
        (runtime: HostRuntime)
        =
        let started = System.Diagnostics.Stopwatch.StartNew()

        let result =
            match local.Active with
            | Some _ -> DbError.internalError "transaction中のANALYZEはEngineが拒否します" |> err
            | None -> analyzeOnSnapshot local limits table sample runtime

        observeStatement
            runtime
            OperationKind.Analyze
            "ANALYZEを実行しました"
            "ANALYZEに失敗しました"
            started.Elapsed.TotalMilliseconds
            result

        result
