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
        =
        function
        | Ok _ ->
            Observability.recordDuration kind elapsedMs
            Observability.info kind successMessage [ ("elapsedMs", box elapsedMs) ] runtime.Observability
        | Error e ->
            Observability.error
                kind
                failureMessage
                [ "code", box e.Code; "message", box e.Message ]
                runtime.Observability

    /// 待機期限が尽きているか。
    let private deadlineExpired =
        Option.exists (fun d -> System.Diagnostics.Stopwatch.GetTimestamp() >= d)

    /// 残り待機時間（ミリ秒）を1〜50msに収める。
    let private waitMsOf =
        function
        | Some d ->
            let remaining = d - System.Diagnostics.Stopwatch.GetTimestamp()
            let ms = remaining * 1000L / System.Diagnostics.Stopwatch.Frequency
            int (max 1L (min 50L ms))
        | None -> 50

    /// StateGate内でDDL待機の次のステップを判定する。
    /// 必要なら待機する。
    let private ddlWaitStepOf (runtime: HostRuntime) (deadline: int64 option) =
        lock runtime.StateGate (fun () ->
            match runtime.Lifecycle with
            | HostLifecycle.Running current ->
                let current = HostRuntime.reclaimAbandoned current runtime

                if Map.isEmpty current.Manager.Active then
                    DdlWaitStep.Done
                elif deadlineExpired deadline then
                    DdlWaitStep.Timeout
                else
                    System.Threading.Monitor.Wait(runtime.StateGate, waitMsOf deadline) |> ignore
                    DdlWaitStep.Wait
            | HostLifecycle.Closed _ -> DdlWaitStep.Closed)

    /// DDLの受け入れ待ちをキャンセル・期限付きで繰り返す。
    [<TailCall>]
    let rec private awaitDrainDdl (runtime: HostRuntime) (limits: ResultLimits) (deadline: int64 option) =
        if limits.Cancel.IsCancellationRequested then
            DbError.create ErrorKind.Cancelled "DDLの待機がキャンセルされました" |> err
        else
            match ddlWaitStepOf runtime deadline with
            | DdlWaitStep.Done -> OkUnit
            | DdlWaitStep.Closed -> HostRuntime.closedError () |> err
            | DdlWaitStep.Timeout -> HostRuntime.timeoutError () |> err
            | DdlWaitStep.Wait -> awaitDrainDdl runtime limits deadline

    /// DDL待機の期限を計算する（timeoutMsが正でなければ期限なし）。
    let private ddlDeadlineOf (timeoutMs: int64) =
        if timeoutMs > 0L then
            System.Diagnostics.Stopwatch.GetTimestamp()
            + timeoutMs * (System.Diagnostics.Stopwatch.Frequency / 1000L)
            |> Some
        else
            None

    /// 待機したDDLの待機回数を数える。
    let private countDdlWait (runtime: HostRuntime) (willWait: bool) =
        if willWait then
            System.Threading.Interlocked.Increment(&runtime.DdlWaitCount) |> ignore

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
            countDdlWait runtime willWait

            result {
                do! awaitDrainDdl runtime limits (ddlDeadlineOf timeoutMs)

                let! value =
                    HostRuntime.serialized (HostRuntime.executeStatementResultOf local limits stmt runtime) runtime

                return! HostRuntime.failOnDurability value
            }
        finally
            lock runtime.StateGate (fun () ->
                runtime.DdlPending <- false
                System.Threading.Monitor.PulseAll runtime.StateGate)

    /// StateGate内でDDLの受け入れを判定し、受け入れた場合はDdlPendingを立てる。
    let private admitDdl (runtime: HostRuntime) (timeoutMs: int64) =
        lock runtime.StateGate (fun () ->
            match runtime.Lifecycle with
            | HostLifecycle.Running current ->
                let current = HostRuntime.reclaimAbandoned current runtime

                if not (Map.isEmpty current.Manager.Active) && timeoutMs = 0L then
                    HostRuntime.busyError () |> err
                else
                    let willWait = not (Map.isEmpty current.Manager.Active)
                    runtime.DdlPending <- true
                    ret willWait
            | HostLifecycle.Closed _ -> HostRuntime.closedError () |> err)

    /// DDLを待機バリア付きで実行する。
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
                result {
                    let! willWait = admitDdl runtime timeoutMs
                    return! runAdmittedDdl local limits stmt timeoutMs willWait runtime
                })

        observeStatement runtime OperationKind.Ddl "DDLを実行しました" "DDLに失敗しました" started.Elapsed.TotalMilliseconds result
        result

    /// 読み取りsnapshot上で統計を収集し、leaseを必ず解放する。
    let private collectStatsOnSnapshot
        (table: string option)
        (sample: int option)
        (limits: ResultLimits)
        (readState: Committed)
        (lease: System.IDisposable)
        =
        try
            ExecState.ofCommitted readState
            |> StatsCollector.collect table sample limits.Cancel limits.Progress
        finally
            lease.Dispose()

    /// 収集した統計を最新カタログへ適用し、確定状態を公開する。
    let private applyStatsResult
        (runtime: HostRuntime)
        (readState: Committed)
        (local: TxnState)
        (stats: TableStats list)
        (statementResult: StatementResult)
        (current: Committed)
        =
        result {
            let! next =
                HostRuntime.execStateOf current local
                |> StatsApply.apply readState.Catalog stats

            HostRuntime.publish next.Committed runtime
            return next.Committed, (next.Txn, statementResult)
        }

    /// 読み取りsnapshot上で統計を収集し、最新カタログへ適用する。
    let private analyzeOnSnapshot
        (local: TxnState)
        (limits: ResultLimits)
        (table: string option)
        (sample: int option)
        (runtime: HostRuntime)
        =
        result {
            let! readState, _, lease = HostSnapshot.acquire None runtime
            let! stats = collectStatsOnSnapshot table sample limits readState lease
            let! statementResult = AnalyzeResult.rows stats

            let! value =
                HostRuntime.serialized (applyStatsResult runtime readState local stats statementResult) runtime

            return! HostRuntime.failOnDurability value
        }

    /// ANALYZEを二相で実行する。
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
