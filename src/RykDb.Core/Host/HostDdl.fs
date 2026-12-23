// ===========================================================================
// HostDdl — DDLの待機バリア・実行とANALYZEの二相実行。
// 依存: HostRuntime / HostSnapshot / HostTypes / AnalyzeResult / StatsApply / StatsCollector / ExecState
// ===========================================================================

namespace RykDb.Core

module internal HostDdl =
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

    [<TailCall>]
    let rec private awaitDrainDdl (runtime: HostRuntime) (limits: ResultLimits) (deadline: int64 option) =
        if limits.Cancel.IsCancellationRequested then
            DbError.create ErrorKind.Cancelled "DDLの待機がキャンセルされました" |> err
        else
            let step =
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

            match step with
            | DdlWaitStep.Done -> ret ()
            | DdlWaitStep.Closed -> HostRuntime.closedError () |> err
            | DdlWaitStep.Timeout -> HostRuntime.timeoutError () |> err
            | DdlWaitStep.Wait -> awaitDrainDdl runtime limits deadline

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

        lock runtime.DdlGate (fun () ->
            let admitted =
                lock runtime.StateGate (fun () ->
                    match runtime.Lifecycle with
                    | HostLifecycle.Closed _ -> Error(HostRuntime.closedError ())
                    | HostLifecycle.Running current ->
                        let current = HostRuntime.reclaimAbandoned current runtime

                        if not (Map.isEmpty current.Manager.Active) && timeoutMs = 0L then
                            Error(HostRuntime.busyError ())
                        else
                            let willWait = not (Map.isEmpty current.Manager.Active)
                            runtime.DdlPending <- true
                            Ok willWait)

            match admitted with
            | Ok willWait ->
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
            | Error e -> err e)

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
        match local.Active with
        | Some _ -> DbError.internalError "transaction中のANALYZEはEngineが拒否します" |> err
        | None ->
            HostSnapshot.acquire None runtime
            >>= fun (readState, _, lease) ->
                collectStatsOnSnapshot table sample limits readState lease
                >>= fun stats ->
                    AnalyzeResult.rows stats
                    >>= fun result ->
                        HostRuntime.serialized (applyStatsResult runtime readState local stats result) runtime
                        >>= HostRuntime.failOnDurability
