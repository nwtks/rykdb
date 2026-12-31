// ===========================================================================
// SessionExecRead — 読み取り経路（スナップショット読み取り・RowReader公開・readループ）。
// 依存: SessionHelpers / SessionTypes / DatabaseHost / Engine / EngineSelect / ExecState / RowReader / SessionExecExclusive
// ===========================================================================

namespace RykDb.Core

module internal SessionExecRead =
    /// 読み取りの入口。
    /// closedならエラー、transaction中ならNone（接続内で直列化する経路へ）。
    /// スナップショット取得とreadersの加算を同じロック区間で行う
    /// （間にcommit + flush + compactionが入ると、古いsnapshotに必要な版が消え得るため）。
    let private tryEnterRead (runtime: SessionRuntime) =
        lock runtime.StateGate (fun () ->
            result {
                match runtime.Local with
                | LocalSession.Closed -> return! SessionHelpers.closedError () |> err
                | LocalSession.Open state when TxnState.inTransaction state -> return None
                | LocalSession.Open _ ->
                    let! readState, registration, lease = runtime.Host.AcquireReadSnapshotWith()
                    runtime.Readers <- runtime.Readers + 1
                    return Some(readState, registration, lease)
            })

    /// 読み取りの出口。
    /// leaseを返してreadersを減らす。
    let private exitRead (runtime: SessionRuntime) (lease: System.IDisposable) =
        lease.Dispose()

        lock runtime.StateGate (fun () ->
            runtime.Readers <- runtime.Readers - 1

            if runtime.Readers = 0 then
                System.Threading.Monitor.PulseAll runtime.StateGate)

    /// RowReaderのリソースを解放する。
    let private readerRelease (runtime: SessionRuntime) (stream: SelectStream) (lease: System.IDisposable) =
        try
            stream.Cleanup()
        finally
            exitRead runtime lease

    /// 捕捉したスナップショットに対してSELECTを開き、RowReaderを作る。
    let private openReaderOnSnapshot (runtime: SessionRuntime) (limits: ResultLimits) (stmt: SelectStatement) =
        result {
            let! entered = tryEnterRead runtime

            match entered with
            | Some(readState, registration, lease) ->
                let opened =
                    result {
                        let! opened =
                            protect (fun () ->
                                EngineSelect.openSelect
                                    limits.Budget
                                    limits.Cancel
                                    limits.Decorrelate
                                    stmt
                                    (Some registration)
                                    (ExecState.ofCommitted readState))

                        return! opened
                    }

                match opened with
                | Ok stream ->
                    return Some(new RowReader(stream.Columns, stream.Op, fun () -> readerRelease runtime stream lease))
                | Error e ->
                    exitRead runtime lease
                    return! err e
            | None -> return None
        }

    /// ゲート・解析・スナップショット取得をまとめる。
    let tryOpenReader (baseLimits: ResultLimits) (sql: string) (parameters: SqlValue array) (runtime: SessionRuntime) =
        result {
            if SessionHelpers.isClosed runtime then
                return! SessionHelpers.closedError () |> err
            else
                match runtime.Host.DurabilityFailure with
                | Some e -> return! err e
                | None ->
                    do! SessionHelpers.validateParameters parameters

                    let parameters =
                        if parameters.Length = 0 then
                            parameters
                        else
                            Row.copyRow parameters

                    let! statements = SessionHelpers.parseStatementsFor parameters sql runtime

                    match statements with
                    | [ Statement.Select stmt ] -> return! openReaderOnSnapshot runtime baseLimits stmt
                    | _ -> return None
        }

    /// 名前付きパラメータ付きで単一SELECTを開く。
    let tryOpenReaderNamed
        (baseLimits: ResultLimits)
        (sql: string)
        (named: Map<string, SqlValue>)
        (runtime: SessionRuntime)
        =
        result {
            if SessionHelpers.isClosed runtime then
                return! SessionHelpers.closedError () |> err
            else
                match runtime.Host.DurabilityFailure with
                | Some e -> return! err e
                | None ->
                    let! named = SessionHelpers.prepareNamedParameters named
                    let! statements = SessionHelpers.parseStatementsForNamed named sql runtime

                    match statements with
                    | [ Statement.Select stmt ] -> return! openReaderOnSnapshot runtime baseLimits stmt
                    | _ -> return None
        }

    /// 読み取り経路の文を順に実行する。
    /// バッチの登録を渡して、文ごとの登録を作らない。
    [<TailCall>]
    let rec private runReadLoop
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (usePlanCache: bool)
        (readState: Committed)
        (registration: ActiveRegistration)
        (budget: ResultBudget)
        (acc: StatementResult list)
        =
        function
        | [] -> ret (List.rev acc)
        | stmt :: tail ->
            let state =
                { ExecState.ofCommitted readState with
                    Registration = Some registration
                }

            let limits = SessionHelpers.limitsOfBudget baseLimits budget

            let executed =
                if usePlanCache then
                    Engine.executeReadStatementWithPlanCache limits runtime.SelectPlanCache stmt state
                else
                    Engine.executeStatementWithLimits limits stmt state

            match executed with
            | Ok(_, result) ->
                runReadLoop
                    runtime
                    baseLimits
                    usePlanCache
                    readState
                    registration
                    (SessionHelpers.consumeBudget result budget)
                    (result :: acc)
                    tail
            | Error e -> err e

    let private runOnSnapshot
        (usePlanCache: bool)
        (baseLimits: ResultLimits)
        (statements: Statement list)
        (runtime: SessionRuntime)
        (readState: Committed)
        (registration: ActiveRegistration)
        (lease: System.IDisposable)
        =
        try
            result {
                let! results =
                    runReadLoop
                        runtime
                        baseLimits
                        usePlanCache
                        readState
                        registration
                        runtime.InitialBudget
                        []
                        statements

                return SessionHelpers.summarize results, SessionTransactionChange.NoChange
            }
        finally
            exitRead runtime lease

    /// 読み取り経路。
    /// SELECT / EXPLAINだけを、捕捉したスナップショットに対してロックなしで実行する。
    let runRead (usePlanCache: bool) (baseLimits: ResultLimits) (statements: Statement list) (runtime: SessionRuntime) =
        result {
            let! entered = tryEnterRead runtime

            return!
                match entered with
                | Some(readState, registration, lease) ->
                    runOnSnapshot usePlanCache baseLimits statements runtime readState registration lease
                | None -> SessionExecExclusive.runExclusive usePlanCache baseLimits statements runtime
        }
