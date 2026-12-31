// ===========================================================================
// SessionExecExclusive — 排他経路の文実行ループ・autocommit再試行・自動ANALYZE。
// 依存: SessionHelpers / SessionTypes / HostTypes / DatabaseHost / EnginePlanCache / Transaction
// ===========================================================================

namespace RykDb.Core

module internal SessionExecExclusive =
    /// autocommit DMLを競合時は指数バックオフで再試行する。
    [<TailCall>]
    let rec private attemptAutoCommitDml
        (setState: TxnState -> unit)
        (runtime: SessionRuntime)
        (stmt: Statement)
        (limits: ResultLimits)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan> option)
        (current: TxnState)
        (attempts: int)
        =
        match runtime.Host.BeginImplicit current with
        | Ok local ->
            match runtime.Host.ExecuteLocalWithPlanCache local limits stmt cache with
            | Ok(local2, result) ->
                match runtime.Host.Commit local2 with
                | Ok(outcome, _) ->
                    match outcome with
                    | CommitOutcome.Committed next -> ret (next, result)
                    | CommitOutcome.CommittedUnsynced(next, e) ->
                        setState next
                        err e
                    | CommitOutcome.RolledBack(next, e) ->
                        setState next

                        if e.Kind = ErrorKind.ConflictError && attempts < runtime.Options.MaxAutoRetries then
                            SessionHelpers.backoffForRetry attempts
                            attemptAutoCommitDml setState runtime stmt limits cache next (attempts + 1)
                        else
                            err e
                | Error e ->
                    runtime.Host.Rollback local2 |> ignore
                    err e
            | Error e ->
                runtime.Host.Rollback local |> ignore
                err e
        | Error e when e.Kind = ErrorKind.ConflictError && attempts < runtime.Options.MaxAutoRetries ->
            SessionHelpers.backoffForRetry attempts
            attemptAutoCommitDml setState runtime stmt limits cache current (attempts + 1)
        | Error e -> err e

    /// autocommit DMLを暗黙transactionで実行し、競合時は文全体を再試行する。
    /// 文の実行はホストの `WriteGate` を取らず、BEGINとCOMMITだけが短くgateを取る。
    let private executeAutoCommitDml
        (setState: TxnState -> unit)
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (usePlanCache: bool)
        (budget: ResultBudget)
        (state: TxnState)
        (stmt: Statement)
        =
        let limits = SessionHelpers.limitsOfBudget baseLimits budget
        let cache = if usePlanCache then Some runtime.SelectPlanCache else None
        attemptAutoCommitDml setState runtime stmt limits cache state 0

    /// 1文をホストへ振り分けて実行する。
    let private executeExclusiveStatement
        (setState: TxnState -> unit)
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (usePlanCache: bool)
        (budget: ResultBudget)
        (state: TxnState)
        (stmt: Statement)
        =
        result {
            match stmt with
            | Statement.Begin(readOnly, isolation) ->
                let! next = runtime.Host.Begin(state, readOnly, isolation)
                return next, StatementResult.Empty
            | Statement.Commit ->
                let! outcome, statementResult = runtime.Host.Commit state
                return! SessionHelpers.commitOutcome setState statementResult outcome
            | Statement.Rollback ->
                match runtime.Host.Rollback state with
                | Ok statementResult -> return statementResult
                | Error e ->
                    if state.ReadOnly then
                        setState TxnState.None

                    return! err e
            | Statement.Savepoint name ->
                return! SessionHelpers.runSavepoint state (fun txn -> ret (Transaction.savepoint name txn))
            | Statement.RollbackTo name -> return! SessionHelpers.runSavepoint state (Transaction.rollbackTo name)
            | Statement.ReleaseSavepoint name ->
                return! SessionHelpers.runSavepoint state (Transaction.releaseSavepoint name)
            | Statement.Analyze(name, sample) when not (TxnState.inTransaction state) ->
                return! runtime.Host.Analyze state (SessionHelpers.limitsOfBudget baseLimits budget) name sample
            | Statement.Checkpoint when not (TxnState.inTransaction state) ->
                do! runtime.Host.Flush()
                return state, StatementResult.Empty
            | Statement.Vacuum when not (TxnState.inTransaction state) ->
                do! runtime.Host.Vacuum()
                return state, StatementResult.Empty
            | stmt when not (TxnState.inTransaction state) && SessionHelpers.isDmlStatement stmt ->
                return! executeAutoCommitDml setState runtime baseLimits usePlanCache budget state stmt
            | stmt when TxnState.inTransaction state ->
                return!
                    runtime.Host.ExecuteLocalWithPlanCache
                        state
                        (SessionHelpers.limitsOfBudget baseLimits budget)
                        stmt
                        (if usePlanCache then Some runtime.SelectPlanCache else None)
            | stmt when SessionHelpers.isDdlStatement stmt ->
                return!
                    runtime.Host.ExecuteDdl
                        state
                        (SessionHelpers.limitsOfBudget baseLimits budget)
                        stmt
                        runtime.Options.DdlWaitTimeoutMs
            | stmt ->
                return! runtime.Host.ExecuteNonTransaction state (SessionHelpers.limitsOfBudget baseLimits budget) stmt
        }

    /// 接続内で文を1つずつ直列化して実行する。
    /// transaction中のSELECT / DMLはホストのWriteGateを取らず、接続ローカルの `Pending` だけを更新する。
    /// ANALYZEは全表走査をホストのWriteGateの外で行う。
    /// BEGIN / COMMIT / ROLLBACKとtransaction外の他の文はホストのWriteGateを通る。
    [<TailCall>]
    let rec private runExclusiveLoop
        (acc: StatementResult list)
        (setState: TxnState -> unit)
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (usePlanCache: bool)
        (budget: ResultBudget)
        (state: TxnState)
        =
        function
        | [] -> ret (List.rev acc)
        | stmt :: tail ->
            let isClosing =
                match stmt with
                | Statement.Commit
                | Statement.Rollback -> true
                | _ -> false

            if not isClosing && SessionHelpers.snapshotAgeExceeded state runtime then
                sprintf
                    "transactionのsnapshotが古すぎます（上限 %d commit）。ROLLBACKして新しいtransactionでやり直してください"
                    runtime.Options.MaxSnapshotAge
                |> DbError.capacity
                |> err
            else
                match executeExclusiveStatement setState runtime baseLimits usePlanCache budget state stmt with
                | Ok(next, result) ->
                    setState next

                    runExclusiveLoop
                        (result :: acc)
                        setState
                        runtime
                        baseLimits
                        usePlanCache
                        (SessionHelpers.consumeBudget result budget)
                        next
                        tail

                | Error e -> err e

    /// WriteGateの内側で文列を実行し、結果とtransaction状態の変化を返す。
    let private runExclusiveLocked
        (usePlanCache: bool)
        (baseLimits: ResultLimits)
        (statements: Statement list)
        (runtime: SessionRuntime)
        =
        result {
            let! state = SessionHelpers.currentLocal runtime
            let wasInTransaction = TxnState.inTransaction state

            let! results =
                runExclusiveLoop
                    []
                    (SessionHelpers.setLocalTxn runtime)
                    runtime
                    baseLimits
                    usePlanCache
                    runtime.InitialBudget
                    state
                    statements

            return
                SessionHelpers.summarize results,
                SessionHelpers.transactionChange wasInTransaction (SessionHelpers.inTransaction runtime)
        }

    /// 統計が古ければ1テーブルだけ自動ANALYZEする（best effort）。
    /// 失敗しても元の文の結果は変えない（次回以降に再試行する）。
    let autoAnalyzeIfNeeded (baseLimits: ResultLimits) (runtime: SessionRuntime) =
        if System.Threading.Interlocked.CompareExchange(&runtime.AutoAnalyzeRunning, 1, 0) = 0 then
            try
                protect (fun () ->
                    match SessionHelpers.currentLocal runtime with
                    | Ok state when not (TxnState.inTransaction state) ->
                        match SessionHelpers.staleTableOfAutoAnalyze runtime.Host.Committed.Catalog runtime with
                        | Some table ->
                            runtime.Host.Analyze
                                state
                                (SessionHelpers.limitsOfBudget baseLimits runtime.InitialBudget)
                                (Some table)
                                (Some 10000)
                            |> ignore
                        | None -> ()
                    | _ -> ())
                |> ignore
            finally
                System.Threading.Interlocked.Exchange(&runtime.AutoAnalyzeRunning, 0) |> ignore

    /// 接続内で文を直列化する経路。
    /// 文を1つずつ実行し、成功するたびに接続ローカルの状態を更新する。
    /// transaction中のSELECT / DMLはホストのWriteGateを取らない。
    /// WALのfsync待ちはホストがWriteGateの外で行う。
    let runExclusive
        (usePlanCache: bool)
        (baseLimits: ResultLimits)
        (statements: Statement list)
        (runtime: SessionRuntime)
        =
        result {
            let! executed =
                lock runtime.WriteGate (fun () -> runExclusiveLocked usePlanCache baseLimits statements runtime)

            let mayChangeStats =
                statements
                |> List.exists (function
                    | Statement.Insert _
                    | Statement.Update _
                    | Statement.Delete _
                    | Statement.Commit -> true
                    | _ -> false)

            if mayChangeStats then
                autoAnalyzeIfNeeded baseLimits runtime

            return executed
        }
