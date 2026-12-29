// ===========================================================================
// SessionExecExclusive — 排他経路の文実行ループ・autocommit再試行・自動ANALYZE。
// 依存: SessionHelpers / SessionTypes / HostTypes / DatabaseHost / EnginePlanCache / Transaction
// ===========================================================================

namespace RykDb.Core

module internal SessionExecExclusive =
    /// autocommit DMLを競合時は指数バックオフで再試行する。
    [<TailCall>]
    let rec private attemptAutoCommitDml
        (runtime: SessionRuntime)
        (setState: TxnState -> unit)
        (stmt: Statement)
        (limits: ResultLimits)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, EnginePlanCache.CachedSelectPlan> option)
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
                            attemptAutoCommitDml runtime setState stmt limits cache next (attempts + 1)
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
            attemptAutoCommitDml runtime setState stmt limits cache current (attempts + 1)
        | Error e -> err e

    /// autocommit DMLを暗黙transactionで実行し、競合時は文全体を再試行する。
    /// 文の実行はホストの `WriteGate` を取らず、BEGINとCOMMITだけが短くgateを取る。
    let private executeAutoCommitDml
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (setState: TxnState -> unit)
        (usePlanCache: bool)
        (budget: ResultBudget)
        (state: TxnState)
        (stmt: Statement)
        =
        let limits = SessionHelpers.limitsOfBudget baseLimits budget
        let cache = if usePlanCache then Some runtime.SelectPlanCache else None
        attemptAutoCommitDml runtime setState stmt limits cache state 0

    /// 1文をホストへ振り分けて実行する。
    let private executeExclusiveStatement
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (setState: TxnState -> unit)
        (usePlanCache: bool)
        (budget: ResultBudget)
        (state: TxnState)
        =
        function
        | Statement.Begin(readOnly, isolation) ->
            runtime.Host.Begin(state, readOnly, isolation)
            |> Result.map (fun next -> next, StatementResult.Empty)
        | Statement.Commit ->
            runtime.Host.Commit state
            >>= fun (outcome, result) -> SessionHelpers.commitOutcome setState result outcome
        | Statement.Rollback ->
            match runtime.Host.Rollback state with
            | Ok result -> Ok result
            | Error e ->
                if state.ReadOnly then
                    setState TxnState.None

                err e
        | Statement.Savepoint name ->
            SessionHelpers.runSavepoint state (fun txn -> ret (Transaction.savepoint name txn))
        | Statement.RollbackTo name -> SessionHelpers.runSavepoint state (Transaction.rollbackTo name)
        | Statement.ReleaseSavepoint name -> SessionHelpers.runSavepoint state (Transaction.releaseSavepoint name)
        | Statement.Analyze(name, sample) when not (TxnState.inTransaction state) ->
            runtime.Host.Analyze state (SessionHelpers.limitsOfBudget baseLimits budget) name sample
        | Statement.Checkpoint when not (TxnState.inTransaction state) ->
            runtime.Host.Flush() |> Result.map (fun () -> state, StatementResult.Empty)
        | Statement.Vacuum when not (TxnState.inTransaction state) ->
            runtime.Host.Vacuum() |> Result.map (fun () -> state, StatementResult.Empty)
        | stmt when not (TxnState.inTransaction state) && SessionHelpers.isDmlStatement stmt ->
            executeAutoCommitDml runtime baseLimits setState usePlanCache budget state stmt
        | stmt when TxnState.inTransaction state ->
            runtime.Host.ExecuteLocalWithPlanCache
                state
                (SessionHelpers.limitsOfBudget baseLimits budget)
                stmt
                (if usePlanCache then Some runtime.SelectPlanCache else None)
        | stmt when SessionHelpers.isDdlStatement stmt ->
            runtime.Host.ExecuteDdl
                state
                (SessionHelpers.limitsOfBudget baseLimits budget)
                stmt
                runtime.Options.DdlWaitTimeoutMs
        | stmt -> runtime.Host.ExecuteNonTransaction state (SessionHelpers.limitsOfBudget baseLimits budget) stmt

    /// 接続内で文を1つずつ直列化して実行する（末尾再帰）。
    /// transaction中のSELECT / DMLはホストのWriteGateを取らず、
    /// 接続ローカルの `Pending` だけを更新する。
    /// ANALYZEは全表走査をホストのWriteGateの外で行う。
    /// BEGIN / COMMIT / ROLLBACKとtransaction外の他の文はホストのWriteGateを通る。
    [<TailCall>]
    let rec private runExclusiveLoop
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (setState: TxnState -> unit)
        (usePlanCache: bool)
        (budget: ResultBudget)
        (acc: StatementResult list)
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

            if not isClosing && SessionHelpers.snapshotAgeExceeded runtime state then
                sprintf
                    "transactionのsnapshotが古すぎます（上限 %d commit）。ROLLBACKして新しいtransactionでやり直してください"
                    runtime.Options.MaxSnapshotAge
                |> DbError.capacity
                |> err
            else
                match executeExclusiveStatement runtime baseLimits setState usePlanCache budget state stmt with
                | Ok(next, result) ->
                    setState next

                    runExclusiveLoop
                        runtime
                        baseLimits
                        setState
                        usePlanCache
                        (SessionHelpers.consumeBudget result budget)
                        (result :: acc)
                        next
                        tail

                | Error e -> err e

    /// 統計が古ければ1テーブルだけ自動ANALYZEする（best effort）。
    /// 失敗しても元の文の結果は変えない（次回以降に再試行する）。
    /// <remarks>
    /// `DbError` だけでなく例外（`OnAnalyzeProgress` のコールバックなど）も握る。
    /// 例外を呼び出し側へ伝えると、COMMIT済みの文の結果が
    /// `executeStatements` の変換で `InternalError` に変わってしまう。
    /// 接続ローカル（`TxnState`）は書き換えない。
    /// transaction外の状態は常に `TxnState.None`（`StatsDeltas` は空）で、
    /// 統計の更新はホストの確定状態にだけ載る。
    /// ここでANALYZE開始時に捕捉した状態を書き戻すと、
    /// 走査中に同じ接続で始まったBEGINやCOMMIT、Closeを上書きしてしまう
    /// （自動ANALYZEは `Session.WriteGate` の外で走る）。
    /// </remarks>
    let autoAnalyzeIfNeeded (runtime: SessionRuntime) (baseLimits: ResultLimits) =
        if System.Threading.Interlocked.CompareExchange(&runtime.AutoAnalyzeRunning, 1, 0) = 0 then
            try
                protect (fun () ->
                    match SessionHelpers.currentLocal runtime with
                    | Ok state when not (TxnState.inTransaction state) ->
                        match SessionHelpers.staleTableOfAutoAnalyze runtime runtime.Host.Committed.Catalog with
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
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (usePlanCache: bool)
        (statements: Statement list)
        =
        let executed =
            lock runtime.WriteGate (fun () ->
                SessionHelpers.currentLocal runtime
                >>= fun state ->
                    let wasInTransaction = TxnState.inTransaction state

                    runExclusiveLoop
                        runtime
                        baseLimits
                        (SessionHelpers.setLocalTxn runtime)
                        usePlanCache
                        runtime.InitialBudget
                        []
                        state
                        statements
                    >>= fun results ->
                        ret (
                            SessionHelpers.summarize results,
                            SessionHelpers.transactionChange wasInTransaction (SessionHelpers.inTransaction runtime)
                        ))

        let mayChangeStats =
            statements
            |> List.exists (function
                | Statement.Insert _
                | Statement.Update _
                | Statement.Delete _
                | Statement.Commit -> true
                | _ -> false)

        executed
        >>= fun result ->
            if mayChangeStats then
                autoAnalyzeIfNeeded runtime baseLimits

            ret result
