// ===========================================================================
// SessionExec — 文の実行ループ（読み取り経路・排他経路・autocommit再試行・自動ANALYZE）。
// 依存: SessionHelpers / SessionTypes / HostTypes / DatabaseHost / Engine / ExecState / Parser / Transaction
// ===========================================================================

namespace RykDb.Core

module internal SessionExec =
    /// 読み取りの入口。
    /// closedならエラー、transaction中ならNone（接続内で直列化する経路へ）。
    /// スナップショット取得とreadersの加算を同じロック区間で行う
    /// （間にcommit + flush + compactionが入ると、古いsnapshotに必要な版が消え得るため）。
    let private tryEnterRead (runtime: SessionRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Local with
            | LocalSession.Closed -> err (SessionHelpers.closedError ())
            | LocalSession.Open state when TxnState.inTransaction state -> ret None
            | LocalSession.Open _ ->
                runtime.Host.AcquireReadSnapshotWith()
                >>= fun (readState, registration, lease) ->
                    runtime.Readers <- runtime.Readers + 1
                    ret (Some(readState, registration, lease)))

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
        match tryEnterRead runtime with
        | Ok None -> ret None
        | Ok(Some(readState, registration, lease)) ->
            let opened =
                protect (fun () ->
                    EngineSelect.openSelect
                        limits.Budget
                        limits.Cancel
                        limits.Decorrelate
                        stmt
                        (Some registration)
                        (ExecState.ofCommitted readState))
                >>= id

            match opened with
            | Error e ->
                exitRead runtime lease
                err e
            | Ok stream ->
                ret (Some(new RowReader(stream.Columns, stream.Op, fun () -> readerRelease runtime stream lease)))
        | Error e -> err e

    /// ゲート・解析・スナップショット取得をまとめる。
    let tryOpenReader (runtime: SessionRuntime) (baseLimits: ResultLimits) (sql: string) (parameters: SqlValue array) =
        if SessionHelpers.isClosed runtime then
            err (SessionHelpers.closedError ())
        else
            match runtime.Host.DurabilityFailure with
            | Some e -> err e
            | None ->
                SessionHelpers.validateParameters parameters
                >>= fun () ->
                    let parameters =
                        if parameters.Length = 0 then
                            parameters
                        else
                            Row.copyRow parameters

                    match SessionHelpers.parseStatementsFor runtime parameters sql with
                    | Ok [ Statement.Select stmt ] -> openReaderOnSnapshot runtime baseLimits stmt
                    | Ok _ -> ret None
                    | Error e -> err e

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
        | Error e when e.Kind = ErrorKind.ConflictError && attempts < runtime.Options.MaxAutoRetries ->
            SessionHelpers.backoffForRetry attempts
            attemptAutoCommitDml runtime setState stmt limits cache current (attempts + 1)
        | Error e -> err e
        | Ok local ->
            match runtime.Host.ExecuteLocalWithPlanCache local limits stmt cache with
            | Error e ->
                runtime.Host.Rollback local |> ignore
                err e
            | Ok(local2, result) ->
                match runtime.Host.Commit local2 with
                | Error e ->
                    runtime.Host.Rollback local2 |> ignore
                    err e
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
                DbError.capacity (
                    sprintf
                        "transactionのsnapshotが古すぎます（上限 %d commit）。ROLLBACKして新しいtransactionでやり直してください"
                        runtime.Options.MaxSnapshotAge
                )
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
    let private autoAnalyzeIfNeeded (runtime: SessionRuntime) (baseLimits: ResultLimits) =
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
    let private runExclusive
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

    /// 読み取り経路。
    /// SELECT / EXPLAINだけを、捕捉したスナップショットに対してロックなしで実行する。
    let private runRead
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (usePlanCache: bool)
        (statements: Statement list)
        =
        match tryEnterRead runtime with
        | Ok None -> runExclusive runtime baseLimits usePlanCache statements
        | Ok(Some(readState, registration, lease)) ->
            try
                runReadLoop runtime baseLimits usePlanCache readState registration runtime.InitialBudget [] statements
                >>= fun results -> ret (SessionHelpers.summarize results, SessionTransactionChange.NoChange)
            finally
                exitRead runtime lease
        | Error e -> err e

    /// 解析済みの文を実行する（ゲート＝closed / durabilityを確認した後）。
    /// <remarks>
    /// 想定外の例外がゲート（`WriteGate` / `Readers` / lease）を跨いで呼び出し側へ漏れると、
    /// `Close` が永久に待つなど後続の操作が壊れる。
    /// `Session` の境界で `InternalError` に変換し、例外を送らない契約にする。
    /// </remarks>
    let executeStatements
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (usePlanCache: bool)
        (statements: Statement list)
        =
        try
            if SessionHelpers.isReadOnlyBatch statements then
                runRead runtime baseLimits usePlanCache statements
            else
                runExclusive runtime baseLimits usePlanCache statements
        with ex ->
            err (DbError.internalError ex.Message)

    /// 解析済みの文を実行する（ゲート＝closed / durabilityを確認した後）。
    /// <remarks>
    /// fsync失敗後もtransactionを閉じるROLLBACKだけは受け付ける。
    /// 残したままだと接続がtransactionを閉じられず、切断するまで回収できない。
    /// ROLLBACKはWALを書かないので安全に通せる。
    /// それ以外の文は従来どおり同じエラーで失敗する。
    /// </remarks>
    let execute (runtime: SessionRuntime) (baseLimits: ResultLimits) (sql: string) (parameters: SqlValue array) =
        if SessionHelpers.isClosed runtime then
            err (SessionHelpers.closedError ())
        else
            SessionHelpers.validateParameters parameters
            >>= fun () ->
                let parameters =
                    if parameters.Length = 0 then
                        parameters
                    else
                        Row.copyRow parameters

                SessionHelpers.parseStatementsFor runtime parameters sql
                >>= fun statements ->
                    match runtime.Host.DurabilityFailure with
                    | Some e when not (List.forall SessionHelpers.isClosingStatement statements) -> err e
                    | _ -> executeStatements runtime baseLimits true statements

    /// 名前付きパラメータ（`:name`）付きで文を実行する。
    let executeNamed (runtime: SessionRuntime) (baseLimits: ResultLimits) (sql: string) (named: Map<string, SqlValue>) =
        if SessionHelpers.isClosed runtime then
            err (SessionHelpers.closedError ())
        else
            SessionHelpers.parseStatementsForNamed runtime named sql
            >>= fun statements ->
                match runtime.Host.DurabilityFailure with
                | Some e when not (List.forall SessionHelpers.isClosingStatement statements) -> err e
                | _ -> executeStatements runtime baseLimits true statements

    /// トランザクションを始める（読み取り専用かどうかと分離レベルを指定する）。
    let beginTransaction (runtime: SessionRuntime) (readOnly: bool) (isolation: IsolationLevel) =
        lock runtime.WriteGate (fun () ->
            SessionHelpers.currentLocal runtime
            >>= fun state ->
                runtime.Host.Begin(state, readOnly, isolation)
                |> Result.map (fun next ->
                    SessionHelpers.setLocalTxn runtime next
                    ()))

    /// COMMIT。
    /// <remarks>
    /// write-write競合で失敗した場合、hostがtransactionをabortする。
    /// 接続はtransaction外へ戻り、`ConflictError` が返る
    /// （同じsnapshotのまま再COMMITしても永久に競合するため）。
    /// </remarks>
    let commit (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            SessionHelpers.currentLocal runtime
            >>= fun state ->
                runtime.Host.Commit state
                >>= fun (outcome, _) -> SessionHelpers.applyCommitOutcome runtime outcome)
        >>= fun () ->
            autoAnalyzeIfNeeded runtime runtime.Limits
            ret ()

    /// ROLLBACK。
    /// <remarks>
    /// transactionが無い場合は何もしない（自動rollback済みでも後始末を失敗させない）。
    /// DBが閉じている場合でも、読み取り専用transactionは接続ローカルを閉じてからエラーを返す。
    /// </remarks>
    let rollback (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            SessionHelpers.currentLocal runtime
            >>= fun state ->
                match runtime.Host.Rollback state with
                | Ok(next, _) ->
                    SessionHelpers.setLocalTxn runtime next
                    ret ()
                | Error e ->
                    if state.ReadOnly then
                        SessionHelpers.setLocalTxn runtime TxnState.None

                    err e)

    /// transactionを開始し、競合時にbodyを再試行する（末尾再帰）。
    [<TailCall>]
    let rec withTransactionRetry
        (runtime: SessionRuntime)
        (isolation: IsolationLevel)
        (maxRetries: int)
        (attempt: int)
        (body: unit -> Result<'T, DbError>)
        =
        match beginTransaction runtime false isolation with
        | Error e -> Error e
        | Ok() ->
            match body () with
            | Error e ->
                rollback runtime |> ignore

                if e.Kind = ErrorKind.ConflictError && attempt < maxRetries then
                    SessionHelpers.backoffForRetry attempt
                    withTransactionRetry runtime isolation maxRetries (attempt + 1) body
                else
                    Error e
            | Ok value ->
                match commit runtime with
                | Ok() -> Ok value
                | Error e ->
                    rollback runtime |> ignore

                    if e.Kind = ErrorKind.ConflictError && attempt < maxRetries then
                        SessionHelpers.backoffForRetry attempt
                        withTransactionRetry runtime isolation maxRetries (attempt + 1) body
                    else
                        Error e

    /// このセッションを閉じる。
    /// <remarks>
    /// 進行中のtransactionはrollbackしてから閉じる。
    /// 実行中の読み取りがある場合は、それらが完了するまで待つ。
    /// 二重Closeは安全。Close後の呼び出しはエラーになる。
    /// `Session.OpenWith` で開いたセッション（ホストを所有）はDB全体を閉じる。
    /// `SessionPool.CreateSession` で作ったセッションは、自分のtransactionをrollbackするだけで、
    /// DBは `SessionPool.Close` まで開いたままになる。
    /// </remarks>
    let close (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            match SessionHelpers.captureForClose runtime with
            | None -> ret ()
            | Some state ->
                SessionHelpers.drainReaders runtime

                let rollback =
                    if TxnState.inTransaction state then
                        match runtime.Host.Rollback state with
                        | Ok _ -> ret ()
                        | Error _ when runtime.Host.IsClosed -> ret ()
                        | Error e -> err e
                    else
                        ret ()

                state.Lease |> Option.iter _.Release()
                let closeResult = if runtime.OwnsHost then runtime.Host.Close() else ret ()
                SessionHelpers.closeOutcome rollback closeResult)

    /// 解析済みの1文を実行する（テスト・ベンチ用。`Execute` と同じゲートを通る）。
    let executeStatement (runtime: SessionRuntime) (stmt: Statement) =
        if SessionHelpers.isClosed runtime then
            err (SessionHelpers.closedError ())
        else
            match runtime.Host.DurabilityFailure with
            | Some e when not (SessionHelpers.isClosingStatement stmt) -> err e
            | _ -> executeStatements runtime runtime.Limits false [ stmt ] |> Result.map fst
