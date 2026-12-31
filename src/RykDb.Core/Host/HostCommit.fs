// ===========================================================================
// HostCommit — BEGIN / COMMIT / ROLLBACKとgroup commitのキュー・leader。
// 依存: Engine / HostCommitBatch / HostRuntime / HostTypes / StatementResult / TransactionManager / TxnState
// ===========================================================================

namespace RykDb.Core

module internal HostCommit =
    /// Group commitで1回にまとめる要求数。
    [<Literal>]
    let private CommitGroupMax = 64

    /// transactionとsnapshot登録を作る。
    /// 読み取り専用はActiveに入れない。
    let private beginTransaction (root: string) (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
        result {
            let! mgr, txn =
                if readOnly then
                    TransactionManager.beginReadOnlyCheckedWithIsolation isolation current.Manager
                else
                    TransactionManager.beginTxnCheckedWithIsolation isolation current.Manager

            let kind =
                if readOnly then
                    ActiveRegistrationKind.ReadOnlyTransaction
                else
                    ActiveRegistrationKind.Transaction

            let registration = current.Store.Runtime.Register(root, txn.Snapshot.SeqNo, kind)
            return mgr, txn, registration
        }

    /// BEGIN直後の接続ローカル状態を作る。
    let private beginLocalState (fresh: Catalog) (txn: Transaction) (lease: RegistrationLease) (readOnly: bool) =
        {
            CatalogAtBegin = fresh
            Active = Some txn
            Pending = None
            Lease = Some lease
            StatsDeltas = Map.empty
            ReadOnly = readOnly
        }

    /// BEGINの本体（接続ローカルの状態を作る）。
    /// カタログは確定状態が持つ最新のものを使う。
    /// ストアのカタログ走査はしない。
    /// 読み取り専用のtransactionは `Active` に入れず、登録種別も `ReadOnlyTransaction` にする。
    /// 書き込みをしないのでcommitの競合検査が不要で、DDLを拒否する必要もない。
    /// snapshot登録がrepeatable readとGC境界を担う。
    let private beginRun (runtime: HostRuntime) (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
        current.Store.Runtime.WithShared(fun () ->
            result {
                let! mgr, txn, registration =
                    beginTransaction runtime.Root readOnly isolation current

                let lease =
                    RegistrationLease(registration, (fun () -> runtime.Abandoned.Enqueue txn.TxnId))

                let next = { current with Manager = mgr }
                HostRuntime.publish next runtime
                let nextLocal = beginLocalState current.Catalog txn lease readOnly
                return next, (nextLocal, StatementResult.Empty)
            })

    /// 実行中の書き込みtransactionがあるDDLのエラー。
    let private guardedBegin (runtime: HostRuntime) (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
        if not readOnly && lock runtime.StateGate (fun () -> runtime.DdlPending) then
            HostRuntime.conflictDdlError () |> err
        else
            beginRun runtime readOnly isolation current

    /// 明示transactionを始める（接続ローカルの状態を返す）。
    /// 既にtransaction中なら何もしない。
    /// DDLの待機・実行中は新しい書き込みtransactionの開始を拒否する。
    let beginTxn (local: TxnState) (readOnly: bool) (isolation: IsolationLevel) (runtime: HostRuntime) =
        result {
            if TxnState.inTransaction local then
                return local
            else
                let! _, (nextLocal, _) =
                    HostRuntime.withManagerGate (guardedBegin runtime readOnly isolation) runtime

                return nextLocal
        }

    /// DDL待機・実行中は暗黙transactionの開始を拒否する。
    let private guardedBeginImplicit (runtime: HostRuntime) (current: Committed) =
        if lock runtime.StateGate (fun () -> runtime.DdlPending) then
            HostRuntime.conflictDdlError () |> err
        else
            beginRun runtime false IsolationLevel.Snapshot current

    /// 暗黙transaction（autocommit DML）を始める。
    /// カタログは確定状態のものをそのまま使う。
    /// DBからの読み直しは行わない。
    /// DDLの待機・実行中は拒否する。
    let beginImplicit (local: TxnState) (runtime: HostRuntime) =
        result {
            if TxnState.inTransaction local then
                return local
            else
                let! _, (nextLocal, _) =
                    HostRuntime.withManagerGate (guardedBeginImplicit runtime) runtime

                return nextLocal
        }

    /// commitキューから上限件数まで要求を取り出す。
    [<TailCall>]
    let rec private drainCommitBatchLoop (remaining: int) (acc: CommitRequest list) (runtime: HostRuntime) =
        if remaining <= 0 then
            List.rev acc
        else
            match runtime.CommitQueue.TryDequeue() with
            | true, request -> drainCommitBatchLoop (remaining - 1) (request :: acc) runtime
            | _ -> List.rev acc

    /// 1バッチ分のcommit要求を取り出す。
    let private drainCommitBatch = drainCommitBatchLoop CommitGroupMax []

    /// commit leaderがキューが空になるまでバッチを処理する。
    [<TailCall>]
    let rec private runCommitLeaderLoop (runtime: HostRuntime) =
        let batch = drainCommitBatch runtime

        if List.isEmpty batch then
            System.Threading.Interlocked.Exchange(&runtime.CommitLeader, 0) |> ignore

            if not runtime.CommitQueue.IsEmpty then
                if System.Threading.Interlocked.CompareExchange(&runtime.CommitLeader, 1, 0) = 0 then
                    runCommitLeaderLoop runtime
        else
            HostCommitBatch.safeProcessCommitBatch runtime batch
            runCommitLeaderLoop runtime

    /// commit要求をキューへ積み、必要ならleaderとして処理を進める。
    let private submitCommitRequest (runtime: HostRuntime) (request: CommitRequest) =
        runtime.CommitQueue.Enqueue request

        if System.Threading.Interlocked.CompareExchange(&runtime.CommitLeader, 1, 0) = 0 then
            runCommitLeaderLoop runtime

    /// fsync失敗をCommitOutcome.CommittedUnsyncedへ変換する。
    let private commitDurabilityError (e: DbError) (result: StatementResult) =
        function
        | CommitOutcome.Committed next ->
            let unsynced =
                sprintf "COMMITは適用されましたが、WALのfsyncに失敗しました（再起動すると失われる可能性があります）: %s" e.Message
                |> DbError.create e.Kind

            ret (CommitOutcome.CommittedUnsynced(next, unsynced), result)
        | CommitOutcome.CommittedUnsynced _
        | CommitOutcome.RolledBack _ as outcome -> ret (outcome, result)

    /// commit要求の完了とWAL同期の結果を待つ。
    let private awaitCommitReply (runtime: HostRuntime) (request: CommitRequest) =
        result {
            let! reply = request.Completion.Task.GetAwaiter().GetResult()

            match reply.Position with
            | Some pos ->
                match runtime.Durability.Await pos with
                | Ok() -> return reply.Outcome, reply.Result
                | Error e -> return! commitDurabilityError e reply.Result reply.Outcome
            | None -> return reply.Outcome, reply.Result
        }

    /// 書き込みtransactionのcommit要求を作る。
    let private commitRequestOf (local: TxnState) =
        {
            Local = local
            Completion = System.Threading.Tasks.TaskCompletionSource<Result<CommitReply, DbError>>()
        }

    /// 書き込みtransactionのCOMMIT結果を返す。
    let private commitWrite (runtime: HostRuntime) (local: TxnState) =
        result {
            HostRuntime.waitForWritePressure runtime
            let request = commitRequestOf local
            submitCommitRequest runtime request
            return! awaitCommitReply runtime request
        }

    /// 読み取り専用transactionのCOMMIT結果を返す。
    let private commitReadOnly (runtime: HostRuntime) (local: TxnState) =
        local.Lease |> Option.iter _.Release()

        match HostRuntime.snapshot runtime with
        | HostLifecycle.Running _ -> CommitOutcome.Committed TxnState.None, StatementResult.Empty
        | HostLifecycle.Closed _ ->
            CommitOutcome.RolledBack(TxnState.None, HostRuntime.closedError ()), StatementResult.Empty

    /// COMMIT。
    /// 接続のtransactionを共有のManagerで確定する。
    let commit (local: TxnState) (runtime: HostRuntime) =
        result {
            match local.Active with
            | Some _ when local.ReadOnly -> return commitReadOnly runtime local
            | Some _ -> return! commitWrite runtime local
            | None -> return! DbError.internalError "コミットするtransactionがありません" |> err
        }

    /// ROLLBACKの本体（共有状態を戻し、接続ローカルをtransaction外へする）。
    let private rollbackResultOf (runtime: HostRuntime) (local: TxnState) (current: Committed) =
        let next = HostRuntime.execStateOf current local |> Engine.executeRollback
        HostRuntime.releaseAndPublish local next runtime
        ret (next.Committed, (next.Txn, StatementResult.Empty))

    /// ROLLBACK。
    /// 接続のtransactionを捨てる。
    let rollback (local: TxnState) (runtime: HostRuntime) =
        result {
            match local.Active with
            | Some _ when local.ReadOnly ->
                local.Lease |> Option.iter _.Release()

                match HostRuntime.snapshot runtime with
                | HostLifecycle.Running _ -> return TxnState.None, StatementResult.Empty
                | HostLifecycle.Closed _ -> return! HostRuntime.closedError () |> err
            | Some _ ->
                let! rollbackResult =
                    HostRuntime.withManagerGate (rollbackResultOf runtime local) runtime

                return snd rollbackResult
            | None -> return local, StatementResult.Empty
        }

    /// transaction以外の文（SELECT / DML / DDL）を実行する。
    let executeNonTransaction (local: TxnState) (limits: ResultLimits) (stmt: Statement) (runtime: HostRuntime) =
        result {
            let! value =
                HostRuntime.serialized (HostRuntime.executeStatementResultOf local limits stmt runtime) runtime

            return! HostRuntime.failOnDurability value
        }
