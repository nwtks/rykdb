// ===========================================================================
// HostCommit — BEGIN / COMMIT / ROLLBACKとgroup commitのキュー・leader。
// 依存: Engine / HostCommitBatch / HostRuntime / HostTypes / StatementResult / TransactionManager / TxnState
// ===========================================================================

namespace RykDb.Core

module internal HostCommit =
    /// transactionとsnapshot登録を作る（読み取り専用はActiveに入れない）。
    let private beginTransaction (root: string) (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
        let begun =
            if readOnly then
                TransactionManager.beginReadOnlyCheckedWithIsolation isolation current.Manager
            else
                TransactionManager.beginTxnCheckedWithIsolation isolation current.Manager

        begun
        >>= fun (mgr, txn) ->
            let kind =
                if readOnly then
                    ActiveRegistrationKind.ReadOnlyTransaction
                else
                    ActiveRegistrationKind.Transaction

            let registration = current.Store.Runtime.Register(root, txn.Snapshot.SeqNo, kind)
            ret (mgr, txn, registration)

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
    /// カタログは確定状態が持つ最新のものを使う（ストアのカタログ走査はしない）。
    /// 読み取り専用のtransactionは `Active` に入れず、登録種別も `ReadOnlyTransaction` にする。
    /// 書き込みをしないのでcommitの競合検査が不要で、DDLを拒否する必要もない。
    /// snapshot登録がrepeatable readとGC境界を担う。
    let private beginRun (runtime: HostRuntime) (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
        current.Store.Runtime.WithShared(fun () ->
            beginTransaction runtime.Root readOnly isolation current
            >>= fun (mgr, txn, registration) ->
                let lease =
                    RegistrationLease(registration, (fun () -> runtime.Abandoned.Enqueue txn.TxnId))

                let next = { current with Manager = mgr }
                HostRuntime.publish next runtime
                let nextLocal = beginLocalState current.Catalog txn lease readOnly
                ret (next, (nextLocal, StatementResult.Empty)))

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

    /// ROLLBACKの本体（共有状態を戻し、接続ローカルをtransaction外へする）。
    let private rollbackResultOf (runtime: HostRuntime) (local: TxnState) (current: Committed) =
        let next = Engine.executeRollback (HostRuntime.execStateOf current local)
        HostRuntime.releaseAndPublish local next runtime
        ret (next.Committed, (next.Txn, StatementResult.Empty))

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
    let private drainCommitBatch = drainCommitBatchLoop HostRuntime.CommitGroupMax []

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

    /// 実行中の書き込みtransactionがあるDDLのエラー。
    let private guardedBegin (runtime: HostRuntime) (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
        if not readOnly && lock runtime.StateGate (fun () -> runtime.DdlPending) then
            HostRuntime.conflictDdlError () |> err
        else
            beginRun runtime readOnly isolation current

    /// DDL待機・実行中は暗黙transactionの開始を拒否する。
    let private guardedBeginImplicit (runtime: HostRuntime) (current: Committed) =
        if lock runtime.StateGate (fun () -> runtime.DdlPending) then
            HostRuntime.conflictDdlError () |> err
        else
            beginRun runtime false IsolationLevel.Snapshot current

    /// 明示transactionを始める（接続ローカルの状態を返す）。
    /// 既にtransaction中なら何もしない。
    /// DDLの待機・実行中は新しい書き込みtransactionの開始を拒否する。
    let beginTxn (local: TxnState) (readOnly: bool) (isolation: IsolationLevel) (runtime: HostRuntime) =
        if TxnState.inTransaction local then
            ret local
        else
            HostRuntime.withManagerGate (guardedBegin runtime readOnly isolation) runtime
            |> Result.map (fun (_, (nextLocal, _)) -> nextLocal)

    /// 暗黙transaction（autocommit DML）を始める。
    /// カタログは確定状態のものをそのまま使う（DBからの読み直しは行わない）。
    /// DDLの待機・実行中は拒否する。
    let beginImplicit (local: TxnState) (runtime: HostRuntime) =
        if TxnState.inTransaction local then
            ret local
        else
            HostRuntime.withManagerGate (guardedBeginImplicit runtime) runtime
            |> Result.map (fun (_, (nextLocal, _)) -> nextLocal)

    /// COMMIT。
    /// 接続のtransactionを共有のManagerで確定する。
    /// <remarks>
    /// write-write競合やバッファ上限超過で失敗した場合、
    /// そのtransactionは再試行してもcommitできない
    /// （競合は同じsnapshotのままでは永久に競合し、上限は減らない）。
    /// そのためtransactionをabortして接続をtransaction外へ戻し、
    /// エラーを `CommitOutcome.RolledBack` として返す。
    /// WALのfsyncに失敗した場合、commitは適用済みだが永続化は保証されない。
    /// 接続をtransaction外へ戻し、`CommitOutcome.CommittedUnsynced` として返す。
    /// それ以外の失敗（WALのI/Oなど）ではtransactionを残す。
    /// </remarks>
    let commit (local: TxnState) (runtime: HostRuntime) =
        match local.Active with
        | Some _ when local.ReadOnly ->
            local.Lease |> Option.iter _.Release()

            match HostRuntime.snapshot runtime with
            | HostLifecycle.Closed _ ->
                ret (CommitOutcome.RolledBack(TxnState.None, HostRuntime.closedError ()), StatementResult.Empty)
            | HostLifecycle.Running _ -> ret (CommitOutcome.Committed TxnState.None, StatementResult.Empty)
        | Some _ ->
            HostRuntime.waitForWritePressure runtime

            let request =
                {
                    Local = local
                    Completion = System.Threading.Tasks.TaskCompletionSource<Result<CommitReply, DbError>>()
                }

            runtime.CommitQueue.Enqueue request

            if System.Threading.Interlocked.CompareExchange(&runtime.CommitLeader, 1, 0) = 0 then
                runCommitLeaderLoop runtime

            request.Completion.Task.GetAwaiter().GetResult()
            >>= fun reply ->
                match reply.Position with
                | Some pos ->
                    match runtime.Durability.Await pos with
                    | Ok() -> ret (reply.Outcome, reply.Result)
                    | Error e -> commitDurabilityError e reply.Result reply.Outcome
                | None -> ret (reply.Outcome, reply.Result)
        | None -> DbError.internalError "コミットするtransactionがありません" |> err

    /// ROLLBACK。
    /// 接続のtransactionを捨てる。
    /// <remarks>
    /// transactionが無い場合は何もしない（成功）。
    /// COMMITの競合で自動rollback済みでも、後始末のROLLBACKを失敗させない。
    /// </remarks>
    let rollback (local: TxnState) (runtime: HostRuntime) =
        match local.Active with
        | Some _ when local.ReadOnly ->
            local.Lease |> Option.iter _.Release()

            match HostRuntime.snapshot runtime with
            | HostLifecycle.Closed _ -> err (HostRuntime.closedError ())
            | HostLifecycle.Running _ -> ret (TxnState.None, StatementResult.Empty)
        | Some _ ->
            HostRuntime.withManagerGate (rollbackResultOf runtime local) runtime
            |> Result.map (fun (_, result) -> result)
        | None -> ret (local, StatementResult.Empty)

    /// transaction以外の文（SELECT / DML / DDL）を実行する。
    let executeNonTransaction (local: TxnState) (limits: ResultLimits) (stmt: Statement) (runtime: HostRuntime) =
        HostRuntime.serialized
            (fun current -> HostRuntime.executeStatementResultOf local limits stmt current runtime)
            runtime
        >>= HostRuntime.failOnDurability
