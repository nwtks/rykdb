// ===========================================================================
// HostCommit — BEGIN / COMMIT / ROLLBACKとgroup commit（キュー・leader・batch適用）。
// 依存: HostRuntime / HostTypes / Engine / RowStore / StatementResult / TransactionManager / TxnState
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
    let beginRun (runtime: HostRuntime) (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
        current.Store.Runtime.WithShared(fun () ->
            beginTransaction runtime.Root readOnly isolation current
            >>= fun (mgr, txn, registration) ->
                let lease =
                    RegistrationLease(registration, (fun () -> runtime.Abandoned.Enqueue txn.TxnId))

                let next = { current with Manager = mgr }
                HostRuntime.publish runtime next
                let nextLocal = beginLocalState current.Catalog txn lease readOnly
                ret (next, (nextLocal, StatementResult.Empty)))

    /// fsync失敗をCommitOutcome.CommittedUnsyncedへ変換する。
    let commitDurabilityError (e: DbError) (result: StatementResult) =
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
        HostRuntime.releaseAndPublish runtime local next
        ret (next.Committed, (next.Txn, StatementResult.Empty))

    let completeCommitRequest (request: CommitRequest) (result: Result<CommitReply, DbError>) =
        request.Completion.TrySetResult result |> ignore

    let abortRequestTransactions (manager: TransactionManager) (locals: TxnState list) =
        locals
        |> List.fold
            (fun current local ->
                match local.Active with
                | Some active ->
                    let txn = local.Pending |> Option.defaultValue active
                    TransactionManager.abort txn current
                | None -> current)
            manager

    let countConflictRollbacks (runtime: HostRuntime) (rolledBack: (CommitRequest * DbError) list) =
        let count =
            rolledBack
            |> List.filter (fun (_, e) -> e.Kind = ErrorKind.ConflictError)
            |> List.length

        if count > 0 then
            System.Threading.Interlocked.Add(&runtime.CommitConflictCount, int64 count)
            |> ignore

    [<TailCall>]
    let rec raiseMaxCommitBatchSize (runtime: HostRuntime) (size: int64) (current: int64) =
        if size > current then
            let seen =
                System.Threading.Interlocked.CompareExchange(&runtime.MaxCommitBatchSize, size, current)

            if seen <> current then
                raiseMaxCommitBatchSize runtime size seen

    let recordCommitBatchSize (runtime: HostRuntime) (size: int64) =
        System.Threading.Interlocked.Increment(&runtime.CommitBatches) |> ignore
        raiseMaxCommitBatchSize runtime size (System.Threading.Volatile.Read(&runtime.MaxCommitBatchSize))

    let prepareCommitOf (runtime: HostRuntime) (current: Committed) (local: TxnState) =
        match local.Active with
        | None -> err (DbError.internalError "コミットするtransactionがありません")
        | Some active ->
            let txn = local.Pending |> Option.defaultValue active
            let execState = HostRuntime.execStateOf current local
            let txn, catalog = ExecState.prepareCommitStats txn execState

            RowStore.prepareCommitToStore runtime.Root execState.Registration current.Manager txn current.Store
            |> Result.map (fun (manager, commitSeq, batches, snapshot) ->
                manager, catalog, commitSeq, batches, snapshot)

    [<TailCall>]
    let rec planCommitRequests (runtime: HostRuntime) (plan: CommitBatchPlan) (requests: CommitRequest list) =
        match requests with
        | [] -> plan
        | request :: rest ->
            let local = request.Local

            match prepareCommitOf runtime plan.Current local with
            | Ok(manager, catalog, commitSeq, batches, snapshot) ->
                let nextCurrent =
                    { plan.Current with
                        Manager = manager
                        Catalog = catalog
                    }

                let prepared =
                    {
                        Request = request
                        Local = local
                        Batches = batches
                        CommitSeq = commitSeq
                        Snapshot = snapshot
                    }

                planCommitRequests
                    runtime
                    { plan with
                        Current = nextCurrent
                        CommittedRequests = prepared :: plan.CommittedRequests
                    }
                    rest
            | Error e when e.Kind = ErrorKind.ConflictError || e.Kind = ErrorKind.CapacityError ->
                let manager = abortRequestTransactions plan.Current.Manager [ local ]
                let nextCurrent = { plan.Current with Manager = manager }

                planCommitRequests
                    runtime
                    { plan with
                        Current = nextCurrent
                        RolledBackRequests = (request, e) :: plan.RolledBackRequests
                    }
                    rest
            | Error e ->
                planCommitRequests
                    runtime
                    { plan with
                        FailedRequests = (request, e) :: plan.FailedRequests
                    }
                    rest

    let processCommitBatch (runtime: HostRuntime) (batch: CommitRequest list) =
        lock runtime.CommitGate (fun () ->
            lock runtime.ManagerGate (fun () ->
                match HostRuntime.snapshot runtime with
                | HostLifecycle.Closed _ ->
                    let e = HostRuntime.closedError ()

                    for request in batch do
                        completeCommitRequest request (Error e)
                | HostLifecycle.Running current ->
                    let current = HostRuntime.reclaimAbandoned runtime current
                    let store, lease = RowStore.acquireSnapshot current.Store
                    let current = { current with Store = store }

                    try
                        let initialPlan =
                            {
                                Current = current
                                CommittedRequests = []
                                RolledBackRequests = []
                                FailedRequests = []
                            }

                        let outcome =
                            current.Store.Runtime.WithShared(fun () ->
                                let plan = planCommitRequests runtime initialPlan batch
                                let plans = List.rev plan.CommittedRequests

                                if List.isEmpty plans then
                                    CommitBatchWritten(plan, current.Store, None)
                                else
                                    let combinedBatches = plans |> List.collect (fun p -> p.Batches)

                                    let last = List.last plans

                                    match
                                        RowStore.writeBatchesWithCommitSeqWith
                                            last.CommitSeq
                                            current.DeferDurability
                                            last.Snapshot
                                            combinedBatches
                                            current.Store
                                    with
                                    | Ok nextStore ->
                                        let position =
                                            HostRuntime.walPositionOf current { current with Store = nextStore }

                                        CommitBatchWritten(plan, nextStore, position)
                                    | Error e -> CommitBatchFailed(plan, e))

                        match outcome with
                        | CommitBatchWritten(plan, nextStore, position) ->
                            let plans = List.rev plan.CommittedRequests
                            let rolledBack = List.rev plan.RolledBackRequests
                            let failed = List.rev plan.FailedRequests

                            for prepared in plans do
                                prepared.Local.Lease |> Option.iter _.Release()

                            for request, _ in rolledBack do
                                request.Local.Lease |> Option.iter _.Release()

                            position |> Option.iter runtime.Durability.Register

                            if not (List.isEmpty plans) || not (List.isEmpty rolledBack) then
                                HostRuntime.publish runtime { plan.Current with Store = nextStore }

                            if not (List.isEmpty plans) then
                                System.Threading.Interlocked.Add(&runtime.CommitCount, int64 plans.Length)
                                |> ignore

                                recordCommitBatchSize runtime (int64 plans.Length)

                            countConflictRollbacks runtime rolledBack

                            for prepared in plans do
                                completeCommitRequest
                                    prepared.Request
                                    (Ok
                                        {
                                            Outcome = CommitOutcome.Committed TxnState.None
                                            Result = StatementResult.Empty
                                            Position = position
                                        })

                            for request, e in rolledBack do
                                completeCommitRequest
                                    request
                                    (Ok
                                        {
                                            Outcome = CommitOutcome.RolledBack(TxnState.None, e)
                                            Result = StatementResult.Empty
                                            Position = None
                                        })

                            for request, e in failed do
                                completeCommitRequest request (Error e)
                        | CommitBatchFailed(plan, e) when e.Kind = ErrorKind.CapacityError ->
                            let plans = List.rev plan.CommittedRequests
                            let rolledBack = List.rev plan.RolledBackRequests
                            let failed = List.rev plan.FailedRequests

                            let consumedLocals =
                                (plans |> List.map (fun p -> p.Local))
                                @ (rolledBack |> List.map (fun (r, _) -> r.Local))

                            let manager = abortRequestTransactions current.Manager consumedLocals

                            for prepared in plans do
                                prepared.Local.Lease |> Option.iter _.Release()

                            for request, _ in rolledBack do
                                request.Local.Lease |> Option.iter _.Release()

                            if not (List.isEmpty plans) || not (List.isEmpty rolledBack) then
                                HostRuntime.publish runtime { current with Manager = manager }

                            countConflictRollbacks runtime rolledBack

                            for prepared in plans do
                                completeCommitRequest
                                    prepared.Request
                                    (Ok
                                        {
                                            Outcome = CommitOutcome.RolledBack(TxnState.None, e)
                                            Result = StatementResult.Empty
                                            Position = None
                                        })

                            for request, rollbackError in rolledBack do
                                completeCommitRequest
                                    request
                                    (Ok
                                        {
                                            Outcome = CommitOutcome.RolledBack(TxnState.None, rollbackError)
                                            Result = StatementResult.Empty
                                            Position = None
                                        })

                            for request, requestError in failed do
                                completeCommitRequest request (Error requestError)
                        | CommitBatchFailed(plan, e) ->
                            let plans = List.rev plan.CommittedRequests
                            let rolledBack = List.rev plan.RolledBackRequests
                            let failed = List.rev plan.FailedRequests
                            let rolledBackLocals = rolledBack |> List.map (fun (r, _) -> r.Local)
                            let manager = abortRequestTransactions current.Manager rolledBackLocals

                            for request, _ in rolledBack do
                                request.Local.Lease |> Option.iter _.Release()

                            if not (List.isEmpty rolledBack) then
                                HostRuntime.publish runtime { current with Manager = manager }

                            countConflictRollbacks runtime rolledBack

                            for request, rollbackError in rolledBack do
                                completeCommitRequest
                                    request
                                    (Ok
                                        {
                                            Outcome = CommitOutcome.RolledBack(TxnState.None, rollbackError)
                                            Result = StatementResult.Empty
                                            Position = None
                                        })

                            for prepared in plans do
                                completeCommitRequest prepared.Request (Error e)

                            for request, requestError in failed do
                                completeCommitRequest request (Error requestError)
                    finally
                        lease.Dispose()))

    let safeProcessCommitBatch (runtime: HostRuntime) (batch: CommitRequest list) =
        try
            processCommitBatch runtime batch
        with e ->
            let error = DbError.internalError (sprintf "commit処理で例外が発生しました: %s" e.Message)

            for request in batch do
                completeCommitRequest request (Error error)

    [<TailCall>]
    let rec drainCommitBatchLoop (runtime: HostRuntime) (remaining: int) (acc: CommitRequest list) =
        if remaining <= 0 then
            List.rev acc
        else
            match runtime.CommitQueue.TryDequeue() with
            | true, request -> drainCommitBatchLoop runtime (remaining - 1) (request :: acc)
            | _ -> List.rev acc

    let drainCommitBatch (runtime: HostRuntime) =
        drainCommitBatchLoop runtime HostRuntime.CommitGroupMax []

    [<TailCall>]
    let rec runCommitLeaderLoop (runtime: HostRuntime) =
        let batch = drainCommitBatch runtime

        if List.isEmpty batch then
            System.Threading.Interlocked.Exchange(&runtime.CommitLeader, 0) |> ignore

            if not runtime.CommitQueue.IsEmpty then
                if System.Threading.Interlocked.CompareExchange(&runtime.CommitLeader, 1, 0) = 0 then
                    runCommitLeaderLoop runtime
        else
            safeProcessCommitBatch runtime batch
            runCommitLeaderLoop runtime

    /// 実行中の書き込みtransactionがあるDDLのエラー。
    let private guardedBegin (runtime: HostRuntime) (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
        if not readOnly && lock runtime.StateGate (fun () -> runtime.DdlPending) then
            HostRuntime.conflictDdlError () |> err
        else
            beginRun runtime readOnly isolation current

    let private guardedBeginImplicit (runtime: HostRuntime) (current: Committed) =
        if lock runtime.StateGate (fun () -> runtime.DdlPending) then
            HostRuntime.conflictDdlError () |> err
        else
            beginRun runtime false IsolationLevel.Snapshot current

    /// 明示transactionを始める（接続ローカルの状態を返す）。
    /// 既にtransaction中なら何もしない。
    /// DDLの待機・実行中は新しい書き込みtransactionの開始を拒否する。
    let beginTxn (runtime: HostRuntime) (local: TxnState) (readOnly: bool) (isolation: IsolationLevel) =
        if TxnState.inTransaction local then
            ret local
        else
            HostRuntime.withManagerGate runtime (guardedBegin runtime readOnly isolation)
            |> Result.map (fun (_, (nextLocal, _)) -> nextLocal)

    /// 暗黙transaction（autocommit DML）を始める。
    /// カタログは確定状態のものをそのまま使う（DBからの読み直しは行わない）。
    /// DDLの待機・実行中は拒否する。
    let beginImplicit (runtime: HostRuntime) (local: TxnState) =
        if TxnState.inTransaction local then
            ret local
        else
            HostRuntime.withManagerGate runtime (guardedBeginImplicit runtime)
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
    let commit (runtime: HostRuntime) (local: TxnState) =
        match local.Active with
        | None -> err (DbError.internalError "コミットするtransactionがありません")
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

            match request.Completion.Task.GetAwaiter().GetResult() with
            | Error e -> err e
            | Ok reply ->
                match reply.Position with
                | None -> ret (reply.Outcome, reply.Result)
                | Some pos ->
                    match runtime.Durability.Await pos with
                    | Ok() -> ret (reply.Outcome, reply.Result)
                    | Error e -> commitDurabilityError e reply.Result reply.Outcome

    /// ROLLBACK。
    /// 接続のtransactionを捨てる。
    /// <remarks>
    /// transactionが無い場合は何もしない（成功）。
    /// COMMITの競合で自動rollback済みでも、後始末のROLLBACKを失敗させない。
    /// </remarks>
    let rollback (runtime: HostRuntime) (local: TxnState) =
        match local.Active with
        | None -> ret (local, StatementResult.Empty)
        | Some _ when local.ReadOnly ->
            local.Lease |> Option.iter _.Release()

            match HostRuntime.snapshot runtime with
            | HostLifecycle.Closed _ -> err (HostRuntime.closedError ())
            | HostLifecycle.Running _ -> ret (TxnState.None, StatementResult.Empty)
        | Some _ ->
            HostRuntime.withManagerGate runtime (rollbackResultOf runtime local)
            |> Result.map (fun (_, result) -> result)

    /// transaction以外の文（SELECT / DML / DDL）を実行する。
    let executeNonTransaction (runtime: HostRuntime) (local: TxnState) (limits: ResultLimits) (stmt: Statement) =
        HostRuntime.serialized runtime (HostRuntime.executeStatementResultOf runtime local limits stmt)
        >>= HostRuntime.failOnDurability
