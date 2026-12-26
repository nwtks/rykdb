// ===========================================================================
// HostCommit — BEGIN / COMMIT / ROLLBACKとgroup commit（キュー・leader・batch適用）。
// 依存: HostRuntime / HostTypes / Engine / RowStore / StatementResult / TransactionManager / TxnState
// ===========================================================================

namespace RykDb.Core

module internal HostCommit =
    /// commitバッチの観測イベント（ロックの外で記録する）。
    type private CommitObservations =
        {
            Committed: int64
            Conflicts: DbError list
        }

    /// 観測イベントが無いときの値。
    let private noObservations = { Committed = 0L; Conflicts = [] }

    /// commitバッチの観測を記録する（CommitGate / ManagerGate の外で呼ぶ）。
    let private emitCommitObservations (runtime: HostRuntime) (observations: CommitObservations) =
        if observations.Committed > 0L then
            Observability.recordCount OperationKind.Commit observations.Committed

            Observability.info
                OperationKind.Commit
                "commitを適用しました"
                [ ("count", box observations.Committed) ]
                runtime.Observability

        if not (List.isEmpty observations.Conflicts) then
            Observability.recordCount OperationKind.CommitConflict (int64 observations.Conflicts.Length)

            for e in observations.Conflicts do
                Observability.warn
                    OperationKind.CommitConflict
                    "commitが競合でrollbackされました"
                    [ "code", box e.Code; "message", box e.Message ]
                    runtime.Observability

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

    /// commit要求へ結果を返す。
    let private completeCommitRequest (request: CommitRequest) (result: Result<CommitReply, DbError>) =
        request.Completion.TrySetResult result |> ignore

    /// 取り消した要求のtransactionをmanagerからabortする。
    let private abortRequestTransactions (manager: TransactionManager) (locals: TxnState list) =
        locals
        |> List.fold
            (fun current local ->
                match local.Active with
                | Some active ->
                    let txn = local.Pending |> Option.defaultValue active
                    TransactionManager.abort txn current
                | None -> current)
            manager

    /// 取り消した要求のうちwrite-write競合の件数を診断カウンタへ加算する。
    let private countConflictRollbacks (runtime: HostRuntime) (rolledBack: (CommitRequest * DbError) list) =
        let count =
            rolledBack
            |> List.filter (fun (_, e) -> e.Kind = ErrorKind.ConflictError)
            |> List.length

        if count > 0 then
            System.Threading.Interlocked.Add(&runtime.CommitConflictCount, int64 count)
            |> ignore

    /// 最大commitバッチサイズをCASで単調に引き上げる。
    [<TailCall>]
    let rec private raiseMaxCommitBatchSize (runtime: HostRuntime) (size: int64) (current: int64) =
        if size > current then
            let seen =
                System.Threading.Interlocked.CompareExchange(&runtime.MaxCommitBatchSize, size, current)

            if seen <> current then
                raiseMaxCommitBatchSize runtime size seen

    /// commitバッチ件数と最大サイズの診断を更新する。
    let private recordCommitBatchSize (runtime: HostRuntime) (size: int64) =
        System.Threading.Interlocked.Increment(&runtime.CommitBatches) |> ignore
        raiseMaxCommitBatchSize runtime size (System.Threading.Volatile.Read(&runtime.MaxCommitBatchSize))

    /// 1つのcommit要求を検証し、書き込みバッチと採番を準備する。
    let private prepareCommitOf (runtime: HostRuntime) (current: Committed) (local: TxnState) =
        match local.Active with
        | Some active ->
            let txn = local.Pending |> Option.defaultValue active
            let execState = HostRuntime.execStateOf current local
            let txn, catalog = ExecState.prepareCommitStats txn execState

            RowStoreWrite.prepareCommitToStore runtime.Root execState.Registration current.Manager txn current.Store
            |> Result.map (fun (manager, commitSeq, batches, snapshot) ->
                manager, catalog, commitSeq, batches, snapshot)
        | None -> DbError.internalError "コミットするtransactionがありません" |> err

    /// commit要求を順に検証してバッチ計画を組み立てる。
    [<TailCall>]
    let rec private planCommitRequests (runtime: HostRuntime) (plan: CommitBatchPlan) (requests: CommitRequest list) =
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

    /// 計画済みのcommit要求を共有ストアへ書き込む。
    let private writeCommitBatchOutcome (runtime: HostRuntime) (current: Committed) (batch: CommitRequest list) =
        let initialPlan =
            {
                Current = current
                CommittedRequests = []
                RolledBackRequests = []
                FailedRequests = []
            }

        current.Store.Runtime.WithShared(fun () ->
            let plan = planCommitRequests runtime initialPlan batch

            // CommittedRequests は先頭に積むので、先頭が最後に計画した要求（最大 CommitSeq）。
            match plan.CommittedRequests with
            | [] -> CommitBatchWritten(plan, current.Store, None)
            | last :: _ ->
                let combinedBatches =
                    plan.CommittedRequests |> List.rev |> List.collect (fun p -> p.Batches)

                match
                    RowStoreWrite.writeBatchesWithCommitSeqWith
                        last.CommitSeq
                        current.DeferDurability
                        last.Snapshot
                        combinedBatches
                        current.Store
                with
                | Ok nextStore ->
                    let position = HostRuntime.walPositionOf current { current with Store = nextStore }
                    CommitBatchWritten(plan, nextStore, position)
                | Error e -> CommitBatchFailed(plan, e))

    /// commit適用後の公開・診断・要求完了を処理する。
    let private finishCommitBatchWritten
        (runtime: HostRuntime)
        (plan: CommitBatchPlan)
        (nextStore: RowStore)
        (position: WalState option)
        =
        let plans = List.rev plan.CommittedRequests
        let rolledBack = List.rev plan.RolledBackRequests
        let failed = List.rev plan.FailedRequests

        for prepared in plans do
            prepared.Local.Lease |> Option.iter _.Release()

        for request, _ in rolledBack do
            request.Local.Lease |> Option.iter _.Release()

        position |> Option.iter runtime.Durability.Register

        if not (List.isEmpty plans) || not (List.isEmpty rolledBack) then
            HostRuntime.publish { plan.Current with Store = nextStore } runtime

        if not (List.isEmpty plans) then
            System.Threading.Interlocked.Add(&runtime.CommitCount, int64 plans.Length)
            |> ignore

            recordCommitBatchSize runtime (int64 plans.Length)

        countConflictRollbacks runtime rolledBack

        for prepared in plans do
            completeCommitRequest
                prepared.Request
                (ret
                    {
                        Outcome = CommitOutcome.Committed TxnState.None
                        Result = StatementResult.Empty
                        Position = position
                    })

        for request, e in rolledBack do
            completeCommitRequest
                request
                (ret
                    {
                        Outcome = CommitOutcome.RolledBack(TxnState.None, e)
                        Result = StatementResult.Empty
                        Position = None
                    })

        for request, e in failed do
            completeCommitRequest request (err e)

        {
            Committed = int64 plans.Length
            Conflicts = rolledBack |> List.map snd
        }

    /// バッファ上限超過で書き込みに失敗したときの後始末と要求完了。
    let private finishCommitBatchCapacityFailed
        (runtime: HostRuntime)
        (current: Committed)
        (plan: CommitBatchPlan)
        (e: DbError)
        =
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
            HostRuntime.publish { current with Manager = manager } runtime

        countConflictRollbacks runtime rolledBack

        for prepared in plans do
            completeCommitRequest
                prepared.Request
                (ret
                    {
                        Outcome = CommitOutcome.RolledBack(TxnState.None, e)
                        Result = StatementResult.Empty
                        Position = None
                    })

        for request, rollbackError in rolledBack do
            completeCommitRequest
                request
                (ret
                    {
                        Outcome = CommitOutcome.RolledBack(TxnState.None, rollbackError)
                        Result = StatementResult.Empty
                        Position = None
                    })

        for request, requestError in failed do
            completeCommitRequest request (err requestError)

        {
            Committed = 0L
            Conflicts = rolledBack |> List.map snd
        }

    /// その他の書き込み失敗時の後始末と要求完了。
    let private finishCommitBatchFailed
        (runtime: HostRuntime)
        (current: Committed)
        (plan: CommitBatchPlan)
        (e: DbError)
        =
        let plans = List.rev plan.CommittedRequests
        let rolledBack = List.rev plan.RolledBackRequests
        let failed = List.rev plan.FailedRequests
        let rolledBackLocals = rolledBack |> List.map (fun (r, _) -> r.Local)
        let manager = abortRequestTransactions current.Manager rolledBackLocals

        for request, _ in rolledBack do
            request.Local.Lease |> Option.iter _.Release()

        if not (List.isEmpty rolledBack) then
            HostRuntime.publish { current with Manager = manager } runtime

        countConflictRollbacks runtime rolledBack

        for request, rollbackError in rolledBack do
            completeCommitRequest
                request
                (ret
                    {
                        Outcome = CommitOutcome.RolledBack(TxnState.None, rollbackError)
                        Result = StatementResult.Empty
                        Position = None
                    })

        for prepared in plans do
            completeCommitRequest prepared.Request (err e)

        for request, requestError in failed do
            completeCommitRequest request (err requestError)

        {
            Committed = 0L
            Conflicts = rolledBack |> List.map snd
        }

    /// CommitGateとManagerGateの下でcommitバッチをストアへ適用する。
    let private processCommitBatch (runtime: HostRuntime) (batch: CommitRequest list) =
        lock runtime.CommitGate (fun () ->
            lock runtime.ManagerGate (fun () ->
                match HostRuntime.snapshot runtime with
                | HostLifecycle.Closed _ ->
                    let e = HostRuntime.closedError ()

                    for request in batch do
                        completeCommitRequest request (err e)

                    noObservations
                | HostLifecycle.Running current ->
                    let current = HostRuntime.reclaimAbandoned current runtime
                    let store, lease = RowStoreScan.acquireSnapshot current.Store
                    let current = { current with Store = store }

                    try
                        match writeCommitBatchOutcome runtime current batch with
                        | CommitBatchWritten(plan, nextStore, position) ->
                            finishCommitBatchWritten runtime plan nextStore position
                        | CommitBatchFailed(plan, e) when e.Kind = ErrorKind.CapacityError ->
                            finishCommitBatchCapacityFailed runtime current plan e
                        | CommitBatchFailed(plan, e) -> finishCommitBatchFailed runtime current plan e
                    finally
                        lease.Dispose()))

    /// commitバッチ処理の例外をInternalErrorへ変換して要求へ返す。
    let private safeProcessCommitBatch (runtime: HostRuntime) (batch: CommitRequest list) =
        let observations =
            try
                processCommitBatch runtime batch
            with e ->
                let error = sprintf "commit処理で例外が発生しました: %s" e.Message |> DbError.internalError

                for request in batch do
                    completeCommitRequest request (err error)

                Observability.error
                    OperationKind.Commit
                    "commit処理で例外が発生しました"
                    [ ("message", box e.Message) ]
                    runtime.Observability

                noObservations

        emitCommitObservations runtime observations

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
            safeProcessCommitBatch runtime batch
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

            match request.Completion.Task.GetAwaiter().GetResult() with
            | Ok reply ->
                match reply.Position with
                | Some pos ->
                    match runtime.Durability.Await pos with
                    | Ok() -> ret (reply.Outcome, reply.Result)
                    | Error e -> commitDurabilityError e reply.Result reply.Outcome
                | None -> ret (reply.Outcome, reply.Result)
            | Error e -> err e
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
