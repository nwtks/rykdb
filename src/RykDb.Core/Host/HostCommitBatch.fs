// ===========================================================================
// HostCommitBatch — group commitのbatch計画・書込み・結果確定（観測イベントを含む）。
// 依存: ExecState / HostRuntime / HostTypes / Observability / RowStore / RowStoreWrite / TransactionManager / TxnState
// ===========================================================================

namespace RykDb.Core

module internal HostCommitBatch =
    /// commitバッチの観測イベント（ロックの外で記録する）。
    type private CommitObservations =
        {
            Committed: int64
            Conflicts: DbError list
        }

    /// 観測イベントが無いときの値。
    let private NoObservations = { Committed = 0L; Conflicts = [] }

    /// commit要求へ結果を返す。
    let private completeCommitRequest (request: CommitRequest) (result: Result<CommitReply, DbError>) =
        request.Completion.TrySetResult result |> ignore

    /// commit成功結果を要求へ返す。
    let private completeCommittedRequest (request: CommitRequest) (position: WalState option) =
        completeCommitRequest
            request
            (ret
                {
                    Outcome = CommitOutcome.Committed TxnState.None
                    Result = StatementResult.Empty
                    Position = position
                })

    /// rollback結果を要求へ返す。
    let private completeRolledBackRequest (request: CommitRequest) (e: DbError) =
        completeCommitRequest
            request
            (ret
                {
                    Outcome = CommitOutcome.RolledBack(TxnState.None, e)
                    Result = StatementResult.Empty
                    Position = None
                })

    /// 失敗結果を要求へ返す。
    let private completeFailedRequest (request: CommitRequest) (e: DbError) = completeCommitRequest request (err e)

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

    /// 計画に含まれる要求のローカル状態を集める。
    let private localsOfPlans (plans: PreparedCommit list) = plans |> List.map (fun p -> p.Local)

    /// 取り消した要求のローカル状態を集める。
    let private localsOfRolledBack (rolledBack: (CommitRequest * DbError) list) =
        rolledBack |> List.map (fun (r, _) -> r.Local)

    /// 取り消した要求のtransactionをabortし、managerを更新した状態を返す。
    let private abortRolledBack (current: Committed) (locals: TxnState list) =
        { current with
            Manager = abortRequestTransactions current.Manager locals
        }

    /// 結果を返す要求が保持するleaseを解放する。
    let private releaseRequestLeases (plans: PreparedCommit list) (rolledBack: (CommitRequest * DbError) list) =
        for prepared in plans do
            prepared.Local.Lease |> Option.iter _.Release()

        for request, _ in rolledBack do
            request.Local.Lease |> Option.iter _.Release()

    /// 取り消した要求のうちwrite-write競合の件数を診断カウンタへ加算する。
    let private countConflictRollbacks (runtime: HostRuntime) (rolledBack: (CommitRequest * DbError) list) =
        let count =
            rolledBack
            |> List.filter (fun (_, e) -> e.Kind = ErrorKind.ConflictError)
            |> List.length

        if count > 0 then
            System.Threading.Interlocked.Add(&runtime.CommitConflictCount, int64 count)
            |> ignore

    /// 1つのcommit要求を検証し、書き込みバッチと採番を準備する。
    let private prepareCommitOf (runtime: HostRuntime) (current: Committed) (local: TxnState) =
        result {
            match local.Active with
            | Some active ->
                let txn = local.Pending |> Option.defaultValue active
                let execState = HostRuntime.execStateOf current local
                let txn, catalog = ExecState.prepareCommitStats txn execState

                let! manager, commitSeq, batches, snapshot =
                    RowStoreWrite.prepareCommitToStore
                        runtime.Root
                        execState.Registration
                        current.Manager
                        txn
                        current.Store

                return manager, catalog, commitSeq, batches, snapshot
            | None -> return! DbError.internalError "コミットするtransactionがありません" |> err
        }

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

    /// 計画に積まれた要求を元の順へ戻す。
    let private splitCommitPlan (plan: CommitBatchPlan) =
        List.rev plan.CommittedRequests, List.rev plan.RolledBackRequests, List.rev plan.FailedRequests

    /// 適用済みcommit要求へ成功結果を返す。
    let private completeCommittedRequests (position: WalState option) (plans: PreparedCommit list) =
        for prepared in plans do
            completeCommittedRequest prepared.Request position

    /// 書き込みに失敗した適用予定の要求へrollback結果を返す。
    let private completeRolledBackPlans (e: DbError) (plans: PreparedCommit list) =
        for prepared in plans do
            completeRolledBackRequest prepared.Request e

    /// 競合で取り消した要求へrollback結果を返す。
    let private completeRolledBackRequests (rolledBack: (CommitRequest * DbError) list) =
        for request, rollbackError in rolledBack do
            completeRolledBackRequest request rollbackError

    /// 失敗した要求へエラーを返す。
    let private completeFailedRequests (failed: (CommitRequest * DbError) list) =
        for request, requestError in failed do
            completeFailedRequest request requestError

    /// 要求の結果から観測イベントの材料を作る。
    let private commitObservationsOf (committed: int64) (rolledBack: (CommitRequest * DbError) list) =
        {
            Committed = committed
            Conflicts = rolledBack |> List.map snd
        }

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

    /// commit適用後の公開・診断・要求完了を処理する。
    let private finishCommitBatchWritten
        (runtime: HostRuntime)
        (plan: CommitBatchPlan)
        (nextStore: RowStore)
        (position: WalState option)
        =
        let plans, rolledBack, failed = splitCommitPlan plan
        releaseRequestLeases plans rolledBack
        position |> Option.iter runtime.Durability.Register

        if not (List.isEmpty plans) || not (List.isEmpty rolledBack) then
            HostRuntime.publish { plan.Current with Store = nextStore } runtime

        if not (List.isEmpty plans) then
            System.Threading.Interlocked.Add(&runtime.CommitCount, int64 plans.Length)
            |> ignore

            recordCommitBatchSize runtime (int64 plans.Length)

        countConflictRollbacks runtime rolledBack
        completeCommittedRequests position plans
        completeRolledBackRequests rolledBack
        completeFailedRequests failed
        commitObservationsOf (int64 plans.Length) rolledBack

    /// バッファ上限超過で書き込みに失敗したときの後始末と要求完了。
    let private finishCommitBatchCapacityFailed
        (runtime: HostRuntime)
        (current: Committed)
        (plan: CommitBatchPlan)
        (e: DbError)
        =
        let plans, rolledBack, failed = splitCommitPlan plan

        let nextCurrent =
            abortRolledBack current (localsOfPlans plans @ localsOfRolledBack rolledBack)

        releaseRequestLeases plans rolledBack

        if not (List.isEmpty plans) || not (List.isEmpty rolledBack) then
            HostRuntime.publish nextCurrent runtime

        countConflictRollbacks runtime rolledBack
        completeRolledBackPlans e plans
        completeRolledBackRequests rolledBack
        completeFailedRequests failed
        commitObservationsOf 0L rolledBack

    /// その他の書き込み失敗時の後始末と要求完了。
    let private finishCommitBatchFailed
        (runtime: HostRuntime)
        (current: Committed)
        (plan: CommitBatchPlan)
        (e: DbError)
        =
        let plans, rolledBack, failed = splitCommitPlan plan
        let nextCurrent = abortRolledBack current (localsOfRolledBack rolledBack)
        releaseRequestLeases [] rolledBack

        if not (List.isEmpty rolledBack) then
            HostRuntime.publish nextCurrent runtime

        countConflictRollbacks runtime rolledBack
        completeRolledBackRequests rolledBack

        for prepared in plans do
            completeFailedRequest prepared.Request e

        completeFailedRequests failed
        commitObservationsOf 0L rolledBack

    /// CommitGateとManagerGateの下でcommitバッチをストアへ適用する。
    let private processCommitBatch (runtime: HostRuntime) (batch: CommitRequest list) =
        lock runtime.CommitGate (fun () ->
            lock runtime.ManagerGate (fun () ->
                match HostRuntime.snapshot runtime with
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
                        lease.Dispose()
                | HostLifecycle.Closed _ ->
                    let e = HostRuntime.closedError ()

                    for request in batch do
                        completeCommitRequest request (err e)

                    NoObservations))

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

    /// commitバッチ処理の例外をInternalErrorへ変換して要求へ返す。
    let safeProcessCommitBatch (runtime: HostRuntime) (batch: CommitRequest list) =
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

                NoObservations

        emitCommitObservations runtime observations
