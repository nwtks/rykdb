// ===========================================================================
// HostSnapshot — 読み取りsnapshot・Version pin・leaseの取得と再試行。
// 依存: HostRuntime / HostTypes / Engine / ExecState / RowStore / StatementResult / TxnState
// ===========================================================================

namespace RykDb.Core

module internal HostSnapshot =
    /// 捕捉→pinの再試行回数の上限。
    /// 超えたら公開状態の変化を待ってから再捕捉する（WriteGate / CommitGateは取らない）。
    [<Literal>]
    let private SnapshotRetryLimit = 8

    /// 読み取り開始を記録し、確定状態とGC境界登録を返す（Close後はエラー）。
    /// <remarks>
    /// 読み取り時にも放棄されたtransactionを回収する。
    /// 書き込みが続かないワークロードでも `Active` とGC境界に古いsnapshotが残らない。
    /// 回収はStateGateの内側で行い、確定状態の更新と同時に公開する。
    /// snapshot登録はVersion pinより前にStateGateの内側で行い、
    /// 捕捉後に始まったcommit/compactionが捕捉時点のsnapshotをGC対象にしないようにする。
    /// </remarks>
    let private enterRead (runtime: HostRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Lifecycle with
            | HostLifecycle.Running state ->
                let state =
                    match HostRuntime.reclaimAbandonedManager state.Manager runtime with
                    | Some manager ->
                        let next = { state with Manager = manager }
                        runtime.Lifecycle <- HostLifecycle.Running next
                        next
                    | None -> state

                let registration =
                    state.Store.Runtime.Register(
                        runtime.Root,
                        state.Manager.LastCommitSeqNo,
                        ActiveRegistrationKind.Statement
                    )

                runtime.Readers <- runtime.Readers + 1
                ret (state, registration, runtime.PublishGeneration)
            | HostLifecycle.Closed _ -> HostRuntime.closedError () |> err)

    /// 読み取りの終了を記録し、0になったら `Close` のdrainを起こす。
    let private releaseRead (runtime: HostRuntime) =
        lock runtime.StateGate (fun () ->
            runtime.Readers <- runtime.Readers - 1

            if runtime.Readers = 0 then
                System.Threading.Monitor.PulseAll runtime.StateGate)

    /// 捕捉したsnapshotのVersionをpinする（例外時は登録と読み取り数を戻す）。
    let private pinSnapshot
        (runtime: HostRuntime)
        (beforePin: (unit -> unit) option)
        (state: Committed)
        (registration: ActiveRegistration)
        =
        try
            beforePin |> Option.iter (fun hook -> hook ())
            RowStoreScan.acquireSnapshot state.Store
        with _ ->
            state.Store.Runtime.Unregister registration
            releaseRead runtime
            reraise ()

    /// pinしたVersionが、捕捉したsnapshotより後の書き込みを公開しているか。
    /// <remarks>
    /// `LastCommitSeqNo`は公開済みcommitの単調増加値なので、
    /// 「捕捉後にcommitが公開されたか」を境界の増減に関係なく検出できる。
    /// `ActiveSnapshot`は新しい登録で下がる（非単調）ため、これだけでは
    /// 「高い境界でGCした後に境界が下がった」場合を見落とす。
    /// GC境界の比較は防御として残す（0は「全版を残す」なので安全側）。
    /// </remarks>
    let private snapshotNeedsRetry (capturedSeq: uint64) (published: PublishedState) =
        capturedSeq <> System.UInt64.MaxValue
        && (published.LastCommitSeqNo > capturedSeq
            || published.ActiveSnapshot <> 0UL && published.ActiveSnapshot > capturedSeq + 1UL)

    /// 捕捉したsnapshotが古ければpinと登録を解放して再試行する。
    let private retryIfStale
        (runtime: HostRuntime)
        (state: Committed)
        (registration: ActiveRegistration)
        (store: RowStore)
        (versionLease: System.IDisposable)
        =
        let published =
            match store.Host with
            | Some host -> host.Current
            | None -> store.Engine.PublishedState

        if snapshotNeedsRetry state.Manager.LastCommitSeqNo published then
            System.Threading.Interlocked.Increment(&runtime.SnapshotRetries) |> ignore
            versionLease.Dispose()
            state.Store.Runtime.Unregister registration
            releaseRead runtime
            System.Threading.Thread.Yield() |> ignore
            true
        else
            false

    /// pinしたstoreを反映した読み取り状態を作る。
    let private readStateOf (state: Committed) (store: RowStore) =
        if obj.ReferenceEquals(store, state.Store) then
            state
        else
            { state with Store = store }

    /// 読み取りの3つの資源（登録・Version pin・読み取り数）を1回だけ解放するleaseを作る。
    let private snapshotLease
        (runtime: HostRuntime)
        (registration: ActiveRegistration)
        (versionLease: System.IDisposable)
        =
        let registrationLease = RegistrationLease registration

        let lease =
            HostRuntime.once (fun () ->
                registrationLease.Release()
                versionLease.Dispose()
                releaseRead runtime)

        registration, lease

    /// 読み取り用のsnapshotとVersion pinを取得する（古ければ取り直す）。
    /// 再試行の上限後は公開状態の変化を待ってから、hookなしで再捕捉する
    /// （WriteGateは取らないので書き込みを止めない）。
    [<TailCall>]
    let rec private acquireWithRetries (runtime: HostRuntime) (attempts: int) (beforePin: (unit -> unit) option) =
        match enterRead runtime with
        | Ok(state, registration, generation) ->
            let store, versionLease = pinSnapshot runtime beforePin state registration

            if retryIfStale runtime state registration store versionLease then
                if attempts >= SnapshotRetryLimit then
                    HostRuntime.waitForPublishChange generation runtime
                    acquireWithRetries runtime 0 None
                else
                    acquireWithRetries runtime (attempts + 1) beforePin
            else
                let readState = readStateOf state store
                let registration, lease = snapshotLease runtime registration versionLease
                ret (readState, registration, lease)
        | Error e -> err e

    /// 読み取り用のsnapshotとVersion pinを取得する。
    let acquire (beforePin: (unit -> unit) option) (runtime: HostRuntime) = acquireWithRetries runtime 0 beforePin

    /// 明示transaction内の文用: 登録はtransaction自身が持つのでVersion pinだけを取る。
    /// transactionの登録がsnapshotを守るため、再取得は不要。
    let private acquireForTxn (runtime: HostRuntime) =
        let entered =
            lock runtime.StateGate (fun () ->
                match runtime.Lifecycle with
                | HostLifecycle.Running state ->
                    let state =
                        match HostRuntime.reclaimAbandonedManager state.Manager runtime with
                        | Some manager ->
                            let next = { state with Manager = manager }
                            runtime.Lifecycle <- HostLifecycle.Running next
                            next
                        | None -> state

                    runtime.Readers <- runtime.Readers + 1
                    ret state
                | HostLifecycle.Closed _ -> HostRuntime.closedError () |> err)

        entered
        >>= fun state ->
            try
                let store, versionLease = RowStoreScan.acquireSnapshot state.Store
                let readState = readStateOf state store

                let lease =
                    HostRuntime.once (fun () ->
                        versionLease.Dispose()
                        releaseRead runtime)

                ret (readState, lease)
            with _ ->
                releaseRead runtime
                reraise ()

    /// transaction内の文を読み取りsnapshot上で実行し、leaseを必ず解放する。
    /// `cache` があればSELECTの計画を再利用する（transaction中も有効）。
    let private executeLocalOnSnapshot
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan> option)
        (local: TxnState)
        (limits: ResultLimits)
        (stmt: Statement)
        (readState: Committed)
        (lease: System.IDisposable)
        =
        try
            let state = HostRuntime.execStateOf readState local

            match cache with
            | Some c -> Engine.executeReadStatementWithPlanCache limits c stmt state
            | None -> Engine.executeStatementWithLimits limits stmt state
            |> Result.map (fun (next, result) -> next.Txn, result)
        finally
            lease.Dispose()

    /// 明示transactionの中の文（SELECT / DML）を、ホストの `WriteGate` を取らずに実行する。
    let executeLocalWithPlanCache
        (local: TxnState)
        (limits: ResultLimits)
        (stmt: Statement)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan> option)
        (runtime: HostRuntime)
        =
        match local.Active with
        | Some _ ->
            acquireForTxn runtime
            >>= fun (readState, lease) -> executeLocalOnSnapshot cache local limits stmt readState lease
        | None -> DbError.internalError "transactionがありません" |> err
