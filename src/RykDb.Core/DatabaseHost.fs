namespace RykDb.Core

/// `DatabaseHost` のライフサイクル。
/// <remarks>
/// `Closed` は終端で、`Close` を実行するときに最後のstateを読めるよう `Committed` を保持する。
/// 「閉じたか」と確定状態を別々のmutableにすると、Close後のpublishを作れてしまう。
/// </remarks>
[<RequireQualifiedAccess>]
type private HostLifecycle =
    | Running of Committed
    | Closed of Committed

/// COMMITの結果。
/// <remarks>
/// write-write競合や書き込みバッファの上限超過は、再試行してもcommitできない。
/// `DatabaseHost.Commit` はその場合、その場でtransactionをabortし、
/// 接続をtransaction外へ戻す。
/// エラーは値として返し、呼び出し側（`Session`）が接続状態を更新してからエラーとして返す。
/// WALのfsyncに失敗した場合もcommitは適用済み（永続化だけ保証されない）。
/// その場合も接続をtransaction外へ戻し、`CommittedUnsynced` で適用済みであることを伝える。
/// 結果を捨ててErrorだけ返すと、接続ローカルが「transaction中」のままhostと分断する。
/// </remarks>
[<RequireQualifiedAccess>]
type internal CommitOutcome =
    | Committed of TxnState
    /// commitは適用済みだが、WALのfsyncに失敗した（永続化は保証されない）。
    | CommittedUnsynced of next: TxnState * error: DbError
    | RolledBack of next: TxnState * error: DbError

/// 同一DBを共有する複数の `Session`（接続）のコミット状態。
/// <remarks>
/// 1つの `RowStore` と `TransactionManager` を全接続で共有し、
/// 各 `Session` は自分だけのtransactionを持つ。
/// - 確定状態（`Committed`）はここが唯一の持ち主。
/// トランザクションと競合履歴の診断スナップショット。
/// `SnapshotAge` は最古の書き込みtransactionのsnapshotと最新commitの差（commit数）。
type TransactionDiagnostics =
    {
        /// commit待ちの書き込みtransaction数（読み取り専用transactionは含まない）。
        ActiveWriteTransactions: int
        /// 最古のactive snapshot（書き込みtransactionが無ければ LastCommitSeqNo + 1）。
        OldestActiveSnapshot: uint64
        /// 最古の書き込みtransactionが保持しているsnapshotの古さ（commit数）。
        SnapshotAge: uint64
        /// 最後にcommitされたSeqNo。
        LastCommitSeqNo: uint64
        /// 競合履歴に保持しているキー数。
        LastCommittedKeys: int
        /// 競合履歴に保持しているkeyspace数。
        LastWriteKeyspaces: int
        /// 履歴を破棄した境界。
        ConflictFloor: uint64
        /// `LastCommitted` を最後に切り詰めたGC境界。
        HistoryGcThreshold: uint64
    }

/// - 書き込み・BEGIN / COMMIT / ROLLBACK・DDLは `writeGate` で直列化する。
/// - 明示transaction内のSELECT / DMLは接続ローカルの状態だけを更新し、`writeGate` を取らない。
/// - 読み取りは `writeGate` を取らず、確定状態のスナップショットを見る。
/// - WALのfsyncはホスト単位で1回にまとめる（`CommitDurability`）。
/// - ストアを開くのも閉じるのもこの型（`OpenWithBackground` / `Close`）。
/// - 閉じるのは所有者だけ（`SessionPool.Close` / 単独の `Session.Close`）。
/// - `Close` は他接続の読み取りが終わるまで待ってからストアを閉じる。
/// </remarks>
type internal DatabaseHost(root: string, state: Committed, ?commitDurability: CommitDurability) =
    /// 捕捉→pinの再試行回数の上限。
    /// 超えたら `writeGate` で書き込みを止めて捕捉し、必ず前進させる。
    [<Literal>]
    let SnapshotRetryLimit = 8

    /// ライフサイクル（確定状態とClose状態）を保護する短いロック。
    let stateGate = obj ()

    /// 書き込み・transaction操作・Closeを直列化するロック。
    let writeGate = obj ()

    /// 放棄された接続のtransactionのTxnId（finalizerが積む）。
    let abandoned = System.Collections.Concurrent.ConcurrentQueue<TxnId>()

    /// 進行中の読み取り（`AcquireReadSnapshot` のlease）数。
    /// `Close` は0になるまで待ってからストアを閉じる。
    /// 接続ごとの `Session.readers` と違い、他接続の読み取りも含めて数える。
    let mutable readers = 0

    /// WALのグループコミット。
    let durability =
        match commitDurability with
        | Some d -> d
        | None -> CommitDurability state.Store.Engine.SyncWal

    /// ホストのライフサイクル（Running / Closed）。
    /// 確定状態はtransactionを持たない（型で保証される）。
    let mutable lifecycle = HostLifecycle.Running { state with DeferDurability = true }

    /// Close後の操作のエラー。
    let closedError () = DbError.internalError "データベースは閉じられています"

    /// 現在のライフサイクルを読む。
    let snapshot () = lock stateGate (fun () -> lifecycle)

    /// 確定状態と接続ローカルのtransactionから実行状態を作る。
    let execStateOf (committed: Committed) (local: TxnState) =
        {
            Committed = committed
            Txn = local
            Registration = local.Lease |> Option.map _.Registration
            Cancel = System.Threading.CancellationToken.None
        }

    /// Close後は何もしない（呼び出しはすべてwriteGateの内側でClosedを確認済み）。
    let publish (state: Committed) =
        lock stateGate (fun () ->
            match lifecycle with
            | HostLifecycle.Running _ -> lifecycle <- HostLifecycle.Running state
            | HostLifecycle.Closed _ -> ())

    /// 放棄されたtransactionをmanagerから外すループ。
    [<TailCall>]
    let rec drainAbandoned
        (abandoned: System.Collections.Concurrent.ConcurrentQueue<TxnId>)
        (changed: bool)
        (manager: TransactionManager)
        =
        match abandoned.TryDequeue() with
        | true, txnId -> drainAbandoned abandoned true (TransactionManager.abortId txnId manager)
        | _ -> manager, changed

    /// 放棄されたtransactionをmanagerから外す（無ければNone）。
    let reclaimAbandonedManager (manager: TransactionManager) =
        match drainAbandoned abandoned false manager with
        | manager, true -> Some manager
        | _, false -> None

    /// 放棄された接続のtransactionをmanagerから外す（`writeGate` の内側で呼ぶ）。
    /// <remarks>
    /// 接続がCloseされずにGCされるとそのtransactionは二度とcommitできない。
    /// `Active` に残すと `activeSnapshot` が下がらず、`LastCommitted` がキーを保持し続ける。
    /// finalizerはキューに積むだけなのでgateで止まらない。`abortId` は冪等。
    /// </remarks>
    let reclaimAbandoned (current: Committed) =
        match reclaimAbandonedManager current.Manager with
        | Some manager ->
            let next = { current with Manager = manager }
            publish next
            next
        | None -> current

    /// run前後のWAL状態からfsync待ちの位置を求める。
    let walPositionOf (before: Committed) (after: Committed) =
        if after.Store.Engine.WalState = before.Store.Engine.WalState then
            None
        else
            after.Store.Engine.WalState

    /// gate外でfsyncを待ち、失敗を永続化エラーとして返す。
    let awaitDurability (value: 'a) =
        function
        | None -> ret (value, None)
        | Some pos ->
            match durability.Await pos with
            | Ok() -> ret (value, None)
            | Error e -> ret (value, Some e)

    /// writeGateの内側でrunを実行し、WAL位置を記録する。
    let runUnderWriteGate (run: Committed -> Result<Committed * 'a, DbError>) =
        lock writeGate (fun () ->
            match snapshot () with
            | HostLifecycle.Closed _ -> err (closedError ()), None
            | HostLifecycle.Running current ->
                let current = reclaimAbandoned current
                let store, lease = RowStore.acquireSnapshot current.Store
                let current = { current with Store = store }

                try
                    match run current with
                    | Error e -> err e, None
                    | Ok(next, value) ->
                        let position = walPositionOf current next
                        position |> Option.iter durability.Register
                        ret value, position
                finally
                    lease.Dispose())

    /// writeGateの内側で実行し、WALを進めたときだけfsyncをgateの外で待つ。
    /// <remarks>
    /// 戻り値は(runの値, 永続化エラー)。
    /// Someならrunの変更は適用済みでfsyncだけが失敗している
    /// （以後の操作は `CommitDurability` の失敗状態でエラーになる）。
    /// runの結果を捨ててErrorだけ返すと、接続状態がhostと分断する
    /// （COMMIT済みなのに「transaction中」のまま残る）。
    /// BEGIN / ROLLBACKと失敗した文はWALを進めないので待たない。
    /// </remarks>
    let serialized (run: Committed -> Result<Committed * 'a, DbError>) =
        let outcome, position = runUnderWriteGate run

        match outcome with
        | Error e -> err e
        | Ok value -> awaitDurability value position

    /// 1回限りの解放を記録するキー。
    let onceGuardKey = "done"

    /// 二重Disposeで読み取り数を2回減らさないための1回限りの解放。
    let once (release: unit -> unit) =
        let guard = System.Collections.Concurrent.ConcurrentDictionary<string, bool>()

        { new System.IDisposable with
            member _.Dispose() =
                if guard.TryAdd(onceGuardKey, true) then
                    release ()
        }

    /// 読み取り開始を記録し、確定状態を返す（Close後はエラー）。
    /// <remarks>
    /// 読み取り時にも放棄されたtransactionを回収する。
    /// 書き込みが続かないワークロードでも `Active` とGC境界に古いsnapshotが残らない。
    /// 回収はstateGateの内側で行い、確定状態の更新と同時に公開する。
    /// </remarks>
    let enterRead () =
        lock stateGate (fun () ->
            match lifecycle with
            | HostLifecycle.Closed _ -> Error(closedError ())
            | HostLifecycle.Running state ->
                let state =
                    match reclaimAbandonedManager state.Manager with
                    | Some manager ->
                        let next = { state with Manager = manager }
                        lifecycle <- HostLifecycle.Running next
                        next
                    | None -> state

                readers <- readers + 1
                Ok state)

    /// 読み取りの終了を記録し、0になったら `Close` のdrainを起こす。
    let releaseRead () =
        lock stateGate (fun () ->
            readers <- readers - 1

            if readers = 0 then
                System.Threading.Monitor.PulseAll stateGate)

    /// 捕捉したsnapshotのVersionをpinする（例外時は読み取り数を戻す）。
    let pinSnapshot (beforePin: (unit -> unit) option) (store: RowStore) =
        try
            beforePin |> Option.iter (fun hook -> hook ())
            RowStore.acquireSnapshot store
        with _ ->
            releaseRead ()
            reraise ()

    /// 読み取り用の登録と、3つの資源を1回だけ解放するleaseを作る。
    let snapshotLease (readState: Committed) (versionLease: System.IDisposable) =
        let registration =
            readState.Store.Runtime.Register(root, readState.Manager.LastCommitSeqNo, ActiveRegistrationKind.Statement)

        let registrationLease = RegistrationLease registration

        let lease =
            once (fun () ->
                registrationLease.Release()
                versionLease.Dispose()
                releaseRead ())

        registration, lease

    /// pinしたVersionが、捕捉したsnapshotより後の書き込みを公開しているか。
    /// <remarks>
    /// `LastCommitSeqNo`は公開済みcommitの単調増加値なので、
    /// 「捕捉後にcommitが公開されたか」を境界の増減に関係なく検出できる。
    /// `ActiveSnapshot`は新しい登録で下がる（非単調）ため、これだけでは
    /// 「高い境界でGCした後に境界が下がった」場合を見落とす。
    /// GC境界の比較は防御として残す（0は「全版を残す」なので安全側）。
    /// </remarks>
    let snapshotNeedsRetry (capturedSeq: uint64) (published: PublishedState) =
        capturedSeq <> System.UInt64.MaxValue
        && (published.LastCommitSeqNo > capturedSeq
            || published.ActiveSnapshot <> 0UL && published.ActiveSnapshot > capturedSeq + 1UL)

    /// 捕捉したsnapshotが古ければpinを解放して再試行する。
    let retryIfStale (state: Committed) (store: RowStore) (versionLease: System.IDisposable) =
        if snapshotNeedsRetry state.Manager.LastCommitSeqNo store.Engine.PublishedState then
            versionLease.Dispose()
            releaseRead ()
            System.Threading.Thread.Yield() |> ignore
            true
        else
            false

    /// pinしたstoreを反映した読み取り状態を作る。
    let readStateOf (state: Committed) (store: RowStore) =
        if obj.ReferenceEquals(store, state.Store) then
            state
        else
            { state with Store = store }

    /// `writeGate` の内側で読み取りsnapshotを捕捉する。
    /// 捕捉中はcommit/DDLが入れないので、再試行なしで整合する。
    let acquireQuiescent () =
        lock writeGate (fun () ->
            match enterRead () with
            | Error e -> err e
            | Ok state ->
                let store, versionLease = pinSnapshot None state.Store
                let readState = readStateOf state store
                let registration, lease = snapshotLease readState versionLease
                ret (readState, registration, lease))

    /// 読み取り用のsnapshotとVersion pinを取得する（古ければ取り直す）。
    /// 連続して古い場合は `writeGate` 下の捕捉へ切り替える。
    [<TailCall>]
    let rec acquireWithRetries (attempts: int) (beforePin: (unit -> unit) option) =
        match enterRead () with
        | Error e -> err e
        | Ok state ->
            let store, versionLease = pinSnapshot beforePin state.Store

            if retryIfStale state store versionLease then
                if attempts >= SnapshotRetryLimit then
                    acquireQuiescent ()
                else
                    acquireWithRetries (attempts + 1) beforePin
            else
                let readState = readStateOf state store
                let registration, lease = snapshotLease readState versionLease
                ret (readState, registration, lease)

    let acquire = acquireWithRetries 0

    /// transaction内の文を読み取りsnapshot上で実行し、leaseを必ず解放する。
    /// `cache` があればSELECTの計画を再利用する（transaction中も有効）。
    let executeLocalOnSnapshot
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, Engine.CachedSelectPlan> option)
        (local: TxnState)
        (limits: ResultLimits)
        (stmt: Statement)
        (readState: Committed)
        (lease: System.IDisposable)
        =
        try
            let state = execStateOf readState local

            let executed =
                match cache with
                | Some c -> Engine.executeReadStatementWithPlanCache limits c stmt state
                | None -> Engine.executeStatementWithLimits limits stmt state

            executed |> Result.map (fun (next, result) -> next.Txn, result)
        finally
            lease.Dispose()

    /// 文の実行結果から、次回の接続ローカル状態を作る。
    let nextLocalOf (local: TxnState) (next: ExecState) =
        { next.Txn with
            Lease = if next.Registration.IsSome then local.Lease else None
        }

    /// 文の実行結果を確定状態へ反映する（transactionが残る場合はManagerだけ）。
    let publishStatement (current: Committed) (next: ExecState) (nextLocal: TxnState) (result: StatementResult) =
        if next.Active.IsNone && next.Pending.IsNone then
            publish next.Committed
            ret (next.Committed, (nextLocal, result))
        else
            let committed = { current with Manager = next.Manager }
            publish committed
            ret (committed, (nextLocal, result))

    /// 非transaction文の実行本体。
    let executeStatementResultOf (local: TxnState) (limits: ResultLimits) (stmt: Statement) (current: Committed) =
        Engine.executeStatementWithLimits limits stmt (execStateOf current local)
        >>= fun (next, result) -> publishStatement current next (nextLocalOf local next) result

    /// 永続化失敗をエラーに変換する（適用済みの文は取り消さない）。
    let failOnDurability (value: 'a, durability: DbError option) =
        match durability with
        | None -> ret value
        | Some e -> err e

    /// 読み取りsnapshot上で統計を収集し、leaseを必ず解放する。
    let collectStatsOnSnapshot
        (table: string option)
        (sample: int option)
        (limits: ResultLimits)
        (readState: Committed)
        (lease: System.IDisposable)
        =
        try
            StatsCollector.collect table sample limits.Cancel limits.Progress (ExecState.ofCommitted readState)
        finally
            lease.Dispose()

    /// 収集した統計を最新カタログへ適用し、確定状態を公開する。
    let applyStatsResult
        (readState: Committed)
        (local: TxnState)
        (stats: TableStats list)
        (result: StatementResult)
        (current: Committed)
        =
        StatsCollector.apply readState.Catalog stats (execStateOf current local)
        >>= fun next ->
            publish next.Committed
            ret (next.Committed, (next.Txn, result))

    /// transactionとsnapshot登録を作る（読み取り専用はActiveに入れない）。
    let beginTransaction (root: string) (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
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
    let beginLocalState (fresh: Catalog) (txn: Transaction) (lease: RegistrationLease) (readOnly: bool) =
        {
            CatalogAtBegin = fresh
            Active = Some txn
            Pending = None
            Lease = Some lease
            StatsDeltas = Map.empty
            ReadOnly = readOnly
        }

    /// BEGINの本体（接続ローカルの状態を作る）。
    /// <remarks>
    /// 読み取り専用のtransactionは `Active` に入れず、登録種別も `ReadOnlyTransaction` にする。
    /// 書き込みをしないのでcommitの競合検査が不要で、DDLを拒否する必要もない。
    /// snapshot登録がrepeatable readとGC境界を担う。
    /// </remarks>
    let beginRun
        (root: string)
        (abandoned: System.Collections.Concurrent.ConcurrentQueue<TxnId>)
        (publish: Committed -> unit)
        (readOnly: bool)
        (isolation: IsolationLevel)
        (current: Committed)
        =
        current.Store.Runtime.WithShared(fun () ->
            beginTransaction root readOnly isolation current
            >>= fun (mgr, txn, registration) ->
                match Catalog.load current.Store with
                | Error e ->
                    current.Store.Runtime.Unregister registration
                    err e
                | Ok fresh ->
                    let lease = RegistrationLease(registration, (fun () -> abandoned.Enqueue txn.TxnId))
                    let next = { current with Manager = mgr }
                    publish next
                    let nextLocal = beginLocalState fresh txn lease readOnly
                    ret (next, (nextLocal, StatementResult.Empty)))

    /// 接続のleaseを解放し、transactionの結果を確定状態へ公開する。
    let releaseAndPublish (local: TxnState) (next: ExecState) =
        local.Lease |> Option.iter _.Release()
        publish next.Committed

    /// COMMITの実行結果をCommitOutcomeへ変換する。
    let commitResultOf (local: TxnState) (current: Committed) =
        match Engine.executeCommit (execStateOf current local) with
        | Ok next ->
            releaseAndPublish local next
            ret (next.Committed, (CommitOutcome.Committed next.Txn, StatementResult.Empty))
        | Error e when e.Kind = ErrorKind.ConflictError || e.Kind = ErrorKind.CapacityError ->
            let rolledBack = Engine.executeRollback (execStateOf current local)
            releaseAndPublish local rolledBack
            ret (rolledBack.Committed, (CommitOutcome.RolledBack(rolledBack.Txn, e), StatementResult.Empty))
        | Error e -> err e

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
    let rollbackResultOf (local: TxnState) (current: Committed) =
        let next = Engine.executeRollback (execStateOf current local)
        releaseAndPublish local next
        ret (next.Committed, (next.Txn, StatementResult.Empty))

    /// Close時にlifecycleをClosedへ遷移させ、旧stateを返す（二重CloseはNone）。
    let captureForClose () =
        lock writeGate (fun () ->
            match snapshot () with
            | HostLifecycle.Closed _ -> None
            | HostLifecycle.Running current ->
                lock stateGate (fun () -> lifecycle <- HostLifecycle.Closed current)
                Some current)

    /// 実行中の読み取りが終わるまで待つ。
    let drainReaders () =
        lock stateGate (fun () ->
            while readers > 0 do
                System.Threading.Monitor.Wait stateGate |> ignore)

    /// Close前のWALを同期し、失敗を返す。
    let syncWalOnClose (state: Committed) =
        match state.Store.Engine.WalState with
        | Some pos ->
            durability.Register pos

            match durability.Await pos with
            | Error e -> Some e
            | Ok() -> None
        | None -> None

    /// 残っているtransactionをmanagerから外す。
    let abortActiveTransactions (state: Committed) =
        if Map.isEmpty state.Manager.Active then
            state
        else
            let mgr =
                state.Manager.Active
                |> Map.toList
                |> List.fold (fun m (_, txn) -> TransactionManager.abort txn m) state.Manager

            { state with Manager = mgr }

    /// 現在のcommitted state（Close後は最後のstate）。
    member _.Committed =
        lock stateGate (fun () ->
            match lifecycle with
            | HostLifecycle.Running state
            | HostLifecycle.Closed state -> state)

    /// 閉じているか。
    member _.IsClosed =
        lock stateGate (fun () ->
            match lifecycle with
            | HostLifecycle.Closed _ -> true
            | HostLifecycle.Running _ -> false)

    /// 永続化（WALのfsync）の失敗。失敗後は全接続がエラーを返す。
    member _.DurabilityFailure = durability.Failure

    /// fsyncの失敗を回復する（最後に失敗したWAL位置を同じ手順で同期し直す）。
    /// 成功すると以後の書き込みが再び受け付けられる。Close後はエラー。
    member this.RecoverDurability() =
        if this.IsClosed then
            err (closedError ())
        else
            durability.Recover()

    /// 読み取り用のcommitted stateとVersion全ファイルのpinを1回で返す
    /// （返したleaseをDisposeするまでGCから守る）。
    /// <remarks>
    /// バッチのsnapshotもStatement種別で登録する。
    /// 文ごとの登録（`Engine`）はその文の実行中しか無いため、
    /// 文と文の間にcommit + compactionが入ると、
    /// バッチ開始時に固定したsnapshotの版がGCされ得る。
    /// 登録はVersionのpinと同じleaseで解放する。
    /// またstateの捕捉とpinの間にcommitが入ると、
    /// pinしたVersionは捕捉時のsnapshotより後のGC境界を持つ。
    /// その場合は新しいcommitted stateを取り直す。
    /// </remarks>
    member _.AcquireReadSnapshotWith(?beforePin: unit -> unit) = acquire beforePin

    /// 明示transactionの中の文（SELECT / DML）を、ホストの `writeGate` を取らずに実行する。
    /// <remarks>
    /// transactionの変更は接続ローカルの `TxnState` にしかなく、共有するManagerを進めない。
    /// そのため他の接続の書き込みを待つ必要がない。
    /// 読み取りは `AcquireReadSnapshot` のsnapshotとVersion pinで一貫性を保ち、
    /// transactionのsnapshotと未commitのバッファは `local` から与える。
    /// DDLはEngineがtransaction中として拒否する。
    /// 文を跨ぐtransactionがある間は、他の接続のDDLも `TransactionExists` で拒否される。
    /// </remarks>
    member this.ExecuteLocalWithPlanCache
        (local: TxnState)
        (limits: ResultLimits)
        (stmt: Statement)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, Engine.CachedSelectPlan> option)
        =
        match local.Active with
        | None -> err (DbError.internalError "transactionがありません")
        | Some _ ->
            this.AcquireReadSnapshotWith()
            >>= fun (readState, _, lease) -> executeLocalOnSnapshot cache local limits stmt readState lease

    /// transaction以外の文（SELECT / DML / DDL）を実行する。
    member _.ExecuteNonTransaction (local: TxnState) (limits: ResultLimits) (stmt: Statement) =
        serialized (executeStatementResultOf local limits stmt) >>= failOnDurability

    /// ANALYZEを二相で実行する。
    /// <remarks>
    /// 1. 読み取りsnapshot上で統計を収集する（ホストの `writeGate` を取らない）。
    ///    書き込みとDDLは並行できる。
    /// 2. 最新のカタログへ統計を適用する（短い `writeGate`）。
    ///    収集の間にテーブルが消えた、または列が変わった統計は適用しない。
    /// </remarks>
    member this.Analyze (local: TxnState) (limits: ResultLimits) (table: string option, sample: int option) =
        match local.Active with
        | Some _ -> err (DbError.internalError "transaction中のANALYZEはEngineが拒否します")
        | None ->
            this.AcquireReadSnapshotWith()
            >>= fun (readState, _, lease) ->
                collectStatsOnSnapshot table sample limits readState lease
                >>= fun stats ->
                    AnalyzeResult.rows stats
                    >>= fun result -> serialized (applyStatsResult readState local stats result) >>= failOnDurability

    /// 明示transactionを始める（接続ローカルの状態を返す）。
    /// 既にtransaction中なら何もしない。
    member _.Begin(local: TxnState, readOnly: bool, isolation: IsolationLevel) =
        if TxnState.inTransaction local then
            ret local
        else
            serialized (beginRun root abandoned publish readOnly isolation)
            |> Result.map (fun ((nextLocal, _), _) -> nextLocal)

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
    member _.Commit(local: TxnState) =
        match local.Active with
        | None -> err (DbError.internalError "コミットするtransactionがありません")
        | Some _ when local.ReadOnly ->
            local.Lease |> Option.iter _.Release()

            match snapshot () with
            | HostLifecycle.Closed _ ->
                ret (CommitOutcome.RolledBack(TxnState.None, closedError ()), StatementResult.Empty)
            | HostLifecycle.Running _ -> ret (CommitOutcome.Committed TxnState.None, StatementResult.Empty)
        | Some _ ->
            serialized (commitResultOf local)
            >>= fun (outcome, result as value, durability) ->
                match durability with
                | None -> ret value
                | Some e -> commitDurabilityError e result outcome

    /// ROLLBACK。
    /// 接続のtransactionを捨てる。
    /// <remarks>
    /// transactionが無い場合は何もしない（成功）。
    /// COMMITの競合で自動rollback済みでも、後始末のROLLBACKを失敗させない。
    /// </remarks>
    member _.Rollback(local: TxnState) =
        match local.Active with
        | None -> ret (local, StatementResult.Empty)
        | Some _ when local.ReadOnly ->
            local.Lease |> Option.iter _.Release()

            match snapshot () with
            | HostLifecycle.Closed _ -> err (closedError ())
            | HostLifecycle.Running _ -> ret (TxnState.None, StatementResult.Empty)
        | Some _ -> serialized (rollbackResultOf local) |> Result.map fst

    /// DB全体を閉じる
    /// （memtableをflushし、WALを削除し、プロセスロックを解放する）。
    /// <remarks>
    /// 他接続の読み取りが終わるまで待ってからストアを閉じる
    /// （閉じたストアを読み続けると、走査中のSSTableが消え得る）。
    /// 残っているtransactionはmanagerから外してから閉じる
    /// （正常経路では `Session.Close` が先にrollbackしている）。
    /// </remarks>
    member _.Close() =
        match captureForClose () with
        | None -> ret ()
        | Some state ->
            drainReaders ()
            let syncError = syncWalOnClose state
            let state = abortActiveTransactions state
            let closeResult = RowStore.close state.Store

            match syncError with
            | Some e -> err e
            | None -> closeResult

module internal DatabaseHost =
    /// ストアの現在のseqNoでTransactionManagerを初期化する。
    let private seedManagerAt (store: RowStore) (mgr: TransactionManager) =
        let lastSeq = RowStore.lastSeqNo store

        { mgr with
            LastCommitSeqNo = lastSeq
            NextSeqNo = lastSeq + 1UL
        }

    /// DROP後始末を試み、失敗したら元のストアとmanagerを使う。
    let private recoverStore (store: RowStore) (catalog: Catalog) (seeded: TransactionManager) =
        match DropCleanupRecovery.recover store seeded catalog with
        | Ok ready -> ready
        | Error _ -> store, seeded

    /// 準備済みの状態からDatabaseHostを組み立てる。
    let private constructHost
        (root: string)
        (store: RowStore)
        (catalog: Catalog)
        (manager: TransactionManager)
        (commitDurability: CommitDurability option)
        =
        new DatabaseHost(
            root,
            {
                Root = root
                Store = store
                Catalog = catalog
                Manager = manager
                DeferDurability = true
            },
            ?commitDurability = commitDurability
        )

    /// 与えたストアでDBを開く。
    /// カタログ読込・DROP後始末・background workerの開始まで行う。
    /// 失敗した場合はストアを閉じる。
    let openWithStore (root: string) (store: RowStore) (commitDurability: CommitDurability option) =
        match Catalog.load store with
        | Error e ->
            RowStore.close store |> ignore
            err e
        | Ok catalog ->
            let seeded = seedManagerAt store (TransactionManager.create ())
            let store, mgr = recoverStore store catalog seeded
            let manager = seedManagerAt store mgr
            RowStore.startBackground store
            constructHost root store catalog manager commitDurability |> ret

    /// background compactionを有効にして開く（公開APIの `Session` が使う）。
    /// 同じrootはプロセス内で1つしか開けない。
    let openWithBackground (root: string) (commitDurability: CommitDurability option) =
        result {
            let! store = RowStore.openStoreWithBackground root
            return! openWithStore root store commitDurability
        }

    /// background compactionを無効にして開く（同期compaction）。
    /// <remarks>
    /// テスト・ベンチ専用。VersionCoordinatorを持たないため読み取りのVersion pinがなく、
    /// compactionと並行読み取りの安全は保証しない（`DeferDeletes` が入力を起動時まで残す）。
    /// 公開APIは `openWithBackground`（`Session.OpenWith`）だけを使う。
    /// </remarks>
    let internal openWith (root: string) (commitDurability: CommitDurability option) =
        result {
            let! store = RowStore.openStore root
            return! openWithStore root store commitDurability
        }
