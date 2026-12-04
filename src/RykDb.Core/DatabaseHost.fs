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
/// WALのfsyncに失敗した場合もcommitは**適用済み**（永続化だけ保証されない）。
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
/// - 書き込み・BEGIN / COMMIT / ROLLBACK・DDLは `writeGate` で直列化する。
/// - 明示transaction内のSELECT / DMLは接続ローカルの状態だけを更新し、`writeGate` を取らない。
/// - 読み取りは `writeGate` を取らず、確定状態のスナップショットを見る。
/// - WALのfsyncはホスト単位で1回にまとめる（`CommitDurability`）。
/// - ストアを開くのも閉じるのもこの型（`OpenWithBackground` / `Close`）。
/// - 閉じるのは所有者だけ（`SessionPool.Close` / 単独の `Session.Close`）。
/// - `Close` は他接続の読み取りが終わるまで待ってからストアを閉じる。
/// </remarks>
type internal DatabaseHost(root: string, state: Committed, ?commitDurability: CommitDurability) =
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
        | None -> CommitDurability(fun pos -> Wal.sync root pos)

    /// ホストのライフサイクル（Running / Closed）。
    /// 確定状態はtransactionを持たない（型で保証される）。
    let mutable lifecycle = HostLifecycle.Running { state with DeferDurability = true }

    /// 現在のライフサイクルを読む。
    let snapshot () = lock stateGate (fun () -> lifecycle)

    /// 確定状態と接続ローカルのtransactionから実行状態を作る。
    let execStateOf (committed: Committed) (local: TxnState) =
        {
            Committed = committed
            Txn = local
            Registration = local.Lease |> Option.map _.Registration
        }

    /// Close後は何もしない（呼び出しはすべてwriteGateの内側でClosedを確認済み）。
    let publish (state: Committed) =
        lock stateGate (fun () ->
            match lifecycle with
            | HostLifecycle.Running _ -> lifecycle <- HostLifecycle.Running state
            | HostLifecycle.Closed _ -> ())

    /// Close後の操作のエラー。
    let closedError () = DbError.internalError "データベースは閉じられています"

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
        (current: Committed)
        =
        current.Store.Runtime.WithShared(fun () ->
            let mgr, txn =
                if readOnly then
                    TransactionManager.beginReadOnly current.Manager
                else
                    TransactionManager.beginTxn current.Manager

            let kind =
                if readOnly then
                    ActiveRegistrationKind.ReadOnlyTransaction
                else
                    ActiveRegistrationKind.Transaction

            let registration = current.Store.Runtime.Register(root, txn.Snapshot.SeqNo, kind)

            match Catalog.load current.Store with
            | Error e ->
                current.Store.Runtime.Unregister registration
                err e
            | Ok fresh ->
                let lease = RegistrationLease(registration, (fun () -> abandoned.Enqueue txn.TxnId))
                let next = { current with Manager = mgr }
                publish next

                let nextLocal: TxnState =
                    {
                        CatalogAtBegin = fresh
                        Active = Some txn
                        Pending = None
                        Lease = Some lease
                        StatsDeltas = Map.empty
                        ReadOnly = readOnly
                    }

                ret (next, (nextLocal, StatementResult.Empty)))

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

    /// 放棄された接続のtransactionをmanagerから外す（`writeGate` の内側で呼ぶ）。
    /// <remarks>
    /// 接続がCloseされずにGCされるとそのtransactionは二度とcommitできない。
    /// `Active` に残すと `activeSnapshot` が下がらず、`LastCommitted` がキーを保持し続ける。
    /// finalizerはキューに積むだけなのでgateで止まらない。`abortId` は冪等。
    /// </remarks>
    let reclaimAbandoned (current: Committed) =
        match drainAbandoned abandoned false current.Manager with
        | manager, true ->
            let next = { current with Manager = manager }
            publish next
            next
        | _, false -> current

    /// writeGateの内側で実行し、WALを進めたときだけfsyncをgateの外で待つ。
    /// <remarks>
    /// 戻り値は (runの値, 永続化エラー)。Someならrunの変更は適用済みでfsyncだけが失敗している
    /// （以後の操作は `CommitDurability` の失敗状態でエラーになる）。
    /// runの結果を捨ててErrorだけ返すと、接続状態がhostと分断する
    /// （COMMIT済みなのに「transaction中」のまま残る）。
    /// BEGIN / ROLLBACKと失敗した文はWALを進めないので待たない。
    /// </remarks>
    let serialized (run: Committed -> Result<Committed * 'a, DbError>) =
        let outcome, position =
            lock writeGate (fun () ->
                match snapshot () with
                | HostLifecycle.Closed _ -> err (closedError ()), None
                | HostLifecycle.Running current ->
                    let current = reclaimAbandoned current
                    let store, lease = RowStore.acquireSnapshot current.Store
                    let current = { current with Store = store }

                    try
                        let outcome, position =
                            match run current with
                            | Error e -> err e, None
                            | Ok(next, value) ->
                                let position =
                                    if next.Store.Engine.WalState = current.Store.Engine.WalState then
                                        None
                                    else
                                        next.Store.Engine.WalState

                                position |> Option.iter durability.Register
                                ret value, position

                        outcome, position
                    finally
                        lease.Dispose())

        match outcome, position with
        | Error e, _ -> err e
        | Ok value, None -> ret (value, None)
        | Ok value, Some pos ->
            match durability.Await pos with
            | Ok() -> ret (value, None)
            | Error e -> ret (value, Some e)

    /// pinしたVersionのGC境界が、捕捉したsnapshotより後のcommitを示すか。
    /// <remarks>
    /// commitは `ActiveSnapshot = commitSeq + 1` 以上を公開する。
    /// captureの後にcommitが公開された場合だけ、そのVersionは捕捉時のsnapshotに
    /// 必要な版をGCで落としている可能性がある。
    /// 0は「全版を残す」なので常に安全側とする。
    /// </remarks>
    let snapshotNeedsRetry (capturedSeq: uint64) (published: PublishedState) =
        published.ActiveSnapshot <> 0UL
        && capturedSeq <> System.UInt64.MaxValue
        && published.ActiveSnapshot > capturedSeq + 1UL

    /// 読み取りの終了を記録し、0になったら `Close` のdrainを起こす。
    let releaseRead () =
        lock stateGate (fun () ->
            readers <- readers - 1

            if readers = 0 then
                System.Threading.Monitor.PulseAll stateGate)

    /// 二重Disposeで読み取り数を2回減らさないための1回限りの解放。
    let once (release: unit -> unit) =
        let guard = System.Collections.Concurrent.ConcurrentDictionary<string, bool>()

        { new System.IDisposable with
            member _.Dispose() =
                if guard.TryAdd("done", true) then
                    release ()
        }

    /// 読み取り開始を記録し、確定状態を返す（Close後はエラー）。
    let enterRead () =
        lock stateGate (fun () ->
            match lifecycle with
            | HostLifecycle.Closed _ -> Error(closedError ())
            | HostLifecycle.Running state ->
                readers <- readers + 1
                Ok state)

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

    [<TailCall>]
    let rec acquire (beforePin: (unit -> unit) option) =
        match enterRead () with
        | Error e -> err e
        | Ok state ->
            let store, versionLease = pinSnapshot beforePin state.Store

            if snapshotNeedsRetry state.Manager.LastCommitSeqNo store.Engine.PublishedState then
                versionLease.Dispose()
                releaseRead ()
                System.Threading.Thread.Yield() |> ignore
                acquire beforePin
            else
                let readState =
                    if obj.ReferenceEquals(store, state.Store) then
                        state
                    else
                        { state with Store = store }

                let registration, lease = snapshotLease readState versionLease
                ret (readState, registration, lease)

    /// 与えたストアでDBを開く。
    /// カタログ読込・DROP後始末・background workerの開始まで行う。
    /// 失敗した場合はストアを閉じる。
    static member OpenWithStore(root: string, store: RowStore, ?commitDurability: CommitDurability) =
        match Catalog.load store with
        | Error e ->
            RowStore.close store |> ignore
            err e
        | Ok catalog ->
            let lastSeq = RowStore.lastSeqNo store

            let seeded =
                { TransactionManager.create () with
                    LastCommitSeqNo = lastSeq
                    NextSeqNo = lastSeq + 1UL
                }

            let store, mgr =
                match seeded |> DropCleanupRecovery.recover store catalog with
                | Ok ready -> ready
                | Error _ -> store, seeded

            let lastSeq = RowStore.lastSeqNo store

            let manager =
                { mgr with
                    LastCommitSeqNo = lastSeq
                    NextSeqNo = lastSeq + 1UL
                }

            RowStore.startBackground store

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
            |> ret

    /// background compactionを有効にして開く（公開APIの `Session` が使う）。
    /// 同じrootはプロセス内で1つしか開けない。
    static member OpenWithBackground(root: string, ?commitDurability: CommitDurability) =
        result {
            let! store = RowStore.openStoreWithBackground root
            return! DatabaseHost.OpenWithStore(root, store, ?commitDurability = commitDurability)
        }

    /// background compactionを無効にして開く（同期compaction）。
    static member OpenWith(root: string, ?commitDurability: CommitDurability) =
        result {
            let! store = RowStore.openStore root
            return! DatabaseHost.OpenWithStore(root, store, ?commitDurability = commitDurability)
        }

    /// 現在のcommitted state（Close後は最後のstate）。
    member _.Committed =
        lock stateGate (fun () ->
            match lifecycle with
            | HostLifecycle.Running state
            | HostLifecycle.Closed state -> state)

    /// 永続化（WALのfsync）の失敗。失敗後は全接続がエラーを返す。
    member _.DurabilityFailure = durability.Failure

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

    /// 読み取り用のcommitted stateとVersion pin、バッチの登録を返す。
    /// 登録は文の実行でも再利用し、文ごとの二重登録を避ける
    /// （エンジンは`ExecState.Registration`があれば自分の登録を作らない）。
    member this.AcquireReadSnapshot() = this.AcquireReadSnapshotWith()

    /// 明示transactionの中の文（SELECT / DML）を、ホストの `writeGate` を取らずに実行する。
    /// <remarks>
    /// transactionの変更は接続ローカルの `TxnState` にしかなく、共有するManagerを進めない。
    /// そのため他の接続の書き込みを待つ必要がない。
    /// 読み取りは `AcquireReadSnapshot` のsnapshotとVersion pinで一貫性を保ち、
    /// transactionのsnapshotと未commitのバッファは `local` から与える。
    /// DDLはEngineがtransaction中として拒否する。
    /// 文を跨ぐtransactionがある間は、他の接続のDDLも `TransactionExists` で拒否される。
    /// </remarks>
    member this.ExecuteLocal (local: TxnState) (limits: ResultLimits) (stmt: Statement) =
        match local.Active with
        | None -> err (DbError.internalError "transaction がありません")
        | Some _ ->
            this.AcquireReadSnapshot()
            >>= fun (readState, _registration, lease) ->
                try
                    let state =
                        {
                            Committed = readState
                            Txn = local
                            Registration = local.Lease |> Option.map _.Registration
                        }

                    Engine.executeStatementWithLimits limits state stmt
                    |> Result.map (fun (next, result) -> next.Txn, result)
                finally
                    lease.Dispose()

    /// ANALYZEを二相で実行する。
    /// <remarks>
    /// 1. 読み取りsnapshot上で統計を収集する（ホストの `writeGate` を取らない）。
    ///    書き込みとDDLは並行できる。
    /// 2. 最新のカタログへ統計を適用する（短い `writeGate`）。
    ///    収集の間にテーブルが消えた、または列が変わった統計は適用しない。
    /// </remarks>
    member this.Analyze (local: TxnState) (limits: ResultLimits) (table: string option, sample: int option) =
        match local.Active with
        | Some _ -> err (DbError.internalError "transaction 中の ANALYZE は Engine が拒否します")
        | None ->
            this.AcquireReadSnapshot()
            >>= fun (readState, _registration, lease) ->
                let stats =
                    try
                        StatsCollector.collect
                            table
                            sample
                            limits.Cancel
                            limits.Progress
                            (ExecState.ofCommitted readState)
                    finally
                        lease.Dispose()

                stats
                >>= fun stats ->
                    Engine.analyzeResultRows stats
                    >>= fun result ->
                        serialized (fun current ->
                            StatsCollector.apply readState.Catalog stats (execStateOf current local)
                            >>= fun next ->
                                publish next.Committed
                                ret (next.Committed, (next.Txn, result)))
                        >>= fun (value, durability) ->
                            match durability with
                            | None -> ret value
                            | Some e -> err e

    /// 明示transactionを始める（接続ローカルの状態を返す）。
    /// 既にtransaction中なら何もしない。
    member _.Begin(local: TxnState, readOnly: bool) =
        if TxnState.inTransaction local then
            ret local
        else
            serialized (beginRun root abandoned publish readOnly)
            |> Result.map (fun ((nextLocal, _), _) -> nextLocal)

    /// COMMIT。接続のtransactionを共有のManagerで確定する。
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
        | None -> err (DbError.internalError "コミットする transaction がありません")
        | Some _ when local.ReadOnly ->
            local.Lease |> Option.iter _.Release()
            ret (CommitOutcome.Committed TxnState.none, StatementResult.Empty)
        | Some _ ->
            serialized (fun current ->
                match Engine.executeCommit (execStateOf current local) with
                | Ok next ->
                    local.Lease |> Option.iter _.Release()
                    publish next.Committed
                    ret (next.Committed, (CommitOutcome.Committed next.Txn, StatementResult.Empty))
                | Error e when e.Kind = ErrorKind.ConflictError || e.Kind = ErrorKind.CapacityError ->
                    let rolledBack = Engine.executeRollback (execStateOf current local)
                    local.Lease |> Option.iter _.Release()
                    publish rolledBack.Committed
                    ret (rolledBack.Committed, (CommitOutcome.RolledBack(rolledBack.Txn, e), StatementResult.Empty))
                | Error e -> err e)
            >>= fun (outcome, result as value, durability) ->
                match durability with
                | None -> ret value
                | Some e ->
                    match outcome with
                    | CommitOutcome.Committed next ->
                        let unsynced =
                            sprintf "COMMIT は適用されましたが、WAL の fsync に失敗しました（再起動すると失われる可能性があります）: %s" e.Message
                            |> DbError.create e.Kind

                        ret (CommitOutcome.CommittedUnsynced(next, unsynced), result)
                    | CommitOutcome.CommittedUnsynced _
                    | CommitOutcome.RolledBack _ -> ret value

    /// ROLLBACK。接続のtransactionを捨てる。
    /// <remarks>
    /// transactionが無い場合は何もしない（成功）。
    /// COMMITの競合で自動rollback済みでも、後始末のROLLBACKを失敗させない。
    /// </remarks>
    member _.Rollback(local: TxnState) =
        match local.Active with
        | None -> ret (local, StatementResult.Empty)
        | Some _ when local.ReadOnly ->
            local.Lease |> Option.iter _.Release()
            ret (TxnState.none, StatementResult.Empty)
        | Some _ ->
            serialized (fun current ->
                let next = Engine.executeRollback (execStateOf current local)
                local.Lease |> Option.iter _.Release()
                publish next.Committed
                ret (next.Committed, (next.Txn, StatementResult.Empty)))
            |> Result.map (fun (value, _) -> value)

    /// transaction以外の文（SELECT / DML / DDL）を実行する。
    member _.ExecuteNonTransaction (local: TxnState) (limits: ResultLimits) (stmt: Statement) =
        serialized (fun current ->
            Engine.executeStatementWithLimits limits (execStateOf current local) stmt
            >>= fun (next, result) ->
                let nextLocal =
                    { next.Txn with
                        Lease = if next.Registration.IsSome then local.Lease else None
                    }

                if next.Active.IsNone && next.Pending.IsNone then
                    publish next.Committed
                    ret (next.Committed, (nextLocal, result))
                else
                    let committed = { current with Manager = next.Manager }
                    publish committed
                    ret (committed, (nextLocal, result)))
        >>= fun (value, durability) ->
            match durability with
            | None -> ret value
            | Some e -> err e

    /// DB全体を閉じる（memtableをflushし、WALを削除し、プロセスロックを解放する）。
    /// <remarks>
    /// 他接続の読み取りが終わるまで待ってからストアを閉じる
    /// （閉じたストアを読み続けると、走査中のSSTableが消え得る）。
    /// 残っているtransactionはmanagerから外してから閉じる
    /// （正常経路では `Session.Close` が先にrollbackしている）。
    /// </remarks>
    member _.Close() =
        let captured =
            lock writeGate (fun () ->
                match snapshot () with
                | HostLifecycle.Closed _ -> None
                | HostLifecycle.Running current ->
                    lock stateGate (fun () -> lifecycle <- HostLifecycle.Closed current)
                    Some current)

        match captured with
        | None -> ret ()
        | Some state ->
            lock stateGate (fun () ->
                while readers > 0 do
                    System.Threading.Monitor.Wait stateGate |> ignore)

            let syncError =
                match state.Store.Engine.WalState with
                | Some pos ->
                    durability.Register pos

                    match durability.Await pos with
                    | Error e -> Some e
                    | Ok() -> None
                | None -> None

            let state =
                if Map.isEmpty state.Manager.Active then
                    state
                else
                    let mgr =
                        state.Manager.Active
                        |> Map.toList
                        |> List.fold (fun m (_, txn) -> TransactionManager.abort txn m) state.Manager

                    { state with Manager = mgr }

            let closeResult = RowStore.close state.Store

            match syncError with
            | Some e -> err e
            | None -> closeResult
