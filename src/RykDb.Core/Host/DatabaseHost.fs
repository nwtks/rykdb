// ===========================================================================
// DatabaseHost — 接続ホストのライフサイクル・コミット・DDL・診断。
// 依存: AnalyzeResult / Backup / Catalog / DbError / DropCleanupRecovery / Engine / ExecState / RowStore / RowStoreOptions / Snapshot / StatementResult / StatsApply / StatsCollector / TransactionManager / TxnState
// ===========================================================================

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

/// DDLのtransaction待機ループの1ステップ。
[<RequireQualifiedAccess>]
type private DdlWaitStep =
    | Done
    | Closed
    | Timeout
    | Wait

/// Group commitの1要求の結果。
type private CommitReply =
    {
        Outcome: CommitOutcome
        Result: StatementResult
        Position: WalState option
    }

/// Group commit待ちの要求。
type private CommitRequest =
    {
        Local: TxnState
        Completion: System.Threading.Tasks.TaskCompletionSource<Result<CommitReply, DbError>>
    }

/// Group commitで書き込む準備ができた1transaction。
type private PreparedCommit =
    {
        Request: CommitRequest
        Local: TxnState
        Batches: (string * Entry array) list
        CommitSeq: SeqNo
        Snapshot: uint64
    }

/// Group commitの台帳。
type private CommitBatchPlan =
    {
        Current: Committed
        CommittedRequests: PreparedCommit list
        RolledBackRequests: (CommitRequest * DbError) list
        FailedRequests: (CommitRequest * DbError) list
    }

/// Group commitの書き込み結果。
type private CommitBatchOutcome =
    | CommitBatchWritten of CommitBatchPlan * RowStore * WalState option
    | CommitBatchFailed of CommitBatchPlan * DbError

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
        /// 直近のcommitで範囲競合検査が走査したキー数。
        RangeConflictScannedKeys: int
        /// 履歴を破棄した境界。
        ConflictFloor: uint64
        /// `LastCommitted` を最後に切り詰めたGC境界。
        HistoryGcThreshold: uint64
        /// DDLが書き込みtransactionの終了を待機中、またはDDLを実行中か。
        DdlPending: bool
        /// 読み取りsnapshotの再取得回数（捕捉後のcommit検出）。
        SnapshotRetries: int64
        /// commitが適用された回数（明示・暗黙transaction）。
        CommitCount: int64
        /// 競合でrollbackされたcommitの回数。
        CommitConflictCount: int64
        /// 1件以上のcommitをWALへまとめたバッチの回数。
        CommitBatches: int64
        /// 1つのcommitバッチに含まれた最大commit数。
        MaxCommitBatchSize: int64
        /// DDLが書き込みtransactionの終了を待った回数。
        DdlWaitCount: int64
    }

/// ストレージの診断スナップショット。
/// 各値は同時刻の原子的な組ではなく、取得順のbest effortな値である。
type StorageDiagnostics =
    {
        /// レベルごとのSSTableファイル数（L0..L6）。
        LevelFiles: int array
        /// レベルごとのSSTable合計バイト数（L0..L6）。
        LevelBytes: int64 array
        /// memtableの概算バイト数。
        MemtableBytes: int64
        /// memtableの上限バイト数。
        MemtableLimitBytes: int64
        /// 凍結memtableの件数。
        FrozenCount: int
        /// 凍結memtableの概算バイト数合計。
        FrozenBytes: int64
        /// L0のSSTableファイル数。
        L0Files: int
        /// DBディレクトリ内のWALファイル数。
        WalFileCount: int
        /// DBディレクトリ内のWALファイルの合計バイト数。
        WalBytes: int64
        /// background compaction workerが処理中または起床待ちか。
        CompactionRunning: bool
        /// 直近のflush失敗（成功したらNone）。
        LastFlushError: DbError option
        /// 直近のbackground compaction失敗（成功したらNone）。
        LastCompactionError: DbError option
        /// 検疫ディレクトリ（.orphans）のファイル数。
        OrphanFileCount: int
        /// ブロックキャッシュのヒット数。
        CacheHits: int64
        /// ブロックキャッシュのミス数。
        CacheMisses: int64
        /// ブロックキャッシュの追い出し数。
        CacheEvictions: int64
        /// ブロックキャッシュが保持しているバイト数。
        CacheBytes: int64
        /// ブロックキャッシュの上限バイト数。
        CacheCapacityBytes: int64
    }

/// `Session.Verify()` の結果。
type StorageVerifyReport =
    {
        /// 検証したSSTableファイル数。
        FilesChecked: int
        /// 検証したデータブロック数。
        BlocksChecked: int
        /// 検証したエントリ数。
        EntriesChecked: int64
        /// 検証時の検疫ディレクトリ（.orphans）のファイル数。
        OrphanFileCount: int
    }

/// - COMMITは`commitQueue`で待機し、leaderが最大`CommitGroupMax`件をまとめて`commitGate`と`managerGate`で適用する。
/// - BEGIN / ROLLBACKは`managerGate`、DDL / Close / Backup / Flushは`writeGate`と`commitGate`で直列化する。
/// - 明示transaction内のSELECT / DMLと暗黙DMLの文実行は、いずれのgateも取らない。
/// - 読み取りはgateを取らず、`stateGate`でsnapshot登録してからVersion pinを取る。
/// - WALのfsyncはホスト単位で1回にまとめる（`CommitDurability`）。
/// - ストアを開くのも閉じるのもこの型（`OpenWithBackground` / `Close`）。
/// - 閉じるのは所有者だけ（`SessionPool.Close` / 単独の `Session.Close`）。
/// - `Close` は他接続の読み取りが終わるまで待ってからストアを閉じる。
/// </remarks>
type internal DatabaseHost
    (
        root: string,
        state: Committed,
        ?commitDurability: CommitDurability,
        ?durabilityMode: DurabilityMode,
        ?commitBatchDelayMicros: int
    ) =
    /// 捕捉→pinの再試行回数の上限。
    /// 超えたら公開状態の変化を待ってから再捕捉する（writeGate / commitGateは取らない）。
    [<Literal>]
    let SnapshotRetryLimit = 8

    /// 再試行の上限後、公開状態の変化を待つ最大時間（ミリ秒）。
    [<Literal>]
    let SnapshotRetryWaitMs = 50

    /// Group commitで1回にまとめる要求数。
    [<Literal>]
    let CommitGroupMax = 64

    /// ライフサイクル（確定状態とClose状態）を保護する短いロック。
    let stateGate = obj ()

    /// Close/Backup/Flush/DDLなどの保守操作を直列化するロック。
    let writeGate = obj ()

    /// Group commitのbatchを直列化するロック。
    let commitGate = obj ()

    /// Managerを変更する操作（BEGIN/ROLLBACK/commit）を直列化するロック。
    let managerGate = obj ()

    /// DDL実行を直列化するロック。
    let ddlGate = obj ()

    /// 実行中または待機中のDDLがあるか（stateGateで保護）。
    /// trueの間は新しい書き込みtransactionの開始を拒否する。
    let mutable ddlPending = false

    /// 放棄された接続のtransactionのTxnId（finalizerが積む）。
    let abandoned = System.Collections.Concurrent.ConcurrentQueue<TxnId>()

    /// 進行中の読み取り（`AcquireReadSnapshot` のlease）数。
    /// `Close` は0になるまで待ってからストアを閉じる。
    /// 接続ごとの `Session.readers` と違い、他接続の読み取りも含めて数える。
    let mutable readers = 0

    /// 確定状態の公開ごとに進む世代（stateGateで保護）。
    let mutable publishGeneration = 0L

    /// Group commitの待ち行列とleader選出。
    let commitQueue = System.Collections.Concurrent.ConcurrentQueue<CommitRequest>()
    let mutable commitLeader = 0

    /// 診断用のカウンタ（`Interlocked`で更新する）。
    let mutable snapshotRetries = 0L
    let mutable commitCount = 0L
    let mutable commitConflictCount = 0L
    let mutable commitBatches = 0L
    let mutable maxCommitBatchSize = 0L
    let mutable ddlWaitCount = 0L

    /// WALのグループコミット。
    let durability =
        match commitDurability with
        | Some d -> d
        | None ->
            CommitDurability(
                state.Store.Engine.SyncWal,
                ?durabilityMode = durabilityMode,
                ?batchDelayMicros = commitBatchDelayMicros
            )

    /// ホストのライフサイクル（Running / Closed）。
    /// 確定状態はtransactionを持たない（型で保証される）。
    let mutable lifecycle = HostLifecycle.Running { state with DeferDurability = true }

    /// Close後の操作のエラー。
    let closedError () = DbError.internalError "データベースは閉じられています"

    let busyError () =
        DbError.conflict "実行中のtransactionがあります。COMMITまたはROLLBACKしてからDDLを実行してください"

    let timeoutError () =
        DbError.conflict "実行中のtransactionが終わるのを待ちましたがタイムアウトしました"

    let conflictDdlError () =
        DbError.conflict "DDLを実行中のためtransactionを開始できません。DDLの完了後にやり直してください"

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
            | HostLifecycle.Closed _ -> ()

            publishGeneration <- publishGeneration + 1L
            System.Threading.Monitor.PulseAll stateGate)

    /// 公開状態が変わるかタイムアウトするまで待つ（stateGateの内側で呼ぶ）。
    [<TailCall>]
    let rec waitForPublishChangeLoop (since: int64) (deadline: int64) =
        if publishGeneration <> since then
            ()
        else
            match lifecycle with
            | HostLifecycle.Closed _ -> ()
            | HostLifecycle.Running _ ->
                let remaining = deadline - System.Diagnostics.Stopwatch.GetTimestamp()

                if remaining <= 0L then
                    ()
                else
                    let ms =
                        remaining * 1000L / System.Diagnostics.Stopwatch.Frequency
                        |> max 1L
                        |> min 50L
                        |> int

                    System.Threading.Monitor.Wait(stateGate, ms) |> ignore
                    waitForPublishChangeLoop since deadline

    /// 再試行の上限後、公開状態の変化を待つ（writeGate / commitGateは取らない）。
    let waitForPublishChange (since: int64) =
        lock stateGate (fun () ->
            let deadline =
                System.Diagnostics.Stopwatch.GetTimestamp()
                + System.Diagnostics.Stopwatch.Frequency * int64 SnapshotRetryWaitMs / 1000L

            waitForPublishChangeLoop since deadline)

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

    /// 保守操作のgateの内側でrunを実行し、WAL位置を記録する。
    let runUnderWriteGate (run: Committed -> Result<Committed * 'a, DbError>) =
        lock writeGate (fun () ->
            lock commitGate (fun () ->
                lock managerGate (fun () ->
                    match snapshot () with
                    | HostLifecycle.Closed _ -> err (closedError ()), None
                    | HostLifecycle.Running current ->
                        let current = reclaimAbandoned current
                        let store, lease = RowStore.acquireSnapshot current.Store
                        let current = { current with Store = store }

                        try
                            match run current with
                            | Error e ->
                                let lastSeq =
                                    max current.Manager.LastCommitSeqNo current.Store.Runtime.SeqNoHighWater

                                let synced = TransactionManager.synchronize lastSeq current.Manager

                                if
                                    synced.NextSeqNo <> current.Manager.NextSeqNo
                                    || synced.LastCommitSeqNo <> current.Manager.LastCommitSeqNo
                                then
                                    let store, rebindLease = RowStore.acquireSnapshot current.Store

                                    try
                                        publish
                                            { current with
                                                Store = store
                                                Manager = synced
                                            }
                                    finally
                                        rebindLease.Dispose()

                                err e, None
                            | Ok(next, value) ->
                                let position = walPositionOf current next
                                position |> Option.iter durability.Register
                                ret value, position
                        finally
                            lease.Dispose())))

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

    /// 読み取り開始を記録し、確定状態とGC境界登録を返す（Close後はエラー）。
    /// <remarks>
    /// 読み取り時にも放棄されたtransactionを回収する。
    /// 書き込みが続かないワークロードでも `Active` とGC境界に古いsnapshotが残らない。
    /// 回収はstateGateの内側で行い、確定状態の更新と同時に公開する。
    /// snapshot登録はVersion pinより前にstateGateの内側で行い、
    /// 捕捉後に始まったcommit/compactionが捕捉時点のsnapshotをGC対象にしないようにする。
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

                let registration =
                    state.Store.Runtime.Register(root, state.Manager.LastCommitSeqNo, ActiveRegistrationKind.Statement)

                readers <- readers + 1
                Ok(state, registration, publishGeneration))

    /// 読み取りの終了を記録し、0になったら `Close` のdrainを起こす。
    let releaseRead () =
        lock stateGate (fun () ->
            readers <- readers - 1

            if readers = 0 then
                System.Threading.Monitor.PulseAll stateGate)

    /// 捕捉したsnapshotのVersionをpinする（例外時は登録と読み取り数を戻す）。
    let pinSnapshot (beforePin: (unit -> unit) option) (state: Committed) (registration: ActiveRegistration) =
        try
            beforePin |> Option.iter (fun hook -> hook ())
            RowStore.acquireSnapshot state.Store
        with _ ->
            state.Store.Runtime.Unregister registration
            releaseRead ()
            reraise ()

    /// 読み取りの3つの資源（登録・Version pin・読み取り数）を1回だけ解放するleaseを作る。
    let snapshotLease (registration: ActiveRegistration) (versionLease: System.IDisposable) =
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

    /// 捕捉したsnapshotが古ければpinと登録を解放して再試行する。
    let retryIfStale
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
            System.Threading.Interlocked.Increment(&snapshotRetries) |> ignore
            versionLease.Dispose()
            state.Store.Runtime.Unregister registration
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

    /// 読み取り用のsnapshotとVersion pinを取得する（古ければ取り直す）。
    /// 再試行の上限後は公開状態の変化を待ってから、hookなしで再捕捉する
    /// （writeGateは取らないので書き込みを止めない）。
    [<TailCall>]
    let rec acquireWithRetries (attempts: int) (beforePin: (unit -> unit) option) =
        match enterRead () with
        | Error e -> err e
        | Ok(state, registration, generation) ->
            let store, versionLease = pinSnapshot beforePin state registration

            if retryIfStale state registration store versionLease then
                if attempts >= SnapshotRetryLimit then
                    waitForPublishChange generation
                    acquireWithRetries 0 None
                else
                    acquireWithRetries (attempts + 1) beforePin
            else
                let readState = readStateOf state store
                let registration, lease = snapshotLease registration versionLease
                ret (readState, registration, lease)

    let acquire = acquireWithRetries 0

    /// 明示transaction内の文用: 登録はtransaction自身が持つのでVersion pinだけを取る。
    /// transactionの登録がsnapshotを守るため、再取得は不要。
    let acquireForTxn () =
        let entered =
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

        match entered with
        | Error e -> err e
        | Ok state ->
            try
                let store, versionLease = RowStore.acquireSnapshot state.Store
                let readState = readStateOf state store

                let lease =
                    once (fun () ->
                        versionLease.Dispose()
                        releaseRead ())

                ret (readState, lease)
            with _ ->
                releaseRead ()
                reraise ()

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
        StatsApply.apply readState.Catalog stats (execStateOf current local)
        >>= fun next ->
            publish next.Committed
            ret (next.Committed, (next.Txn, result))

    /// 確定状態のmemtableをflushし、ホストへ公開する。
    /// 失敗しても採番済みの状態を公開し、flushエラーを値として返す。
    let flushResultOf (current: Committed) =
        RowStore.flushNow current.Store
        >>= fun (store, flushError) ->
            let next = { current with Store = store }
            publish next
            ret (next, flushError)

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
    /// カタログは確定状態が持つ最新のものを使う（ストアのカタログ走査はしない）。
    /// 読み取り専用のtransactionは `Active` に入れず、登録種別も `ReadOnlyTransaction` にする。
    /// 書き込みをしないのでcommitの競合検査が不要で、DDLを拒否する必要もない。
    /// snapshot登録がrepeatable readとGC境界を担う。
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
                let lease = RegistrationLease(registration, (fun () -> abandoned.Enqueue txn.TxnId))
                let next = { current with Manager = mgr }
                publish next
                let nextLocal = beginLocalState current.Catalog txn lease readOnly
                ret (next, (nextLocal, StatementResult.Empty)))

    /// 接続のleaseを解放し、transactionの結果を確定状態へ公開する。
    let releaseAndPublish (local: TxnState) (next: ExecState) =
        local.Lease |> Option.iter _.Release()
        publish next.Committed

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

    /// Managerを変更する操作（BEGIN/ROLLBACK）を直列化して実行する。
    let withManagerGate (run: Committed -> Result<Committed * 'a, DbError>) =
        lock managerGate (fun () ->
            match snapshot () with
            | HostLifecycle.Closed _ -> err (closedError ())
            | HostLifecycle.Running current ->
                let current = reclaimAbandoned current
                run current)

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

    let countConflictRollbacks (rolledBack: (CommitRequest * DbError) list) =
        let count =
            rolledBack
            |> List.filter (fun (_, e) -> e.Kind = ErrorKind.ConflictError)
            |> List.length

        if count > 0 then
            System.Threading.Interlocked.Add(&commitConflictCount, int64 count) |> ignore

    [<TailCall>]
    let rec raiseMaxCommitBatchSize (size: int64) (current: int64) =
        if size > current then
            let seen =
                System.Threading.Interlocked.CompareExchange(&maxCommitBatchSize, size, current)

            if seen <> current then
                raiseMaxCommitBatchSize size seen

    let recordCommitBatchSize (size: int64) =
        System.Threading.Interlocked.Increment(&commitBatches) |> ignore
        raiseMaxCommitBatchSize size (System.Threading.Volatile.Read(&maxCommitBatchSize))

    let prepareCommitOf (current: Committed) (local: TxnState) =
        match local.Active with
        | None -> err (DbError.internalError "コミットするtransactionがありません")
        | Some active ->
            let txn = local.Pending |> Option.defaultValue active
            let execState = execStateOf current local
            let txn, catalog = ExecState.prepareCommitStats txn execState

            RowStore.prepareCommitToStore root execState.Registration current.Manager txn current.Store
            |> Result.map (fun (manager, commitSeq, batches, snapshot) ->
                manager, catalog, commitSeq, batches, snapshot)

    [<TailCall>]
    let rec planCommitRequests (plan: CommitBatchPlan) (requests: CommitRequest list) =
        match requests with
        | [] -> plan
        | request :: rest ->
            let local = request.Local

            match prepareCommitOf plan.Current local with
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
                    { plan with
                        Current = nextCurrent
                        CommittedRequests = prepared :: plan.CommittedRequests
                    }
                    rest
            | Error e when e.Kind = ErrorKind.ConflictError || e.Kind = ErrorKind.CapacityError ->
                let manager = abortRequestTransactions plan.Current.Manager [ local ]
                let nextCurrent = { plan.Current with Manager = manager }

                planCommitRequests
                    { plan with
                        Current = nextCurrent
                        RolledBackRequests = (request, e) :: plan.RolledBackRequests
                    }
                    rest
            | Error e ->
                planCommitRequests
                    { plan with
                        FailedRequests = (request, e) :: plan.FailedRequests
                    }
                    rest

    let processCommitBatch (batch: CommitRequest list) =
        lock commitGate (fun () ->
            lock managerGate (fun () ->
                match snapshot () with
                | HostLifecycle.Closed _ ->
                    let e = closedError ()

                    for request in batch do
                        completeCommitRequest request (Error e)
                | HostLifecycle.Running current ->
                    let current = reclaimAbandoned current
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
                                let plan = planCommitRequests initialPlan batch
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
                                        let position = walPositionOf current { current with Store = nextStore }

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

                            position |> Option.iter durability.Register

                            if not (List.isEmpty plans) || not (List.isEmpty rolledBack) then
                                publish { plan.Current with Store = nextStore }

                            if not (List.isEmpty plans) then
                                System.Threading.Interlocked.Add(&commitCount, int64 plans.Length) |> ignore
                                recordCommitBatchSize (int64 plans.Length)

                            countConflictRollbacks rolledBack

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
                                publish { current with Manager = manager }

                            countConflictRollbacks rolledBack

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
                                publish { current with Manager = manager }

                            countConflictRollbacks rolledBack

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

    let safeProcessCommitBatch (batch: CommitRequest list) =
        try
            processCommitBatch batch
        with e ->
            let error = DbError.internalError (sprintf "commit処理で例外が発生しました: %s" e.Message)

            for request in batch do
                completeCommitRequest request (Error error)

    [<TailCall>]
    let rec drainCommitBatchLoop (remaining: int) (acc: CommitRequest list) =
        if remaining <= 0 then
            List.rev acc
        else
            match commitQueue.TryDequeue() with
            | true, request -> drainCommitBatchLoop (remaining - 1) (request :: acc)
            | _ -> List.rev acc

    let drainCommitBatch () = drainCommitBatchLoop CommitGroupMax []

    [<TailCall>]
    let rec runCommitLeaderLoop () =
        let batch = drainCommitBatch ()

        if List.isEmpty batch then
            System.Threading.Interlocked.Exchange(&commitLeader, 0) |> ignore

            if not commitQueue.IsEmpty then
                if System.Threading.Interlocked.CompareExchange(&commitLeader, 1, 0) = 0 then
                    runCommitLeaderLoop ()
        else
            safeProcessCommitBatch batch
            runCommitLeaderLoop ()

    /// Close時にlifecycleをClosedへ遷移させ、旧stateを返す（二重CloseはNone）。
    let captureForClose () =
        lock writeGate (fun () ->
            lock commitGate (fun () ->
                lock managerGate (fun () ->
                    match snapshot () with
                    | HostLifecycle.Closed _ -> None
                    | HostLifecycle.Running current ->
                        lock stateGate (fun () ->
                            lifecycle <- HostLifecycle.Closed current
                            System.Threading.Monitor.PulseAll stateGate)

                        Some current)))

    /// 実行中の読み取りが終わるまで待つ。
    let drainReaders () =
        lock stateGate (fun () ->
            while readers > 0 do
                System.Threading.Monitor.Wait stateGate |> ignore)

    /// Close前のWALを同期し、失敗を返す。
    let syncWalOnClose (state: Committed) =
        match state.Store.Engine.WalState with
        | Some pos -> durability.SyncOnClose pos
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

    [<TailCall>]
    let rec awaitDrainDdl (limits: ResultLimits) (deadline: int64 option) =
        if limits.Cancel.IsCancellationRequested then
            DbError.create ErrorKind.Cancelled "DDLの待機がキャンセルされました" |> err
        else
            let step =
                lock stateGate (fun () ->
                    match lifecycle with
                    | HostLifecycle.Closed _ -> DdlWaitStep.Closed
                    | HostLifecycle.Running current ->
                        let current = reclaimAbandoned current

                        if Map.isEmpty current.Manager.Active then
                            DdlWaitStep.Done
                        else
                            let expired =
                                match deadline with
                                | Some d -> System.Diagnostics.Stopwatch.GetTimestamp() >= d
                                | None -> false

                            if expired then
                                DdlWaitStep.Timeout
                            else
                                let waitMs =
                                    match deadline with
                                    | None -> 50
                                    | Some d ->
                                        let remaining = d - System.Diagnostics.Stopwatch.GetTimestamp()
                                        let ms = remaining * 1000L / System.Diagnostics.Stopwatch.Frequency
                                        int (max 1L (min 50L ms))

                                System.Threading.Monitor.Wait(stateGate, waitMs) |> ignore
                                DdlWaitStep.Wait)

            match step with
            | DdlWaitStep.Done -> ret ()
            | DdlWaitStep.Closed -> err (closedError ())
            | DdlWaitStep.Timeout -> err (timeoutError ())
            | DdlWaitStep.Wait -> awaitDrainDdl limits deadline

    let guardedBegin (readOnly: bool) (isolation: IsolationLevel) (current: Committed) =
        if not readOnly && lock stateGate (fun () -> ddlPending) then
            conflictDdlError () |> err
        else
            beginRun root abandoned publish readOnly isolation current

    let guardedBeginImplicit (current: Committed) =
        if lock stateGate (fun () -> ddlPending) then
            conflictDdlError () |> err
        else
            beginRun root abandoned publish false IsolationLevel.Snapshot current

    /// writeGateの外でL0のslowdownを待つ（stopしきい値の拒否は書き込み時に判定する）。
    let waitForWritePressure () =
        match snapshot () with
        | HostLifecycle.Closed _ -> ()
        | HostLifecycle.Running current ->
            match current.Store.Host with
            | Some host -> host.WaitForWritePressure() |> ignore
            | None -> ()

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

    /// DDLが待機中または実行中か。
    member _.DdlPending = lock stateGate (fun () -> ddlPending)

    /// 診断用カウンタ（読み取りsnapshotの再取得回数）。
    member _.SnapshotRetryCount = System.Threading.Volatile.Read(&snapshotRetries)

    /// 診断用カウンタ（commitの適用回数）。
    member _.CommitCount = System.Threading.Volatile.Read(&commitCount)

    /// 診断用カウンタ（競合によるcommit失敗回数）。
    member _.CommitConflictCount = System.Threading.Volatile.Read(&commitConflictCount)

    /// 診断用カウンタ（commitバッチ回数）。
    member _.CommitBatches = System.Threading.Volatile.Read(&commitBatches)

    /// 診断用カウンタ（最大commitバッチサイズ）。
    member _.MaxCommitBatchSize = System.Threading.Volatile.Read(&maxCommitBatchSize)

    /// 診断用カウンタ（DDLが書き込みtransactionを待った回数）。
    member _.DdlWaitCount = System.Threading.Volatile.Read(&ddlWaitCount)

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
    member _.ExecuteLocalWithPlanCache
        (local: TxnState)
        (limits: ResultLimits)
        (stmt: Statement)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, Engine.CachedSelectPlan> option)
        =
        match local.Active with
        | None -> err (DbError.internalError "transactionがありません")
        | Some _ ->
            acquireForTxn ()
            >>= fun (readState, lease) -> executeLocalOnSnapshot cache local limits stmt readState lease

    /// transaction以外の文（SELECT / DML / DDL）を実行する。
    member _.ExecuteNonTransaction (local: TxnState) (limits: ResultLimits) (stmt: Statement) =
        serialized (executeStatementResultOf local limits stmt) >>= failOnDurability

    /// 確定済みmemtableを強制的にSSTableへflushする。
    /// 接続ローカルの未commit transactionは変更しない。
    /// flush失敗は `LastFlushError` に残し、呼び出し側へエラーを返す。
    member _.Flush() =
        serialized flushResultOf
        >>= fun (flushError, durabilityError) ->
            match flushError, durabilityError with
            | Some e, _ -> err e
            | None, Some e -> err e
            | None, None -> ret ()

    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    /// 保守gate中にflushし、VersionをpinしてからSSTableをコピーする。
    member _.BackupTo(targetDir: string) =
        let backupLocked () =
            match snapshot () with
            | HostLifecycle.Closed _ -> err (closedError ())
            | HostLifecycle.Running current ->
                let current = reclaimAbandoned current
                let store, lease = RowStore.acquireSnapshot current.Store

                try
                    RowStore.flushNow store
                    >>= fun (flushedStore, flushError) ->
                        let next = { current with Store = flushedStore }
                        publish next

                        match flushError with
                        | Some e -> err e
                        | None ->
                            let version, pinLease =
                                match next.Store.Host with
                                | Some coordinator ->
                                    let state, pin = coordinator.AcquireCall()
                                    state.Version, Some pin
                                | None -> flushedStore.Engine.PublishedState.Version, None

                            try
                                Backup.backupHost
                                    root
                                    version
                                    next.Manager.LastCommitSeqNo
                                    targetDir
                                    flushedStore.Engine.SyncBackend
                            finally
                                pinLease |> Option.iter _.Dispose()
                finally
                    lease.Dispose()

        lock writeGate (fun () -> lock commitGate (fun () -> lock managerGate backupLocked))

    /// DDLを待機バリア付きで実行する。
    /// <remarks>
    /// - `timeoutMs = 0` なら、書き込みtransactionが残っているときは待たずに`ConflictError`。
    /// - 正なら、残っている書き込みtransactionが終わるまで最大`timeoutMs`ミリ秒待つ。
    /// - 負なら、キャンセルされるまで待つ。
    /// 待機はホストの`writeGate`を取る前に行う（書き込みtransactionのcommitを止めないため）。
    /// `ddlPending`中は新しい書き込みtransactionの開始を拒否し、既存transactionのdrain後に
    /// `writeGate`を取ってDDLを実行する。
    /// </remarks>
    member _.ExecuteDdl (local: TxnState) (limits: ResultLimits) (stmt: Statement) (timeoutMs: int64) =
        waitForWritePressure ()

        lock ddlGate (fun () ->
            let admitted =
                lock stateGate (fun () ->
                    match lifecycle with
                    | HostLifecycle.Closed _ -> Error(closedError ())
                    | HostLifecycle.Running current ->
                        let current = reclaimAbandoned current

                        if not (Map.isEmpty current.Manager.Active) && timeoutMs = 0L then
                            Error(busyError ())
                        else
                            let willWait = not (Map.isEmpty current.Manager.Active)
                            ddlPending <- true
                            Ok willWait)

            match admitted with
            | Error e -> err e
            | Ok willWait ->
                try
                    if willWait then
                        System.Threading.Interlocked.Increment(&ddlWaitCount) |> ignore

                    let deadline =
                        if timeoutMs > 0L then
                            Some(
                                System.Diagnostics.Stopwatch.GetTimestamp()
                                + timeoutMs * (System.Diagnostics.Stopwatch.Frequency / 1000L)
                            )
                        else
                            None

                    awaitDrainDdl limits deadline
                    >>= fun () -> serialized (executeStatementResultOf local limits stmt) >>= failOnDurability
                finally
                    lock stateGate (fun () ->
                        ddlPending <- false
                        System.Threading.Monitor.PulseAll stateGate))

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
    /// DDLの待機・実行中は新しい書き込みtransactionの開始を拒否する。
    member _.Begin(local: TxnState, readOnly: bool, isolation: IsolationLevel) =
        if TxnState.inTransaction local then
            ret local
        else
            withManagerGate (guardedBegin readOnly isolation)
            |> Result.map (fun (_, (nextLocal, _)) -> nextLocal)

    /// 暗黙transaction（autocommit DML）を始める。
    /// カタログは確定状態のものをそのまま使う（DBからの読み直しは行わない）。
    /// DDLの待機・実行中は拒否する。
    member _.BeginImplicit(local: TxnState) =
        if TxnState.inTransaction local then
            ret local
        else
            withManagerGate guardedBeginImplicit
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
            waitForWritePressure ()

            let request =
                {
                    Local = local
                    Completion = System.Threading.Tasks.TaskCompletionSource<Result<CommitReply, DbError>>()
                }

            commitQueue.Enqueue request

            if System.Threading.Interlocked.CompareExchange(&commitLeader, 1, 0) = 0 then
                runCommitLeaderLoop ()

            match request.Completion.Task.GetAwaiter().GetResult() with
            | Error e -> err e
            | Ok reply ->
                match reply.Position with
                | None -> ret (reply.Outcome, reply.Result)
                | Some pos ->
                    match durability.Await pos with
                    | Ok() -> ret (reply.Outcome, reply.Result)
                    | Error e -> commitDurabilityError e reply.Result reply.Outcome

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
        | Some _ ->
            withManagerGate (rollbackResultOf local)
            |> Result.map (fun (_, result) -> result)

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
        (durabilityMode: DurabilityMode)
        (commitBatchDelayMicros: int)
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
            ?commitDurability = commitDurability,
            ?durabilityMode = Some durabilityMode,
            ?commitBatchDelayMicros = Some commitBatchDelayMicros
        )

    /// 与えたストアでDBを開く（永続化モードとグループコミット待機を指定）。
    /// カタログ読込・DROP後始末・background workerの開始まで行う。
    /// 失敗した場合はストアを閉じる。
    let private openWithStoreWith
        (root: string)
        (store: RowStore)
        (commitDurability: CommitDurability option)
        (durabilityMode: DurabilityMode)
        (commitBatchDelayMicros: int)
        =
        match Catalog.load store with
        | Error e ->
            RowStore.close store |> ignore
            err e
        | Ok catalog ->
            let seeded = seedManagerAt store (TransactionManager.create ())
            let store, mgr = recoverStore store catalog seeded
            let manager = seedManagerAt store mgr
            RowStore.startBackground store

            constructHost root store catalog manager commitDurability durabilityMode commitBatchDelayMicros
            |> ret

    /// background compactionを有効にして開く（永続化設定とエンジン設定を指定）。
    /// 同じrootはプロセス内で1つしか開けない。
    let openWithBackgroundWithOptions
        (root: string)
        (commitDurability: CommitDurability option)
        (durabilityMode: DurabilityMode)
        (commitBatchDelayMicros: int)
        (engineOptions: StorageEngineOpenOptions)
        =
        result {
            let storeOptions =
                { RowStoreOptions.Background with
                    EngineOptions = engineOptions
                }

            let! store = RowStore.openStoreWithBackgroundOptions storeOptions root
            return! openWithStoreWith root store commitDurability durabilityMode commitBatchDelayMicros
        }

    /// 与えたストアでDBを開く（既定の永続化設定）。
    let internal openWithStore (root: string) (store: RowStore) (commitDurability: CommitDurability option) =
        openWithStoreWith root store commitDurability DurabilityMode.Full 0

    /// background compactionを無効にして、指定したエンジン設定で開く（同期compaction）。
    let internal openWithOptions
        (root: string)
        (commitDurability: CommitDurability option)
        (engineOptions: StorageEngineOpenOptions)
        =
        result {
            let storeOptions =
                { RowStoreOptions.Default with
                    EngineOptions = engineOptions
                }

            let! store = RowStore.openStoreWithBackgroundOptions storeOptions root
            return! openWithStore root store commitDurability
        }
