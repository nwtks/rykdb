// ===========================================================================
// HostRuntime — 接続ホストの共有状態（ゲート・ライフサイクル・queue・カウンタ・永続化）。
// 依存: HostTypes / CommitDurability / Engine / ExecState / RowStore / StatementResult / TransactionManager / TxnState
// ===========================================================================

namespace RykDb.Core

/// `DatabaseHost` が共有する可変状態とロック。
/// <remarks>
/// ゲートの取得順は `WriteGate` → `CommitGate` → `ManagerGate` → `RootRuntime` → `StateGate` に固定する
/// （commit leaderは`CommitGate` → `ManagerGate` → `RootRuntime` → `StateGate`）。
/// </remarks>
type internal HostRuntime =
    {
        /// DBのルートディレクトリ（snapshot登録に使う）。
        Root: string
        /// ライフサイクル（確定状態とClose状態）を保護する短いロック。
        StateGate: obj
        /// Close/Backup/Flush/DDLなどの保守操作を直列化するロック。
        WriteGate: obj
        /// Group commitのbatchを直列化するロック。
        CommitGate: obj
        /// Managerを変更する操作（BEGIN/ROLLBACK/commit）を直列化するロック。
        ManagerGate: obj
        /// DDL実行を直列化するロック。
        DdlGate: obj
        /// 実行中または待機中のDDLがあるか（StateGateで保護）。
        /// trueの間は新しい書き込みtransactionの開始を拒否する。
        mutable DdlPending: bool
        /// 放棄された接続のtransactionのTxnId（finalizerが積む）。
        Abandoned: System.Collections.Concurrent.ConcurrentQueue<TxnId>
        /// 進行中の読み取り（`AcquireReadSnapshot` のlease）数。
        /// `Close` は0になるまで待ってからストアを閉じる。
        /// 接続ごとの `SessionRuntime.Readers` と違い、他接続の読み取りも含めて数える。
        mutable Readers: int
        /// 確定状態の公開ごとに進む世代（StateGateで保護）。
        mutable PublishGeneration: int64
        /// Group commitの待ち行列とleader選出。
        CommitQueue: System.Collections.Concurrent.ConcurrentQueue<CommitRequest>
        mutable CommitLeader: int
        /// 診断用のカウンタ（`Interlocked`で更新する）。
        mutable SnapshotRetries: int64
        mutable CommitCount: int64
        mutable CommitConflictCount: int64
        mutable CommitBatches: int64
        mutable MaxCommitBatchSize: int64
        mutable DdlWaitCount: int64
        /// 直近のflush成功時刻のUTC ticks（0は成功なし。`Interlocked`で更新する）。
        mutable LastFlushSucceededTicks: int64
        /// 直近のcompaction成功時刻のUTC ticks（0は成功なし。`Interlocked`で更新する）。
        mutable LastCompactionSucceededTicks: int64
        /// 運用観測（メトリクスと構造化ログ）。
        Observability: Observability
        /// WALのグループコミット。
        Durability: CommitDurability
        /// ホストのライフサイクル（Running / Closed）。
        /// 確定状態はtransactionを持たない（型で保証される）。
        mutable Lifecycle: HostLifecycle
    }

module internal HostRuntime =
    /// 捕捉→pinの再試行回数の上限。
    /// 超えたら公開状態の変化を待ってから再捕捉する（WriteGate / CommitGateは取らない）。
    [<Literal>]
    let SnapshotRetryLimit = 8

    /// 再試行の上限後、公開状態の変化を待つ最大時間（ミリ秒）。
    [<Literal>]
    let private SnapshotRetryWaitMs = 50

    /// Group commitで1回にまとめる要求数。
    [<Literal>]
    let CommitGroupMax = 64

    /// 初期状態からホストの共有状態を作る。
    let create
        (root: string)
        (initialState: Committed)
        (commitDurability: CommitDurability option)
        (durabilityMode: DurabilityMode option)
        (commitBatchDelayMicros: int option)
        (observability: Observability option)
        =
        let durability =
            match commitDurability with
            | Some d -> d
            | None ->
                CommitDurability(
                    initialState.Store.Engine.SyncWal,
                    ?durabilityMode = durabilityMode,
                    ?batchDelayMicros = commitBatchDelayMicros
                )

        {
            Root = root
            StateGate = obj ()
            WriteGate = obj ()
            CommitGate = obj ()
            ManagerGate = obj ()
            DdlGate = obj ()
            DdlPending = false
            Abandoned = System.Collections.Concurrent.ConcurrentQueue<TxnId>()
            Readers = 0
            PublishGeneration = 0L
            CommitQueue = System.Collections.Concurrent.ConcurrentQueue<CommitRequest>()
            CommitLeader = 0
            SnapshotRetries = 0L
            CommitCount = 0L
            CommitConflictCount = 0L
            CommitBatches = 0L
            MaxCommitBatchSize = 0L
            DdlWaitCount = 0L
            LastFlushSucceededTicks = 0L
            LastCompactionSucceededTicks = 0L
            Observability = observability |> Option.defaultValue Observability.Default
            Durability = durability
            Lifecycle =
                HostLifecycle.Running
                    { initialState with
                        DeferDurability = true
                    }
        }

    /// Close後の操作のエラー。
    let closedError () = DbError.internalError "データベースは閉じられています"

    /// 実行中の書き込みtransactionがあるDDLのエラー。
    let busyError () =
        DbError.conflict "実行中のtransactionがあります。COMMITまたはROLLBACKしてからDDLを実行してください"

    /// DDL待機のタイムアウト。
    let timeoutError () =
        DbError.conflict "実行中のtransactionが終わるのを待ちましたがタイムアウトしました"

    /// DDL中の書き込みtransaction開始の拒否。
    let conflictDdlError () =
        DbError.conflict "DDLを実行中のためtransactionを開始できません。DDLの完了後にやり直してください"

    /// 現在のライフサイクルを読む。
    let snapshot (runtime: HostRuntime) =
        lock runtime.StateGate (fun () -> runtime.Lifecycle)

    /// 確定状態と接続ローカルのtransactionから実行状態を作る。
    let execStateOf (committed: Committed) (local: TxnState) =
        {
            Committed = committed
            Txn = local
            Registration = local.Lease |> Option.map _.Registration
            Cancel = System.Threading.CancellationToken.None
        }

    /// Close後は何もしない（呼び出しはすべてWriteGateの内側でClosedを確認済み）。
    let publish (state: Committed) (runtime: HostRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Lifecycle with
            | HostLifecycle.Running _ -> runtime.Lifecycle <- HostLifecycle.Running state
            | HostLifecycle.Closed _ -> ()

            runtime.PublishGeneration <- runtime.PublishGeneration + 1L
            System.Threading.Monitor.PulseAll runtime.StateGate)

    /// 現在のcommitted state（Close後は最後のstate）。
    let committed (runtime: HostRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Lifecycle with
            | HostLifecycle.Running state
            | HostLifecycle.Closed state -> state)

    /// 閉じているか。
    let isClosed (runtime: HostRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Lifecycle with
            | HostLifecycle.Closed _ -> true
            | HostLifecycle.Running _ -> false)

    /// DDLが待機中または実行中か。
    let ddlPending (runtime: HostRuntime) =
        lock runtime.StateGate (fun () -> runtime.DdlPending)

    /// 永続化（WALのfsync）の失敗。失敗後は全接続がエラーを返す。
    let durabilityFailure (runtime: HostRuntime) = runtime.Durability.Failure

    /// 公開状態が変わるかタイムアウトするまで待つ（StateGateの内側で呼ぶ）。
    [<TailCall>]
    let rec private waitForPublishChangeLoop (runtime: HostRuntime) (since: int64) (deadline: int64) =
        if runtime.PublishGeneration <> since then
            ()
        else
            match runtime.Lifecycle with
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

                    System.Threading.Monitor.Wait(runtime.StateGate, ms) |> ignore
                    waitForPublishChangeLoop runtime since deadline

    /// 再試行の上限後、公開状態の変化を待つ（WriteGate / CommitGateは取らない）。
    let waitForPublishChange (since: int64) (runtime: HostRuntime) =
        lock runtime.StateGate (fun () ->
            let deadline =
                System.Diagnostics.Stopwatch.GetTimestamp()
                + System.Diagnostics.Stopwatch.Frequency * int64 SnapshotRetryWaitMs / 1000L

            waitForPublishChangeLoop runtime since deadline)

    /// 放棄されたtransactionをmanagerから外すループ。
    [<TailCall>]
    let rec private drainAbandoned
        (abandoned: System.Collections.Concurrent.ConcurrentQueue<TxnId>)
        (changed: bool)
        (manager: TransactionManager)
        =
        match abandoned.TryDequeue() with
        | true, txnId -> drainAbandoned abandoned true (TransactionManager.abortId txnId manager)
        | _ -> manager, changed

    /// 放棄されたtransactionをmanagerから外す（無ければNone）。
    let reclaimAbandonedManager (manager: TransactionManager) (runtime: HostRuntime) =
        match drainAbandoned runtime.Abandoned false manager with
        | manager, true -> Some manager
        | _, false -> None

    /// 放棄された接続のtransactionをmanagerから外す（`WriteGate` の内側で呼ぶ）。
    /// <remarks>
    /// 接続がCloseされずにGCされるとそのtransactionは二度とcommitできない。
    /// `Active` に残すと `activeSnapshot` が下がらず、`LastCommitted` がキーを保持し続ける。
    /// finalizerはキューに積むだけなのでgateで止まらない。`abortId` は冪等。
    /// </remarks>
    let reclaimAbandoned (current: Committed) (runtime: HostRuntime) =
        match reclaimAbandonedManager current.Manager runtime with
        | Some manager ->
            let next = { current with Manager = manager }
            publish next runtime
            next
        | None -> current

    /// run前後のWAL状態からfsync待ちの位置を求める。
    let walPositionOf (before: Committed) (after: Committed) =
        if after.Store.Engine.WalState = before.Store.Engine.WalState then
            None
        else
            after.Store.Engine.WalState

    /// gate外でfsyncを待ち、失敗を永続化エラーとして返す。
    let private awaitDurability (runtime: HostRuntime) (value: 'a) (position: WalState option) =
        match position with
        | Some pos ->
            match runtime.Durability.Await pos with
            | Ok() -> ret (value, None)
            | Error e -> ret (value, Some e)
        | None -> ret (value, None)

    /// 保守操作のgateの内側でrunを実行し、WAL位置を記録する。
    let private runUnderWriteGate (runtime: HostRuntime) (run: Committed -> Result<Committed * 'a, DbError>) =
        lock runtime.WriteGate (fun () ->
            lock runtime.CommitGate (fun () ->
                lock runtime.ManagerGate (fun () ->
                    match snapshot runtime with
                    | HostLifecycle.Closed _ -> closedError () |> err, None
                    | HostLifecycle.Running current ->
                        let current = reclaimAbandoned current runtime
                        let store, lease = RowStoreScan.acquireSnapshot current.Store
                        let current = { current with Store = store }

                        try
                            match run current with
                            | Ok(next, value) ->
                                let position = walPositionOf current next
                                position |> Option.iter runtime.Durability.Register
                                ret value, position
                            | Error e ->
                                let lastSeq =
                                    max current.Manager.LastCommitSeqNo current.Store.Runtime.SeqNoHighWater

                                let synced = TransactionManager.synchronize lastSeq current.Manager

                                if
                                    synced.NextSeqNo <> current.Manager.NextSeqNo
                                    || synced.LastCommitSeqNo <> current.Manager.LastCommitSeqNo
                                then
                                    let store, rebindLease = RowStoreScan.acquireSnapshot current.Store

                                    try
                                        publish
                                            { current with
                                                Store = store
                                                Manager = synced
                                            }
                                            runtime
                                    finally
                                        rebindLease.Dispose()

                                err e, None
                        finally
                            lease.Dispose())))

    /// WriteGateの内側で実行し、WALを進めたときだけfsyncをgateの外で待つ。
    /// <remarks>
    /// 戻り値は(runの値, 永続化エラー)。
    /// Someならrunの変更は適用済みでfsyncだけが失敗している
    /// （以後の操作は `CommitDurability` の失敗状態でエラーになる）。
    /// runの結果を捨ててErrorだけ返すと、接続状態がhostと分断する
    /// （COMMIT済みなのに「transaction中」のまま残る）。
    /// BEGIN / ROLLBACKと失敗した文はWALを進めないので待たない。
    /// </remarks>
    let serialized (run: Committed -> Result<Committed * 'a, DbError>) (runtime: HostRuntime) =
        let outcome, position = runUnderWriteGate runtime run

        match outcome with
        | Ok value -> awaitDurability runtime value position
        | Error e -> err e

    /// 1回限りの解放を記録するキー。
    let private onceGuardKey = "done"

    /// 二重Disposeで読み取り数を2回減らさないための1回限りの解放。
    let once (release: unit -> unit) =
        let guard = System.Collections.Concurrent.ConcurrentDictionary<string, bool>()

        { new System.IDisposable with
            member _.Dispose() =
                if guard.TryAdd(onceGuardKey, true) then
                    release ()
        }

    /// Managerを変更する操作（BEGIN/ROLLBACK）を直列化して実行する。
    let withManagerGate (run: Committed -> Result<Committed * 'a, DbError>) (runtime: HostRuntime) =
        lock runtime.ManagerGate (fun () ->
            match snapshot runtime with
            | HostLifecycle.Closed _ -> closedError () |> err
            | HostLifecycle.Running current ->
                let current = reclaimAbandoned current runtime
                run current)

    /// WriteGateの外でL0のslowdownを待つ（stopしきい値の拒否は書き込み時に判定する）。
    let waitForWritePressure (runtime: HostRuntime) =
        match snapshot runtime with
        | HostLifecycle.Closed _ -> ()
        | HostLifecycle.Running current ->
            match current.Store.Host with
            | Some host -> host.WaitForWritePressure() |> ignore
            | None -> ()

    /// 文の実行結果から、次回の接続ローカル状態を作る。
    let private nextLocalOf (local: TxnState) (next: ExecState) =
        { next.Txn with
            Lease = if next.Registration.IsSome then local.Lease else None
        }

    /// 文の実行結果を確定状態へ反映する（transactionが残る場合はManagerだけ）。
    let private publishStatement
        (runtime: HostRuntime)
        (current: Committed)
        (next: ExecState)
        (nextLocal: TxnState)
        (result: StatementResult)
        =
        if next.Active.IsNone && next.Pending.IsNone then
            publish next.Committed runtime
            ret (next.Committed, (nextLocal, result))
        else
            let committed = { current with Manager = next.Manager }
            publish committed runtime
            ret (committed, (nextLocal, result))

    /// 非transaction文の実行本体。
    let executeStatementResultOf
        (local: TxnState)
        (limits: ResultLimits)
        (stmt: Statement)
        (current: Committed)
        (runtime: HostRuntime)
        =
        Engine.executeStatementWithLimits limits stmt (execStateOf current local)
        >>= fun (next, result) -> publishStatement runtime current next (nextLocalOf local next) result

    /// 永続化失敗をエラーに変換する（適用済みの文は取り消さない）。
    let failOnDurability (value: 'a, durability: DbError option) =
        match durability with
        | Some e -> err e
        | None -> ret value

    /// 接続のleaseを解放し、transactionの結果を確定状態へ公開する。
    let releaseAndPublish (local: TxnState) (next: ExecState) (runtime: HostRuntime) =
        local.Lease |> Option.iter _.Release()
        publish next.Committed runtime
