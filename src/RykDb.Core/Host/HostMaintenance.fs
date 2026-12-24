// ===========================================================================
// HostMaintenance — ホストのflush・backup・closeとWAL同期・transaction中断。
// 依存: HostRuntime / HostTypes / Backup / RowStore / TransactionManager / TxnState
// ===========================================================================

namespace RykDb.Core

module internal HostMaintenance =
    /// 確定状態のmemtableをflushし、ホストへ公開する。
    /// 失敗しても採番済みの状態を公開し、flushエラーを値として返す。
    let private flushResultOf (runtime: HostRuntime) (current: Committed) =
        RowStoreWrite.flushNow current.Store
        >>= fun (store, flushError) ->
            let next = { current with Store = store }
            HostRuntime.publish next runtime
            ret (next, flushError)

    /// flush成功を診断へ記録する。
    let private recordFlushSucceeded (runtime: HostRuntime) =
        System.Threading.Interlocked.Exchange(&runtime.LastFlushSucceededTicks, System.DateTimeOffset.UtcNow.Ticks)
        |> ignore

    /// 確定済みmemtableを強制的にSSTableへflushする。
    /// 接続ローカルの未commit transactionは変更しない。
    /// flush失敗は `LastFlushError` に残し、呼び出し側へエラーを返す。
    let flush (runtime: HostRuntime) =
        let started = System.Diagnostics.Stopwatch.StartNew()

        HostRuntime.serialized (flushResultOf runtime) runtime
        >>= fun (flushError, durabilityError) ->
            match flushError, durabilityError with
            | Some e, _ ->
                Observability.error
                    OperationKind.Flush
                    "flushに失敗しました"
                    [ "code", box e.Code; "message", box e.Message ]
                    runtime.Observability

                err e
            | None, Some e ->
                Observability.error
                    OperationKind.Flush
                    "flushのWAL同期に失敗しました"
                    [ "code", box e.Code; "message", box e.Message ]
                    runtime.Observability

                err e
            | None, None ->
                recordFlushSucceeded runtime
                Observability.recordDuration OperationKind.Flush started.Elapsed.TotalMilliseconds

                Observability.info
                    OperationKind.Flush
                    "flushしました"
                    [ ("elapsedMs", box started.Elapsed.TotalMilliseconds) ]
                    runtime.Observability

                ret ()

    /// flush後にcoordinatorの強制compactionを実行し、同期した状態を公開する。
    let private vacuumRunOf (runtime: HostRuntime) (current: Committed) =
        RowStoreWrite.flushNow current.Store
        >>= fun (store, flushError) ->
            let next = { current with Store = store }
            HostRuntime.publish next runtime

            match flushError with
            | Some e -> err e
            | None ->
                match store.Host with
                | Some coordinator ->
                    coordinator.Vacuum()
                    |> Result.map (fun () ->
                        let synced =
                            { store with
                                Engine = store.Engine.WithHostState coordinator.Current
                            }

                        let final = { next with Store = synced }
                        HostRuntime.publish final runtime
                        final, ())
                | None -> ret (next, ())

    /// 確定済みmemtableをflushし、閾値に関係なく全レベルを強制compactionする（VACUUM）。
    /// 古い版とtombstoneを回収する。期限切れの検疫済み孤児も削除する（best effort）。
    /// 同期オープン（`Host = None`）では強制compactionは行わず、flushだけを行う。
    let vacuum (runtime: HostRuntime) =
        let started = System.Diagnostics.Stopwatch.StartNew()

        let result =
            HostRuntime.serialized (vacuumRunOf runtime) runtime
            >>= fun ((), durabilityError) ->
                match durabilityError with
                | Some e -> err e
                | None -> ret ()

        match result with
        | Ok() ->
            recordFlushSucceeded runtime
            Recovery.collectExpiredOrphans runtime.Root
            Observability.recordDuration OperationKind.Compaction started.Elapsed.TotalMilliseconds

            Observability.info
                OperationKind.Compaction
                "vacuumしました"
                [ ("elapsedMs", box started.Elapsed.TotalMilliseconds) ]
                runtime.Observability

            ret ()
        | Error e ->
            Observability.error
                OperationKind.Compaction
                "vacuumに失敗しました"
                [ "code", box e.Code; "message", box e.Message ]
                runtime.Observability

            err e

    /// バックアップ対象のVersionをpinしてSSTableをコピーする（leaseを必ず破棄する）。
    let private backupPinnedVersion
        (targetDir: string)
        (runtime: HostRuntime)
        (next: Committed)
        (flushedStore: RowStore)
        =
        let version, pinLease =
            match next.Store.Host with
            | Some coordinator ->
                let state, pin = coordinator.AcquireCall()
                state.Version, Some pin
            | None -> flushedStore.Engine.PublishedState.Version, None

        try
            Backup.backupHost
                runtime.Root
                version
                next.Manager.LastCommitSeqNo
                targetDir
                flushedStore.Engine.SyncBackend
        finally
            pinLease |> Option.iter _.Dispose()

    /// バックアップの本体（保守gateの内側で実行する）。
    let private backupLockedOf (targetDir: string) (runtime: HostRuntime) =
        match HostRuntime.snapshot runtime with
        | HostLifecycle.Closed _ -> HostRuntime.closedError () |> err
        | HostLifecycle.Running current ->
            let current = HostRuntime.reclaimAbandoned current runtime
            let store, lease = RowStoreScan.acquireSnapshot current.Store

            try
                RowStoreWrite.flushNow store
                >>= fun (flushedStore, flushError) ->
                    let next = { current with Store = flushedStore }
                    HostRuntime.publish next runtime

                    match flushError with
                    | Some e -> err e
                    | None -> backupPinnedVersion targetDir runtime next flushedStore
            finally
                lease.Dispose()

    /// 保守gateを順に取得してバックアップを実行する。
    let private backupToLocked (targetDir: string) (runtime: HostRuntime) =
        lock runtime.WriteGate (fun () ->
            lock runtime.CommitGate (fun () -> lock runtime.ManagerGate (fun () -> backupLockedOf targetDir runtime)))

    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    /// 保守gate中にflushし、VersionをpinしてからSSTableをコピーする。
    let backupTo (targetDir: string) (runtime: HostRuntime) =
        let started = System.Diagnostics.Stopwatch.StartNew()
        let result = backupToLocked targetDir runtime

        match result with
        | Ok report ->
            Observability.recordDuration OperationKind.Backup started.Elapsed.TotalMilliseconds

            Observability.info
                OperationKind.Backup
                "バックアップを作成しました"
                [
                    "files", box report.FilesCopied
                    "bytes", box report.BytesCopied
                    "seq", box report.SnapshotSeqNo
                    "elapsedMs", box started.Elapsed.TotalMilliseconds
                ]
                runtime.Observability
        | Error e ->
            Observability.error
                OperationKind.Backup
                "バックアップに失敗しました"
                [ "code", box e.Code; "message", box e.Message ]
                runtime.Observability

        result

    /// lifecycleをClosedへ遷移させ、旧stateを返す（二重CloseはNone）。
    let private transitionToClosed (runtime: HostRuntime) =
        match HostRuntime.snapshot runtime with
        | HostLifecycle.Closed _ -> None
        | HostLifecycle.Running current ->
            lock runtime.StateGate (fun () ->
                runtime.Lifecycle <- HostLifecycle.Closed current
                System.Threading.Monitor.PulseAll runtime.StateGate)

            Some current

    /// Close時にlifecycleをClosedへ遷移させ、旧stateを返す（二重CloseはNone）。
    let private captureForClose (runtime: HostRuntime) =
        lock runtime.WriteGate (fun () ->
            lock runtime.CommitGate (fun () -> lock runtime.ManagerGate (fun () -> transitionToClosed runtime)))

    /// 実行中の読み取りが終わるまで待つ。
    let private drainReaders (runtime: HostRuntime) =
        lock runtime.StateGate (fun () ->
            while runtime.Readers > 0 do
                System.Threading.Monitor.Wait runtime.StateGate |> ignore)

    /// Close前のWALを同期し、失敗を返す。
    let private syncWalOnClose (runtime: HostRuntime) (state: Committed) =
        match state.Store.Engine.WalState with
        | Some pos -> runtime.Durability.SyncOnClose pos
        | None -> None

    /// 残っているtransactionをmanagerから外す。
    let private abortActiveTransactions (state: Committed) =
        if Map.isEmpty state.Manager.Active then
            state
        else
            let mgr =
                state.Manager.Active
                |> Map.toList
                |> List.fold (fun m (_, txn) -> TransactionManager.abort txn m) state.Manager

            { state with Manager = mgr }

    /// DB全体を閉じる
    /// （memtableをflushし、WALを削除し、プロセスロックを解放する）。
    /// <remarks>
    /// 他接続の読み取りが終わるまで待ってからストアを閉じる
    /// （閉じたストアを読み続けると、走査中のSSTableが消え得る）。
    /// 残っているtransactionはmanagerから外してから閉じる
    /// （正常経路では `Session.Close` が先にrollbackしている）。
    /// </remarks>
    let close (runtime: HostRuntime) =
        match captureForClose runtime with
        | None -> ret ()
        | Some state ->
            drainReaders runtime
            let syncError = syncWalOnClose runtime state
            let state = abortActiveTransactions state
            let closeResult = RowStoreOpen.close state.Store

            match syncError with
            | Some e -> err e
            | None -> closeResult

    /// fsyncの失敗を回復する（最後に失敗したWAL位置を同じ手順で同期し直す）。
    /// 成功すると以後の書き込みが再び受け付けられる。Close後はエラー。
    let recoverDurability (runtime: HostRuntime) =
        if HostRuntime.isClosed runtime then
            HostRuntime.closedError () |> err
        else
            runtime.Durability.Recover()
