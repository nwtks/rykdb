// ===========================================================================
// HostMaintenance — ホストのflush・backup・closeとWAL同期・transaction中断。
// 依存: HostRuntime / HostTypes / Backup / RowStore / TransactionManager / TxnState
// ===========================================================================

namespace RykDb.Core

module internal HostMaintenance =
    /// 確定状態のmemtableをflushし、ホストへ公開する。
    /// 失敗しても採番済みの状態を公開し、flushエラーを値として返す。
    let private flushResultOf (runtime: HostRuntime) (current: Committed) =
        result {
            let! store, flushError = RowStoreWrite.flushNow current.Store
            let next = { current with Store = store }
            HostRuntime.publish next runtime
            return next, flushError
        }

    /// flush失敗を診断へ記録する。
    let private logFlushFailure (runtime: HostRuntime) (e: DbError) =
        Observability.error
            OperationKind.Flush
            "flushに失敗しました"
            [ "code", box e.Code; "message", box e.Message ]
            runtime.Observability

    /// flushのWAL同期失敗を診断へ記録する。
    let private logFlushWalSyncFailure (runtime: HostRuntime) (e: DbError) =
        Observability.error
            OperationKind.Flush
            "flushのWAL同期に失敗しました"
            [ "code", box e.Code; "message", box e.Message ]
            runtime.Observability

    /// flush成功を診断へ記録する。
    let private recordFlushSucceeded (runtime: HostRuntime) =
        System.Threading.Interlocked.Exchange(&runtime.LastFlushSucceededTicks, System.DateTimeOffset.UtcNow.Ticks)
        |> ignore

    /// flush成功を診断・観測へ記録する。
    let private observeFlushSuccess (runtime: HostRuntime) (elapsedMs: float) =
        recordFlushSucceeded runtime
        Observability.recordDuration OperationKind.Flush elapsedMs
        Observability.info OperationKind.Flush "flushしました" [ ("elapsedMs", box elapsedMs) ] runtime.Observability

    /// 確定済みmemtableを強制的にSSTableへflushする。
    /// 接続ローカルの未commit transactionは変更しない。
    /// flush失敗は `LastFlushError` に残し、呼び出し側へエラーを返す。
    let flush (runtime: HostRuntime) =
        result {
            let started = System.Diagnostics.Stopwatch.StartNew()

            let! flushError, durabilityError =
                HostRuntime.serialized (flushResultOf runtime) runtime

            match flushError, durabilityError with
            | Some e, _ ->
                logFlushFailure runtime e
                return! err e
            | None, Some e ->
                logFlushWalSyncFailure runtime e
                return! err e
            | None, None ->
                observeFlushSuccess runtime started.Elapsed.TotalMilliseconds
                return ()
        }

    /// flush後にcoordinatorの強制compactionを実行し、同期した状態を公開する。
    /// 同期オープン（`Host = None`）では強制compactionは行わず、flushだけを行う。
    let private vacuumRunOf (runtime: HostRuntime) (current: Committed) =
        result {
            let! next, flushError = flushResultOf runtime current

            match flushError with
            | Some e -> return! err e
            | None ->
                match next.Store.Host with
                | Some coordinator ->
                    do! coordinator.Vacuum()

                    let final =
                        { next with
                            Store =
                                { next.Store with
                                    Engine = next.Store.Engine.WithHostState coordinator.Current
                                }
                        }

                    HostRuntime.publish final runtime
                    return final, ()
                | None -> return next, ()
        }

    /// vacuum失敗を診断へ記録する。
    let private logVacuumFailure (runtime: HostRuntime) (e: DbError) =
        Observability.error
            OperationKind.Compaction
            "vacuumに失敗しました"
            [ "code", box e.Code; "message", box e.Message ]
            runtime.Observability

    /// vacuum成功時の診断記録・期限切れ孤児の回収・観測を行う。
    let private finishVacuum (runtime: HostRuntime) (elapsedMs: float) =
        recordFlushSucceeded runtime
        Recovery.collectExpiredOrphans runtime.Root
        Observability.recordDuration OperationKind.Compaction elapsedMs
        Observability.info OperationKind.Compaction "vacuumしました" [ ("elapsedMs", box elapsedMs) ] runtime.Observability

    /// 確定済みmemtableをflushし、閾値に関係なく全レベルを強制compactionする（VACUUM）。
    /// 古い版とtombstoneを回収する。
    /// 期限切れの検疫済み孤児も削除する（best effort）。
    let vacuum (runtime: HostRuntime) =
        result {
            let started = System.Diagnostics.Stopwatch.StartNew()

            let! (), durabilityError =
                HostRuntime.serialized (vacuumRunOf runtime) runtime
                |> Result.mapError (fun e ->
                    logVacuumFailure runtime e
                    e)

            match durabilityError with
            | Some e ->
                logVacuumFailure runtime e
                return! err e
            | None ->
                finishVacuum runtime started.Elapsed.TotalMilliseconds
                return ()
        }

    /// バックアップ対象のVersionをpinしてSSTableをコピーする。
    /// leaseを必ず破棄する。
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
        | HostLifecycle.Running current ->
            let current = HostRuntime.reclaimAbandoned current runtime
            let store, lease = RowStoreScan.acquireSnapshot current.Store
            let current = { current with Store = store }

            try
                result {
                    let! next, flushError = flushResultOf runtime current

                    match flushError with
                    | Some e -> return! err e
                    | None -> return! backupPinnedVersion targetDir runtime next next.Store
                }
            finally
                lease.Dispose()
        | HostLifecycle.Closed _ -> HostRuntime.closedError () |> err

    /// 保守gateを順に取得してバックアップを実行する。
    let private backupToLocked (targetDir: string) (runtime: HostRuntime) =
        lock runtime.WriteGate (fun () ->
            lock runtime.CommitGate (fun () -> lock runtime.ManagerGate (fun () -> backupLockedOf targetDir runtime)))

    /// バックアップ結果を観測へ記録する。
    let private observeBackup (runtime: HostRuntime) (elapsedMs: float) =
        function
        | Ok report ->
            Observability.recordDuration OperationKind.Backup elapsedMs

            Observability.info
                OperationKind.Backup
                "バックアップを作成しました"
                [
                    "files", box report.FilesCopied
                    "bytes", box report.BytesCopied
                    "seq", box report.SnapshotSeqNo
                    "elapsedMs", box elapsedMs
                ]
                runtime.Observability
        | Error e ->
            Observability.error
                OperationKind.Backup
                "バックアップに失敗しました"
                [ "code", box e.Code; "message", box e.Message ]
                runtime.Observability

    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    /// 保守gate中にflushし、VersionをpinしてからSSTableをコピーする。
    let backupTo (targetDir: string) (runtime: HostRuntime) =
        let started = System.Diagnostics.Stopwatch.StartNew()
        let result = backupToLocked targetDir runtime
        observeBackup runtime started.Elapsed.TotalMilliseconds result
        result

    /// lifecycleをClosedへ遷移させ、旧stateを返す（二重CloseはNone）。
    let private transitionToClosed (runtime: HostRuntime) =
        match HostRuntime.snapshot runtime with
        | HostLifecycle.Running current ->
            lock runtime.StateGate (fun () ->
                runtime.Lifecycle <- HostLifecycle.Closed current
                System.Threading.Monitor.PulseAll runtime.StateGate)

            Some current
        | HostLifecycle.Closed _ -> None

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
        state.Store.Engine.WalState |> Option.bind runtime.Durability.SyncOnClose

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

    /// DB全体を閉じる。
    /// memtableをflushし、WALを削除し、プロセスロックを解放する。
    let close (runtime: HostRuntime) =
        match captureForClose runtime with
        | Some state ->
            drainReaders runtime
            let syncError = syncWalOnClose runtime state
            let state = abortActiveTransactions state
            let closeResult = RowStoreOpen.close state.Store

            match syncError with
            | Some e -> err e
            | None -> closeResult
        | None -> OkUnit

    /// fsyncの失敗を回復する。
    /// 最後に失敗したWAL位置を同じ手順で同期し直す。
    /// 成功すると以後の書き込みが再び受け付けられる。
    /// Close後はエラー。
    let recoverDurability (runtime: HostRuntime) =
        if HostRuntime.isClosed runtime then
            HostRuntime.closedError () |> err
        else
            runtime.Durability.Recover()
