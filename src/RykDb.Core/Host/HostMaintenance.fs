// ===========================================================================
// HostMaintenance — ホストのflush・backup・closeとWAL同期・transaction中断。
// 依存: HostRuntime / HostTypes / Backup / RowStore / TransactionManager / TxnState
// ===========================================================================

namespace RykDb.Core

module internal HostMaintenance =
    /// 確定状態のmemtableをflushし、ホストへ公開する。
    /// 失敗しても採番済みの状態を公開し、flushエラーを値として返す。
    let private flushResultOf (runtime: HostRuntime) (current: Committed) =
        RowStore.flushNow current.Store
        >>= fun (store, flushError) ->
            let next = { current with Store = store }
            HostRuntime.publish runtime next
            ret (next, flushError)

    /// 確定済みmemtableを強制的にSSTableへflushする。
    /// 接続ローカルの未commit transactionは変更しない。
    /// flush失敗は `LastFlushError` に残し、呼び出し側へエラーを返す。
    let flush (runtime: HostRuntime) =
        HostRuntime.serialized runtime (flushResultOf runtime)
        >>= fun (flushError, durabilityError) ->
            match flushError, durabilityError with
            | Some e, _ -> err e
            | None, Some e -> err e
            | None, None -> ret ()

    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    /// 保守gate中にflushし、VersionをpinしてからSSTableをコピーする。
    let backupTo (runtime: HostRuntime) (targetDir: string) =
        let backupLocked () =
            match HostRuntime.snapshot runtime with
            | HostLifecycle.Closed _ -> err (HostRuntime.closedError ())
            | HostLifecycle.Running current ->
                let current = HostRuntime.reclaimAbandoned runtime current
                let store, lease = RowStore.acquireSnapshot current.Store

                try
                    RowStore.flushNow store
                    >>= fun (flushedStore, flushError) ->
                        let next = { current with Store = flushedStore }
                        HostRuntime.publish runtime next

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
                                    runtime.Root
                                    version
                                    next.Manager.LastCommitSeqNo
                                    targetDir
                                    flushedStore.Engine.SyncBackend
                            finally
                                pinLease |> Option.iter _.Dispose()
                finally
                    lease.Dispose()

        lock runtime.WriteGate (fun () -> lock runtime.CommitGate (fun () -> lock runtime.ManagerGate backupLocked))

    /// Close時にlifecycleをClosedへ遷移させ、旧stateを返す（二重CloseはNone）。
    let private captureForClose (runtime: HostRuntime) =
        lock runtime.WriteGate (fun () ->
            lock runtime.CommitGate (fun () ->
                lock runtime.ManagerGate (fun () ->
                    match HostRuntime.snapshot runtime with
                    | HostLifecycle.Closed _ -> None
                    | HostLifecycle.Running current ->
                        lock runtime.StateGate (fun () ->
                            runtime.Lifecycle <- HostLifecycle.Closed current
                            System.Threading.Monitor.PulseAll runtime.StateGate)

                        Some current)))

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
            let closeResult = RowStore.close state.Store

            match syncError with
            | Some e -> err e
            | None -> closeResult

    /// fsyncの失敗を回復する（最後に失敗したWAL位置を同じ手順で同期し直す）。
    /// 成功すると以後の書き込みが再び受け付けられる。Close後はエラー。
    let recoverDurability (runtime: HostRuntime) =
        if HostRuntime.isClosed runtime then
            err (HostRuntime.closedError ())
        else
            runtime.Durability.Recover()
