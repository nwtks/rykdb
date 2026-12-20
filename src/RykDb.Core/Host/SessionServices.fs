// ===========================================================================
// SessionServices — 接続の診断・flush・backup・verify・回復・テーブル一覧・計画準備。
// 依存: SessionHelpers / SessionTypes / HostTypes / Engine / ExecState / TransactionManager
// ===========================================================================

namespace RykDb.Core

module internal SessionServices =
    open SessionHelpers

    /// 直近のflush失敗（成功したらNone）。
    let lastFlushError (runtime: SessionRuntime) =
        runtime.Host.Committed.Store.Engine.LastFlushError

    /// 直近のbackground compactionの失敗（成功したらNone）。
    /// background compaction無効で開いた場合は常にNone。
    let lastCompactionError (runtime: SessionRuntime) =
        runtime.Host.Committed.Store.Host |> Option.bind _.LastCompactionError

    /// トランザクションと競合履歴の診断スナップショット。
    /// 長いtransactionがあると `SnapshotAge` が大きくなり、GCと履歴が滞留する。
    let diagnostics (runtime: SessionRuntime) : TransactionDiagnostics =
        let status = TransactionManager.status runtime.Host.Committed.Manager

        let snapshotAge =
            if status.ActiveCount = 0 then
                0UL
            else
                status.LastCommitSeqNo - status.OldestActiveSnapshot

        {
            ActiveWriteTransactions = status.ActiveCount
            OldestActiveSnapshot = status.OldestActiveSnapshot
            SnapshotAge = snapshotAge
            LastCommitSeqNo = status.LastCommitSeqNo
            LastCommittedKeys = status.LastCommittedKeys
            LastWriteKeyspaces = status.LastWriteKeyspaces
            RangeConflictScannedKeys = status.RangeConflictScannedKeys
            ConflictFloor = status.ConflictFloor
            HistoryGcThreshold = status.HistoryGcThreshold
            DdlPending = runtime.Host.DdlPending
            SnapshotRetries = runtime.Host.SnapshotRetryCount
            CommitCount = runtime.Host.CommitCount
            CommitConflictCount = runtime.Host.CommitConflictCount
            CommitBatches = runtime.Host.CommitBatches
            MaxCommitBatchSize = runtime.Host.MaxCommitBatchSize
            DdlWaitCount = runtime.Host.DdlWaitCount
        }

    /// ストレージの診断スナップショット（レベル構成・memtable・WAL・compaction状態）。
    let storageDiagnostics (runtime: SessionRuntime) : StorageDiagnostics =
        let state = runtime.Host.Committed
        let engine = state.Store.Engine
        let engineDiagnostics = engine.Diagnostics

        let version =
            match state.Store.Host with
            | Some coordinator -> coordinator.Current.Version
            | None -> engine.PublishedState.Version

        let levelFiles = version.Files |> Array.map Array.length
        let levelBytes = version.Files |> Array.map (Array.sumBy _.Size)
        let l0Files = if levelFiles.Length = 0 then 0 else levelFiles.[0]

        let compactionRunning =
            state.Store.Host |> Option.exists (fun coordinator -> coordinator.IsWorking)

        let frozen =
            match state.Store.Host with
            | Some coordinator -> coordinator.Current.Frozen
            | None -> engine.PublishedState.Frozen

        let frozenBytes =
            frozen |> List.sumBy (fun batch -> int64 (Memtable.approxBytes batch.Mem))

        {
            LevelFiles = levelFiles
            LevelBytes = levelBytes
            MemtableBytes = engineDiagnostics.MemtableBytes
            MemtableLimitBytes = engineDiagnostics.MemtableLimitBytes
            FrozenCount = List.length frozen
            FrozenBytes = frozenBytes
            L0Files = l0Files
            WalFileCount = engineDiagnostics.WalFileCount
            WalBytes = engineDiagnostics.WalBytes
            CompactionRunning = compactionRunning
            LastFlushError = engine.LastFlushError
            LastCompactionError = state.Store.Host |> Option.bind _.LastCompactionError
            OrphanFileCount = engineDiagnostics.OrphanFileCount
            CacheHits = engineDiagnostics.CacheHits
            CacheMisses = engineDiagnostics.CacheMisses
            CacheEvictions = engineDiagnostics.CacheEvictions
            CacheBytes = engineDiagnostics.CacheBytes
            CacheCapacityBytes = engineDiagnostics.CacheCapacityBytes
        }

    /// 確定済みmemtableを強制的にSSTableへflushする。
    /// 接続ローカルの未commit transactionは変更しない。
    /// 失敗時は直近の失敗を `LastFlushError` に残してエラーを返す。
    let flush (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            currentLocal runtime
            >>= fun _ ->
                match runtime.Host.DurabilityFailure with
                | Some e -> err e
                | None -> runtime.Host.Flush())

    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    /// 接続の未commit transactionは含めない。
    let backupTo (runtime: SessionRuntime) (targetDir: string) =
        lock runtime.WriteGate (fun () ->
            currentLocal runtime
            >>= fun _ ->
                match runtime.Host.DurabilityFailure with
                | Some e -> err e
                | None -> runtime.Host.BackupTo targetDir)

    /// 現在のVersionが参照するすべてのSSTableの全データブロックを検証する。
    /// 読み取り専用で、破損を検出しても修復はしない。
    /// 実行中はsnapshotのVersionをpinし、検証中にcompactionがファイルを削除しないようにする。
    let verify (runtime: SessionRuntime) =
        if isClosed runtime then
            err (closedError ())
        else
            runtime.Host.AcquireReadSnapshotWith()
            >>= fun (readState, _, lease) ->
                try
                    readState.Store.Engine.Verify()
                    |> Result.map (fun stats ->
                        {
                            FilesChecked = stats.FilesChecked
                            BlocksChecked = stats.BlocksChecked
                            EntriesChecked = stats.EntriesChecked
                            OrphanFileCount = readState.Store.Engine.Diagnostics.OrphanFileCount
                        })
                finally
                    lease.Dispose()

    /// fsync失敗からの回復を試みる。
    /// <remarks>
    /// fsync失敗後は `Execute` / `TryOpenReader` が同じエラーで拒否される。
    /// この呼び出しが成功すると、失敗時点のWAL位置を同期し直して通常の書き込みへ戻る。
    /// 失敗位置が不明な場合とClose後はエラーを返す。
    /// </remarks>
    let recoverDurability (runtime: SessionRuntime) =
        if isClosed runtime then
            err (closedError ())
        else
            runtime.Host.RecoverDurability()

    /// テーブル一覧を返す。
    let tableNames (runtime: SessionRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Local with
            | LocalSession.Closed -> err (closedError ())
            | LocalSession.Open _ -> ret (runtime.Host.Committed.Catalog.Tables |> List.map _.Name))

    /// SELECTの計画だけを組み立てる（テスト・ベンチ用）。
    /// <remarks>
    /// 書き込みを挟まない用途に限る（固定snapshotをActiveSnapshotに登録しない）。
    /// </remarks>
    let prepareSelect (runtime: SessionRuntime) (stmt: SelectStatement) =
        Engine.prepareSelect stmt (ExecState.ofCommitted runtime.Host.Committed)

    /// 結合順の戦略を指定して SELECTの計画だけを組み立てる（テスト・ベンチ用）。
    let prepareSelectWith (runtime: SessionRuntime) (strategy: JoinOrderStrategy) (stmt: SelectStatement) =
        Engine.prepareSelectWith strategy stmt (ExecState.ofCommitted runtime.Host.Committed)
