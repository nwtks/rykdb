// ===========================================================================
// SessionServices — 接続の診断・flush・backup・verify・回復・テーブル一覧・計画準備。
// 依存: SessionHelpers / SessionTypes / HostTypes / Engine / ExecState / TransactionManager
// ===========================================================================

namespace RykDb.Core

module internal SessionServices =
    /// 直近のflush失敗（成功したらNone）。
    let lastFlushError (runtime: SessionRuntime) =
        runtime.Host.Committed.Store.Engine.LastFlushError

    /// 直近のbackground compactionの失敗（成功したらNone）。
    /// background compaction無効で開いた場合は常にNone。
    let lastCompactionError (runtime: SessionRuntime) =
        runtime.Host.Committed.Store.Host |> Option.bind _.LastCompactionError

    /// DBディレクトリの合計バイト数（best effort）。
    /// 読めないファイルは0として数える。
    let private diskBytesOf (root: string) =
        match protect (fun () -> System.IO.Directory.Exists root) with
        | Ok true ->
            match
                protect (fun () ->
                    System.IO.Directory.EnumerateFiles(root, "*", System.IO.SearchOption.AllDirectories)
                    |> Seq.sumBy (fun p ->
                        match protect (fun () -> System.IO.FileInfo(p).Length) with
                        | Ok n -> n
                        | Error _ -> 0L))
            with
            | Ok n -> n
            | Error _ -> 0L
        | Ok false -> 0L
        | Error _ -> 0L

    /// `Committed` からトランザクション診断を作る（スナップショット用）。
    let private diagnosticsOf (state: Committed) (host: DatabaseHost) =
        let status = TransactionManager.status state.Manager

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
            RangeConflictScannedKeys = status.RangeConflictScannedKeys
            ConflictFloor = status.ConflictFloor
            HistoryGcThreshold = status.HistoryGcThreshold
            DdlPending = host.DdlPending
            SnapshotRetries = host.SnapshotRetryCount
            CommitCount = host.CommitCount
            CommitConflictCount = host.CommitConflictCount
            CommitBatches = host.CommitBatches
            MaxCommitBatchSize = host.MaxCommitBatchSize
            DdlWaitCount = host.DdlWaitCount
        }

    /// トランザクションと競合履歴の診断スナップショット。
    /// 長いtransactionがあると `SnapshotAge` が大きくなり、GCと履歴が滞留する。
    let diagnostics (runtime: SessionRuntime) =
        diagnosticsOf runtime.Host.Committed runtime.Host

    /// `Committed` からストレージ診断を作る（スナップショット用）。
    let private storageDiagnosticsOf (state: Committed) =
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

    /// ストレージの診断スナップショット（レベル構成・memtable・WAL・compaction状態）。
    let storageDiagnostics (runtime: SessionRuntime) =
        storageDiagnosticsOf runtime.Host.Committed

    /// 直近のcompaction成功時刻を求める。
    /// coordinatorの記録が無ければホスト側の記録を使う。
    let private lastCompactionSucceededOf (state: Committed) (host: DatabaseHost) =
        match state.Store.Host with
        | Some coordinator ->
            let ticks = coordinator.Current.LastCompactionSucceededTicks

            if ticks = 0L then
                host.LastCompactionSucceededAtUtc
            else
                Some(System.DateTimeOffset(ticks, System.TimeSpan.Zero))
        | None -> host.LastCompactionSucceededAtUtc

    /// 診断スナップショット。
    /// トランザクション診断とストレージ診断を1つの取得時刻でまとめる。
    let diagnosticsSnapshot (runtime: SessionRuntime) =
        let capturedAt = System.DateTimeOffset.UtcNow
        let state = runtime.Host.Committed

        {
            CapturedAtUtc = capturedAt
            Transaction = diagnosticsOf state runtime.Host
            Storage = storageDiagnosticsOf state
            ActiveReaders = runtime.Host.ActiveReaders
            DiskBytes = diskBytesOf state.Root
            LastFlushSucceededAtUtc = runtime.Host.LastFlushSucceededAtUtc
            LastCompactionSucceededAtUtc = lastCompactionSucceededOf state runtime.Host
        }

    /// 確定済みmemtableを強制的にSSTableへflushする。
    /// 接続ローカルの未commit transactionは変更しない。
    /// 失敗時は直近の失敗を `LastFlushError` に残してエラーを返す。
    let flush (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            result {
                let! _ = SessionHelpers.currentLocal runtime

                return!
                    match runtime.Host.DurabilityFailure with
                    | Some e -> err e
                    | None -> runtime.Host.Flush()
            })

    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    /// 接続の未commit transactionは含めない。
    let backupTo (targetDir: string) (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            result {
                let! _ = SessionHelpers.currentLocal runtime

                return!
                    match runtime.Host.DurabilityFailure with
                    | Some e -> err e
                    | None -> runtime.Host.BackupTo targetDir
            })

    /// 取得したread snapshotのVersionをpinしたままSSTableを検証する。
    let private verifyWithLease (readState: Committed) (lease: System.IDisposable) =
        try
            result {
                let! stats = readState.Store.Engine.Verify()

                return
                    {
                        FilesChecked = stats.FilesChecked
                        BlocksChecked = stats.BlocksChecked
                        EntriesChecked = stats.EntriesChecked
                        OrphanFileCount = readState.Store.Engine.Diagnostics.OrphanFileCount
                    }
            }
        finally
            lease.Dispose()

    /// 現在のsnapshot上でSSTableを検証する。
    /// Close後はエラー。
    let private verifySnapshot (runtime: SessionRuntime) =
        result {
            if SessionHelpers.isClosed runtime then
                return! SessionHelpers.closedError () |> err
            else
                let! readState, _, lease = runtime.Host.AcquireReadSnapshotWith()
                return! verifyWithLease readState lease
        }

    /// 検証結果を観測へ記録する。
    let private observeVerify
        (runtime: SessionRuntime)
        (elapsedMs: float)
        (result: Result<StorageVerifyReport, DbError>)
        =
        match result with
        | Ok report ->
            Observability.recordDuration OperationKind.Verify elapsedMs

            Observability.info
                OperationKind.Verify
                "検証しました"
                [
                    "files", box report.FilesChecked
                    "blocks", box report.BlocksChecked
                    "entries", box report.EntriesChecked
                    "elapsedMs", box elapsedMs
                ]
                runtime.Options.Observability

        | Error e ->
            Observability.error
                OperationKind.Verify
                "検証に失敗しました"
                [ "code", box e.Code; "message", box e.Message ]
                runtime.Options.Observability

    /// 現在のVersionが参照するすべてのSSTableの全データブロックを検証する。
    /// 読み取り専用で、破損を検出しても修復はしない。
    /// 実行中はsnapshotのVersionをpinし、検証中にcompactionがファイルを削除しないようにする。
    let verify (runtime: SessionRuntime) =
        let started = System.Diagnostics.Stopwatch.StartNew()
        let result = verifySnapshot runtime
        observeVerify runtime started.Elapsed.TotalMilliseconds result
        result

    /// fsync失敗からの回復を試みる。
    let recoverDurability (runtime: SessionRuntime) =
        if SessionHelpers.isClosed runtime then
            SessionHelpers.closedError () |> err
        else
            runtime.Host.RecoverDurability()

    /// テーブル一覧を返す。
    let tableNames (runtime: SessionRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Local with
            | LocalSession.Open _ -> runtime.Host.Committed.Catalog.Tables |> List.map _.Name |> ret
            | LocalSession.Closed -> SessionHelpers.closedError () |> err)

    /// 結合順の戦略を指定して SELECTの計画だけを組み立てる
    /// （テスト・ベンチ用）。
    let internal prepareSelectWith (strategy: JoinOrderStrategy) (stmt: SelectStatement) (runtime: SessionRuntime) =
        EnginePlanCache.prepareSelectWith strategy stmt (ExecState.ofCommitted runtime.Host.Committed)

    /// SELECTの計画だけを組み立てる
    /// （テスト・ベンチ用）。
    let internal prepareSelect = prepareSelectWith JoinOrderStrategy.Dp
