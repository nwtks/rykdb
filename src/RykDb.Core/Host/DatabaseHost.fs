// ===========================================================================
// DatabaseHost — 接続ホストのクラス殻と公開メンバの委譲。
// 依存: HostRuntime / HostTypes / HostSnapshot / HostCommit / HostDdl / HostMaintenance / Backup / Catalog / DropCleanupRecovery / RowStore / RowStoreOptions
// ===========================================================================

namespace RykDb.Core

/// 同一DBを共有する複数の `Session`（接続）のコミット状態。
type internal DatabaseHost
    (
        root: string,
        state: Committed,
        ?commitDurability: CommitDurability,
        ?durabilityMode: DurabilityMode,
        ?commitBatchDelayMicros: int,
        ?observability: Observability
    ) =
    let runtime =
        HostRuntime.create root state commitDurability durabilityMode commitBatchDelayMicros observability

    /// 現在のcommitted state（Close後は最後のstate）。
    member _.Committed = HostRuntime.committed runtime

    /// 閉じているか。
    member _.IsClosed = HostRuntime.isClosed runtime

    /// 永続化（WALのfsync）の失敗。失敗後は全接続がエラーを返す。
    member _.DurabilityFailure = HostRuntime.durabilityFailure runtime

    /// DDLが待機中または実行中か。
    member _.DdlPending = HostRuntime.ddlPending runtime

    /// 診断用カウンタ（読み取りsnapshotの再取得回数）。
    member _.SnapshotRetryCount = System.Threading.Volatile.Read(&runtime.SnapshotRetries)

    /// 診断用カウンタ（commitの適用回数）。
    member _.CommitCount = System.Threading.Volatile.Read(&runtime.CommitCount)

    /// 診断用カウンタ（競合によるcommit失敗回数）。
    member _.CommitConflictCount =
        System.Threading.Volatile.Read(&runtime.CommitConflictCount)

    /// 診断用カウンタ（commitバッチ回数）。
    member _.CommitBatches = System.Threading.Volatile.Read(&runtime.CommitBatches)

    /// 診断用カウンタ（最大commitバッチサイズ）。
    member _.MaxCommitBatchSize =
        System.Threading.Volatile.Read(&runtime.MaxCommitBatchSize)

    /// 診断用カウンタ（DDLが書き込みtransactionを待った回数）。
    member _.DdlWaitCount = System.Threading.Volatile.Read(&runtime.DdlWaitCount)

    /// 進行中の読み取りsnapshot数。
    member _.ActiveReaders = lock runtime.StateGate (fun () -> runtime.Readers)

    /// 直近のflush成功時刻（UTC。成功したことが無ければ `None`）。
    member _.LastFlushSucceededAtUtc =
        let ticks = System.Threading.Volatile.Read(&runtime.LastFlushSucceededTicks)

        if ticks = 0L then
            None
        else
            Some(System.DateTimeOffset(ticks, System.TimeSpan.Zero))

    /// 直近のcompaction成功時刻（UTC。成功したことが無ければ `None`）。
    member _.LastCompactionSucceededAtUtc =
        let ticks = System.Threading.Volatile.Read(&runtime.LastCompactionSucceededTicks)

        if ticks = 0L then
            None
        else
            Some(System.DateTimeOffset(ticks, System.TimeSpan.Zero))

    /// flush成功を診断へ記録する（内部用）。
    member internal _.RecordFlushSucceeded() =
        System.Threading.Interlocked.Exchange(&runtime.LastFlushSucceededTicks, System.DateTimeOffset.UtcNow.Ticks)
        |> ignore

    /// compaction成功を診断へ記録する（内部用）。
    member internal _.RecordCompactionSucceeded() =
        System.Threading.Interlocked.Exchange(&runtime.LastCompactionSucceededTicks, System.DateTimeOffset.UtcNow.Ticks)
        |> ignore

    /// fsyncの失敗を回復する。
    /// 最後に失敗したWAL位置を同じ手順で同期し直す。
    /// 成功すると以後の書き込みが再び受け付けられる。
    /// Close後はエラー。
    member _.RecoverDurability() =
        HostMaintenance.recoverDurability runtime

    /// 読み取り用のcommitted stateとVersion全ファイルのpinを1回で返す。
    /// 返したleaseをDisposeするまでGCから守る。
    member _.AcquireReadSnapshotWith(?beforePin: unit -> unit) = HostSnapshot.acquire beforePin runtime

    /// 明示transactionの中の文（SELECT / DML）を、ホストの `WriteGate` を取らずに実行する。
    member _.ExecuteLocalWithPlanCache
        (local: TxnState)
        (limits: ResultLimits)
        (stmt: Statement)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan> option)
        =
        HostSnapshot.executeLocalWithPlanCache local limits stmt cache runtime

    /// transaction以外の文（SELECT / DML / DDL）を実行する。
    member _.ExecuteNonTransaction (local: TxnState) (limits: ResultLimits) (stmt: Statement) =
        HostCommit.executeNonTransaction local limits stmt runtime

    /// 確定済みmemtableを強制的にSSTableへflushする。
    /// 接続ローカルの未commit transactionは変更しない。
    /// flush失敗は `LastFlushError` に残し、呼び出し側へエラーを返す。
    member _.Flush() = HostMaintenance.flush runtime

    /// VACUUM: flushし、閾値に関係なく全レベルを強制compactionする。
    /// 接続ローカルの未commit transactionは変更しない。
    member _.Vacuum() = HostMaintenance.vacuum runtime

    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    /// 保守gate中にflushし、VersionをpinしてからSSTableをコピーする。
    member _.BackupTo(targetDir: string) =
        HostMaintenance.backupTo targetDir runtime

    /// DDLを待機バリア付きで実行する。
    member _.ExecuteDdl (local: TxnState) (limits: ResultLimits) (stmt: Statement) (timeoutMs: int64) =
        HostDdl.executeDdl local limits stmt timeoutMs runtime

    /// ANALYZEを二相で実行する。
    member _.Analyze (local: TxnState) (limits: ResultLimits) (table: string option) (sample: int option) =
        HostDdl.analyze local limits table sample runtime

    /// 明示transactionを始める（接続ローカルの状態を返す）。
    /// 既にtransaction中なら何もしない。
    /// DDLの待機・実行中は新しい書き込みtransactionの開始を拒否する。
    member _.Begin(local: TxnState, readOnly: bool, isolation: IsolationLevel) =
        HostCommit.beginTxn local readOnly isolation runtime

    /// 暗黙transaction（autocommit DML）を始める。
    /// カタログは確定状態のものをそのまま使う（DBからの読み直しは行わない）。
    /// DDLの待機・実行中は拒否する。
    member _.BeginImplicit(local: TxnState) = HostCommit.beginImplicit local runtime

    /// COMMIT。
    /// 接続のtransactionを共有のManagerで確定する。
    member _.Commit(local: TxnState) = HostCommit.commit local runtime

    /// ROLLBACK。
    /// 接続のtransactionを捨てる。
    member _.Rollback(local: TxnState) = HostCommit.rollback local runtime

    /// DB全体を閉じる
    /// （memtableをflushし、WALを削除し、プロセスロックを解放する）。
    member _.Close() = HostMaintenance.close runtime

module internal DatabaseHost =
    /// ストアの現在のseqNoでTransactionManagerを初期化する。
    let private seedManagerAt (store: RowStore) (mgr: TransactionManager) =
        let lastSeq = RowStoreWrite.lastSeqNo store

        { mgr with
            LastCommitSeqNo = lastSeq
            NextSeqNo = lastSeq + 1UL
        }

    /// DROP後始末を試み、失敗したら元のストアとmanagerを使う。
    let private recoverStore (seeded: TransactionManager) (store: RowStore) (catalog: Catalog) =
        match DropCleanupRecovery.recover seeded store catalog with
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
        (observability: Observability option)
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
            ?commitBatchDelayMicros = Some commitBatchDelayMicros,
            ?observability = observability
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
        (observability: Observability option)
        =
        match CatalogStore.load store with
        | Ok catalog ->
            let seeded = seedManagerAt store (TransactionManager.create ())
            let store, mgr = recoverStore seeded store catalog
            let manager = seedManagerAt store mgr
            RowStoreOpen.startBackground store

            constructHost
                root
                store
                catalog
                manager
                commitDurability
                durabilityMode
                commitBatchDelayMicros
                observability
            |> ret
        | Error e ->
            RowStoreOpen.close store |> ignore
            err e

    /// background compactionを有効にして開く（永続化設定とエンジン設定を指定）。
    /// 同じrootはプロセス内で1つしか開けない。
    let openWithBackgroundWithOptions
        (root: string)
        (commitDurability: CommitDurability option)
        (durabilityMode: DurabilityMode)
        (commitBatchDelayMicros: int)
        (engineOptions: StorageEngineOpenOptions)
        (observability: Observability option)
        =
        result {
            let storeOptions =
                { RowStoreOptions.Background with
                    EngineOptions = engineOptions
                }

            let! store = RowStoreOpen.openStoreWithBackgroundOptions storeOptions root
            return! openWithStoreWith root store commitDurability durabilityMode commitBatchDelayMicros observability
        }

    /// 与えたストアでDBを開く（既定の永続化設定）。
    /// （テスト・ベンチ用）。
    let internal openWithStore (root: string) (store: RowStore) (commitDurability: CommitDurability option) =
        openWithStoreWith root store commitDurability DurabilityMode.Full 0 None

    /// background compactionを無効にして、指定したエンジン設定で開く。
    /// （テスト・ベンチ用）。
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

            let! store = RowStoreOpen.openStoreWithBackgroundOptions storeOptions root
            return! openWithStore root store commitDurability
        }
