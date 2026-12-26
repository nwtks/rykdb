// ===========================================================================
// DatabaseHost — 接続ホストのクラス殻と公開メンバの委譲。
// 依存: HostRuntime / HostTypes / HostSnapshot / HostCommit / HostDdl / HostMaintenance / Backup / Catalog / DropCleanupRecovery / RowStore / RowStoreOptions
// ===========================================================================

namespace RykDb.Core

/// 同一DBを共有する複数の `Session`（接続）のコミット状態。
/// <remarks>
/// 1つの `RowStore` と `TransactionManager` を全接続で共有し、
/// 各 `Session` は自分だけのtransactionを持つ。
/// - 確定状態（`Committed`）はここが唯一の持ち主。
/// - COMMITは`CommitQueue`で待機し、leaderが最大`CommitGroupMax`件をまとめて`CommitGate`と`ManagerGate`で適用する。
/// - BEGIN / ROLLBACKは`ManagerGate`、DDL / Close / Backup / Flushは`WriteGate`と`CommitGate`で直列化する。
/// - 明示transaction内のSELECT / DMLと暗黙DMLの文実行は、いずれのgateも取らない。
/// - 読み取りはgateを取らず、`StateGate`でsnapshot登録してからVersion pinを取る。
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

    /// fsyncの失敗を回復する（最後に失敗したWAL位置を同じ手順で同期し直す）。
    /// 成功すると以後の書き込みが再び受け付けられる。Close後はエラー。
    member _.RecoverDurability() =
        HostMaintenance.recoverDurability runtime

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
    member _.AcquireReadSnapshotWith(?beforePin: unit -> unit) = HostSnapshot.acquire beforePin runtime

    /// 明示transactionの中の文（SELECT / DML）を、ホストの `WriteGate` を取らずに実行する。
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
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, EnginePlanCache.CachedSelectPlan> option)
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
    /// <remarks>
    /// - `timeoutMs = 0` なら、書き込みtransactionが残っているときは待たずに`ConflictError`。
    /// - 正なら、残っている書き込みtransactionが終わるまで最大`timeoutMs`ミリ秒待つ。
    /// - 負なら、キャンセルされるまで待つ。
    /// 待機はホストの`WriteGate`を取る前に行う（書き込みtransactionのcommitを止めないため）。
    /// `DdlPending`中は新しい書き込みtransactionの開始を拒否し、既存transactionのdrain後に
    /// `WriteGate`を取ってDDLを実行する。
    /// </remarks>
    member _.ExecuteDdl (local: TxnState) (limits: ResultLimits) (stmt: Statement) (timeoutMs: int64) =
        HostDdl.executeDdl local limits stmt timeoutMs runtime

    /// ANALYZEを二相で実行する。
    /// <remarks>
    /// 1. 読み取りsnapshot上で統計を収集する（ホストの `WriteGate` を取らない）。
    ///    書き込みとDDLは並行できる。
    /// 2. 最新のカタログへ統計を適用する（短い `WriteGate`）。
    ///    収集の間にテーブルが消えた、または列が変わった統計は適用しない。
    /// </remarks>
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
    member _.Commit(local: TxnState) = HostCommit.commit local runtime

    /// ROLLBACK。
    /// 接続のtransactionを捨てる。
    /// <remarks>
    /// transactionが無い場合は何もしない（成功）。
    /// COMMITの競合で自動rollback済みでも、後始末のROLLBACKを失敗させない。
    /// </remarks>
    member _.Rollback(local: TxnState) = HostCommit.rollback local runtime

    /// DB全体を閉じる
    /// （memtableをflushし、WALを削除し、プロセスロックを解放する）。
    /// <remarks>
    /// 他接続の読み取りが終わるまで待ってからストアを閉じる
    /// （閉じたストアを読み続けると、走査中のSSTableが消え得る）。
    /// 残っているtransactionはmanagerから外してから閉じる
    /// （正常経路では `Session.Close` が先にrollbackしている）。
    /// </remarks>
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
        | Error e ->
            RowStoreOpen.close store |> ignore
            err e
        | Ok catalog ->
            let seeded = seedManagerAt store (TransactionManager.create ())
            let store, mgr = recoverStore store catalog seeded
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
    let internal openWithStore (root: string) (store: RowStore) (commitDurability: CommitDurability option) =
        openWithStoreWith root store commitDurability DurabilityMode.Full 0 None

    /// background compactionを無効にして、指定したエンジン設定で開く（同期flush）。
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
