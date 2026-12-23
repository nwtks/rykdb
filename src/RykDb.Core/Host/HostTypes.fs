// ===========================================================================
// HostTypes — 接続ホストのライフサイクル・commit結果・診断型。
// 依存: DbError / Memtable / RowStore / SeqNo / StatementResult / TxnState / WalState / Committed
// ===========================================================================

namespace RykDb.Core

/// `DatabaseHost` のライフサイクル。
/// <remarks>
/// `Closed` は終端で、`Close` を実行するときに最後のstateを読めるよう `Committed` を保持する。
/// 「閉じたか」と確定状態を別々のmutableにすると、Close後のpublishを作れてしまう。
/// </remarks>
[<RequireQualifiedAccess>]
type internal HostLifecycle =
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
type internal DdlWaitStep =
    | Done
    | Closed
    | Timeout
    | Wait

/// Group commitの1要求の結果。
type internal CommitReply =
    {
        Outcome: CommitOutcome
        Result: StatementResult
        Position: WalState option
    }

/// Group commit待ちの要求。
type internal CommitRequest =
    {
        Local: TxnState
        Completion: System.Threading.Tasks.TaskCompletionSource<Result<CommitReply, DbError>>
    }

/// Group commitで書き込む準備ができた1transaction。
type internal PreparedCommit =
    {
        Request: CommitRequest
        Local: TxnState
        Batches: (string * Entry array) list
        CommitSeq: SeqNo
        Snapshot: uint64
    }

/// Group commitの台帳。
type internal CommitBatchPlan =
    {
        Current: Committed
        CommittedRequests: PreparedCommit list
        RolledBackRequests: (CommitRequest * DbError) list
        FailedRequests: (CommitRequest * DbError) list
    }

/// Group commitの書き込み結果。
type internal CommitBatchOutcome =
    | CommitBatchWritten of CommitBatchPlan * RowStore * WalState option
    | CommitBatchFailed of CommitBatchPlan * DbError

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

/// 診断スナップショット（トランザクション診断とストレージ診断を1つの取得時刻でまとめたもの）。
/// <remarks>
/// `CapturedAtUtc` は取得開始時刻（UTC）。
/// `Transaction` と `Storage` は同じ `Committed` から取得するため、
/// 取得中にcommitが入っても世代は混ざらない（カウンタは取得順のbest effort）。
/// </remarks>
type DiagnosticsSnapshot =
    {
        /// 取得開始時刻（UTC）。
        CapturedAtUtc: System.DateTimeOffset
        /// トランザクション診断。
        Transaction: TransactionDiagnostics
        /// ストレージ診断。
        Storage: StorageDiagnostics
        /// 進行中の読み取りsnapshot数（`AcquireReadSnapshot` のlease数）。
        ActiveReaders: int
        /// DBディレクトリの合計バイト数（SSTable + WAL + MANIFEST + その他、best effort）。
        DiskBytes: int64
        /// 直近のflush成功時刻（UTC。成功したことが無ければ `None`）。
        LastFlushSucceededAtUtc: System.DateTimeOffset option
        /// 直近のcompaction成功時刻（UTC。成功したことが無ければ `None`）。
        LastCompactionSucceededAtUtc: System.DateTimeOffset option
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
