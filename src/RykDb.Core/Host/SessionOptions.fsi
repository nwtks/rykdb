// ===========================================================================
// SessionOptions — 接続の結果上限・作業メモリ・永続化・compaction設定のシグネチャ。
// 依存: BlockCompression / DbError / DurabilityMode / DurabilityProfile / MemoryBudget / StorageEngineOpenOptions / StorageSync
// ===========================================================================

namespace RykDb.Core

/// Sessionの結果上限と作業メモリ。
[<NoEquality; NoComparison>]
type SessionOptions =
    {
        /// 1回のExecuteで保持するSELECT行数の上限。
        MaxResultRows: int64
        /// 1回のExecuteで保持するSELECT行のメモリ概算上限。
        MaxResultBytes: int64
        /// JOIN / DISTINCT / GROUP BY / INが作業用に保持してよいメモリの概算上限（バイト）。
        WorkMemBytes: int64
        /// ORDER BYの受け皿（メモリ内で整列する上限）。
        SortBufferBytes: int64
        /// 一時ファイルの置き場所（`None` はOSの一時ディレクトリ）。
        SpillDirectory: string option
        /// 相関サブクエリのdecorrelationを有効にする。
        Decorrelate: bool
        /// 実行中の文をキャンセルするトークン。
        Cancel: System.Threading.CancellationToken
        /// ANALYZEの進捗（処理名, 処理済み行数）。
        OnAnalyzeProgress: (string * int64 -> unit) option
        /// 統計が古くなったテーブルを自動でANALYZEする変更行数の下限。
        AutoAnalyzeMinChanges: int64
        /// 明示transactionのsnapshotが古くなってよいcommit数の上限。
        MaxSnapshotAge: int64
        /// autocommit DMLが競合したときに文全体を再試行する回数。
        MaxAutoRetries: int
        /// DDLが実行中の書き込みtransactionを待つ時間（ミリ秒）。
        DdlWaitTimeoutMs: int64
        /// commitの永続化モード。
        DurabilityMode: DurabilityMode
        /// グループコミットのリーダーがfsync前に待つ時間（マイクロ秒）。
        CommitBatchDelayMicros: int
        /// SSTableのデータブロック圧縮方式。
        BlockCompression: BlockCompression
        /// ブロックキャッシュの上限バイト数。
        BlockCacheBytes: int64
        /// クラッシュ時の永続化保証レベル。
        DurabilityProfile: DurabilityProfile
        /// 上限超過時にmemtableを凍結してbackground flushを任せるか。
        BackgroundFlush: bool
        /// compaction workerの定期起床間隔（ミリ秒。0で無効）。
        CompactionIntervalMs: int
        /// compaction失敗時の指数的backoffの上限（ミリ秒）。
        CompactionMaxBackoffMs: int
        /// compaction出力の平均レート上限（バイト/秒）。
        CompactionBytesPerSecond: int64
        /// L0ファイル数がこの値以上なら書き込みを待つ。
        L0SlowdownThreshold: int
        /// L0ファイル数がこの値以上なら書き込みを拒否する。
        L0StopThreshold: int
        /// 凍結memtable数の上限。
        MaxFrozenCount: int
        /// 凍結memtableの合計バイト上限。
        MaxFrozenBytes: int64
        /// 並列compactionのworker数。
        CompactionWorkers: int
        /// 運用観測（メトリクスと構造化ログ）の設定。
        Observability: Observability
    }

    /// 既定値（結果100万行 / 256MiB、作業256MiB、ソート受け皿64MiB）。
    static member Default: SessionOptions

module internal SessionOptions =
    /// 上限値が有効か検査する（`-1` 未満はエラー）。
    val validate: options: SessionOptions -> Result<unit, DbError>
    /// SessionOptionsからStorageEngineの起動設定を作る。
    val engineOptionsOf: options: SessionOptions -> StorageEngineOpenOptions
