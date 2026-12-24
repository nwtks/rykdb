// ===========================================================================
// SessionOptions — 接続の結果上限・作業メモリ・永続化・compaction設定。
// 依存: BlockCompression / DbError / DurabilityMode / DurabilityProfile / MemoryBudget / StorageEngineOpenOptions / StorageSync
// ===========================================================================

namespace RykDb.Core

/// Sessionの結果上限と作業メモリ。
[<NoEquality; NoComparison>]
type SessionOptions =
    {
        /// 1回のExecuteで保持するSELECT行数の上限。
        /// `-1` で無制限（`-2` 以下はエラー）。
        MaxResultRows: int64
        /// 1回のExecuteで保持するSELECT行のメモリ概算上限。
        /// `-1` で無制限（`-2` 以下はエラー）。
        MaxResultBytes: int64
        /// JOIN / DISTINCT / GROUP BY / INが作業用に保持してよいメモリの概算上限（バイト）。
        /// 超えた分は一時ファイルへ退避する。`-1` で無制限（`-2` 以下はエラー）。
        WorkMemBytes: int64
        /// ORDER BYの受け皿（メモリ内で整列する上限）。
        /// 超えた分は一時ファイルのrunへ退避する。`-1` で無制限（`-2` 以下はエラー）。
        SortBufferBytes: int64
        /// 一時ファイルの置き場所（`None` はOSの一時ディレクトリ）。
        SpillDirectory: string option
        /// 相関サブクエリのdecorrelationを有効にする（診断・A/B用。既定はtrue）。
        Decorrelate: bool
        /// 実行中の文をキャンセルするトークン
        /// （SELECT・EXPLAIN ANALYZE・UPDATE / DELETEの候補走査・ANALYZEが対象）。
        /// `CancellationTokenSource.CancelAfter` と組み合わせるとタイムアウトになる。
        Cancel: System.Threading.CancellationToken
        /// ANALYZEの進捗（処理名, 処理済み行数）。
        OnAnalyzeProgress: (string * int64 -> unit) option
        /// 統計が古くなったテーブルを自動でANALYZEする変更行数の下限。
        /// 0で無効。行数の20%以上が変わった場合だけ対象にする。
        /// 自動ANALYZEは`SAMPLE 10000`で行い、失敗しても文自体は成功のままにする。
        AutoAnalyzeMinChanges: int64
        /// 明示transactionのsnapshotが古くなってよいcommit数の上限。
        /// 超えたtransactionの次の文は `CapacityError` になる。
        /// `-1` で無制限（`-2` 以下はエラー）。
        MaxSnapshotAge: int64
        /// autocommit DMLが競合したときに文全体を再試行する回数。
        /// 0で再試行しない。
        MaxAutoRetries: int
        /// DDLが実行中の書き込みtransactionを待つ時間（ミリ秒。既定5000）。
        /// 0で待たずに`ConflictError`、`-1`で無制限に待つ。
        DdlWaitTimeoutMs: int64
        /// commitの永続化モード（既定はFull）。
        DurabilityMode: DurabilityMode
        /// グループコミットのリーダーがfsync前に待つ時間（マイクロ秒。既定0）。
        CommitBatchDelayMicros: int
        /// SSTableのデータブロック圧縮方式（既定はDeflate）。
        BlockCompression: BlockCompression
        /// ブロックキャッシュの上限バイト数（0で無効。既定16MiB）。
        BlockCacheBytes: int64
        /// クラッシュ時の永続化保証レベル（既定はProcessCrash）。
        DurabilityProfile: DurabilityProfile
        /// 上限超過時にmemtableを凍結してbackground flushを任せるか。
        BackgroundFlush: bool
        /// compaction workerの定期起床間隔（ミリ秒。0で無効）。
        CompactionIntervalMs: int
        /// compaction失敗時の指数的backoffの上限（ミリ秒）。
        CompactionMaxBackoffMs: int
        /// compaction出力の平均レート上限（バイト/秒。0で無制限）。
        CompactionBytesPerSecond: int64
        /// L0ファイル数がこの値以上なら書き込みを待つ（0で無効）。
        L0SlowdownThreshold: int
        /// L0ファイル数がこの値以上なら書き込みを拒否する（0で無効）。
        L0StopThreshold: int
        /// 凍結memtable数の上限（0で無効）。
        MaxFrozenCount: int
        /// 凍結memtableの合計バイト上限（0で無効）。
        MaxFrozenBytes: int64
        /// 並列compactionのworker数（1で単一worker）。
        CompactionWorkers: int
        /// memtableのメモリ上限（バイト。既定64MiB、0以下はエラー）。
        MemLimitBytes: int
        /// L0のファイル数がこの数以上になったらL0 → L1のcompactionを行います。
        L0CompactionTrigger: int
        /// レベルごとの容量上限（バイト。L0..L6の7要素）。
        MaxLevelBytes: int64 array
        /// 出力SSTableファイルの目標バイト数（概算）。
        OutputFileTargetBytes: int64
        /// 1回のcompactionでseedとするファイル数の目安。
        MaxCompactionInputFiles: int
        /// 運用観測（メトリクスと構造化ログ）の設定。
        Observability: Observability
    }

    /// 既定値（結果100万行 / 256MiB、作業256MiB、ソート受け皿64MiB）。
    static member Default =
        {
            MaxResultRows = 1_000_000L
            MaxResultBytes = 256L * 1024L * 1024L
            WorkMemBytes = MemoryBudget.Default.Work
            SortBufferBytes = MemoryBudget.Default.Sort
            SpillDirectory = None
            Decorrelate = true
            Cancel = System.Threading.CancellationToken.None
            OnAnalyzeProgress = None
            AutoAnalyzeMinChanges = 1000L
            MaxSnapshotAge = -1L
            MaxAutoRetries = 5
            DdlWaitTimeoutMs = 5000L
            DurabilityMode = DurabilityMode.Full
            CommitBatchDelayMicros = 0
            BlockCompression = BlockCompression.Deflate
            BlockCacheBytes = 16L * 1024L * 1024L
            DurabilityProfile = DurabilityProfile.ProcessCrash
            BackgroundFlush = true
            CompactionIntervalMs = 1000
            CompactionMaxBackoffMs = 30000
            CompactionBytesPerSecond = 0L
            L0SlowdownThreshold = 0
            L0StopThreshold = 0
            MaxFrozenCount = 8
            MaxFrozenBytes = 256L * 1024L * 1024L
            CompactionWorkers = 1
            MemLimitBytes = 64 * 1024 * 1024
            L0CompactionTrigger = CompactionOptions.Defaults.L0CompactionTrigger
            MaxLevelBytes = CompactionOptions.Defaults.MaxLevelBytes
            OutputFileTargetBytes = CompactionOptions.Defaults.OutputFileTargetBytes
            MaxCompactionInputFiles = CompactionOptions.Defaults.MaxInputFiles
            Observability = Observability.Default
        }

module internal SessionOptions =
    /// 上限値が有効か検査する（`-1` 未満はエラー）。
    let validate (options: SessionOptions) =
        if options.MaxResultRows < -1L then
            DbError.capacity "MaxResultRowsは -1（無制限）以上でなければなりません" |> err
        elif options.MaxResultBytes < -1L then
            DbError.capacity "MaxResultBytesは -1（無制限）以上でなければなりません" |> err
        elif options.WorkMemBytes < -1L then
            DbError.capacity "WorkMemBytesは -1（無制限）以上でなければなりません" |> err
        elif options.SortBufferBytes < -1L then
            DbError.capacity "SortBufferBytesは -1（無制限）以上でなければなりません" |> err
        elif options.AutoAnalyzeMinChanges < 0L then
            DbError.capacity "AutoAnalyzeMinChangesは0以上でなければなりません" |> err
        elif options.MaxSnapshotAge < -1L then
            DbError.capacity "MaxSnapshotAgeは -1（無制限）以上でなければなりません" |> err
        elif options.MaxAutoRetries < 0 then
            DbError.capacity "MaxAutoRetriesは0以上でなければなりません" |> err
        elif options.DdlWaitTimeoutMs < -1L then
            DbError.capacity "DdlWaitTimeoutMsは -1（無制限）以上でなければなりません" |> err
        elif options.CommitBatchDelayMicros < 0 then
            DbError.capacity "CommitBatchDelayMicrosは0以上でなければなりません" |> err
        elif options.BlockCacheBytes < 0L then
            DbError.capacity "BlockCacheBytesは0以上でなければなりません" |> err
        elif options.CompactionIntervalMs < 0 then
            DbError.capacity "CompactionIntervalMsは0以上でなければなりません" |> err
        elif options.CompactionMaxBackoffMs < 0 then
            DbError.capacity "CompactionMaxBackoffMsは0以上でなければなりません" |> err
        elif options.CompactionBytesPerSecond < 0L then
            DbError.capacity "CompactionBytesPerSecondは0以上でなければなりません" |> err
        elif options.L0SlowdownThreshold < 0 then
            DbError.capacity "L0SlowdownThresholdは0以上でなければなりません" |> err
        elif options.L0StopThreshold < 0 then
            DbError.capacity "L0StopThresholdは0以上でなければなりません" |> err
        elif options.MaxFrozenCount < 0 then
            DbError.capacity "MaxFrozenCountは0以上でなければなりません" |> err
        elif options.MaxFrozenBytes < 0L then
            DbError.capacity "MaxFrozenBytesは0以上でなければなりません" |> err
        elif options.CompactionWorkers < 1 then
            DbError.capacity "CompactionWorkersは1以上でなければなりません" |> err
        elif options.MemLimitBytes <= 0 then
            DbError.capacity "MemLimitBytesは1以上でなければなりません" |> err
        elif options.L0CompactionTrigger < 1 then
            DbError.capacity "L0CompactionTriggerは1以上でなければなりません" |> err
        elif options.MaxLevelBytes.Length <> Levels.Count then
            DbError.capacity (sprintf "MaxLevelBytesは%d要素でなければなりません" Levels.Count) |> err
        elif options.MaxLevelBytes |> Array.exists (fun n -> n < 0L) then
            DbError.capacity "MaxLevelBytesは0以上でなければなりません" |> err
        elif options.OutputFileTargetBytes <= 0L then
            DbError.capacity "OutputFileTargetBytesは1以上でなければなりません" |> err
        elif options.MaxCompactionInputFiles < 1 then
            DbError.capacity "MaxCompactionInputFilesは1以上でなければなりません" |> err
        elif
            match options.DurabilityProfile with
            | DurabilityProfile.PowerLoss sync -> not sync.SupportsDirectorySync
            | DurabilityProfile.ProcessCrash -> false
        then
            DbError.typeError "DurabilityProfile.PowerLossにはディレクトリ同期対応のバックエンドが必要です" |> err
        else
            ret ()

    /// SessionOptionsからStorageEngineの起動設定を作る。
    let engineOptionsOf (options: SessionOptions) =
        { StorageEngineOpenOptions.Default with
            MemLimitBytes = Some options.MemLimitBytes
            Compaction =
                { CompactionOptions.Defaults with
                    MaxLevelBytes = options.MaxLevelBytes
                    L0CompactionTrigger = options.L0CompactionTrigger
                    MaxInputFiles = options.MaxCompactionInputFiles
                    OutputFileTargetBytes = options.OutputFileTargetBytes
                }
            Compression = options.BlockCompression
            BlockCacheBytes = options.BlockCacheBytes
            SyncBackend = DurabilityProfile.syncOf options.DurabilityProfile
            BackgroundFlush = options.BackgroundFlush
            CompactionIntervalMs = options.CompactionIntervalMs
            CompactionMaxBackoffMs = options.CompactionMaxBackoffMs
            CompactionBytesPerSecond = options.CompactionBytesPerSecond
            L0SlowdownThreshold = options.L0SlowdownThreshold
            L0StopThreshold = options.L0StopThreshold
            MaxFrozenCount = options.MaxFrozenCount
            MaxFrozenBytes = options.MaxFrozenBytes
            CompactionWorkers = options.CompactionWorkers
            Observability = options.Observability
        }
