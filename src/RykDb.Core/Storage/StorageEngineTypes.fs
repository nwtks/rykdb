// ===========================================================================
// StorageEngineTypes — StorageEngineの型・オプション・操作面。
// 依存: CompactionOptions
// ===========================================================================

namespace RykDb.Core

/// 1つのDBが共有する実行時状態。
/// `StorageEngine` の不変コピー間で参照を共有し、DBの寿命と一緒に回収する。
type internal StorageRuntime(cacheBytes: int64) =
    /// flush / compaction / closeを直列化するgate。
    let gate = new System.Threading.SemaphoreSlim(1, 1)

    /// 直近のflush失敗を入れるセルのキー。
    let stateKey = "current"

    /// 直近のflush失敗（成功したらNone）。
    let lastFlushError =
        System.Collections.Concurrent.ConcurrentDictionary<string, DbError option>()

    do lastFlushError.[stateKey] <- None

    let cache = BlockCache cacheBytes

    member _.Gate = gate
    member _.Cache = cache

    /// 直近のflushの失敗（成功したらNone）。
    member _.LastFlushError
        with get () = lastFlushError.[stateKey]
        and set (value: DbError option) = lastFlushError.[stateKey] <- value

/// ストレージの診断値（memtable・WAL・検疫・キャッシュ）。取得はbest effort。
type internal StorageEngineDiagnostics =
    {
        MemtableBytes: int64
        MemtableLimitBytes: int64
        WalFileCount: int
        WalBytes: int64
        OrphanFileCount: int
        CacheHits: int64
        CacheMisses: int64
        CacheEvictions: int64
        CacheBytes: int64
        CacheCapacityBytes: int64
    }

/// 全SSTableのブロック検証結果。
type internal StorageVerifyStats =
    {
        FilesChecked: int
        BlocksChecked: int
        EntriesChecked: int64
    }

/// RowStoreが使うStorageEngineの操作面。
/// テストではメモリ実装に差し替えられる。
type internal IStorageEngine =
    /// 次に採番するSeqNo。
    abstract NextSeqNo: SeqNo
    /// エンジンが保存済み（またはメモリ上で保持）する最大SeqNo。
    abstract LastSeqNo: SeqNo
    /// 最古のactive snapshotのSeqNo（GC境界）。0は全版を残す。
    abstract ActiveSnapshot: uint64
    /// MANIFESTに反映済みの状態（background compactionが共有する）。
    abstract PublishedState: PublishedState
    /// 現在のWAL位置。メモリエンジンはNone。
    abstract WalState: WalState option
    /// 直近のflush失敗（成功したらNone）。
    abstract LastFlushError: DbError option
    /// ストレージの診断値（memtable・WAL・検疫・キャッシュ）。
    abstract Diagnostics: StorageEngineDiagnostics
    /// ファイル・ディレクトリ同期のバックエンド。
    abstract SyncBackend: IStorageSync
    /// background flushが有効か。
    abstract BackgroundFlushEnabled: bool

    /// WALを指定位置までfsyncする。WALを持たないengineはOk()を返す。
    abstract SyncWal: position: WalState -> Result<unit, DbError>
    /// すべてのSSTableの全データブロックを検証する。
    abstract Verify: unit -> Result<StorageVerifyStats, DbError>
    /// memtableを上限に関係なくflushする。空なら何もしない。
    /// 失敗時も採番済みファイル番号を反映したengineとエラーを返す。
    abstract FlushNow: allocateFileNumber: (unit -> FileNumber) -> Result<IStorageEngine * DbError option, DbError>

    /// 列マスクに従って必要な列だけ復号して1行を引く。
    abstract GetAtMasked: key: byte array -> mask: Mask -> visible: uint64 option -> Result<SstEntry option, DbError>

    /// 複数キーを列マスク付きで引く（結果は入力と同じ順序）。
    abstract GetManyMasked:
        keys: byte array array -> mask: Mask -> visible: uint64 option -> Result<SstEntry option array, DbError>

    /// 行の値が必要ないときは `needsValues = false`（値を作らず空の行を返す）。
    abstract ScanAtValues:
        startKey: byte array -> limit: int -> visible: uint64 option -> needsValues: bool -> Result<SstScan, DbError>

    /// 列マスクに従って必要な列だけ復号する。
    abstract ScanAtMasked:
        startKey: byte array -> limit: int -> mask: Mask -> visible: uint64 option -> Result<SstScan, DbError>

    /// 末尾（endKey以下）からキー降順で走査する。
    abstract ScanDescValues:
        startKey: byte array option ->
        endKey: byte array option ->
        limit: int ->
        visible: uint64 option ->
        needsValues: bool ->
            Result<SstScan, DbError>

    /// 末尾からキー降順で、列マスクに従って必要な列だけ復号する。
    abstract ScanDescMasked:
        startKey: byte array option ->
        endKey: byte array option ->
        limit: int ->
        mask: Mask ->
        visible: uint64 option ->
            Result<SstScan, DbError>

    /// WALへ追記してfsyncし、memtableへ反映する。
    abstract WriteBatch: entries: Entry array -> Result<IStorageEngine, DbError>
    /// WAL追記のみ行い、fsyncは呼び出し側に任せる。
    abstract WriteBatchDeferred: entries: Entry array -> Result<IStorageEngine, DbError>
    /// 次SeqNoだけを差し替えたengineを返す。
    abstract WithNextSeqNo: nextSeqNo: SeqNo -> IStorageEngine
    /// active snapshotだけを差し替えたengineを返す。
    abstract WithActiveSnapshot: snapshot: uint64 -> IStorageEngine
    /// coordinatorが公開したVersion / MANIFEST番号 / GC境界で差し替える。
    abstract WithHostState: state: PublishedState -> IStorageEngine
    /// 上限超過時はflushだけを行う（compactionはしない）。
    /// 戻り値のboolは「実際にflushしたか」。
    abstract FlushIfNeeded: allocateFileNumber: (unit -> FileNumber) -> Result<IStorageEngine * bool, DbError>
    /// 上限超過時にmemtableを凍結する（background flushが有効な場合だけ）。
    abstract FreezeIfNeeded: unit -> Result<IStorageEngine * FrozenMemtable option, DbError>
    /// memtableをflushしてWALをfsyncする。
    abstract Close: unit -> Result<unit, DbError>

/// StorageEngineを開くときの設定。
type internal StorageEngineOpenOptions =
    {
        /// memtableのメモリ上限（Noneは既定値）。
        MemLimitBytes: int option
        /// compactionの設定。
        Compaction: CompactionOptions
        /// compactionの入力をすぐ削除せず、起動時の検証後に回すか。
        DeferDeletes: bool
        /// SSTableのデータブロック圧縮方式。
        Compression: BlockCompression
        /// ブロックキャッシュの上限バイト数（0で無効）。
        BlockCacheBytes: int64
        /// ファイル・ディレクトリ同期のバックエンド。
        SyncBackend: IStorageSync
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
        /// 運用観測（background flush / compactionのメトリクスとログ）。
        Observability: Observability
        /// テスト用: 復旧のチェックポイントで呼ばれる（Noneなら何もしない）。
        RecoveryHook: (string -> unit) option
    }

[<RequireQualifiedAccess>]
module internal StorageEngineOpenOptions =
    /// 既定のストレージ起動オプション。
    let Default =
        {
            MemLimitBytes = None
            Compaction = CompactionOptions.Defaults
            DeferDeletes = true
            Compression = BlockCompression.Deflate
            BlockCacheBytes = 16L * 1024L * 1024L
            SyncBackend = BclStorageSync.Instance :> IStorageSync
            BackgroundFlush = false
            CompactionIntervalMs = 1000
            CompactionMaxBackoffMs = 30000
            CompactionBytesPerSecond = 0L
            L0SlowdownThreshold = 0
            L0StopThreshold = 0
            MaxFrozenCount = 8
            MaxFrozenBytes = 256L * 1024L * 1024L
            CompactionWorkers = 1
            Observability = Observability.Default
            RecoveryHook = None
        }

/// StorageEngineの不変状態。
/// すべての操作は新しい状態を返す。
type internal StorageEngine =
    {
        /// データベースのディレクトリ
        Dir: string
        /// 有効なmanifest番号
        /// （単位 `manifestNo`。SSTableのファイル番号とは取り違えない）。
        ManifestNumber: ManifestNumber
        /// 現在のLSM形状
        Version: Version
        /// 書き込み先memtable
        Mem: Memtable
        /// 現在のWAL
        Wal: WalState
        /// 次に採番するseqNo
        NextSeqNo: SeqNo
        /// 次に採番するtxnId
        NextTxnId: TxnId
        /// memtableのメモリ上限（超えたらflushする）
        MemLimitBytes: int
        /// compactionの入力をすぐ削除せず、起動時の検証後に回すか
        DeferDeletes: bool
        /// コンパクションの設定
        Compaction: CompactionOptions
        /// SSTableのデータブロック圧縮方式。
        Compression: BlockCompression
        /// ファイル・ディレクトリ同期のバックエンド。
        Sync: IStorageSync
        /// まだSSTableへ書き出していない凍結memtable（古い順）。
        Frozen: FrozenMemtable list
        /// 上限超過時にmemtableを凍結してbackground flushを任せるか。
        BackgroundFlush: bool
        /// 最古のactive snapshotのSeqNo。
        /// GCは「これより新しい版」と「これ以下の最新1版」を残す（CompactionGC.gcGroup）。
        /// 0は「全版を残す」。
        ActiveSnapshot: uint64
        /// DBごとの実行時状態（書き込みGate・キャッシュ）。
        Runtime: StorageRuntime
    }
