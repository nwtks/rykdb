// ===========================================================================
// RowStoreTypes — RowStoreの型とオプション。
// 依存: StorageEngineOpenOptions
// ===========================================================================

namespace RykDb.Core

/// RowStoreの開き方。
/// `BackgroundCompaction = false` は同期flush（background workerなし）。
type internal RowStoreOptions =
    {
        BackgroundCompaction: bool
        /// StorageEngineを開くときの設定。
        EngineOptions: StorageEngineOpenOptions
        /// テスト用: background compactionのストレージ操作を差し替える。
        CoordinatorStorageFactory: CoordinatorStorageFactory option
    }

module internal RowStoreOptions =
    /// 既定の設定（同期flush、メモリ上限なし）。
    let Default =
        {
            BackgroundCompaction = false
            EngineOptions = StorageEngineOpenOptions.Default
            CoordinatorStorageFactory = None
        }

    /// background compactionを有効にした設定。
    let Background =
        { Default with
            BackgroundCompaction = true
        }

/// 1本のLSMツリーと、その論理keyspaceを束ねたもの。
/// エンジンを差し替えられるので、テストではディスクに触れない実装を使える。
[<NoEquality; NoComparison>]
type internal RowStore =
    {
        Root: string
        Engine: IStorageEngine
        /// プロセス間ロックの寿命管理。
        /// メモリ上のテスト用storeはNone（ファイルを作らない）。
        Lock: ProcessLockLease option
        /// background compactionの共有状態。同期実装ではNone。
        Host: VersionCoordinator option
        /// DBごとのRootRuntimeとactive snapshot登録。
        Runtime: RootRuntime
    }

module internal RowStoreTypes =
    /// 論理keyspace名は物理キーの接頭辞で表すため、エンジンは常に1本。
    let ensure (store: RowStore) = ret store.Engine
