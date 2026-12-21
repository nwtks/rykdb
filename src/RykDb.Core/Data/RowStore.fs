// ===========================================================================
// RowStore — テーブル・索引・カタログを1本のLSMツリーへ載せる層。
//
//   論理keyspace: "t:<table>" / "i:<index>" / "__catalog__"
//   物理キー     : [varint(keyspaceのUTF-8長)][keyspace][論理キー]
//
// keyspaceはキーの前方一致する接頭辞で分離する。
// 別keyspaceのキーが混ざらないよう、走査は接頭辞の境界で停止し、返すキーから接頭辞を外す。
// 行は列順のSqlValue配列。保存時ValueCodecでバイト列に変換する。
// 依存: RowStoreOpen / RowStoreScan / RowStoreTypes / RowStoreWrite
// ===========================================================================

namespace RykDb.Core

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module internal RowStore =
    /// 論理keyspace名は物理キーの接頭辞で表すため、エンジンは常に1本。
    let ensure (store: RowStore) = RowStoreTypes.ensure store

    let lastSeqNo (store: RowStore) = RowStoreWrite.lastSeqNo store

    let flushNow (store: RowStore) = RowStoreWrite.flushNow store

    let writeBatchesWithCommitSeqWith
        (lastCommitSeqNo: uint64)
        (deferDurability: bool)
        (activeSnapshot: uint64)
        (batches: (string * Entry array) list)
        (store: RowStore)
        =
        RowStoreWrite.writeBatchesWithCommitSeqWith lastCommitSeqNo deferDurability activeSnapshot batches store

    let writeBatchesWithSnapshotWith
        (deferDurability: bool)
        (activeSnapshot: uint64)
        (batches: (string * Entry array) list)
        (store: RowStore)
        =
        RowStoreWrite.writeBatchesWithSnapshotWith deferDurability activeSnapshot batches store

    let prepareCommitToStore
        (root: string)
        (registration: ActiveRegistration option)
        (mgr: TransactionManager)
        (txn: Transaction)
        (store: RowStore)
        =
        RowStoreWrite.prepareCommitToStore root registration mgr txn store

    let commitToStoreWith
        (deferDurability: bool)
        (root: string)
        (registration: ActiveRegistration option)
        (mgr: TransactionManager)
        (txn: Transaction)
        (store: RowStore)
        =
        RowStoreWrite.commitToStoreWith deferDurability root registration mgr txn store

    let acquireSnapshot (store: RowStore) = RowStoreScan.acquireSnapshot store

    let getAtMasked (keyspace: string) (key: byte array) (mask: Mask) (visible: uint64 option) (store: RowStore) =
        RowStoreScan.getAtMasked keyspace key mask visible store

    let getManyAtMasked
        (keyspace: string)
        (keys: byte array array)
        (mask: Mask)
        (visible: uint64 option)
        (store: RowStore)
        =
        RowStoreScan.getManyAtMasked keyspace keys mask visible store

    let scanAtRawMasked
        (keyspace: string)
        (startKey: byte array)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (store: RowStore)
        =
        RowStoreScan.scanAtRawMasked keyspace startKey limit mask visible scope store

    let scanAtRawMaskedUnstripped
        (keyspace: string)
        (startKey: byte array)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (store: RowStore)
        =
        RowStoreScan.scanAtRawMaskedUnstripped keyspace startKey limit mask visible scope store

    let scanAtRawMaskedDesc
        (keyspace: string)
        (startKey: SqlValue array option)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (store: RowStore)
        =
        RowStoreScan.scanAtRawMaskedDesc keyspace startKey endKey limit mask visible scope store

    let scan (keyspace: string) (startKey: byte array) (limit: int) (store: RowStore) =
        RowStoreScan.scan keyspace startKey limit store

    let scanKeys (keyspace: string) (startKey: byte array) (limit: int) (store: RowStore) =
        RowStoreScan.scanKeys keyspace startKey limit store

    let clearKeyspaceChunks (mgr: TransactionManager) (space: string) (store: RowStore) =
        RowStoreScan.clearKeyspaceChunks mgr space store

    let openStore (root: string) = RowStoreOpen.openStore root

    let openStoreWithBackgroundOptions (options: RowStoreOptions) (root: string) =
        RowStoreOpen.openStoreWithBackgroundOptions options root

    let internal openStoreTakingOver (root: string) = RowStoreOpen.openStoreTakingOver root

    let startBackground (store: RowStore) = RowStoreOpen.startBackground store

    let internal openStoreWithOptions (options: RowStoreOptions) (root: string) =
        RowStoreOpen.openStoreWithOptions options root

    let close (store: RowStore) = RowStoreOpen.close store
