// ===========================================================================
// RowDml — 行DMLの公開ファサード（主キー・索引走査）。
// 依存: RowDmlAccess / RowDmlIndex / RowDmlPrimary
// ===========================================================================

namespace RykDb.Core

/// DML — スキーマとtransactionを使う上位操作。
/// 1行の書き込みは「主キーへの1件 + 各索引への1件」。
/// これらは論理keyspaceが違うだけで物理的には同じLSMに入り、
/// 1回のWALバッチで原子的にcommitされる。
/// 削除は主キー + 全索引にtombstoneを書く
/// （書き漏らすと索引経由で消えた行が復活する）。
module internal RowDml =
    let tableSpace (schema: TableSchema) = RowDmlAccess.tableSpace schema

    let indexSpace (index: IndexSchema) = RowDmlAccess.indexSpace index

    let prepareIndexAccess (schema: TableSchema) = RowDmlAccess.prepareIndexAccess schema

    let indexAccessMasks (schema: TableSchema) (index: IndexSchema) (mask: bool array) =
        RowDmlAccess.indexAccessMasks schema index mask

    let getByPrimaryKeyBytesWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (key: byte array)
        (mask: bool array)
        (visible: uint64 option)
        (txn: Transaction)
        =
        RowDmlPrimary.getByPrimaryKeyBytesWithTxnMask store schema key mask visible txn

    let getByPrimaryKeyWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (key: SqlValue array)
        (mask: bool array)
        (visible: uint64 option)
        (txn: Transaction)
        =
        RowDmlPrimary.getByPrimaryKeyWithTxnMask store schema key mask visible txn

    let getManyByPrimaryKeyBytesWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (keys: byte array array)
        (mask: bool array)
        (visible: uint64 option)
        (txn: Transaction)
        =
        RowDmlPrimary.getManyByPrimaryKeyBytesWithTxnMask store schema keys mask visible txn

    let scanByPrimaryKeyMasked
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        =
        RowDmlPrimary.scanByPrimaryKeyMasked store schema limit mask visible

    let scanByPrimaryKeyWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        RowDmlPrimary.scanByPrimaryKeyWithTxnMask store schema limit mask visible scope txn

    let scanByPrimaryKeyRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        RowDmlPrimary.scanByPrimaryKeyRangeWithTxnMask store schema startKey endKey limit mask visible scope txn

    let scanByPrimaryKeyPrefixRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        RowDmlPrimary.scanByPrimaryKeyPrefixRangeWithTxnMask store schema startKey endKey limit mask visible scope txn

    let scanByPrimaryKeyDescWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        RowDmlPrimary.scanByPrimaryKeyDescWithTxnMask store schema lower upper limit mask visible scope txn

    let scanByPrimaryKeyPrefixWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (prefix: SqlValue array)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        RowDmlPrimary.scanByPrimaryKeyPrefixWithTxnMask store schema prefix limit mask visible scope txn

    let scanByIndexPrefixWithSlots
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (values: SqlValue array)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        RowDmlIndex.scanByIndexPrefixWithSlots store schema index values limit mask visible scope slots

    let scanByIndexPrefixWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (values: SqlValue array)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        RowDmlIndex.scanByIndexPrefixWithTxnMask store schema index values limit mask visible scope txn

    let scanByIndexRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        RowDmlIndex.scanByIndexRangeWithTxnMask store schema index lower upper limit mask visible scope txn

    let scanByIndexDescWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        RowDmlIndex.scanByIndexDescWithTxnMask store schema index lower upper limit mask visible scope txn
