// ===========================================================================
// Memtable — memtableのシグネチャ。
// 依存: Bytes / Cursor / DbError / Hashing / KeyOrder / Reader / SqlValue / ValueCodec / Writer
// ===========================================================================

namespace RykDb.Core

/// memtableの1エントリ。
type internal Entry =
    {
        /// 論理keyspaceの接頭辞を含む物理キー
        Key: byte array
        /// 書き込みの論理時計。大きいほど新しい
        SeqNo: SeqNo
        /// Someが値、Noneが削除tombstone
        Value: SqlValue array option
    }

module internal Entry =
    val put: byte array -> SeqNo -> SqlValue array -> Entry
    val delete: byte array -> SeqNo -> Entry
    val maxSeqNo: seq<Entry> -> SeqNo
    val compareKeys: Entry -> Entry -> int
    val encodeBatch: TxnId -> Entry array -> Result<byte array, DbError>
    val decodeBatch: byte array -> Result<TxnId * Entry array, DbError>

/// memtable（永続Treap）。
type internal Memtable

module internal Memtable =
    val Empty: Memtable
    val insert: Entry -> Memtable -> Memtable
    val apply: seq<Entry> -> Memtable -> Memtable
    val getVisible: byte array -> uint64 option -> Memtable -> Entry option
    val rangeScan: byte array -> int -> Memtable -> seq<Entry>
    val rangeScanDesc: byte array option -> byte array option -> int -> Memtable -> seq<Entry>
    val isEmpty: Memtable -> bool
    val count: Memtable -> int
    val approxBytes: Memtable -> int
