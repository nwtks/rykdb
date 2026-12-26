// ===========================================================================
// Memtable — memtableのシグネチャ。
// 依存: Bytes / Cursor / DbError / Hashing / KeyOrder / LoadedRow / Reader / SqlValue / ValueCodec / Writer
// ===========================================================================

namespace RykDb.Core

/// memtableの1エントリ。
type internal Entry =
    {
        /// 論理keyspaceの接頭辞を含む物理キー
        Key: byte array
        /// 書き込みの論理時計。大きいほど新しい
        SeqNo: SeqNo
        /// ValueSomeが値、ValueNoneが削除tombstone
        Value: SqlValue array voption
    }

module internal Entry =
    val put: byte array -> SeqNo -> SqlValue array -> Entry
    val delete: byte array -> SeqNo -> Entry
    val maxSeqNo: seq<Entry> -> SeqNo
    val encodeBatch: TxnId -> Entry array -> Result<byte array, DbError>
    val decodeBatch: byte array -> Result<TxnId * Entry array, DbError>

/// memtable（永続Treap）。
type internal Memtable

/// memtable走査の状態（`.fsi` で表現を隠す）。
type internal MemScanState

/// memtable走査の1ステップ（割当なしの構造体）。
[<Struct; NoEquality; NoComparison>]
type internal MemScanStep =
    | MemScanDone
    | MemScanEntry of entry: Entry * next: MemScanState

module internal Memtable =
    val Empty: Memtable
    val insert: Entry -> Memtable -> Memtable
    val apply: seq<Entry> -> Memtable -> Memtable
    val getVisible: byte array -> uint64 option -> Memtable -> Entry option
    val rangeScan: byte array -> int -> Memtable -> seq<Entry>
    val rangeScanDesc: byte array option -> byte array option -> int -> Memtable -> seq<Entry>
    val startRangeScan: byte array -> int -> Mask option -> Memtable -> MemScanState
    val startRangeScanDesc: byte array option -> byte array option -> int -> Mask option -> Memtable -> MemScanState
    val nextRangeScan: MemScanState -> MemScanStep
    val isEmpty: Memtable -> bool
    val count: Memtable -> int
    val approxBytes: Memtable -> int
