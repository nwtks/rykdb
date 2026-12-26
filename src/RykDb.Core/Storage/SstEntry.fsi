// ===========================================================================
// SstEntry — SSTableエントリのシグネチャ。
// 依存: Cursor / DbError / KeyOrder / SqlValue / ValueCodec / Writer
// ===========================================================================

namespace RykDb.Core


/// SSTableブロック内の値タグ。
module internal SstValueTag =
    [<Literal>]
    val Tombstone: byte = 0uy

    [<Literal>]
    val Value: byte = 1uy

    [<Literal>]
    val TagBytes: int = 1

/// ブロック内の符号化された値の位置（削除タグ + 値本体）。
type internal RawSstValue

/// SSTableの1エントリ。
type internal SstEntry

module internal SstEntry =
    val make: byte array -> SeqNo -> SqlValue array voption -> SstEntry
    val makeRaw: byte array -> SeqNo -> RawSstValue -> SstEntry
    val withKey: byte array -> SstEntry -> SstEntry
    val key: SstEntry -> byte array
    val seqNo: SstEntry -> SeqNo
    val value: SstEntry -> SqlValue array voption
    val compare: SstEntry -> SstEntry -> int
    val isDelete: SstEntry -> bool
    val encodedValueLength: SstEntry -> int
    val writeValueTo: byte array -> int -> SstEntry -> Result<int, DbError>
    val emptyValueOption: SqlValue array voption
    val decodeValueAt: int -> Cursor -> Result<SeqNo * SqlValue array voption * Cursor, DbError>
    val decodeSkippedValueAt: int -> Cursor -> Result<SeqNo * SqlValue array voption * Cursor, DbError>
    val decodeMaskedValueAt: Mask -> bool -> int -> Cursor -> Result<SeqNo * SqlValue array voption * Cursor, DbError>
    val decodeRawValueAt: int -> Cursor -> Result<SeqNo * RawSstValue * Cursor, DbError>
    val approximateBytes: SstEntry -> int
