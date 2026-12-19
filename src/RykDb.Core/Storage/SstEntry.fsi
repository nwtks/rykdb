// ===========================================================================
// SstEntry — SSTableエントリのシグネチャ。
// 依存: Cursor / DbError / KeyOrder / SqlValue / ValueCodec / Writer
// ===========================================================================

namespace RykDb.Core


/// ブロック内の符号化された値の位置（削除タグ + 値本体）。
type internal RawSstValue

/// SSTableの1エントリ。
type internal SstEntry

module internal SstEntry =
    val make: byte array -> SeqNo -> SqlValue array option -> SstEntry
    val makeRaw: byte array -> SeqNo -> RawSstValue -> SstEntry
    val withKey: byte array -> SstEntry -> SstEntry
    val key: SstEntry -> byte array
    val seqNo: SstEntry -> SeqNo
    val value: SstEntry -> SqlValue array option
    val compare: SstEntry -> SstEntry -> int
    val isDelete: SstEntry -> bool
    val encodedValueLength: SstEntry -> int
    val writeValueTo: byte array -> int -> SstEntry -> Result<int, DbError>
    val decodeValue: byte array -> Result<SeqNo * SqlValue array option, DbError>
    val decodeValueAt: int -> Cursor -> Result<SeqNo * SqlValue array option * Cursor, DbError>
    val decodeSkippedValueAt: int -> Cursor -> Result<SeqNo * SqlValue array option * Cursor, DbError>

    val decodeMaskedValueAt:
        bool array -> bool -> int -> Cursor -> Result<SeqNo * SqlValue array option * Cursor, DbError>

    val decodeRawValueAt: int -> Cursor -> Result<SeqNo * RawSstValue * Cursor, DbError>
    val decoded: SstEntry -> Result<SqlValue array option, DbError>
    val approximateBytes: SstEntry -> int
