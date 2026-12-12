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

/// SSTableの遅延走査（one-shot）。
[<Sealed>]
type internal SstScan =
    interface System.IDisposable

module internal SstScan =
    val Empty: SstScan
    val ofStep: (unit -> Result<(SstEntry * SstScan) option, DbError>) -> SstScan
    val ofStepWithClose: (unit -> Result<(SstEntry * SstScan) option, DbError>) -> (unit -> unit) -> SstScan

    val ofArray:
        SstEntry array ->
        int ->
        int ->
        int ->
        (int -> Result<(SstEntry * SstScan) option, DbError>) ->
        (unit -> unit) ->
            SstScan

    val ofState<'s> : 's -> ('s -> Result<(SstEntry * SstScan) option, DbError>) -> ('s -> unit) -> SstScan
    val ofFilter: (SstEntry -> bool) -> SstScan -> SstScan
    val ofScoped: obj -> ScanScope -> SstScan -> SstScan
    val next: SstScan -> Result<(SstEntry * SstScan) option, DbError>
    val dispose: SstScan -> unit
    val withResource: System.IDisposable -> SstScan -> SstScan
    val withScan: (SstScan -> Result<'a, DbError>) -> SstScan -> Result<'a, DbError>
    val scoped: ScanScope -> SstScan -> SstScan
    val emit: (unit -> SstScan) -> SstEntry -> SstScan
    val toArray: SstScan -> Result<SstEntry array, DbError>
    val filter: (SstEntry -> bool) -> SstScan -> SstScan

/// 開いたソースのk-way merge。
type internal SstMerge

module internal SstMerge =
    val Empty: SstMerge
    val EmptyDesc: SstMerge
    val insert: int -> SstEntry -> SstScan -> SstMerge -> SstMerge
    val ofScans: SstScan array -> Result<SstMerge, DbError>
    val ofScansDesc: SstScan array -> Result<SstMerge, DbError>
    val top: SstMerge -> SstEntry option
    val next: SstMerge -> Result<(SstEntry * SstMerge) option, DbError>
    val dispose: SstMerge -> unit
