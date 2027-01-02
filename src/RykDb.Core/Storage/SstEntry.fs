// ===========================================================================
// SstEntry — SSTableの1エントリ（値スライス・復号・比較）。
// 依存: Cursor / DbError / KeyOrder / SqlValue / ValueCodec / Writer
// ===========================================================================

namespace RykDb.Core

/// SSTableブロック内の値タグ。
/// `RawSstValue.Buffer.[Offset]` の先頭1バイトがこのタグ。
module internal SstValueTag =
    /// 削除tombstone。
    [<Literal>]
    let Tombstone = 0uy

    /// 値が存在する。
    [<Literal>]
    let Value = 1uy

    /// タグの符号化長（バイト）。
    [<Literal>]
    let TagBytes = 1

/// SSTableブロック内の符号化された値の位置。
/// `Buffer.[Offset]` が削除タグ（0 = tombstone / 1 = 値）で、続きが値本体。
/// ブロックのバッファを参照するので、スライスを持つ間はバッファがGCされない。
type internal RawSstValue =
    {
        Buffer: byte array
        Offset: int
        Length: int
    }

/// SSTableの1エントリ。
type internal SstEntry =
    {
        Key: byte array
        SeqNo: SeqNo
        /// ValueNoneが削除tombstone（復号済みの値）
        Value: SqlValue array voption
        /// 符号化されたままの値（compaction用。`Value` とどちらか一方だけが有効）
        RawValue: RawSstValue voption
    }

module internal SstEntry =
    /// 復号済みの値を持つエントリを作る。
    let make (key: byte array) (seqNo: SeqNo) (value: SqlValue array voption) =
        {
            Key = key
            SeqNo = seqNo
            Value = value
            RawValue = ValueNone
        }

    /// 復号せずに値スライスを保持するエントリ（compaction用）。
    let makeRaw (key: byte array) (seqNo: SeqNo) (raw: RawSstValue) =
        {
            Key = key
            SeqNo = seqNo
            Value = ValueNone
            RawValue = ValueSome raw
        }

    /// キーを差し替えたエントリ（SeqNoと値はそのまま）。
    let withKey (newKey: byte array) (e: SstEntry) = { e with Key = newKey }

    /// キー。
    let key (e: SstEntry) = e.Key

    /// SeqNo。
    let seqNo (e: SstEntry) = e.SeqNo

    /// 復号済みの値（ValueNoneはtombstone）。
    let value (e: SstEntry) = e.Value

    /// 並び。
    /// キー昇順・同一キーはSeqNo降順（新しい版が先）。
    /// 定義は `KeyOrder.compare` に1つだけ置く。
    let compare (a: SstEntry) (b: SstEntry) =
        KeyOrder.compare a.Key a.SeqNo b.Key b.SeqNo

    /// 削除tombstoneか（rawスライスと復号済み値の両方に対応）。
    let isDelete (e: SstEntry) =
        match e.RawValue with
        | ValueSome raw -> raw.Length > 0 && raw.Buffer.[raw.Offset] = SstValueTag.Tombstone
        | ValueNone -> e.Value.IsNone

    /// 値部分の正確な符号化長。
    let encodedValueLength (e: SstEntry) =
        let seqLength = Writer.varintLength e.SeqNo

        match e.RawValue with
        | ValueSome raw -> seqLength + raw.Length
        | ValueNone ->
            match e.Value with
            | ValueSome values -> seqLength + SstValueTag.TagBytes + ValueCodec.encodedValuesLength values
            | ValueNone -> seqLength + SstValueTag.TagBytes + ValueCodec.encodedValuesLength [||]

    /// 値部分を出力配列へ直接書く。
    /// 次の位置を返す。
    let writeValueTo (out: byte array) (pos: int) (e: SstEntry) =
        let pos = Writer.writeVarintTo out pos e.SeqNo

        match e.RawValue with
        | ValueSome raw ->
            Array.blit raw.Buffer raw.Offset out pos raw.Length
            ret (pos + raw.Length)
        | ValueNone ->
            match e.Value with
            | ValueSome values ->
                out.[pos] <- SstValueTag.Value
                ValueCodec.writeValuesTo out (pos + SstValueTag.TagBytes) values
            | ValueNone ->
                out.[pos] <- SstValueTag.Tombstone
                ValueCodec.writeValuesTo out (pos + SstValueTag.TagBytes) [||]

    /// SeqNoのvarintをデコードする本体。
    [<TailCall>]
    let rec private readSeqNoLoop (shift: int) (acc: uint64) (c: Cursor) =
        if shift > 63 || Cursor.pos c >= Cursor.endPos c then
            ValueNone
        else
            let b = (Cursor.data c).[Cursor.pos c]
            let payload = b &&& 0x7Fuy

            if shift = 63 && payload > 1uy then
                ValueNone
            else
                let acc = acc ||| (uint64 payload <<< shift)
                let next = Cursor.advance 1 c

                if b &&& 0x80uy <> 0uy then
                    readSeqNoLoop (shift + 7) acc next
                else
                    ValueSome struct (acc, next)

    /// varintのSeqNoを読む。
    let private readSeqNo = readSeqNoLoop 0 0UL

    /// エントリのヘッダ（SeqNoと削除タグ）を読む。
    /// 失敗も含めて構造体で返し、行ごとの `Result` 確保を避ける。
    [<Struct; NoEquality; NoComparison>]
    type private Header =
        | HeaderOk of SeqNo * byte * Cursor
        | HeaderError of DbError

    /// エントリのヘッダ（SeqNoと削除タグ）を読む。
    let private headerOf (c: Cursor) =
        match readSeqNo c with
        | ValueSome struct (seqNo, afterSeq) ->
            if Cursor.pos afterSeq >= Cursor.endPos afterSeq then
                DbError.corruption "Sstable: 値タグがありません" |> HeaderError
            else
                let tag = (Cursor.data afterSeq).[Cursor.pos afterSeq]
                HeaderOk(seqNo, tag, Cursor.advance 1 afterSeq)
        | ValueNone -> DbError.corruption "Sstable: SeqNoのvarintが不正です" |> HeaderError

    /// 不正な長さの切り出しエラー。
    let private sliceError (length: int) (c: Cursor) =
        sprintf "Cursor: %dバイトを切り出せません（残り%dバイト）" length (Cursor.remaining c)
        |> DbError.corruption
        |> err

    /// 削除タグと値本体を復号する。
    let private decodePayload (tag: byte) (payload: Cursor) : Result<SqlValue array voption, DbError> =
        ValueCodec.readValues payload
        >>= fun (values, _) ->
            if tag = SstValueTag.Tombstone then
                ret ValueNone
            elif tag = SstValueTag.Value then
                ret (ValueSome values)
            else
                sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption |> err

    /// 列が必要ない走査で共有する空の値（`ValueSome Array.empty`）。
    /// 行ごとに `ValueSome` を作らない。
    let emptyValueOption = ValueSome Array.empty<SqlValue>

    /// 値部分をカーソルから直接復元する。
    /// `length` バイトを消費した次のカーソルも返す。
    /// 値の一時配列を作らずにブロックを読み進められる。
    let decodeValueAt (length: int) (c: Cursor) =
        match Cursor.trySliceAt length c with
        | ValueSome struct (value, rest) ->
            match headerOf value with
            | HeaderOk(seqNo, tag, payload) -> decodePayload tag payload >>= fun decoded -> ret (seqNo, decoded, rest)
            | HeaderError e -> err e
        | ValueNone -> sliceError length c

    /// 値を復号せず、削除タグだけ見て空の行を返す。
    /// 列が1つも不要なクエリ（COUNT(*) など）用。
    /// `length` バイトを消費した次のカーソルも返す。
    let decodeSkippedValueAt (length: int) (c: Cursor) =
        match Cursor.trySliceAt length c with
        | ValueSome struct (value, rest) ->
            match headerOf value with
            | HeaderOk(seqNo, SstValueTag.Tombstone, _) -> ret (seqNo, ValueNone, rest)
            | HeaderOk(seqNo, SstValueTag.Value, _) -> ret (seqNo, emptyValueOption, rest)
            | HeaderOk(_, tag, _) -> sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption |> err
            | HeaderError e -> err e
        | ValueNone -> sliceError length c

    /// 列マスクに従って値を復号する（カーソルは返さない）。
    /// `mask` がfalseの列は `SqlValue.Unloaded` を置き、値本体を読み飛ばす。
    /// `keepsNothing` は「どの列も必要ない」の事前計算（行ごとにforallしない）。
    /// 行ごとの `Result` と組を作らないよう構造体の `DbResult` で返す。
    let decodeMaskedValueAt (mask: Mask) (keepsNothing: bool) (length: int) (c: Cursor) =
        match Cursor.trySliceAt length c with
        | ValueSome struct (value, _) ->
            match headerOf value with
            | HeaderOk(seqNo, SstValueTag.Tombstone, _) -> DbOk struct (seqNo, ValueNone)
            | HeaderOk(seqNo, SstValueTag.Value, payload) ->
                if keepsNothing then
                    DbOk struct (seqNo, ValueSome(Array.create mask.Length SqlValue.Unloaded))
                else
                    match ValueCodec.readValuesMaskedArray mask payload with
                    | DbOk values -> DbOk struct (seqNo, ValueSome values)
                    | DbErr e -> DbErr e
            | HeaderOk(_, tag, _) -> sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption |> DbErr
            | HeaderError e -> DbErr e
        | ValueNone ->
            sprintf "Cursor: %dバイトを切り出せません（残り%dバイト）" length (Cursor.remaining c)
            |> DbError.corruption
            |> DbErr

    /// 符号化された値の位置を返す（復号しない）。
    /// `length` バイトを消費した次のカーソルも返す。
    let decodeRawValueAt (length: int) (c: Cursor) =
        match Cursor.trySliceAt length c with
        | ValueSome struct (value, rest) ->
            match headerOf value with
            | HeaderOk(seqNo, tag, payload) ->
                if tag <> SstValueTag.Tombstone && tag <> SstValueTag.Value then
                    sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption |> err
                else
                    let rawStart = Cursor.pos payload - 1

                    ret (
                        seqNo,
                        {
                            Buffer = Cursor.data value
                            Offset = rawStart
                            Length = Cursor.endPos value - rawStart
                        },
                        rest
                    )
            | HeaderError e -> err e
        | ValueNone -> sliceError length c

    /// 1エントリの符号化後のおおよそのバイト数。
    /// compactionの出力をバイト幅で分けるための見積りで、実際のSSTableサイズとは厳密には一致しない。
    let approximateBytes (e: SstEntry) =
        let valueTotal =
            match e.RawValue with
            | ValueSome raw -> Writer.varintLength e.SeqNo + raw.Length
            | ValueNone ->
                match e.Value with
                | ValueSome vs -> Array.sumBy ValueCodec.approximateBytes vs + 4
                | ValueNone -> 2

        e.Key.Length + valueTotal
