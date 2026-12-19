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
        /// Noneが削除tombstone（復号済みの値）
        Value: SqlValue array option
        /// 符号化されたままの値（compaction用。`Value` とどちらか一方だけが有効）
        RawValue: RawSstValue option
    }

module internal SstEntry =
    /// 復号済みの値を持つエントリを作る。
    let make (key: byte array) (seqNo: SeqNo) (value: SqlValue array option) =
        {
            Key = key
            SeqNo = seqNo
            Value = value
            RawValue = None
        }

    /// 復号せずに値スライスを保持するエントリ（compaction用）。
    let makeRaw (key: byte array) (seqNo: SeqNo) (raw: RawSstValue) =
        {
            Key = key
            SeqNo = seqNo
            Value = None
            RawValue = Some raw
        }

    /// キーを差し替えたエントリ（SeqNoと値はそのまま）。
    let withKey (newKey: byte array) (e: SstEntry) = { e with Key = newKey }

    /// キー。
    let key (e: SstEntry) = e.Key

    /// SeqNo。
    let seqNo (e: SstEntry) = e.SeqNo

    /// 復号済みの値（Noneはtombstone）。
    let value (e: SstEntry) = e.Value

    /// 並び。
    /// キー昇順・同一キーはSeqNo降順（新しい版が先）。
    /// 定義は `KeyOrder.compare` に1つだけ置く。
    let compare (a: SstEntry) (b: SstEntry) =
        KeyOrder.compare a.Key a.SeqNo b.Key b.SeqNo

    let isDelete (e: SstEntry) =
        match e.RawValue with
        | Some raw -> raw.Length > 0 && raw.Buffer.[raw.Offset] = SstValueTag.Tombstone
        | None -> e.Value.IsNone

    /// 値部分の正確な符号化長。
    let encodedValueLength (e: SstEntry) =
        let seqLength = Writer.varintLength e.SeqNo

        match e.RawValue with
        | Some raw -> seqLength + raw.Length
        | None ->
            match e.Value with
            | None -> seqLength + SstValueTag.TagBytes + ValueCodec.encodedValuesLength [||]
            | Some values -> seqLength + SstValueTag.TagBytes + ValueCodec.encodedValuesLength values

    /// 値部分を出力配列へ直接書く。
    /// 次の位置を返す。
    let writeValueTo (out: byte array) (pos: int) (e: SstEntry) =
        let pos = Writer.writeVarintTo out pos e.SeqNo

        match e.RawValue with
        | Some raw ->
            Array.blit raw.Buffer raw.Offset out pos raw.Length
            ret (pos + raw.Length)
        | None ->
            match e.Value with
            | None ->
                out.[pos] <- SstValueTag.Tombstone
                ValueCodec.writeValuesTo out (pos + SstValueTag.TagBytes) [||]
            | Some values ->
                out.[pos] <- SstValueTag.Value
                ValueCodec.writeValuesTo out (pos + SstValueTag.TagBytes) values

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
    let private decodeHeader (c: Cursor) =
        match readSeqNo c with
        | ValueNone -> DbError.corruption "Sstable: SeqNoのvarintが不正です" |> err
        | ValueSome struct (seqNo, c) ->
            if Cursor.pos c >= Cursor.endPos c then
                DbError.corruption "Sstable: 値タグがありません" |> err
            else
                let tag = (Cursor.data c).[Cursor.pos c]
                ret (seqNo, tag, Cursor.advance 1 c)

    /// 削除タグと値本体を復号する。
    let private decodePayload (seqNo: SeqNo) (tag: byte) (c: Cursor) =
        result {
            let! values, _ = ValueCodec.readValues c

            if tag = SstValueTag.Tombstone then
                return seqNo, None
            elif tag = SstValueTag.Value then
                return seqNo, Some values
            else
                return! sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption |> err
        }

    /// 値部分をカーソルから直接復元する。
    /// `length` バイトを消費した次のカーソルも返す。
    /// 値の一時配列を作らずにブロックを読み進められる。
    let decodeValueAt (length: int) (c: Cursor) =
        Cursor.splitAt length c
        >>= fun (value, rest) ->
            decodeHeader value
            >>= fun (seqNo, tag, payload) -> decodePayload seqNo tag payload
            |> Result.map (fun (seqNo, decoded) -> seqNo, decoded, rest)

    /// 値を復号せず、削除タグだけ見て空の行を返す。
    /// 列が1つも不要なクエリ（COUNT(*) など）用。
    /// `length` バイトを消費した次のカーソルも返す。
    let decodeSkippedValueAt (length: int) (c: Cursor) =
        Cursor.splitAt length c
        >>= fun (value, rest) ->
            decodeHeader value
            >>= function
                | seqNo, SstValueTag.Tombstone, _ -> ret (seqNo, None, rest)
                | seqNo, SstValueTag.Value, _ -> ret (seqNo, Some Array.empty<SqlValue>, rest)
                | _, tag, _ -> sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption |> err

    /// 列マスクに従って値を復号する。
    /// `mask` がfalseの列は `SqlValue.Unloaded` を置き、値本体を読み飛ばす。
    /// `keepsNothing` は「どの列も必要ない」の事前計算（行ごとにforallしない）。
    let decodeMaskedValueAt (mask: Mask) (keepsNothing: bool) (length: int) (c: Cursor) =
        Cursor.splitAt length c
        >>= fun (value, rest) ->
            decodeHeader value
            >>= function
                | seqNo, SstValueTag.Tombstone, _ -> ret (seqNo, None, rest)
                | seqNo, SstValueTag.Value, payload ->
                    if keepsNothing then
                        ret (seqNo, Some(Array.create mask.Length SqlValue.Unloaded), rest)
                    else
                        ValueCodec.readValuesMasked mask payload
                        |> Result.map (fun (values, _) -> seqNo, Some values, rest)
                | _, tag, _ -> sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption |> err

    /// 符号化された値の位置を返す（復号しない）。
    /// `length` バイトを消費した次のカーソルも返す。
    let decodeRawValueAt (length: int) (c: Cursor) =
        Cursor.splitAt length c
        >>= fun (value, rest) ->
            decodeHeader value
            >>= fun (seqNo, tag, payload) ->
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

    /// 1エントリの符号化後のおおよそのバイト数。
    /// compactionの出力をバイト幅で分けるための見積りで、実際のSSTableサイズとは厳密には一致しない。
    let approximateBytes (e: SstEntry) =
        let valueTotal =
            match e.RawValue with
            | Some raw -> Writer.varintLength e.SeqNo + raw.Length
            | None ->
                match e.Value with
                | None -> 2
                | Some vs -> Array.sumBy ValueCodec.approximateBytes vs + 4

        e.Key.Length + valueTotal
