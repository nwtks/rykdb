// ===========================================================================
// Reader — カーソルからのプリミティブ読み取りと共通 I/O バッファ。
// 依存: Cursor / DbError
// ===========================================================================

namespace RykDb.Core

/// ファイル入出力の共通バッファサイズ（64 KiB）。
module internal IoBuffer =
    /// 共通バッファサイズ（バイト）。
    [<Literal>]
    let Bytes = 64 * 1024

module internal Reader =
    /// 1バイト読む（末尾超過は `CorruptionError`）。
    let inline readByte (c: Cursor) =
        if Cursor.atEnd c then
            "Reader: 読み取り位置が末尾を超えました" |> DbError.corruption |> err
        else
            ret ((Cursor.data c).[Cursor.pos c], Cursor.advance 1 c)

    /// `count` バイトを新しい配列へ読む。
    let inline readBytes (count: int) (c: Cursor) =
        let d = Cursor.data c
        let p = Cursor.pos c
        let e = Cursor.endPos c

        if count < 0 || p < 0 || e < p || e > d.Length || count > e - p then
            sprintf "Reader: %dバイトを読み取れません（残り%d）" count (Cursor.remaining c)
            |> DbError.corruption
            |> err
        else
            ret (Array.sub d p count, Cursor.advance count c)

    /// BOOLを1バイトから読む（0以外はtrue）。
    let inline readBool (c: Cursor) =
        readByte c |> Result.map (fun (b, c') -> b <> 0uy, c')

    /// 呼び出し側の配列へ読み取る（読み取り用の配列を確保しない）。
    let copyBytesInto (dest: byte array) (destOffset: int) (count: int) (c: Cursor) =
        let d = Cursor.data c
        let p = Cursor.pos c
        let e = Cursor.endPos c

        if
            count < 0
            || destOffset < 0
            || destOffset > dest.Length - count
            || p < 0
            || e < p
            || e > d.Length
            || count > e - p
        then
            sprintf "Reader: %dバイトを読み取れません（残り%d）" count (Cursor.remaining c)
            |> DbError.corruption
            |> err
        else
            Array.blit d p dest destOffset count
            ret (Cursor.advance count c)

    /// varintをデコードする本体。
    [<TailCall>]
    let rec private decodeVarintV (shift: int) (acc: uint64) (c: Cursor) =
        if shift > 63 || Cursor.pos c >= Cursor.endPos c then
            ValueNone
        else
            let b = (Cursor.data c).[Cursor.pos c]
            let payload = b &&& 0x7Fuy

            if shift = 63 && payload > 1uy then
                ValueNone
            else
                let acc' = acc ||| (uint64 payload <<< shift)
                let next = Cursor.advance 1 c

                if b &&& 0x80uy <> 0uy then
                    decodeVarintV (shift + 7) acc' next
                else
                    ValueSome struct (acc', next)

    /// 符号なしLEB128を読む。
    let private readVarintV = decodeVarintV 0 0UL

    /// 失敗を `ValueNone` で返すvarint読み取り（ホットパス用）。
    let tryReadVarint (c: Cursor) = readVarintV c

    /// 符号なしLEB128を読む。
    let readVarint (c: Cursor) =
        match readVarintV c with
        | ValueSome struct (v, c') -> ret (v, c')
        | ValueNone -> "Reader: varintが不正です（長すぎるか末尾を超えました）" |> DbError.corruption |> err

    /// リトルエンディアン8バイト。
    /// 値ごとに配列を作らない（行のデコードで最も呼ばれる）。
    let inline readInt64LE (c: Cursor) =
        if Cursor.endPos c - Cursor.pos c < 8 then
            "Reader: 読み取り位置が末尾を超えました" |> DbError.corruption |> err
        else
            let d = Cursor.data c
            let p = Cursor.pos c

            let v =
                int64 d.[p]
                ||| (int64 d.[p + 1] <<< 8)
                ||| (int64 d.[p + 2] <<< 16)
                ||| (int64 d.[p + 3] <<< 24)
                ||| (int64 d.[p + 4] <<< 32)
                ||| (int64 d.[p + 5] <<< 40)
                ||| (int64 d.[p + 6] <<< 48)
                ||| (int64 d.[p + 7] <<< 56)

            ret (v, Cursor.advance 8 c)

    /// リトルエンディアン4バイト（符号なし）を読む。
    let inline readUInt32LE (c: Cursor) =
        if Cursor.endPos c - Cursor.pos c < 4 then
            "Reader: 読み取り位置が末尾を超えました" |> DbError.corruption |> err
        else
            let d = Cursor.data c
            let p = Cursor.pos c

            let v =
                uint32 d.[p]
                ||| (uint32 d.[p + 1] <<< 8)
                ||| (uint32 d.[p + 2] <<< 16)
                ||| (uint32 d.[p + 3] <<< 24)

            ret (v, Cursor.advance 4 c)

    /// ビッグエンディアン8バイト（符号なし）。
    /// 順序保持された整数の復元。
    let inline readUint64BE (c: Cursor) =
        if Cursor.endPos c - Cursor.pos c < 8 then
            "Reader: 読み取り位置が末尾を超えました" |> DbError.corruption |> err
        else
            let d = Cursor.data c
            let p = Cursor.pos c

            let v =
                uint64 d.[p] <<< 56
                ||| (uint64 d.[p + 1] <<< 48)
                ||| (uint64 d.[p + 2] <<< 40)
                ||| (uint64 d.[p + 3] <<< 32)
                ||| (uint64 d.[p + 4] <<< 24)
                ||| (uint64 d.[p + 5] <<< 16)
                ||| (uint64 d.[p + 6] <<< 8)
                ||| uint64 d.[p + 7]

            ret (v, Cursor.advance 8 c)

    /// 長さ付きバイト列を読む（`Writer.lengthPrefixed` の逆）。
    let inline readLengthPrefixed (c: Cursor) =
        readVarint c
        >>= fun (n, c') ->
            if n > uint64 System.Int32.MaxValue then
                sprintf "Reader: 長すぎる長さ指定%d" n |> DbError.corruption |> err
            else
                readBytes (int n) c'

    /// 長さ付きUTF-8文字列を読む（Writer.strの逆）。
    let inline readStr (c: Cursor) =
        readLengthPrefixed c
        |> Result.map (fun (bs, c') -> System.Text.Encoding.UTF8.GetString bs, c')

    /// 残り件数だけ読み出してリストへ積む本体。
    [<TailCall>]
    let rec private readItemsLoop
        (acc: 'a list)
        (readOne: Cursor -> Result<'a * Cursor, DbError>)
        (rest: uint64)
        (c: Cursor)
        =
        if rest = 0UL then
            ret (List.rev acc, c)
        else
            match readOne c with
            | Ok(v, c') -> readItemsLoop (v :: acc) readOne (rest - 1UL) c'
            | Error e -> err e

    /// count件を1件ずつ読み出してリストにする。
    /// 「1件読む」処理はreadOneに切り出し、ループはここ1箇所にまとめる。
    let readItems (readOne: Cursor -> Result<'a * Cursor, DbError>) (count: uint64) (c: Cursor) =
        readItemsLoop [] readOne count c
