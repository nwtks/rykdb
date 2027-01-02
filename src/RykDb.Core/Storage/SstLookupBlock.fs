// ===========================================================================
// SstLookupBlock — 点検索が共有するブロック解析（エントリヘッダ・キー再構成・比較・ブロック読み）。
// 依存: BloomFilter / Bytes / Cursor / DbError / Hashing / SstBlock / SstEntry
// ===========================================================================

namespace RykDb.Core

/// 点検索が共有するブロック解析のプリミティブ。
/// 単一キー検索（`SstLookup`）と複数キー検索（`SstLookupMany`）の両方から使う。
/// ブロック内のエントリ配列を作らず、ヘッダとキーを割当なしで読む。
module internal SstLookupBlock =
    /// Bloom filterでキーが含まれ得るかを判定する。
    let mayContainPartial (key: byte array) (partial: SstReadInfo) =
        partial.Bloom
        |> Option.forall (fun bloom -> Hashing.hashBytes key |> Hashing.mix |> BloomFilter.mightContain bloom)

    /// ブロック内のvarintを読む。
    [<TailCall>]
    let rec private readVarintGo (shift: int) (acc: uint64) (data: byte array) (payloadLen: int) (i: int) =
        if i >= payloadLen || shift >= 64 then
            struct (false, 0UL, i)
        else
            let b = data.[i]
            let payload = b &&& 0x7Fuy

            if shift = 63 && payload > 1uy then
                struct (false, 0UL, i)
            else
                let acc = acc ||| (uint64 payload <<< shift)

                if b &&& 0x80uy = 0uy then
                    struct (true, acc, i + 1)
                else
                    readVarintGo (shift + 7) acc data payloadLen (i + 1)

    /// 指定位置のvarintを読む。
    let private readVarintAt = readVarintGo 0 0UL

    /// ブロック内の1エントリのヘッダ（割当なし）。
    [<Struct; NoEquality; NoComparison>]
    type internal EntryHeader =
        | EntryHeaderOk of int * int * int * int
        | EntryHeaderError of DbError

    /// ブロック内の1エントリのヘッダを読む。
    /// 接頭辞長・キー末尾長・キー開始位置・値長を返す。
    let entryHeaderAt (data: byte array) (payloadLen: int) (pos: int) =
        let struct (ok1, shared, p1) = readVarintAt data payloadLen pos
        let struct (ok2, tailLen, p2) = readVarintAt data payloadLen p1
        let struct (ok3, valueLen, p3) = readVarintAt data payloadLen p2

        if not (ok1 && ok2 && ok3) then
            DbError.corruption "Sstable: ブロックのvarintが不正です" |> EntryHeaderError
        elif shared > uint64 System.Int32.MaxValue then
            DbError.corruption "Sstable: キー長が不正です" |> EntryHeaderError
        elif
            tailLen > uint64 System.Int32.MaxValue
            || int tailLen > System.Int32.MaxValue - int shared
        then
            DbError.corruption "Sstable: キー長が不正です" |> EntryHeaderError
        elif int tailLen > payloadLen - p3 then
            DbError.corruption "Sstable: キーがブロックの終端を超えています" |> EntryHeaderError
        else
            let valuePos = p3 + int tailLen

            if valueLen > uint64 System.Int32.MaxValue || int valueLen > payloadLen - valuePos then
                DbError.corruption "Sstable: 値がブロックの終端を超えています" |> EntryHeaderError
            else
                EntryHeaderOk(int shared, int tailLen, p3, int valueLen)

    /// 値部分を復号する（列マスクを適用する場合がある）。
    /// 値の範囲はヘッダ読み取りで検証済みなので `Cursor.ofRange` を使う（割当なし）。
    let decodeLookupValue (data: byte array) (mask: Mask) (keepsNothing: bool) (valuePos: int) (valueLen: int) =
        SstEntry.decodeMaskedValueAt mask keepsNothing valueLen (Cursor.ofRange data valuePos valueLen)

    /// 接頭辞を解いたキーを再利用バッファへ書く。
    /// バッファの [0, shared) は直前キーの先頭と一致している前提で、
    /// 足りなければ広げたバッファを返す。
    let writeEntryKey (buf: byte array) (shared: int) (data: byte array) (keyStart: int) (tailLength: int) =
        let needed = shared + tailLength

        if needed <= buf.Length then
            Array.blit data keyStart buf shared tailLength
            buf
        else
            let grown = Array.zeroCreate<byte>(max needed (max 64 (buf.Length * 2)))
            Array.blit buf 0 grown 0 shared
            Array.blit data keyStart grown shared tailLength
            grown

    /// バッファの [0, len) をキーと比較する本体（比較位置を引数で進める）。
    [<TailCall>]
    let rec private compareBufferKeyGo (buf: byte array) (len: int) (key: byte array) (n: int) (i: int) =
        if i >= n then
            compare len key.Length
        elif buf.[i] <> key.[i] then
            compare (int buf.[i]) (int key.[i])
        else
            compareBufferKeyGo buf len key n (i + 1)

    /// バッファの [0, len) をキーと比較する。
    let compareBufferKey (buf: byte array) (len: int) (key: byte array) =
        compareBufferKeyGo buf len key (min len key.Length) 0

    /// 直前キーの [shared, prevLen) と、新しいエントリのキー末尾を比較する本体。
    [<TailCall>]
    let rec private comparePrevTailGo
        (buf: byte array)
        (shared: int)
        (prevTail: int)
        (data: byte array)
        (keyStart: int)
        (tailLength: int)
        (n: int)
        (i: int)
        =
        if i >= n then
            compare prevTail tailLength
        elif buf.[shared + i] <> data.[keyStart + i] then
            compare (int buf.[shared + i]) (int data.[keyStart + i])
        else
            comparePrevTailGo buf shared prevTail data keyStart tailLength n (i + 1)

    /// 直前キーの [shared, prevLen) と、新しいエントリのキー末尾を比較する。
    /// 新しいキーは直前キーと先頭 shared バイトが同じなので、この比較で昇順を検査できる。
    let comparePrevTail
        (buf: byte array)
        (shared: int)
        (prevLen: int)
        (data: byte array)
        (keyStart: int)
        (tailLength: int)
        =
        let prevTail = prevLen - shared
        comparePrevTailGo buf shared prevTail data keyStart tailLength (min prevTail tailLength) 0

    /// 1ブロックを読み、チェックサムを検証して(data, payloadLen)を返す。
    /// キャッシュ済みのブロックは検証済みの印が立っていれば再検証しない
    /// （キャッシュ内のバイト列は差し替わらないため、検証は1回で足りる）。
    let readLookupBlock (indexEntry: SstIndexEntry) (partial: SstReadInfo) =
        SstBlock.readDecodedBlockEntry partial indexEntry
        >>= fun (entry, data) ->
            let n = data.Length
            let payloadLen = n - 4

            if n < 4 then
                DbError.corruption "Sstable: ブロックにチェックサムがありません" |> err
            elif
                entry |> Option.exists (fun e -> e.Verified)
                || Hashing.checksumRange data 0 payloadLen = Bytes.readLE32 data payloadLen
            then
                entry |> Option.iter (fun e -> e.Verified <- true)
                ret (data, payloadLen)
            else
                DbError.corruption "Sstable: ブロックのチェックサム不一致" |> err
