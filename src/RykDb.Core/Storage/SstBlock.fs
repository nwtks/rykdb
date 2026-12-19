// ===========================================================================
// SstBlock — SSTableのブロック復号（圧縮展開・チェックサム検証・生ブロック読み）。
// 依存: Bytes / Cursor / DbError / Hashing / Reader / SstEntry
// ===========================================================================

namespace RykDb.Core

/// SSTableの部分読み取りに必要なメタデータ（不変）。
/// <remarks>
/// footer / index / Bloom / metaを1回解析した結果で、ファイル内容だけで決まる純粋な値。
/// `FileMetaData.ReadInfo` に載せ、読み取りのたびに開き直さない。
/// DB・プロセスの寿命にわたるキャッシュではない（不変のVersionに付随する）。
/// </remarks>
type internal SstReadInfo =
    {
        Path: string
        /// ファイル形式のバージョン（ブロックの囲み・圧縮の有無を決める）。
        FormatVersion: int
        /// このファイルに紐づくブロックキャッシュ（Noneならキャッシュしない）。
        Cache: BlockCache option
        Index: SstIndexEntry array
        MinKey: byte array
        MaxKey: byte array
        Bloom: BloomFilter option
        EntryCount: int64
        MaxSeqNo: SeqNo
    }

/// ブロック内の値をどう扱うか。
/// Decodeは通常のクエリ、Rawはcompaction、Skipは列が不要なクエリ。
/// `MaskValues` はマスクと「どの列も要らない」の事前計算を持つ。
type internal ValueMode =
    | DecodeValues
    | RawValues
    | SkipValues
    | MaskValues of bool array * bool

module internal SstBlock =
    /// 展開後のブロック長の上限（破損による巨大割当を防ぐ）。
    [<Literal>]
    let private MaxBlockBytes = 64 * 1024 * 1024

    /// 配列に空きがなければ成長させる。
    let private growItems (items: 'Item array) (count: int) =
        if count < items.Length then
            items
        else
            let grown = Array.zeroCreate<'Item>(max 16 (items.Length * 2))
            Array.blit items 0 grown 0 count
            grown

    /// カーソルを末尾まで読み、配列へ詰める。
    [<TailCall>]
    let rec private readItem
        (step: Cursor -> 'State -> Result<Cursor * 'Item * 'State, DbError>)
        (c: Cursor)
        (state: 'State)
        (count: int)
        (items: 'Item array)
        =
        if Cursor.atEnd c then
            if count = items.Length then
                ret items
            else
                ret (Array.sub items 0 count)
        else
            match step c state with
            | Ok(c', item, state') ->
                let items = growItems items count
                items.[count] <- item
                readItem step c' state' (count + 1) items
            | Error e -> err e

    /// Cursorから終端まで1件ずつ読み出して配列にまとめる。
    /// stepは「読むたびに変わる状態」（キーの接頭辞共有など）を
    /// `(cursor, state) -> Result<cursor * 要素 * state, DbError>` として受け取る。
    /// 状態が要らないときはunitを渡す。
    let readItems (step: Cursor -> 'State -> Result<Cursor * 'Item * 'State, DbError>) (c: Cursor) (state: 'State) =
        readItem step c state 0 (Array.zeroCreate<'Item> 128)

    /// 圧縮ストリームを期待長ちょうどまで展開する再帰本体。
    /// 更新後の総バイト数と「期待長を超えたか」を返す。
    [<TailCall>]
    let rec private decompressPump
        (stream: System.IO.Stream)
        (output: System.IO.MemoryStream)
        (buffer: byte array)
        (expectedLen: int)
        (total: int)
        =
        let allowed = expectedLen - total + 1
        let read = stream.Read(buffer, 0, min buffer.Length allowed)

        if read <= 0 then
            total, false
        else
            let total = total + read

            if total > expectedLen then
                total, true
            else
                output.Write(buffer, 0, read)
                decompressPump stream output buffer expectedLen total

    /// 圧縮ペイロードを期待長ちょうどのブロックへ展開する。
    let private decompressBlock (codec: byte) (payload: byte array) (expectedLen: int) =
        try
            use input = new System.IO.MemoryStream(payload, false)

            use stream =
                if codec = 1uy then
                    new System.IO.Compression.DeflateStream(input, System.IO.Compression.CompressionMode.Decompress)
                    :> System.IO.Stream
                else
                    new System.IO.Compression.BrotliStream(input, System.IO.Compression.CompressionMode.Decompress)
                    :> System.IO.Stream

            let output = new System.IO.MemoryStream(expectedLen)
            let buffer = Array.zeroCreate<byte> 8192
            let total, tooLong = decompressPump stream output buffer expectedLen 0

            if tooLong || total <> expectedLen then
                err (DbError.corruption "Sstable: ブロックの展開長が一致しません")
            else
                ret (output.ToArray())
        with
        | :? System.IO.InvalidDataException as e -> err (DbError.corruption ("Sstable: ブロックの圧縮データが不正です: " + e.Message))
        | :? System.IO.IOException as e -> err (DbError.io e)
        | e -> err (DbError.internalError e.Message)

    /// 保存されたブロックの囲みを解いて、チェックサム付きの生ブロックへ戻す。
    let decodeStoredBlock (formatVersion: int) (data: byte array) (offset: int) (length: int) =
        if offset < 0 || length < 0 || offset > data.Length - length then
            err (DbError.corruption "Sstable: ブロック範囲が不正です")
        elif formatVersion <= 6 then
            ret (Array.sub data offset length)
        elif length < 2 then
            err (DbError.corruption "Sstable: 圧縮ブロックが短すぎます")
        else
            let codec = data.[offset]

            Cursor.createSlice data (offset + 1) (length - 1)
            >>= fun c ->
                Reader.readVarint c
                >>= fun (rawLen, c) ->
                    let ratioLimit = int64 length * 1024L + 1024L

                    if rawLen < 4UL || rawLen > uint64 MaxBlockBytes || int64 rawLen > ratioLimit then
                        err (DbError.corruption "Sstable: 展開後のブロック長が不正です")
                    else
                        let remaining = Cursor.remaining c

                        Reader.readBytes remaining c
                        >>= fun (payload, _) ->
                            match codec with
                            | 0uy ->
                                if payload.Length <> int rawLen then
                                    err (DbError.corruption "Sstable: 無圧縮ブロックの長さが一致しません")
                                else
                                    ret payload
                            | 1uy
                            | 2uy -> decompressBlock codec payload (int rawLen)
                            | _ -> err (DbError.corruption "Sstable: 未知のブロック圧縮方式です")

    /// 索引エントリが指すブロックをファイルから読む。
    let private readBlockOf (path: string) (indexEntry: SstIndexEntry) =
        protect (fun () ->
            use stream = System.IO.File.OpenRead path
            stream.Seek(int64 indexEntry.Offset, System.IO.SeekOrigin.Begin) |> ignore
            let buffer = Array.zeroCreate<byte> indexEntry.Length
            stream.ReadExactly(buffer, 0, buffer.Length)
            buffer)

    /// キャッシュにあれば展開済みブロックを返す。
    let private cachedBlockOf (partial: SstReadInfo) (indexEntry: SstIndexEntry) =
        partial.Cache
        |> Option.bind (fun cache -> cache.TryGet(partial.Path, indexEntry.Offset))

    /// 展開済みブロックをキャッシュへ入れる。
    let private cacheBlockOf (partial: SstReadInfo) (indexEntry: SstIndexEntry) (data: byte array) =
        partial.Cache
        |> Option.iter (fun cache -> cache.Add(partial.Path, indexEntry.Offset, data))

    /// ブロックを読み、圧縮を解き、キャッシュを使って返す。
    let readDecodedBlock (partial: SstReadInfo) (indexEntry: SstIndexEntry) =
        match cachedBlockOf partial indexEntry with
        | Some data -> ret data
        | None ->
            readBlockOf partial.Path indexEntry
            >>= fun stored ->
                decodeStoredBlock partial.FormatVersion stored 0 stored.Length
                >>= fun data ->
                    cacheBlockOf partial indexEntry data
                    ret data

    /// 索引上でstartKey以上になる最初のブロックを二分探索する。
    [<TailCall>]
    let rec searchBlock (startKey: byte array) (lo: int) (hi: int) (partial: SstReadInfo) =
        if lo >= hi then
            lo
        else
            let mid = lo + (hi - lo) / 2

            if Bytes.compare partial.Index.[mid].LastKey startKey < 0 then
                searchBlock startKey (mid + 1) hi partial
            else
                searchBlock startKey lo mid partial

    /// ブロックエントリのヘッダを読む（接頭辞長・キー末尾長・値長）。
    let private readBlockEntryHeader (c: Cursor) (prev: byte array) =
        result {
            let! shared, c = Reader.readVarint c

            if shared > uint64 prev.Length then
                return! err (DbError.corruption "Sstable: 接頭辞長が直前のキーを超えています")
            else
                let! nonShared, c = Reader.readVarint c

                if nonShared > uint64 System.Int32.MaxValue then
                    return! err (DbError.corruption "Sstable: キー長が不正です")
                else
                    let sharedLength = int shared
                    let tailLength = int nonShared

                    if tailLength > System.Int32.MaxValue - sharedLength then
                        return! err (DbError.corruption "Sstable: キー長が不正です")
                    else
                        let! valueLen, c = Reader.readVarint c

                        if valueLen > uint64 System.Int32.MaxValue then
                            return! err (DbError.corruption "Sstable: 値長が不正です")
                        else
                            return c, sharedLength, tailLength, int valueLen
        }

    /// 値の扱いを mode に従って復号する。
    let private decodeValueByMode (mode: ValueMode) (key: byte array) (valueLen: int) (c: Cursor) =
        match mode with
        | DecodeValues ->
            SstEntry.decodeValueAt valueLen c
            |> Result.map (fun (seqNo, value, c) -> c, SstEntry.make key seqNo value)
        | RawValues ->
            SstEntry.decodeRawValueAt valueLen c
            |> Result.map (fun (seqNo, raw, c) -> c, SstEntry.makeRaw key seqNo raw)
        | SkipValues ->
            SstEntry.decodeSkippedValueAt valueLen c
            |> Result.map (fun (seqNo, value, c) -> c, SstEntry.make key seqNo value)
        | MaskValues(mask, keepsNothing) ->
            SstEntry.decodeMaskedValueAt mask keepsNothing valueLen c
            |> Result.map (fun (seqNo, value, c) -> c, SstEntry.make key seqNo value)

    /// ブロック内の1エントリを復号する（値の扱いはmodeで決める）。
    let private decodeBlockEntry (mode: ValueMode) (c: Cursor) (prev: byte array) =
        result {
            let! c, sharedLength, tailLength, valueLen = readBlockEntryHeader c prev
            let key = Array.zeroCreate<byte>(sharedLength + tailLength)
            Array.blit prev 0 key 0 sharedLength

            return!
                Reader.copyBytesInto key sharedLength tailLength c
                >>= fun c ->
                    if Bytes.compare prev key > 0 then
                        err (DbError.corruption "Sstable: ブロック内のキーが昇順ではありません")
                    else
                        decodeValueByMode mode key valueLen c
                        |> Result.map (fun (c, entry) -> c, entry, key)
        }

    /// バッファ内の範囲にある1ブロックをエントリ列へ復元する。
    /// 末尾4バイトのチェックサムを検証する。
    let parseBlockAt (mode: ValueMode) (data: byte array) (offset: int) (length: int) =
        if offset < 0 || length < 4 || offset > data.Length - length then
            err (DbError.corruption "Sstable: ブロック範囲が不正です")
        else
            let payloadLen = length - 4
            let payloadStart = offset
            let stored = Bytes.readLE32 data (payloadStart + payloadLen)

            if Hashing.checksumRange data payloadStart payloadLen <> stored then
                err (DbError.corruption "Sstable: ブロックのチェックサム不一致")
            else
                Cursor.createSlice data payloadStart payloadLen
                >>= fun payload -> readItems (decodeBlockEntry mode) payload [||]

    /// 解析したブロックが索引のLastKeyと前ブロックの範囲と整合するか。
    let validateParsedBlock (i: int) (partial: SstReadInfo) (entries: SstEntry array) =
        if
            entries.Length = 0
            || Bytes.compare (SstEntry.key entries.[entries.Length - 1]) partial.Index.[i].LastKey
               <> 0
        then
            err (DbError.corruption "Sstable: 索引のLastKeyとブロックが一致しません")
        elif
            i > 0
            && Bytes.compare partial.Index.[i - 1].LastKey (SstEntry.key entries.[0]) > 0
        then
            err (DbError.corruption "Sstable: 前のブロックのLastKeyより小さいキーで始まっています")
        else
            ret entries

    /// 生バイトから1ブロックを解析する。
    let parseRawBlock (mode: ValueMode) (raw: byte array) (startOffset: int) (i: int) (partial: SstReadInfo) =
        let ie = partial.Index.[i]

        match cachedBlockOf partial ie with
        | Some inner -> parseBlockAt mode inner 0 inner.Length >>= validateParsedBlock i partial
        | None ->
            if raw.Length = 0 then
                readDecodedBlock partial ie
                >>= fun inner -> parseBlockAt mode inner 0 inner.Length >>= validateParsedBlock i partial
            else
                let relativeOffset = ie.Offset - startOffset

                if relativeOffset < 0 || ie.Length < 0 || relativeOffset > raw.Length - ie.Length then
                    err (DbError.corruption "Sstable: 索引範囲が読み込みブロックの範囲外です")
                else
                    decodeStoredBlock partial.FormatVersion raw relativeOffset ie.Length
                    >>= fun inner ->
                        cacheBlockOf partial ie inner
                        parseBlockAt mode inner 0 inner.Length >>= validateParsedBlock i partial

    /// 最大batchBlocks個分の生バイトをまとめて読む。
    let readRawBatch (stream: Lazy<System.IO.FileStream>) (batchBlocks: int) (i: int) (partial: SstReadInfo) =
        let batchEnd = min (i + batchBlocks) partial.Index.Length

        let allCached =
            i < batchEnd
            && partial.Cache
               |> Option.exists (fun cache ->
                   seq { i .. batchEnd - 1 }
                   |> Seq.forall (fun block -> cache.Contains(partial.Path, partial.Index.[block].Offset)))

        if allCached then
            ret ([||], 0, batchEnd)
        else
            let startOffset = partial.Index.[i].Offset
            let endEntry = partial.Index.[batchEnd - 1]
            let total = int64 endEntry.Offset + int64 endEntry.Length - int64 startOffset

            if total < 0L || total > int64 System.Int32.MaxValue then
                err (DbError.corruption "Sstable: 索引範囲が不正です")
            else
                protect (fun () ->
                    let s = stream.Value
                    s.Seek(int64 startOffset, System.IO.SeekOrigin.Begin) |> ignore
                    let buffer = Array.zeroCreate<byte>(int total)
                    s.ReadExactly(buffer, 0, int total)
                    buffer, startOffset, batchEnd)
