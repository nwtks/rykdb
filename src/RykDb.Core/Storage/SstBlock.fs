// ===========================================================================
// SstBlock — SSTableのブロック復号（圧縮展開・チェックサム検証・生ブロック読み）。
// 依存: Bytes / Cursor / DbError / Hashing / Reader / SstEntry
// ===========================================================================

namespace RykDb.Core

/// SSTableの部分読み取りに必要なメタデータ（不変）。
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
    | MaskValues of Mask * bool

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
        (count: int)
        (items: 'Item array)
        (step: Cursor -> 'State -> Result<Cursor * 'Item * 'State, DbError>)
        (c: Cursor)
        (state: 'State)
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
                readItem (count + 1) items step c' state'
            | Error e -> err e

    /// Cursorから終端まで1件ずつ読み出して配列にまとめる。
    /// stepは「読むたびに変わる状態」（キーの接頭辞共有など）を
    /// `(cursor, state) -> Result<cursor * 要素 * state, DbError>` として受け取る。
    /// 状態が要らないときはunitを渡す。
    let readItems (step: Cursor -> 'State -> Result<Cursor * 'Item * 'State, DbError>) (c: Cursor) (state: 'State) =
        readItem 0 (Array.zeroCreate<'Item> 128) step c state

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
                DbError.corruption "Sstable: ブロックの展開長が一致しません" |> err
            else
                ret (output.ToArray())
        with
        | :? System.IO.InvalidDataException as e ->
            "Sstable: ブロックの圧縮データが不正です: " + e.Message |> DbError.corruption |> err
        | :? System.IO.IOException as e -> DbError.io e |> err
        | e -> DbError.internalError e.Message |> err

    /// 保存されたブロックの囲みを解いて、チェックサム付きの生ブロックへ戻す。
    let decodeStoredBlock (formatVersion: int) (data: byte array) (offset: int) (length: int) =
        if offset < 0 || length < 0 || offset > data.Length - length then
            DbError.corruption "Sstable: ブロック範囲が不正です" |> err
        elif formatVersion <= 6 then
            ret (Array.sub data offset length)
        elif length < 2 then
            DbError.corruption "Sstable: 圧縮ブロックが短すぎます" |> err
        else
            let codec = data.[offset]

            Cursor.createSlice data (offset + 1) (length - 1)
            >>= fun c ->
                Reader.readVarint c
                >>= fun (rawLen, c) ->
                    let ratioLimit = int64 length * 1024L + 1024L

                    if rawLen < 4UL || rawLen > uint64 MaxBlockBytes || int64 rawLen > ratioLimit then
                        DbError.corruption "Sstable: 展開後のブロック長が不正です" |> err
                    else
                        let remaining = Cursor.remaining c

                        Reader.readBytes remaining c
                        >>= fun (payload, _) ->
                            match codec with
                            | 0uy ->
                                if payload.Length <> int rawLen then
                                    DbError.corruption "Sstable: 無圧縮ブロックの長さが一致しません" |> err
                                else
                                    ret payload
                            | 1uy
                            | 2uy -> decompressBlock codec payload (int rawLen)
                            | _ -> DbError.corruption "Sstable: 未知のブロック圧縮方式です" |> err

    /// 索引エントリが指すブロックをファイルから読む。
    let private readBlockOf (path: string) (indexEntry: SstIndexEntry) =
        protect (fun () ->
            use stream = System.IO.File.OpenRead path
            stream.Seek(int64 indexEntry.Offset, System.IO.SeekOrigin.Begin) |> ignore
            let buffer = Array.zeroCreate<byte> indexEntry.Length
            stream.ReadExactly(buffer, 0, buffer.Length)
            buffer)

    /// キャッシュにあれば展開済みブロックのエントリを返す。
    let private cachedEntryOf (partial: SstReadInfo) (indexEntry: SstIndexEntry) =
        partial.Cache |> Option.bind _.TryGetEntry(partial.Path, indexEntry.Offset)

    /// 展開済みブロックをキャッシュへ入れる。
    /// キャッシュが有効なら収めたエントリを返す（検証済みの印を付けるため）。
    let private cacheEntryOf (partial: SstReadInfo) (indexEntry: SstIndexEntry) (data: byte array) =
        match partial.Cache with
        | Some cache -> Some(cache.AddEntry(partial.Path, indexEntry.Offset, BlockCacheEntry data))
        | None -> None

    /// ブロックを読み、圧縮を解き、キャッシュのエントリ（無効ならNone）とデータを返す。
    let readDecodedBlockEntry (partial: SstReadInfo) (indexEntry: SstIndexEntry) =
        match cachedEntryOf partial indexEntry with
        | Some entry -> ret (Some entry, entry.Data)
        | None ->
            readBlockOf partial.Path indexEntry
            >>= fun stored ->
                decodeStoredBlock partial.FormatVersion stored 0 stored.Length
                >>= fun data -> ret (cacheEntryOf partial indexEntry data, data)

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

    /// ブロック内の可変長整数を読む（読み取り位置だけを返す）。
    /// 行ごとに `Cursor` の `Result` を作らないための専用パーサ。
    [<TailCall>]
    let rec private varintAt (data: byte array) (shift: int) (acc: uint64) (pos: int) (endPos: int) =
        if shift > 63 || pos >= endPos then
            ValueNone
        else
            let b = data.[pos]
            let payload = b &&& 0x7Fuy

            if shift = 63 && payload > 1uy then
                ValueNone
            else
                let acc = acc ||| (uint64 payload <<< shift)

                if b &&& 0x80uy <> 0uy then
                    varintAt data (shift + 7) acc (pos + 1) endPos
                else
                    ValueSome struct (acc, pos + 1)

    /// 1エントリ復号の結果（割当なしで返す）。
    [<Struct; NoEquality; NoComparison>]
    type private BlockEntryStep =
        | BlockEntry of int * SstEntry * byte array
        | BlockEntryError of DbError

    /// 値の扱いを mode に従って復号し、SstEntryを作る。
    let private decodeEntryValue
        (mode: ValueMode)
        (data: byte array)
        (valuePos: int)
        (valueLen: int)
        (key: byte array)
        =
        match mode with
        | SkipValues
        | MaskValues(_, true) ->
            let valueEnd = valuePos + valueLen

            match varintAt data 0 0UL valuePos valueEnd with
            | ValueNone -> DbError.corruption "Sstable: SeqNoのvarintが不正です" |> BlockEntryError
            | ValueSome struct (seqNo, tagPos) ->
                if tagPos >= valueEnd then
                    DbError.corruption "Sstable: 値タグがありません" |> BlockEntryError
                else
                    match data.[tagPos] with
                    | SstValueTag.Tombstone -> BlockEntry(valuePos + valueLen, SstEntry.make key seqNo ValueNone, key)
                    | SstValueTag.Value ->
                        BlockEntry(valuePos + valueLen, SstEntry.make key seqNo SstEntry.emptyValueOption, key)
                    | tag -> sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption |> BlockEntryError
        | DecodeValues ->
            let c = Cursor.ofRange data valuePos valueLen

            match SstEntry.decodeValueAt valueLen c with
            | Ok(seqNo, value, _) -> BlockEntry(valuePos + valueLen, SstEntry.make key seqNo value, key)
            | Error e -> BlockEntryError e
        | RawValues ->
            let c = Cursor.ofRange data valuePos valueLen

            match SstEntry.decodeRawValueAt valueLen c with
            | Ok(seqNo, raw, _) -> BlockEntry(valuePos + valueLen, SstEntry.makeRaw key seqNo raw, key)
            | Error e -> BlockEntryError e
        | MaskValues(mask, false) ->
            let c = Cursor.ofRange data valuePos valueLen

            match SstEntry.decodeMaskedValueAt mask false valueLen c with
            | DbOk struct (seqNo, value) -> BlockEntry(valuePos + valueLen, SstEntry.make key seqNo value, key)
            | DbErr e -> BlockEntryError e

    /// ブロック内の1エントリを復号する（値の扱いはmodeで決める）。
    /// 行ごとの `Result` / `Cursor` の生成を避け、配列の位置で直接読む。
    let private decodeBlockEntryAt
        (mode: ValueMode)
        (data: byte array)
        (startPos: int)
        (endPos: int)
        (prev: byte array)
        =
        match varintAt data 0 0UL startPos endPos with
        | ValueNone -> DbError.corruption "Sstable: ブロックのvarintが不正です" |> BlockEntryError
        | ValueSome struct (shared, p1) ->
            if shared > uint64 prev.Length then
                DbError.corruption "Sstable: 接頭辞長が直前のキーを超えています" |> BlockEntryError
            else
                match varintAt data 0 0UL p1 endPos with
                | ValueNone -> DbError.corruption "Sstable: ブロックのvarintが不正です" |> BlockEntryError
                | ValueSome struct (nonShared, p2) ->
                    if nonShared > uint64 System.Int32.MaxValue then
                        DbError.corruption "Sstable: キー長が不正です" |> BlockEntryError
                    else
                        let sharedLength = int shared
                        let tailLength = int nonShared

                        if tailLength > System.Int32.MaxValue - sharedLength then
                            DbError.corruption "Sstable: キー長が不正です" |> BlockEntryError
                        else
                            match varintAt data 0 0UL p2 endPos with
                            | ValueNone -> DbError.corruption "Sstable: ブロックのvarintが不正です" |> BlockEntryError
                            | ValueSome struct (valueLenRaw, p3) ->
                                if valueLenRaw > uint64 System.Int32.MaxValue then
                                    DbError.corruption "Sstable: 値長が不正です" |> BlockEntryError
                                else
                                    let valueLen = int valueLenRaw

                                    if tailLength > endPos - p3 then
                                        sprintf "Reader: %dバイトを読み取れません（残り%d）" tailLength (endPos - p3)
                                        |> DbError.corruption
                                        |> BlockEntryError
                                    else
                                        let valuePos = p3 + tailLength

                                        if valueLen > endPos - valuePos then
                                            sprintf "Cursor: %dバイトを切り出せません（残り%dバイト）" valueLen (endPos - valuePos)
                                            |> DbError.corruption
                                            |> BlockEntryError
                                        else
                                            let key = Array.zeroCreate<byte>(sharedLength + tailLength)

                                            if sharedLength > 0 then
                                                Array.blit prev 0 key 0 sharedLength

                                            if tailLength > 0 then
                                                Array.blit data p3 key sharedLength tailLength

                                            if Bytes.compare prev key > 0 then
                                                DbError.corruption "Sstable: ブロック内のキーが昇順ではありません" |> BlockEntryError
                                            else
                                                decodeEntryValue mode data valuePos valueLen key

    /// ブロックの全エントリを配列へ復元する。
    [<TailCall>]
    let rec private parseBlockEntries
        (mode: ValueMode)
        (data: byte array)
        (endPos: int)
        (pos: int)
        (prev: byte array)
        (items: SstEntry array)
        (count: int)
        =
        if pos >= endPos then
            if count = items.Length then
                ret items
            else
                ret (Array.sub items 0 count)
        else
            match decodeBlockEntryAt mode data pos endPos prev with
            | BlockEntryError e -> err e
            | BlockEntry(nextPos, entry, key) ->
                let items = growItems items count
                items.[count] <- entry
                parseBlockEntries mode data endPos nextPos key items (count + 1)

    /// バッファ内の範囲にある1ブロックをエントリ列へ復元する。
    /// 末尾4バイトのチェックサムを検証する。
    /// `entry` はキャッシュ済みブロックのエントリ（キャッシュ無効ならNone）。
    /// 検証済みの印が立っていれば再検証しない（キャッシュ内のバイト列は変わらないため）。
    let parseBlockAtEntry
        (mode: ValueMode)
        (entry: BlockCacheEntry option)
        (data: byte array)
        (offset: int)
        (length: int)
        =
        if offset < 0 || length < 4 || offset > data.Length - length then
            DbError.corruption "Sstable: ブロック範囲が不正です" |> err
        else
            let payloadLen = length - 4
            let payloadStart = offset

            let verified =
                match entry with
                | Some e when e.Verified -> true
                | _ ->
                    let stored = Bytes.readLE32 data (payloadStart + payloadLen)

                    if Hashing.checksumRange data payloadStart payloadLen <> stored then
                        false
                    else
                        entry |> Option.iter (fun e -> e.Verified <- true)
                        true

            if not verified then
                DbError.corruption "Sstable: ブロックのチェックサム不一致" |> err
            else
                parseBlockEntries
                    mode
                    data
                    (payloadStart + payloadLen)
                    payloadStart
                    [||]
                    (Array.zeroCreate<SstEntry> 128)
                    0

    /// バッファ内の範囲にある1ブロックをエントリ列へ復元する（キャッシュ経由でないデータ）。
    let parseBlockAt (mode: ValueMode) (data: byte array) (offset: int) (length: int) =
        parseBlockAtEntry mode None data offset length

    /// 解析したブロックが索引のLastKeyと前ブロックの範囲と整合するか。
    let validateParsedBlock (i: int) (partial: SstReadInfo) (entries: SstEntry array) =
        if
            entries.Length = 0
            || Bytes.compare (SstEntry.key entries.[entries.Length - 1]) partial.Index.[i].LastKey
               <> 0
        then
            DbError.corruption "Sstable: 索引のLastKeyとブロックが一致しません" |> err
        elif
            i > 0
            && Bytes.compare partial.Index.[i - 1].LastKey (SstEntry.key entries.[0]) > 0
        then
            DbError.corruption "Sstable: 前のブロックのLastKeyより小さいキーで始まっています" |> err
        else
            ret entries

    /// 生バイトから1ブロックを解析する。
    let parseRawBlock (mode: ValueMode) (raw: byte array) (startOffset: int) (i: int) (partial: SstReadInfo) =
        let ie = partial.Index.[i]

        match cachedEntryOf partial ie with
        | Some entry ->
            parseBlockAtEntry mode (Some entry) entry.Data 0 entry.Data.Length
            >>= validateParsedBlock i partial
        | None ->
            if raw.Length = 0 then
                readDecodedBlockEntry partial ie
                >>= fun (entry, inner) ->
                    parseBlockAtEntry mode entry inner 0 inner.Length
                    >>= validateParsedBlock i partial
            else
                let relativeOffset = ie.Offset - startOffset

                if relativeOffset < 0 || ie.Length < 0 || relativeOffset > raw.Length - ie.Length then
                    DbError.corruption "Sstable: 索引範囲が読み込みブロックの範囲外です" |> err
                else
                    decodeStoredBlock partial.FormatVersion raw relativeOffset ie.Length
                    >>= fun inner ->
                        let entry = cacheEntryOf partial ie inner

                        parseBlockAtEntry mode entry inner 0 inner.Length
                        >>= validateParsedBlock i partial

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
                DbError.corruption "Sstable: 索引範囲が不正です" |> err
            else
                protect (fun () ->
                    let s = stream.Value
                    s.Seek(int64 startOffset, System.IO.SeekOrigin.Begin) |> ignore
                    let buffer = Array.zeroCreate<byte>(int total)
                    s.ReadExactly(buffer, 0, int total)
                    buffer, startOffset, batchEnd)
