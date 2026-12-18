// ===========================================================================
// SstableReader — 不変のソート済みファイルの読み取り（部分読み・走査・ポイント検索）。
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

/// SSTableの全データブロックを検証した結果。
type internal SstVerifyStats =
    {
        /// 検証したブロック数。
        BlocksChecked: int
        /// 検証したエントリ数。
        EntriesChecked: int64
    }

module internal SstableReader =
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
    let private readItems
        (step: Cursor -> 'State -> Result<Cursor * 'Item * 'State, DbError>)
        (c: Cursor)
        (state: 'State)
        =
        readItem step c state 0 (Array.zeroCreate<'Item> 128)

    /// メタデータから最小・最大キーを取り出す。
    /// 空のテーブルはメタデータが無い（空キー）。
    /// 中身があるのに壊れていればCorruptionError（空キーへ黙って倒さない）。
    let private readMinMaxKey (metaBytes: byte array) =
        if metaBytes.Length = 0 then
            ret ([||], [||])
        else
            Cursor.create metaBytes
            |> Reader.readLengthPrefixed
            >>= fun (mn, c) -> Reader.readLengthPrefixed c |> Result.map (fun (mx, _) -> mn, mx)

    /// Bloom filterのバイト列を復元する。
    let private readBloomBytes (bytes: byte array) =
        if bytes.Length = 0 then
            ret None
        else
            BloomFilter.deserialize bytes |> Result.map Some

    /// 索引の1エントリを読む。
    let private decodeIndexEntry (c: Cursor) =
        result {
            let! lastKey, c1 = Reader.readLengthPrefixed c
            let! off, c2 = Reader.readInt64LE c1
            let! len, c3 = Reader.readInt64LE c2

            if
                off < 0L
                || len < 0L
                || off > int64 System.Int32.MaxValue
                || len > int64 System.Int32.MaxValue
            then
                return! err (DbError.corruption "Sstable: 索引の位置が不正です")
            else
                let entry =
                    {
                        LastKey = lastKey
                        Offset = int off
                        Length = int len
                    }

                return c3, entry, ()
        }

    /// 索引バイト列をエントリ配列にする。
    let private parseIndexBytes (bytes: byte array) =
        if bytes.Length = 0 then
            ret [||]
        else
            readItems (fun c _ -> decodeIndexEntry c) (Cursor.create bytes) ()

    /// 索引エントリの重なり・順序の判定。
    type private IndexOrder =
        | IndexOverlap
        | IndexOutOfOrder
        | IndexOrdered

    /// 前エントリとの重なりとLastKeyの昇順を判定する。
    let private indexOrderOf (prev: SstIndexEntry) (entry: SstIndexEntry) =
        if int64 entry.Offset < int64 prev.Offset + int64 prev.Length then
            IndexOverlap
        elif Bytes.compare prev.LastKey entry.LastKey > 0 then
            IndexOutOfOrder
        else
            IndexOrdered

    /// 索引エントリの範囲と順序を検証する。
    [<TailCall>]
    let rec private validateIndex (footerStart: int64) (prev: SstIndexEntry option) =
        function
        | [] -> ret ()
        | entry :: rest ->
            let endPos = int64 entry.Offset + int64 entry.Length

            if endPos > footerStart then
                err (DbError.corruption "Sstable: 索引の範囲がファイル外です")
            else
                match prev with
                | Some prevEntry ->
                    match indexOrderOf prevEntry entry with
                    | IndexOverlap -> err (DbError.corruption "Sstable: 索引の範囲が重なっています")
                    | IndexOutOfOrder -> err (DbError.corruption "Sstable: 索引のLastKeyが昇順ではありません")
                    | IndexOrdered -> validateIndex footerStart (Some entry) rest
                | None -> validateIndex footerStart (Some entry) rest

    /// 索引エントリの範囲と順序を検証する。
    let private validateIndexEntries (footerStart: int64) (entries: SstIndexEntry array) =
        validateIndex footerStart None (Array.toList entries)

    /// ストリームの指定範囲をバイト列として読む。
    let private readRegion (stream: System.IO.FileStream) (offset: int64) (length: int) =
        if length = 0 then
            [||]
        else
            stream.Seek(offset, System.IO.SeekOrigin.Begin) |> ignore
            let buffer = Array.zeroCreate<byte> length
            stream.ReadExactly(buffer, 0, length)
            buffer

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
    let private decodeStoredBlock (formatVersion: int) (data: byte array) (offset: int) (length: int) =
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
    let private readDecodedBlock (partial: SstReadInfo) (indexEntry: SstIndexEntry) =
        match cachedBlockOf partial indexEntry with
        | Some data -> ret data
        | None ->
            readBlockOf partial.Path indexEntry
            >>= fun stored ->
                decodeStoredBlock partial.FormatVersion stored 0 stored.Length
                >>= fun data ->
                    cacheBlockOf partial indexEntry data
                    ret data

    /// Footerを読む。
    let private readFooter (stream: System.IO.FileStream) (size: int) =
        let start = stream.Length - int64 size

        if start < 0L then
            None
        else
            let bytes = readRegion stream start size

            if System.Text.Encoding.ASCII.GetString(bytes, 0, SstableFooter.Magic.Length) = SstableFooter.Magic then
                Some(start, bytes)
            else
                None

    /// 読み出したメタデータを検証してSstReadInfoを組み立てる。
    let private partialInfoOf
        (path: string)
        (footerStart: int64)
        (footer: SstFooterInfo)
        (metaBytes: byte array)
        (bloomBytes: byte array)
        (indexBytes: byte array)
        =
        result {
            let! minKey, maxKey = readMinMaxKey metaBytes
            let! bloom = readBloomBytes bloomBytes
            let! indexEntries = parseIndexBytes indexBytes

            if
                Hashing.checksumChunks [| metaBytes; bloomBytes; indexBytes |]
                <> footer.MetadataChecksum
            then
                return! err (DbError.corruption "Sstable: 部分読みメタデータのチェックサム不一致")
            else if (footer.EntryCount = 0) <> (indexEntries.Length = 0) then
                return! err (DbError.corruption "Sstable: エントリ数と索引の有無が一致しません")
            else
                do! validateIndexEntries footerStart indexEntries

                return
                    {
                        Path = path
                        FormatVersion = footer.Version
                        Cache = None
                        Index = indexEntries
                        MinKey = minKey
                        MaxKey = maxKey
                        Bloom = bloom
                        EntryCount = int64 footer.EntryCount
                        MaxSeqNo = footer.MaxSeqNo
                    }
        }

    /// 部分読みのメタデータを読んでSstReadInfoを作る。
    let private readPartialInfo (stream: System.IO.FileStream) (path: string) =
        match readFooter stream SstableFooter.FooterSize with
        | None -> err (DbError.corruption "Sstable: Footerがありません")
        | Some(footerStart, footerBytes) ->
            SstableFooter.parseFooterBytes footerStart footerBytes
            >>= fun footer ->
                let metaBytes = readRegion stream (int64 footer.MetaOff) footer.MetaLen
                let bloomBytes = readRegion stream (int64 footer.BloomOff) footer.BloomLen
                let indexBytes = readRegion stream (int64 footer.IndexOff) footer.IndexLen
                partialInfoOf path footerStart footer metaBytes bloomBytes indexBytes

    /// ファイルの一部だけを読んでSSTableを開く。
    /// footer / index / Bloom / metaだけを読み、データブロックは必要になったとき読む。
    let openPartial (path: string) =
        protect (fun () ->
            use stream = System.IO.File.OpenRead path
            readPartialInfo stream path)
        >>= id

    /// 索引上でstartKey以上になる最初のブロックを二分探索する。
    [<TailCall>]
    let rec private searchBlock (startKey: byte array) (lo: int) (hi: int) (partial: SstReadInfo) =
        if lo >= hi then
            lo
        else
            let mid = lo + (hi - lo) / 2

            if Bytes.compare partial.Index.[mid].LastKey startKey < 0 then
                searchBlock startKey (mid + 1) hi partial
            else
                searchBlock startKey lo mid partial

    /// ブロック内の値をどう扱うか。
    /// Decodeは通常のクエリ、Rawはcompaction、Skipは列が不要なクエリ。
    /// `MaskValues` はマスクと「どの列も要らない」の事前計算を持つ。
    type private ValueMode =
        | DecodeValues
        | RawValues
        | SkipValues
        | MaskValues of bool array * bool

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
    let private parseBlockAt (mode: ValueMode) (data: byte array) (offset: int) (length: int) =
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
    let private validateParsedBlock (i: int) (partial: SstReadInfo) (entries: SstEntry array) =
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

    /// 全データブロックを検証するループ本体。
    /// 各ブロックのCRC・キー順・索引との一致を確認し、合計件数とMaxSeqNoをFooterと突き合わせる。
    [<TailCall>]
    let rec private verifyBlocksLoop
        (stream: System.IO.FileStream)
        (i: int)
        (total: int64)
        (maxSeq: SeqNo)
        (partial: SstReadInfo)
        =
        if i >= partial.Index.Length then
            if total <> partial.EntryCount then
                err (DbError.corruption "Sstable: ブロックのエントリ数がFooterと一致しません")
            elif maxSeq <> partial.MaxSeqNo then
                err (DbError.corruption "Sstable: MaxSeqNoがFooterと一致しません")
            else
                ret
                    {
                        BlocksChecked = partial.Index.Length
                        EntriesChecked = total
                    }
        else
            let ie = partial.Index.[i]
            let stored = readRegion stream (int64 ie.Offset) ie.Length

            match decodeStoredBlock partial.FormatVersion stored 0 stored.Length with
            | Error e -> err e
            | Ok bytes ->
                match parseBlockAt RawValues bytes 0 bytes.Length with
                | Error e -> err e
                | Ok entries ->
                    match validateParsedBlock i partial entries with
                    | Error e -> err e
                    | Ok entries ->
                        let blockMax = entries |> Array.fold (fun acc e -> max acc (SstEntry.seqNo e)) 0UL

                        verifyBlocksLoop stream (i + 1) (total + int64 entries.Length) (max maxSeq blockMax) partial

    /// 全データブロックを読み、CRC・キー順・件数・MaxSeqNoを検証する。
    /// 値は復号しない（破損検出専用）。openPartial済みのメタデータを前提とする。
    let verifyBlocks (partial: SstReadInfo) =
        if partial.Index.Length = 0 then
            if partial.EntryCount = 0L then
                if partial.MaxSeqNo = 0UL then
                    ret
                        {
                            BlocksChecked = 0
                            EntriesChecked = 0L
                        }
                else
                    err (DbError.corruption "Sstable: MaxSeqNoがFooterと一致しません")
            else
                err (DbError.corruption "Sstable: エントリ数と索引の有無が一致しません")
        else
            protect (fun () ->
                use stream =
                    new System.IO.FileStream(
                        partial.Path,
                        System.IO.FileMode.Open,
                        System.IO.FileAccess.Read,
                        System.IO.FileShare.Read,
                        IoBuffer.Bytes,
                        System.IO.FileOptions.SequentialScan
                    )

                verifyBlocksLoop stream 0 0L 0UL partial)
            >>= id

    /// 生バイトから1ブロックを解析する。
    let private parseRawBlock (mode: ValueMode) (raw: byte array) (startOffset: int) (i: int) (partial: SstReadInfo) =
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
    let private readRawBatch (stream: Lazy<System.IO.FileStream>) (batchBlocks: int) (i: int) (partial: SstReadInfo) =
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

    /// 開いたファイルストリームを閉じる。
    let private closeScanStream (stream: Lazy<System.IO.FileStream>) =
        if stream.IsValueCreated then
            stream.Value.Dispose()

    /// 次のブロック（バッチ）を読み込む。
    let rec private loadBlock
        (stream: Lazy<System.IO.FileStream>)
        (mode: ValueMode)
        (startKey: byte array)
        (limit: int)
        (batchBlocks: int)
        (raw: byte array)
        (startOffset: int)
        (batchEnd: int)
        (count: int)
        (i: int)
        (partial: SstReadInfo)
        =
        if i >= partial.Index.Length || limit > 0 && count >= limit then
            closeScanStream stream
            SstScan.Empty
        elif i < batchEnd then
            SstScan.ofStepWithClose
                (fun () ->
                    match parseRawBlock mode raw startOffset i partial with
                    | Error e ->
                        closeScanStream stream
                        err e
                    | Ok entries ->
                        SstScan.next (
                            scanEntries
                                stream
                                mode
                                startKey
                                limit
                                batchBlocks
                                raw
                                startOffset
                                batchEnd
                                count
                                (i + 1)
                                partial
                                0
                                entries
                        ))
                (fun () -> closeScanStream stream)
        else
            SstScan.ofStepWithClose
                (fun () ->
                    match readRawBatch stream batchBlocks i partial with
                    | Error e ->
                        closeScanStream stream
                        err e
                    | Ok(raw, startOffset, batchEnd) ->
                        SstScan.next (
                            loadBlock stream mode startKey limit batchBlocks raw startOffset batchEnd count i partial
                        ))
                (fun () -> closeScanStream stream)

    /// 読み込み済みブロックの残りエントリを走査する。
    and private scanEntries
        (stream: Lazy<System.IO.FileStream>)
        (mode: ValueMode)
        (startKey: byte array)
        (limit: int)
        (batchBlocks: int)
        (raw: byte array)
        (startOffset: int)
        (batchEnd: int)
        (count: int)
        (i: int)
        (partial: SstReadInfo)
        (pos: int)
        (entries: SstEntry array)
        =
        if pos >= entries.Length then
            loadBlock stream mode startKey limit batchBlocks raw startOffset batchEnd count i partial
        elif limit > 0 && count >= limit then
            closeScanStream stream
            SstScan.Empty
        elif Bytes.compare (SstEntry.key entries.[pos]) startKey < 0 then
            SstScan.ofStepWithClose
                (fun () ->
                    SstScan.next (
                        scanEntries
                            stream
                            mode
                            startKey
                            limit
                            batchBlocks
                            raw
                            startOffset
                            batchEnd
                            count
                            i
                            partial
                            (pos + 1)
                            entries
                    ))
                (fun () -> closeScanStream stream)
        else
            SstScan.ofArray
                entries
                pos
                count
                limit
                (fun nextCount ->
                    SstScan.next (
                        loadBlock stream mode startKey limit batchBlocks raw startOffset batchEnd nextCount i partial
                    ))
                (fun () -> closeScanStream stream)

    /// 最初のバッチを読んで走査を開始する。
    let private startRangeScanOf
        (stream: Lazy<System.IO.FileStream>)
        (mode: ValueMode)
        (startKey: byte array)
        (limit: int)
        (batchBlocks: int)
        (startBlock: int)
        (partial: SstReadInfo)
        =
        SstScan.ofStepWithClose
            (fun () ->
                match readRawBatch stream batchBlocks startBlock partial with
                | Error e ->
                    closeScanStream stream
                    err e
                | Ok(raw, startOffset, batchEnd) ->
                    SstScan.next (
                        loadBlock stream mode startKey limit batchBlocks raw startOffset batchEnd 0 startBlock partial
                    ))
            (fun () -> closeScanStream stream)

    /// 部分読みしたreaderからstartKey以降を遅延生成する。
    /// ブロックは最大8個まとめて1回のopenで読み、解析は必要になったときだけ行う。
    /// `RawValues` はcompaction用で値を復号せずスライスだけを保持し、
    /// `SkipValues` は値が不要なクエリ用で空の行を返す。
    let private rangeScanPartialWith (mode: ValueMode) (startKey: byte array) (limit: int) (partial: SstReadInfo) =
        let stream =
            lazy
                (new System.IO.FileStream(
                    partial.Path,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.Read,
                    System.IO.FileShare.Read,
                    IoBuffer.Bytes,
                    System.IO.FileOptions.SequentialScan
                ))

        let batchBlocks = 8
        let startBlock = searchBlock startKey 0 partial.Index.Length partial

        if startBlock >= partial.Index.Length then
            closeScanStream stream
            SstScan.Empty
        else
            startRangeScanOf stream mode startKey limit batchBlocks startBlock partial

    /// 値を復号せずに走査する（compaction用）。
    let rangeScanPartialRaw = rangeScanPartialWith RawValues

    /// 値を復号せず、空の行だけを返す（列が不要なクエリ用）。
    let rangeScanPartialSkipped = rangeScanPartialWith SkipValues

    /// 列マスクに従って必要な列だけ復号する。
    /// 「どの列も要らない」は走査の構築時に1回だけ判定する。
    let rangeScanPartialMasked (mask: bool array) =
        let keepsNothing = mask.Length = 0 || Array.forall not mask
        rangeScanPartialWith (MaskValues(mask, keepsNothing))

    /// 値を復号しながら走査する（通常のクエリ・検証用）。
    let rangeScanPartial = rangeScanPartialWith DecodeValues

    /// 逆順走査の位置（ブロック番号とブロック内の位置）。
    type private DescReadState =
        {
            Block: int
            Entries: SstEntry array
            Pos: int
        }

    /// 逆順走査用に索引が指すブロックを読む。
    let private readReverseBlock (indexEntry: SstIndexEntry) (partial: SstReadInfo) =
        readDecodedBlock partial indexEntry

    /// 逆順走査でエントリが範囲外か（上限超えは飛ばす、下限未満は終了）。
    let private descEntryRange (startKey: byte array option) (endKey: byte array option) (e: SstEntry) =
        let belowLower =
            match startKey with
            | Some k -> Bytes.compare (SstEntry.key e) k < 0
            | None -> false

        let tooHigh =
            match endKey with
            | Some k -> Bytes.compare (SstEntry.key e) k > 0
            | None -> false

        tooHigh, belowLower

    /// 逆順走査の次エントリ（キー降順。同一キーのSeqNo順は問わない）。
    /// ブロックは末尾から1つずつ読み、`endKey` より大きいキーは飛ばす。
    [<TailCall>]
    let rec private descNext
        (mode: ValueMode)
        (startKey: byte array option)
        (endKey: byte array option)
        (partial: SstReadInfo)
        (state: DescReadState)
        =
        if state.Pos >= 0 then
            let e = state.Entries.[state.Pos]
            let nextState = { state with Pos = state.Pos - 1 }
            let tooHigh, belowLower = descEntryRange startKey endKey e

            if tooHigh then
                descNext mode startKey endKey partial nextState
            elif belowLower then
                ret None
            else
                ret (Some(e, nextState))
        elif state.Block <= 0 then
            ret None
        else
            let blockIndex = state.Block - 1

            match readReverseBlock partial.Index.[blockIndex] partial with
            | Error e -> err e
            | Ok raw ->
                match parseBlockAt mode raw 0 raw.Length with
                | Error e -> err e
                | Ok entries ->
                    descNext
                        mode
                        startKey
                        endKey
                        partial
                        {
                            Block = blockIndex
                            Entries = entries
                            Pos = entries.Length - 1
                        }

    /// 逆順走査の1段（`rangeScanDescPartialWith` の走査関数）。
    /// 継続そのものを `SstScan.ofState` へ渡すため自己参照が要り、
    /// 戻り値を組に詰めるので末尾呼び出しにはできない（他の走査継続と同じ形）。
    let rec private descStep
        (mode: ValueMode)
        (startKey: byte array option)
        (endKey: byte array option)
        (partial: SstReadInfo)
        (state: DescReadState)
        =
        match descNext mode startKey endKey partial state with
        | Error e -> err e
        | Ok None -> ret None
        | Ok(Some(entry, nextState)) ->
            ret (Some(entry, SstScan.ofState nextState (descStep mode startKey endKey partial) (fun _ -> ())))

    /// `[startKey, endKey]` をキー降順で走査する（値を復号する）。
    let private rangeScanDescPartialWith
        (mode: ValueMode)
        (startKey: byte array option)
        (endKey: byte array option)
        (partial: SstReadInfo)
        =
        let blockCount = partial.Index.Length

        if blockCount = 0 then
            SstScan.Empty
        else
            let startBlock =
                match endKey with
                | None -> blockCount - 1
                | Some key ->
                    let found = searchBlock key 0 blockCount partial
                    if found >= blockCount then blockCount - 1 else found

            SstScan.ofState
                {
                    Block = startBlock + 1
                    Entries = [||]
                    Pos = -1
                }
                (descStep mode startKey endKey partial)
                (fun _ -> ())

    /// 逆順走査（値なし）。
    let rangeScanDescPartialSkipped (startKey: byte array option) (endKey: byte array option) (partial: SstReadInfo) =
        rangeScanDescPartialWith SkipValues startKey endKey partial

    /// 逆順走査（生値・compaction用）。
    let rangeScanDescPartialRaw (startKey: byte array option) (endKey: byte array option) (partial: SstReadInfo) =
        rangeScanDescPartialWith RawValues startKey endKey partial

    /// 逆順走査（列マスク付き）。
    let rangeScanDescPartialMasked
        (mask: bool array)
        (startKey: byte array option)
        (endKey: byte array option)
        (partial: SstReadInfo)
        =
        let keepsNothing = mask.Length = 0 || Array.forall not mask
        rangeScanDescPartialWith (MaskValues(mask, keepsNothing)) startKey endKey partial

    /// 逆順走査（値を復号する）。
    let rangeScanDescPartial (startKey: byte array option) (endKey: byte array option) (partial: SstReadInfo) =
        rangeScanDescPartialWith DecodeValues startKey endKey partial

    /// Bloom filterでキーが含まれ得るかを判定する。
    let private mayContainPartial (key: byte array) (partial: SstReadInfo) =
        match partial.Bloom with
        | None -> true
        | Some bloom -> Hashing.hashBytes key |> Hashing.mix |> BloomFilter.mightContain bloom

    /// 索引エントリが指すブロックを読む。
    let private readIndexBlock (indexEntry: SstIndexEntry) (partial: SstReadInfo) = readDecodedBlock partial indexEntry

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

    /// ブロックエントリの3つのvarintを読む（失敗ならNone）。
    let private readLookupVarints (data: byte array) (payloadLen: int) (pos: int) =
        let struct (ok1, shared, p1) = readVarintAt data payloadLen pos
        let struct (ok2, tailLen, p2) = readVarintAt data payloadLen p1
        let struct (ok3, valueLen, p3) = readVarintAt data payloadLen p2

        if ok1 && ok2 && ok3 then
            Some(shared, tailLen, valueLen, p3)
        else
            None

    /// ブロック内の1エントリのヘッダを読み、接頭辞長・キー末尾長・キー開始位置・値長を返す。
    let private readLookupHeader (data: byte array) (payloadLen: int) (prev: byte array) (pos: int) =
        match readLookupVarints data payloadLen pos with
        | None -> err (DbError.corruption "Sstable: ブロックのvarintが不正です")
        | Some(shared, tailLen, valueLen, p3) ->
            if shared > uint64 prev.Length then
                err (DbError.corruption "Sstable: 接頭辞長が直前のキーを超えています")
            elif
                tailLen > uint64 System.Int32.MaxValue
                || int tailLen > System.Int32.MaxValue - int shared
            then
                err (DbError.corruption "Sstable: キー長が不正です")
            elif int tailLen > payloadLen - p3 then
                err (DbError.corruption "Sstable: キーがブロックの終端を超えています")
            else
                let sharedLength = int shared
                let tailLength = int tailLen
                let valuePos = p3 + tailLength

                if valueLen > uint64 System.Int32.MaxValue || int valueLen > payloadLen - valuePos then
                    err (DbError.corruption "Sstable: 値がブロックの終端を超えています")
                else
                    ret struct (sharedLength, tailLength, p3, int valueLen)

    /// 値部分を復号する（列マスクを適用する場合がある）。
    let private decodeLookupValue
        (data: byte array)
        (mask: bool array)
        (keepsNothing: bool)
        (valuePos: int)
        (valueLen: int)
        =
        Cursor.createSlice data valuePos valueLen
        >>= SstEntry.decodeMaskedValueAt mask keepsNothing valueLen

    /// ブロック内の1エントリのヘッダを読み、キーと値の位置・長さを返す。
    let private readLookupEntry (data: byte array) (payloadLen: int) (prev: byte array) (pos: int) =
        readLookupHeader data payloadLen prev pos
        >>= fun struct (sharedLength, tailLength, keyStart, valueLength) ->
            let valuePos = keyStart + tailLength
            let entryKey = Array.zeroCreate<byte>(sharedLength + tailLength)
            Array.blit prev 0 entryKey 0 sharedLength
            Array.blit data keyStart entryKey sharedLength tailLength
            ret (entryKey, valuePos, valueLength)

    /// 可視ならエントリを返す。
    let private visibleEntryOf (visible: uint64 option) (entryKey: byte array) (seqNo: uint64) (value: Row option) =
        let isVisible =
            match visible with
            | Some s -> seqNo <= s
            | None -> true

        if isVisible then
            Some(SstEntry.make entryKey seqNo value)
        else
            None

    /// ブロック内を先頭から走査してキーを探す。
    [<TailCall>]
    let rec private scanLookupBlock
        (key: byte array)
        (mask: bool array)
        (keepsNothing: bool)
        (visible: uint64 option)
        (indexEntry: SstIndexEntry)
        (data: byte array)
        (payloadLen: int)
        (prev: byte array)
        (pos: int)
        =
        if pos >= payloadLen then
            if Bytes.compare prev indexEntry.LastKey <> 0 then
                err (DbError.corruption "Sstable: 索引のLastKeyとブロックが一致しません")
            else
                ret None
        else
            match readLookupEntry data payloadLen prev pos with
            | Error e -> err e
            | Ok(entryKey, valuePos, valueLength) ->
                if Bytes.compare prev entryKey > 0 then
                    err (DbError.corruption "Sstable: ブロック内のキーが昇順ではありません")
                else
                    let ordering = Bytes.compare entryKey key

                    if ordering < 0 then
                        scanLookupBlock
                            key
                            mask
                            keepsNothing
                            visible
                            indexEntry
                            data
                            payloadLen
                            entryKey
                            (valuePos + valueLength)
                    elif ordering > 0 then
                        ret None
                    else
                        match decodeLookupValue data mask keepsNothing valuePos valueLength with
                        | Ok(seqNo, value, _) ->
                            match visibleEntryOf visible entryKey seqNo value with
                            | Some e -> ret (Some e)
                            | None ->
                                scanLookupBlock
                                    key
                                    mask
                                    keepsNothing
                                    visible
                                    indexEntry
                                    data
                                    payloadLen
                                    entryKey
                                    (valuePos + valueLength)
                        | Error e -> err e

    /// 1ブロックを読み、チェックサムを検証して(data, payloadLen)を返す。
    let private readLookupBlock (indexEntry: SstIndexEntry) (partial: SstReadInfo) =
        readIndexBlock indexEntry partial
        >>= fun data ->
            let n = data.Length
            let payloadLen = n - 4

            if n < 4 then
                err (DbError.corruption "Sstable: ブロックにチェックサムがありません")
            elif Hashing.checksumRange data 0 payloadLen <> Bytes.readLE32 data payloadLen then
                err (DbError.corruption "Sstable: ブロックのチェックサム不一致")
            else
                ret (data, payloadLen)

    /// 1ブロックを検索する（チェックサムを検証してから走査）。
    let private lookupIndexEntry
        (key: byte array)
        (mask: bool array)
        (visible: uint64 option)
        (indexEntry: SstIndexEntry)
        (partial: SstReadInfo)
        =
        readLookupBlock indexEntry partial
        >>= fun (data, payloadLen) ->
            let keepsNothing = mask.Length = 0 || Array.forall not mask
            scanLookupBlock key mask keepsNothing visible indexEntry data payloadLen [||] 0

    /// 索引を先頭から辿って最初の可視版を探す。
    [<TailCall>]
    let rec private findIndexEntry
        (key: byte array)
        (mask: bool array)
        (visible: uint64 option)
        (i: int)
        (partial: SstReadInfo)
        =
        if i >= partial.Index.Length then
            ret None
        else
            let indexEntry = partial.Index.[i]

            match lookupIndexEntry key mask visible indexEntry partial with
            | Ok(Some e) -> ret (Some e)
            | Ok None ->
                if Bytes.compare indexEntry.LastKey key = 0 then
                    findIndexEntry key mask visible (i + 1) partial
                else
                    ret None
            | Error e -> err e

    /// 部分読みで1キーを検索する。
    /// 同一キーの複数版はSeqNo降順で並ぶので、最初の可視版を返す。
    /// 可視版がブロック末尾まで無い場合は、次のブロックに古い版が続く可能性があるため読み進める。
    let private lookupWith (key: byte array) (mask: bool array) (visible: uint64 option) (partial: SstReadInfo) =
        if not (mayContainPartial key partial) then
            ret None
        else
            findIndexEntry key mask visible (searchBlock key 0 partial.Index.Length partial) partial

    /// 列マスクに従って必要な列だけ復号して1キーを検索する。
    let lookupMasked (key: byte array) (mask: bool array) (visible: uint64 option) (partial: SstReadInfo) =
        lookupWith key mask visible partial

    /// ブロック内の1キーを検索し、次ブロックへ回すキーをcarriedへ積む。
    let private scanLookupGroupItem
        (results: SstEntry option array)
        (mask: bool array)
        (keepsNothing: bool)
        (visible: uint64 option)
        (partial: SstReadInfo)
        (block: int)
        (indexEntry: SstIndexEntry)
        (data: byte array)
        (payloadLen: int)
        (carried: (int * byte array * int) list)
        (_, key: byte array, i: int)
        =
        scanLookupBlock key mask keepsNothing visible indexEntry data payloadLen [||] 0
        |> Result.map (function
            | Some e ->
                results.[i] <- Some e
                carried
            | None ->
                if Bytes.compare indexEntry.LastKey key = 0 && block + 1 < partial.Index.Length then
                    (block + 1, key, i) :: carried
                else
                    carried)

    /// 1ブロックのキー群を検索し、次ブロックへ回すキーを返す。
    let private scanLookupGroup
        (results: SstEntry option array)
        (mask: bool array)
        (keepsNothing: bool)
        (visible: uint64 option)
        (partial: SstReadInfo)
        (block: int)
        (group: (int * byte array * int) list)
        =
        let indexEntry = partial.Index.[block]

        readLookupBlock indexEntry partial
        >>= fun (data, payloadLen) ->
            group
            |> List.fold
                (fun acc item ->
                    acc
                    >>= fun c ->
                        scanLookupGroupItem
                            results
                            mask
                            keepsNothing
                            visible
                            partial
                            block
                            indexEntry
                            data
                            payloadLen
                            c
                            item)
                (ret [])

    /// 複数キー検索のブロック群を順に処理する。
    [<TailCall>]
    let rec private scanLookupGroups
        (results: SstEntry option array)
        (mask: bool array)
        (keepsNothing: bool)
        (visible: uint64 option)
        (partial: SstReadInfo)
        (items: (int * byte array * int) list)
        =
        match items with
        | [] -> ret results
        | (block, _, _) :: _ ->
            let group, rest = items |> List.partition (fun (b, _, _) -> b = block)

            if block >= partial.Index.Length then
                scanLookupGroups results mask keepsNothing visible partial rest
            else
                match scanLookupGroup results mask keepsNothing visible partial block group with
                | Error e -> err e
                | Ok carried -> scanLookupGroups results mask keepsNothing visible partial (List.rev carried @ rest)

    /// 複数キーをブロック単位でまとめて検索する（部分読み）。
    /// 同じブロックに入るキーはブロックを1回だけ読み、その中で各キーを解決する。
    /// 戻り値は keys と同じ順（見つからないキーは None）。
    /// 可視版がブロック末尾で見つからない場合は、既存検索と同じく次ブロックへ続ける。
    let lookupManyMasked (keys: byte array array) (mask: bool array) (visible: uint64 option) (partial: SstReadInfo) =
        let results = Array.create keys.Length None
        let keepsNothing = mask.Length = 0 || Array.forall not mask

        let candidates =
            keys
            |> Array.mapi (fun i key -> i, key)
            |> Array.filter (fun (_, key) -> mayContainPartial key partial)

        if candidates.Length = 0 then
            ret results
        else
            candidates
            |> Array.map (fun (i, key) ->
                let block = searchBlock key 0 partial.Index.Length partial
                block, key, i)
            |> Array.sortWith (fun (b1, k1, _) (b2, k2, _) ->
                let c = compare b1 b2
                if c <> 0 then c else Bytes.compare k1 k2)
            |> Array.toList
            |> scanLookupGroups results mask keepsNothing visible partial
