// ===========================================================================
// SstReader — SSTableの開梱・Footer/索引解析・全体検証と公開ファサード。
// 依存: BloomFilter / Bytes / Cursor / DbError / Hashing / IoBuffer / Reader / SstBlock / SstEntry / SstFormat / SstLookup / SstRange
// ===========================================================================

namespace RykDb.Core

/// SSTableの全データブロックを検証した結果。
type internal SstVerifyStats =
    {
        /// 検証したブロック数。
        BlocksChecked: int
        /// 検証したエントリ数。
        EntriesChecked: int64
    }

module internal SstReader =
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
                return! DbError.corruption "Sstable: 索引の位置が不正です" |> err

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
            SstBlock.readItems (fun c _ -> decodeIndexEntry c) (Cursor.create bytes) ()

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
                DbError.corruption "Sstable: 索引の範囲がファイル外です" |> err
            else
                match prev with
                | Some prevEntry ->
                    match indexOrderOf prevEntry entry with
                    | IndexOverlap -> DbError.corruption "Sstable: 索引の範囲が重なっています" |> err
                    | IndexOutOfOrder -> DbError.corruption "Sstable: 索引のLastKeyが昇順ではありません" |> err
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

    /// Footerを読む。
    let private readFooter (stream: System.IO.FileStream) (size: int) =
        let start = stream.Length - int64 size

        if start < 0L then
            None
        else
            let bytes = readRegion stream start size

            if System.Text.Encoding.ASCII.GetString(bytes, 0, SstFormat.Magic.Length) = SstFormat.Magic then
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
                return! DbError.corruption "Sstable: 部分読みメタデータのチェックサム不一致" |> err

            if (footer.EntryCount = 0) <> (indexEntries.Length = 0) then
                return! DbError.corruption "Sstable: エントリ数と索引の有無が一致しません" |> err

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
        match readFooter stream SstFormat.FooterSize with
        | None -> DbError.corruption "Sstable: Footerがありません" |> err
        | Some(footerStart, footerBytes) ->
            SstFormat.parseFooterBytes footerStart footerBytes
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
                DbError.corruption "Sstable: ブロックのエントリ数がFooterと一致しません" |> err
            elif maxSeq <> partial.MaxSeqNo then
                DbError.corruption "Sstable: MaxSeqNoがFooterと一致しません" |> err
            else
                ret
                    {
                        BlocksChecked = partial.Index.Length
                        EntriesChecked = total
                    }
        else
            let ie = partial.Index.[i]
            let stored = readRegion stream (int64 ie.Offset) ie.Length

            match SstBlock.decodeStoredBlock partial.FormatVersion stored 0 stored.Length with
            | Ok bytes ->
                match SstBlock.parseBlockAt RawValues bytes 0 bytes.Length with
                | Ok entries ->
                    match SstBlock.validateParsedBlock i partial entries with
                    | Ok entries ->
                        let blockMax = entries |> Array.fold (fun acc e -> max acc (SstEntry.seqNo e)) 0UL
                        verifyBlocksLoop stream (i + 1) (total + int64 entries.Length) (max maxSeq blockMax) partial
                    | Error e -> err e
                | Error e -> err e
            | Error e -> err e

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
                    DbError.corruption "Sstable: MaxSeqNoがFooterと一致しません" |> err
            else
                DbError.corruption "Sstable: エントリ数と索引の有無が一致しません" |> err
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
