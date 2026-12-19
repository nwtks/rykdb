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
        match readFooter stream SstFormat.FooterSize with
        | None -> err (DbError.corruption "Sstable: Footerがありません")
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

            match SstBlock.decodeStoredBlock partial.FormatVersion stored 0 stored.Length with
            | Error e -> err e
            | Ok bytes ->
                match SstBlock.parseBlockAt RawValues bytes 0 bytes.Length with
                | Error e -> err e
                | Ok entries ->
                    match SstBlock.validateParsedBlock i partial entries with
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

    /// 値を復号せずに走査する（compaction用）。
    let rangeScanPartialRaw = SstRange.rangeScanPartialRaw

    /// 値を復号せず、空の行だけを返す（列が不要なクエリ用）。
    let rangeScanPartialSkipped = SstRange.rangeScanPartialSkipped

    /// 列マスクに従って必要な列だけ復号する。
    /// 「どの列も要らない」は走査の構築時に1回だけ判定する。
    let rangeScanPartialMasked = SstRange.rangeScanPartialMasked

    /// 値を復号しながら走査する（通常のクエリ・検証用）。
    let rangeScanPartial = SstRange.rangeScanPartial

    /// 逆順走査（値なし）。
    let rangeScanDescPartialSkipped = SstRange.rangeScanDescPartialSkipped

    /// 逆順走査（生値・compaction用）。
    let rangeScanDescPartialRaw = SstRange.rangeScanDescPartialRaw

    /// 逆順走査（列マスク付き）。
    let rangeScanDescPartialMasked = SstRange.rangeScanDescPartialMasked

    /// 逆順走査（値を復号する）。
    let rangeScanDescPartial = SstRange.rangeScanDescPartial

    /// 列マスクに従って必要な列だけ復号して1キーを検索する。
    let lookupMasked = SstLookup.lookupMasked

    /// 複数キーをブロック単位でまとめて検索する（部分読み）。
    /// 同じブロックに入るキーはブロックを1回だけ読み、その中で各キーを解決する。
    /// 戻り値は keys と同じ順（見つからないキーは None）。
    /// 可視版がブロック末尾で見つからない場合は、既存検索と同じく次ブロックへ続ける。
    let lookupManyMasked = SstLookup.lookupManyMasked
