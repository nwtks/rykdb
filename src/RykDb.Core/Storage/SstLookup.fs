// ===========================================================================
// SstLookup — SSTableの単一キー点検索（索引二分探索とブロック内走査）。
// 依存: Bytes / DbError / SstBlock / SstEntry / SstLookupBlock
// ===========================================================================

namespace RykDb.Core

/// 単一キーの点検索。
/// Bloom filterで枝刈りし、IndexのLastKeyを二分探索して該当ブロックを走査する。
/// 可視版がブロック末尾まで無い場合は、同じキーを含む次のブロックへ読み進める。
module internal SstLookup =
    /// ブロック内を先頭から走査して1キーを探す本体。
    /// `buf` の [0, prevLen) が直前キー、`nextPos` が次に読むエントリの位置。
    /// ここまでの直前に読んだキーが索引のLastKeyと一致することをブロック終端で確かめる。
    [<TailCall>]
    let rec private scanLookupBlockFrom
        (key: byte array)
        (mask: Mask)
        (keepsNothing: bool)
        (visible: uint64 option)
        (indexEntry: SstIndexEntry)
        (data: byte array)
        (payloadLen: int)
        (buf: byte array)
        (prevLen: int)
        (nextPos: int)
        =
        if nextPos >= payloadLen then
            if SstLookupBlock.compareBufferKey buf prevLen indexEntry.LastKey <> 0 then
                DbError.corruption "Sstable: 索引のLastKeyとブロックが一致しません" |> err
            else
                ret None
        else
            match SstLookupBlock.entryHeaderAt data payloadLen nextPos with
            | SstLookupBlock.EntryHeaderOk(shared, tailLength, keyStart, valueLength) ->
                let valuePos = keyStart + tailLength

                if shared > prevLen then
                    DbError.corruption "Sstable: 接頭辞長が直前のキーを超えています" |> err
                elif
                    prevLen > shared
                    && SstLookupBlock.comparePrevTail buf shared prevLen data keyStart tailLength > 0
                then
                    DbError.corruption "Sstable: ブロック内のキーが昇順ではありません" |> err
                else
                    let buf = SstLookupBlock.writeEntryKey buf shared data keyStart tailLength
                    let prevLen = shared + tailLength
                    let ordering = SstLookupBlock.compareBufferKey buf prevLen key

                    if ordering < 0 then
                        scanLookupBlockFrom
                            key
                            mask
                            keepsNothing
                            visible
                            indexEntry
                            data
                            payloadLen
                            buf
                            prevLen
                            (valuePos + valueLength)
                    elif ordering > 0 then
                        ret None
                    else
                        match SstLookupBlock.decodeLookupValue data mask keepsNothing valuePos valueLength with
                        | DbOk struct (seqNo, value) ->
                            if visible |> Option.forall (fun s -> seqNo <= s) then
                                ret (Some(SstEntry.make (Array.sub buf 0 prevLen) seqNo value))
                            else
                                scanLookupBlockFrom
                                    key
                                    mask
                                    keepsNothing
                                    visible
                                    indexEntry
                                    data
                                    payloadLen
                                    buf
                                    prevLen
                                    (valuePos + valueLength)
                        | DbErr e -> err e
            | SstLookupBlock.EntryHeaderError e -> err e

    /// ブロック内を先頭から走査して1キーを探す。
    /// キーの再構成はバッファを再利用し、エントリごとにキー配列を作らない。
    let private scanLookupBlock
        (key: byte array)
        (mask: Mask)
        (keepsNothing: bool)
        (visible: uint64 option)
        (indexEntry: SstIndexEntry)
        (data: byte array)
        (payloadLen: int)
        =
        scanLookupBlockFrom
            key
            mask
            keepsNothing
            visible
            indexEntry
            data
            payloadLen
            (Array.zeroCreate<byte>(max 64 key.Length))
            0
            0

    /// 1ブロックを検索する（チェックサムを検証してから走査）。
    let private lookupIndexEntry
        (key: byte array)
        (mask: Mask)
        (visible: uint64 option)
        (indexEntry: SstIndexEntry)
        (partial: SstReadInfo)
        =
        SstLookupBlock.readLookupBlock indexEntry partial
        >>= fun (data, payloadLen) ->
            let keepsNothing = mask.Length = 0 || Array.forall not mask
            scanLookupBlock key mask keepsNothing visible indexEntry data payloadLen

    /// 索引を先頭から辿って最初の可視版を探す。
    [<TailCall>]
    let rec private findIndexEntry
        (key: byte array)
        (mask: Mask)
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
    let lookupMasked (key: byte array) (mask: Mask) (visible: uint64 option) (partial: SstReadInfo) =
        if not (SstLookupBlock.mayContainPartial key partial) then
            ret None
        else
            findIndexEntry key mask visible (SstBlock.searchBlock key 0 partial.Index.Length partial) partial
