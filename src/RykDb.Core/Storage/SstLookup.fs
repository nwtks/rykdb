// ===========================================================================
// SstLookup — SSTableの点検索（1キー・複数キーのブロック単位検索）。
// 依存: BloomFilter / Bytes / Cursor / DbError / Hashing / SstBlock / SstEntry
// ===========================================================================

namespace RykDb.Core

module internal SstLookup =
    /// Bloom filterでキーが含まれ得るかを判定する。
    let private mayContainPartial (key: byte array) (partial: SstReadInfo) =
        partial.Bloom
        |> Option.forall (fun bloom -> Hashing.hashBytes key |> Hashing.mix |> BloomFilter.mightContain bloom)

    /// 索引エントリが指すブロックを読む。
    let private readIndexBlock (indexEntry: SstIndexEntry) (partial: SstReadInfo) =
        SstBlock.readDecodedBlock partial indexEntry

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
        | Some(shared, tailLen, valueLen, p3) ->
            if shared > uint64 prev.Length then
                DbError.corruption "Sstable: 接頭辞長が直前のキーを超えています" |> err
            elif
                tailLen > uint64 System.Int32.MaxValue
                || int tailLen > System.Int32.MaxValue - int shared
            then
                DbError.corruption "Sstable: キー長が不正です" |> err
            elif int tailLen > payloadLen - p3 then
                DbError.corruption "Sstable: キーがブロックの終端を超えています" |> err
            else
                let sharedLength = int shared
                let tailLength = int tailLen
                let valuePos = p3 + tailLength

                if valueLen > uint64 System.Int32.MaxValue || int valueLen > payloadLen - valuePos then
                    DbError.corruption "Sstable: 値がブロックの終端を超えています" |> err
                else
                    ret struct (sharedLength, tailLength, p3, int valueLen)
        | None -> DbError.corruption "Sstable: ブロックのvarintが不正です" |> err

    /// 値部分を復号する（列マスクを適用する場合がある）。
    let private decodeLookupValue (data: byte array) (mask: Mask) (keepsNothing: bool) (valuePos: int) (valueLen: int) =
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
    let private visibleEntryOf (visible: uint64 option) (entryKey: byte array) (seqNo: uint64) (value: Row voption) =
        let isVisible = visible |> Option.forall (fun s -> seqNo <= s)

        if isVisible then
            Some(SstEntry.make entryKey seqNo value)
        else
            None

    /// ブロック内を先頭から走査してキーを探す。
    [<TailCall>]
    let rec private scanLookupBlock
        (key: byte array)
        (mask: Mask)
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
                DbError.corruption "Sstable: 索引のLastKeyとブロックが一致しません" |> err
            else
                ret None
        else
            match readLookupEntry data payloadLen prev pos with
            | Ok(entryKey, valuePos, valueLength) ->
                if Bytes.compare prev entryKey > 0 then
                    DbError.corruption "Sstable: ブロック内のキーが昇順ではありません" |> err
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
            | Error e -> err e

    /// 1ブロックを読み、チェックサムを検証して(data, payloadLen)を返す。
    let private readLookupBlock (indexEntry: SstIndexEntry) (partial: SstReadInfo) =
        readIndexBlock indexEntry partial
        >>= fun data ->
            let n = data.Length
            let payloadLen = n - 4

            if n < 4 then
                DbError.corruption "Sstable: ブロックにチェックサムがありません" |> err
            elif Hashing.checksumRange data 0 payloadLen <> Bytes.readLE32 data payloadLen then
                DbError.corruption "Sstable: ブロックのチェックサム不一致" |> err
            else
                ret (data, payloadLen)

    /// 1ブロックを検索する（チェックサムを検証してから走査）。
    let private lookupIndexEntry
        (key: byte array)
        (mask: Mask)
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
        if not (mayContainPartial key partial) then
            ret None
        else
            findIndexEntry key mask visible (SstBlock.searchBlock key 0 partial.Index.Length partial) partial

    /// ブロック内の1キーを検索し、次ブロックへ回すキーをcarriedへ積む。
    let private scanLookupGroupItem
        (results: SstEntry option array)
        (mask: Mask)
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
        (mask: Mask)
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
        (mask: Mask)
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
                | Ok carried -> scanLookupGroups results mask keepsNothing visible partial (List.rev carried @ rest)
                | Error e -> err e

    /// 複数キーをブロック単位でまとめて検索する（部分読み）。
    /// 同じブロックに入るキーはブロックを1回だけ読み、その中で各キーを解決する。
    /// 戻り値は keys と同じ順（見つからないキーは None）。
    /// 可視版がブロック末尾で見つからない場合は、既存検索と同じく次ブロックへ続ける。
    let lookupManyMasked (keys: byte array array) (mask: Mask) (visible: uint64 option) (partial: SstReadInfo) =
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
                let block = SstBlock.searchBlock key 0 partial.Index.Length partial
                block, key, i)
            |> Array.sortWith (fun (b1, k1, _) (b2, k2, _) ->
                let c = compare b1 b2
                if c <> 0 then c else Bytes.compare k1 k2)
            |> Array.toList
            |> scanLookupGroups results mask keepsNothing visible partial
