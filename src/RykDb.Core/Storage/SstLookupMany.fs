// ===========================================================================
// SstLookupMany — SSTableの複数キー点検索（ブロック単位でまとめて読む）。
// 依存: Bytes / DbError / SstBlock / SstEntry / SstLookupBlock
// ===========================================================================

namespace RykDb.Core

/// 複数キーの点検索。
/// キーを開始ブロックでグループ化し、同じブロックに入るキーをブロック1回の読みで解決する。
/// ブロック内はキー順に1回だけ走査し、可視版がブロック末尾で見つからないキーは次ブロックへ回す。
module internal SstLookupMany =
    /// ブロック内走査の位置（キーをまたいで引き継ぐ）。
    /// `ValuePos` が0以上なら、その位置のエントリを解析済みで未比較のまま持っている。
    [<Struct; NoEquality; NoComparison>]
    type private BlockWalk =
        {
            Buf: byte array
            PrevLen: int
            NextPos: int
            ValuePos: int
            ValueLen: int
        }

    /// 同じキーが並ぶ範囲の終端（groupはキー昇順）。
    [<TailCall>]
    let rec private groupRunEnd (group: ResizeArray<byte array * int>) (key: byte array) (j: int) =
        if j < group.Count && Bytes.compare (fst group.[j]) key = 0 then
            groupRunEnd group key (j + 1)
        else
            j

    /// ブロック内の1キーを現在の位置から探す。
    /// 見つかれば `Some`、ブロック内に可視版が無ければ `None` を返す。
    /// 位置は後続のキーへ引き継ぐため戻り値で返す。
    [<TailCall>]
    let rec private findKeyInBlock
        (key: byte array)
        (mask: Mask)
        (keepsNothing: bool)
        (visible: uint64 option)
        (indexEntry: SstIndexEntry)
        (data: byte array)
        (payloadLen: int)
        (walk: BlockWalk)
        =
        if walk.ValuePos >= 0 then
            let ordering = SstLookupBlock.compareBufferKey walk.Buf walk.PrevLen key

            if ordering = 0 then
                match SstLookupBlock.decodeLookupValue data mask keepsNothing walk.ValuePos walk.ValueLen with
                | DbOk struct (seqNo, value) ->
                    if visible |> Option.forall (fun s -> seqNo <= s) then
                        let found = SstEntry.make (Array.sub walk.Buf 0 walk.PrevLen) seqNo value
                        ret struct ({ walk with ValuePos = -1 }, Some found)
                    else
                        findKeyInBlock
                            key
                            mask
                            keepsNothing
                            visible
                            indexEntry
                            data
                            payloadLen
                            { walk with ValuePos = -1 }
                | DbErr e -> err e
            elif ordering < 0 then
                findKeyInBlock key mask keepsNothing visible indexEntry data payloadLen { walk with ValuePos = -1 }
            else
                ret struct (walk, None)
        elif walk.NextPos >= payloadLen then
            if SstLookupBlock.compareBufferKey walk.Buf walk.PrevLen indexEntry.LastKey <> 0 then
                DbError.corruption "Sstable: 索引のLastKeyとブロックが一致しません" |> err
            else
                ret struct (walk, None)
        else
            match SstLookupBlock.entryHeaderAt data payloadLen walk.NextPos with
            | SstLookupBlock.EntryHeaderOk(shared, tailLength, keyStart, valueLength) ->
                let valuePos = keyStart + tailLength

                if shared > walk.PrevLen then
                    DbError.corruption "Sstable: 接頭辞長が直前のキーを超えています" |> err
                elif
                    walk.PrevLen > shared
                    && SstLookupBlock.comparePrevTail walk.Buf shared walk.PrevLen data keyStart tailLength > 0
                then
                    DbError.corruption "Sstable: ブロック内のキーが昇順ではありません" |> err
                else
                    let buf = SstLookupBlock.writeEntryKey walk.Buf shared data keyStart tailLength

                    findKeyInBlock
                        key
                        mask
                        keepsNothing
                        visible
                        indexEntry
                        data
                        payloadLen
                        {
                            Buf = buf
                            PrevLen = shared + tailLength
                            NextPos = valuePos + valueLength
                            ValuePos = valuePos
                            ValueLen = valueLength
                        }
            | SstLookupBlock.EntryHeaderError e -> err e

    /// 1ブロックのキー群（キー昇順）を検索する。
    /// ブロックを先頭から1回だけ走査し、キー順に突き合わせる。
    /// 見つからなかったキーのうちブロックの末尾キーと一致するものは、次のブロックへ回す（carried）。
    [<TailCall>]
    let rec private lookupGroupFrom
        (results: SstEntry option array)
        (mask: Mask)
        (keepsNothing: bool)
        (visible: uint64 option)
        (indexEntry: SstIndexEntry)
        (data: byte array)
        (payloadLen: int)
        (hasNextBlock: bool)
        (group: ResizeArray<byte array * int>)
        (carried: ResizeArray<byte array * int>)
        (gi: int)
        (walk: BlockWalk)
        =
        if gi >= group.Count then
            OkUnit
        else
            let key = fst group.[gi]
            let gj = groupRunEnd group key (gi + 1)

            match findKeyInBlock key mask keepsNothing visible indexEntry data payloadLen walk with
            | Ok struct (walk', found) ->
                let carry = found.IsNone && hasNextBlock && Bytes.compare indexEntry.LastKey key = 0

                for k in gi .. gj - 1 do
                    let _, i = group.[k]
                    results.[i] <- found

                    if carry then
                        carried.Add((key, i))

                lookupGroupFrom
                    results
                    mask
                    keepsNothing
                    visible
                    indexEntry
                    data
                    payloadLen
                    hasNextBlock
                    group
                    carried
                    gj
                    walk'
            | Error e -> err e

    /// ブロックごとのキー群を、ブロック番号の小さい順に処理する。
    [<TailCall>]
    let rec private lookupGroupsInOrder
        (results: SstEntry option array)
        (mask: Mask)
        (keepsNothing: bool)
        (visible: uint64 option)
        (partial: SstReadInfo)
        (groups: System.Collections.Generic.SortedDictionary<int, ResizeArray<byte array * int>>)
        =
        match Seq.tryHead groups with
        | Some first ->
            let block = first.Key
            let group = first.Value
            groups.Remove block |> ignore

            if block >= partial.Index.Length then
                lookupGroupsInOrder results mask keepsNothing visible partial groups
            else
                let indexEntry = partial.Index.[block]

                match SstLookupBlock.readLookupBlock indexEntry partial with
                | Ok(data, payloadLen) ->
                    let carried = ResizeArray<byte array * int>()

                    let walk =
                        {
                            Buf = Array.zeroCreate<byte> 64
                            PrevLen = 0
                            NextPos = 0
                            ValuePos = -1
                            ValueLen = 0
                        }

                    match
                        lookupGroupFrom
                            results
                            mask
                            keepsNothing
                            visible
                            indexEntry
                            data
                            payloadLen
                            (block + 1 < partial.Index.Length)
                            group
                            carried
                            0
                            walk
                    with
                    | Ok() ->
                        if carried.Count > 0 then
                            match groups.TryGetValue(block + 1) with
                            | true, nextGroup ->
                                nextGroup.AddRange carried
                                nextGroup.Sort(fun (k1, _) (k2, _) -> Bytes.compare k1 k2)
                            | _ -> groups.[block + 1] <- carried

                        lookupGroupsInOrder results mask keepsNothing visible partial groups
                    | Error e -> err e
                | Error e -> err e
        | None -> ret results

    /// 複数キーをブロック単位でまとめて検索する（部分読み）。
    /// 同じブロックに入るキーはブロックを1回だけ読み、ブロック内もキー順に1回だけ走査する。
    /// 戻り値は keys と同じ順（見つからないキーは None）。
    /// 可視版がブロック末尾で見つからない場合は、既存検索と同じく次ブロックへ続ける。
    let lookupManyMasked (keys: byte array array) (mask: Mask) (visible: uint64 option) (partial: SstReadInfo) =
        let results = Array.create keys.Length None
        let keepsNothing = mask.Length = 0 || Array.forall not mask

        let candidates =
            keys
            |> Array.mapi (fun i key -> i, key)
            |> Array.filter (fun (_, key) -> SstLookupBlock.mayContainPartial key partial)

        if candidates.Length = 0 then
            ret results
        else
            let sorted =
                candidates
                |> Array.map (fun (i, key) -> SstBlock.searchBlock key 0 partial.Index.Length partial, key, i)
                |> Array.sortWith (fun (b1, k1, _) (b2, k2, _) ->
                    let c = compare b1 b2
                    if c <> 0 then c else Bytes.compare k1 k2)

            let groups =
                System.Collections.Generic.SortedDictionary<int, ResizeArray<byte array * int>>()

            for block, key, i in sorted do
                match groups.TryGetValue block with
                | true, group -> group.Add((key, i))
                | _ ->
                    let group = ResizeArray<byte array * int>()
                    group.Add((key, i))
                    groups.[block] <- group

            lookupGroupsInOrder results mask keepsNothing visible partial groups
