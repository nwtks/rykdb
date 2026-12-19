// ===========================================================================
// SstRange — SSTableの範囲走査（昇順・降順の遅延走査）。
// 依存: Bytes / IoBuffer / SstBlock / SstEntry / SstScan
// ===========================================================================

namespace RykDb.Core

module internal SstRange =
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
                    match SstBlock.parseRawBlock mode raw startOffset i partial with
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
                    match SstBlock.readRawBatch stream batchBlocks i partial with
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
                match SstBlock.readRawBatch stream batchBlocks startBlock partial with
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
        let startBlock = SstBlock.searchBlock startKey 0 partial.Index.Length partial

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
        SstBlock.readDecodedBlock partial indexEntry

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
                match SstBlock.parseBlockAt mode raw 0 raw.Length with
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
                    let found = SstBlock.searchBlock key 0 blockCount partial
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
