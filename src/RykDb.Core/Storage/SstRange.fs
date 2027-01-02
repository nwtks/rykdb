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

    /// 昇順走査の固定設定（走査中は不変）。
    type private AscScanConfig =
        {
            Stream: Lazy<System.IO.FileStream>
            Mode: ValueMode
            StartKey: byte array
            Limit: int
            BatchBlocks: int
            Partial: SstReadInfo
        }

    /// 昇順走査の現在のブロック位置（ブロック単位で更新する）。
    type private AscBlockCursor =
        {
            Config: AscScanConfig
            Block: int
            Raw: byte array
            StartOffset: int
            BatchEnd: int
        }

    /// 昇順走査の状態（ブロック内の位置と返した件数）。
    type private AscScanState =
        {
            Cursor: AscBlockCursor
            Entries: SstEntry array
            Pos: int
            Count: int
        }

    /// 昇順走査のストリームを閉じる。
    let private closeAscScanObj (stateObj: obj) =
        let state = unbox<AscScanState> stateObj
        closeScanStream state.Cursor.Config.Stream

    /// 昇順走査の1段。
    /// ブロックの読み込み・解析・開始キー未満のスキップを進め、
    /// 返す行があるときだけ次の状態を継続へ埋め込む。
    /// 継続そのものを `SstScan.ofObjState` へ渡すため自己参照が要る。
    let rec private ascStepObj (stateObj: obj) =
        let state = unbox<AscScanState> stateObj
        let cursor = state.Cursor
        let cfg = cursor.Config

        if state.Pos >= state.Entries.Length then
            if cfg.Limit > 0 && state.Count >= cfg.Limit then
                closeScanStream cfg.Stream
                SstStepDone
            elif cursor.Block >= cfg.Partial.Index.Length then
                closeScanStream cfg.Stream
                SstStepDone
            elif cursor.Block < cursor.BatchEnd then
                match SstBlock.parseRawBlock cfg.Mode cursor.Raw cursor.StartOffset cursor.Block cfg.Partial with
                | Ok entries ->
                    ascStepObj (
                        box
                            {
                                Cursor = { cursor with Block = cursor.Block + 1 }
                                Entries = entries
                                Pos = 0
                                Count = state.Count
                            }
                    )
                | Error e ->
                    closeScanStream cfg.Stream
                    SstStepError e
            else
                match SstBlock.readRawBatch cfg.Stream cfg.BatchBlocks cursor.Block cfg.Partial with
                | Ok(raw, startOffset, batchEnd) ->
                    ascStepObj (
                        box
                            { state with
                                Cursor =
                                    { cursor with
                                        Raw = raw
                                        StartOffset = startOffset
                                        BatchEnd = batchEnd
                                    }
                            }
                    )
                | Error e ->
                    closeScanStream cfg.Stream
                    SstStepError e
        elif cfg.Limit > 0 && state.Count >= cfg.Limit then
            closeScanStream cfg.Stream
            SstStepDone
        elif Bytes.compare (SstEntry.key state.Entries.[state.Pos]) cfg.StartKey < 0 then
            ascStepObj (box { state with Pos = state.Pos + 1 })
        else
            let entry = state.Entries.[state.Pos]

            let advanced =
                { state with
                    Pos = state.Pos + 1
                    Count = state.Count + 1
                }

            SstStepEntry(entry, SstScan.ofObjState (box advanced) ascStepObj closeAscScanObj)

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
            let config =
                {
                    Stream = stream
                    Mode = mode
                    StartKey = startKey
                    Limit = limit
                    BatchBlocks = batchBlocks
                    Partial = partial
                }

            let initial =
                {
                    Cursor =
                        {
                            Config = config
                            Block = startBlock
                            Raw = [||]
                            StartOffset = 0
                            BatchEnd = 0
                        }
                    Entries = [||]
                    Pos = 0
                    Count = 0
                }

            SstScan.ofObjState (box initial) ascStepObj closeAscScanObj

    /// 値を復号せずに走査する（compaction用）。
    let rangeScanPartialRaw = rangeScanPartialWith RawValues

    /// 値を復号せず、空の行だけを返す（列が不要なクエリ用）。
    let rangeScanPartialSkipped = rangeScanPartialWith SkipValues

    /// 列マスクに従って必要な列だけ復号する。
    /// 「どの列も要らない」は走査の構築時に1回だけ判定する。
    let rangeScanPartialMasked (mask: Mask) =
        let keepsNothing = mask.Length = 0 || Array.forall not mask
        rangeScanPartialWith (MaskValues(mask, keepsNothing))

    /// 値を復号しながら走査する（通常のクエリ・検証用）。
    let rangeScanPartial = rangeScanPartialWith DecodeValues

    /// 逆順走査の固定設定（走査中は不変）。
    type private DescScanConfig =
        {
            Mode: ValueMode
            StartKey: byte array option
            EndKey: byte array option
            Partial: SstReadInfo
        }

    /// 逆順走査の状態（固定設定とブロック番号・ブロック内の位置）。
    type private DescScanState =
        {
            Config: DescScanConfig
            Block: int
            Entries: SstEntry array
            Pos: int
        }

    /// 逆順走査用に索引が指すブロックを読む。
    let private readReverseBlock (indexEntry: SstIndexEntry) (partial: SstReadInfo) =
        SstBlock.readDecodedBlockEntry partial indexEntry

    /// 逆順走査でエントリが範囲外か（上限超えは飛ばす、下限未満は終了）。
    let private descEntryRange (startKey: byte array option) (endKey: byte array option) (e: SstEntry) =
        let belowLower =
            startKey |> Option.exists (fun k -> Bytes.compare (SstEntry.key e) k < 0)

        let tooHigh =
            endKey |> Option.exists (fun k -> Bytes.compare (SstEntry.key e) k > 0)

        tooHigh, belowLower

    /// 逆順走査の次エントリ（キー降順。同一キーのSeqNo順は問わない）。
    /// ブロックは末尾から1つずつ読み、`endKey` より大きいキーは飛ばす。
    [<TailCall>]
    let rec private descNext (state: DescScanState) =
        let cfg = state.Config

        if state.Pos >= 0 then
            let e = state.Entries.[state.Pos]
            let nextState = { state with Pos = state.Pos - 1 }
            let tooHigh, belowLower = descEntryRange cfg.StartKey cfg.EndKey e

            if tooHigh then descNext nextState
            elif belowLower then ret None
            else ret (Some(e, nextState))
        elif state.Block <= 0 then
            ret None
        else
            let blockIndex = state.Block - 1

            match readReverseBlock cfg.Partial.Index.[blockIndex] cfg.Partial with
            | Ok(entry, raw) ->
                match SstBlock.parseBlockAtEntry cfg.Mode entry raw 0 raw.Length with
                | Ok entries ->
                    descNext
                        {
                            Config = cfg
                            Block = blockIndex
                            Entries = entries
                            Pos = entries.Length - 1
                        }
                | Error e -> err e
            | Error e -> err e

    /// 逆順走査はファイルハンドルを持たない。
    let private descCloseObj (_: obj) = ()

    /// 逆順走査の1段（`rangeScanDescPartialWith` の走査関数）。
    /// 継続そのものを `SstScan.ofObjState` へ渡すため自己参照が要り、
    /// 戻り値を組に詰めるので末尾呼び出しにはできない（他の走査継続と同じ形）。
    let rec private descStepObj (stateObj: obj) =
        match descNext (unbox<DescScanState> stateObj) with
        | Ok(Some(entry, nextState)) -> SstStepEntry(entry, SstScan.ofObjState (box nextState) descStepObj descCloseObj)
        | Ok None -> SstStepDone
        | Error e -> SstStepError e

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

            let config =
                {
                    Mode = mode
                    StartKey = startKey
                    EndKey = endKey
                    Partial = partial
                }

            SstScan.ofObjState
                (box
                    {
                        Config = config
                        Block = startBlock + 1
                        Entries = [||]
                        Pos = -1
                    })
                descStepObj
                descCloseObj

    /// 逆順走査（値なし）。
    let rangeScanDescPartialSkipped (startKey: byte array option) (endKey: byte array option) (partial: SstReadInfo) =
        rangeScanDescPartialWith SkipValues startKey endKey partial

    /// 逆順走査（列マスク付き）。
    let rangeScanDescPartialMasked
        (mask: Mask)
        (startKey: byte array option)
        (endKey: byte array option)
        (partial: SstReadInfo)
        =
        let keepsNothing = mask.Length = 0 || Array.forall not mask
        rangeScanDescPartialWith (MaskValues(mask, keepsNothing)) startKey endKey partial

    /// 逆順走査（値を復号する）。
    let rangeScanDescPartial (startKey: byte array option) (endKey: byte array option) (partial: SstReadInfo) =
        rangeScanDescPartialWith DecodeValues startKey endKey partial
