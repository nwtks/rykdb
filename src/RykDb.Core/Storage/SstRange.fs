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

    /// 開始キー未満のエントリを飛ばした、最初の位置。
    [<TailCall>]
    let rec private firstAtOrAfterStart (entries: SstEntry array) (i: int) (startKey: byte array) =
        if i >= entries.Length then
            entries.Length
        elif Bytes.compare (SstEntry.key entries.[i]) startKey < 0 then
            firstAtOrAfterStart entries (i + 1) startKey
        else
            i

    /// 昇順走査の1段。
    /// ブロックの読み込み・解析を進め、返すエントリがあるときはブロックの残りを
    /// 1つのチャンクとして返す（継続はブロック終端で1回だけ作る）。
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
        else
            let start = firstAtOrAfterStart state.Entries state.Pos cfg.StartKey

            if start >= state.Entries.Length then
                ascStepObj (
                    box
                        { state with
                            Pos = state.Entries.Length
                        }
                )
            else
                let stop =
                    if cfg.Limit > 0 then
                        min state.Entries.Length (start + (cfg.Limit - state.Count))
                    else
                        state.Entries.Length

                let advanced =
                    { state with
                        Pos = stop
                        Count = state.Count + (stop - start)
                    }

                SstStepEntries(state.Entries, start, stop, SstScan.ofObjState (box advanced) ascStepObj closeAscScanObj)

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

    /// 上限キーを超えるエントリを飛ばした、処理対象の最大インデックス（無ければ-1）。
    [<TailCall>]
    let rec private skipAboveEnd (entries: SstEntry array) (i: int) (endKey: byte array option) =
        if i < 0 then
            -1
        else
            match endKey with
            | Some k when Bytes.compare (SstEntry.key entries.[i]) k > 0 -> skipAboveEnd entries (i - 1) endKey
            | _ -> i

    /// 下限キー未満のエントリに当たる直前の、処理対象の最小インデックス。
    [<TailCall>]
    let rec private belowStartOf (entries: SstEntry array) (i: int) (startKey: byte array option) =
        if i < 0 then
            0
        else
            let below =
                startKey
                |> Option.exists (fun k -> Bytes.compare (SstEntry.key entries.[i]) k < 0)

            if below then
                i + 1
            else
                belowStartOf entries (i - 1) startKey

    /// 逆順走査はファイルハンドルを持たない。
    let private descCloseObj (_: obj) = ()

    /// 逆順走査の1段。
    /// ブロックを末尾から読み、範囲内の残りをキー降順（逆順配列）の1チャンクとして返す。
    let rec private descStepObj (stateObj: obj) =
        let state = unbox<DescScanState> stateObj
        let cfg = state.Config

        if state.Pos < 0 then
            if state.Block <= 0 then
                SstStepDone
            else
                let blockIndex = state.Block - 1

                match readReverseBlock cfg.Partial.Index.[blockIndex] cfg.Partial with
                | Ok(entry, raw) ->
                    match SstBlock.parseBlockAtEntry cfg.Mode entry raw 0 raw.Length with
                    | Ok entries ->
                        descStepObj (
                            box
                                {
                                    Config = cfg
                                    Block = blockIndex
                                    Entries = entries
                                    Pos = entries.Length - 1
                                }
                        )
                    | Error e -> SstStepError e
                | Error e -> SstStepError e
        else
            let entries = state.Entries
            let hi = skipAboveEnd entries state.Pos cfg.EndKey

            if hi < 0 then
                descStepObj (box { state with Pos = -1 })
            else
                let lo = belowStartOf entries hi cfg.StartKey

                if lo > hi then
                    SstStepDone
                else
                    let len = hi - lo + 1
                    let reversed = Array.init len (fun i -> entries.[hi - i])
                    let nextState = { state with Pos = lo - 1 }
                    SstStepEntries(reversed, 0, len, SstScan.ofObjState (box nextState) descStepObj descCloseObj)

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
