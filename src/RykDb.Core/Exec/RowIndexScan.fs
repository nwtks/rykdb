// ===========================================================================
// RowIndexScan — 索引スキャンの状態機械（store走査とtxnスロットのマージ）。
// 依存: Bytes / DbError / Op / Row / SstEntry / SstScan
// ===========================================================================

namespace RykDb.Core

module internal RowIndexScan =
    /// スロット配列と件数を作る。
    let private slotArrayWithCountOf (slots: (byte array * Row option) list) =
        let arr = List.toArray slots
        arr, arr.Length

    /// 索引スキャンの固定設定（走査中は不変）。
    type private IndexScanConfig =
        {
            RowOf: byte array -> Result<Row, DbError>
            InRange: byte array -> bool
            SlotArr: (byte array * Row option) array
            SlotCount: int
        }

    /// 索引スキャンのマージ状態。
    type private IndexScanState =
        {
            SlotIndex: int
            Scan: SstScan
            StoreHead: SstEntry voption
            Chunk: SstEntry array
            ChunkPos: int
            ChunkStop: int
        }

    /// ストア走査の次のエントリを状態へ読み込む（チャンク内は位置だけ進める）。
    [<TailCall>]
    let rec private loadNextStore (state: IndexScanState) =
        if state.ChunkPos < state.ChunkStop then
            ret (
                Some
                    { state with
                        StoreHead = ValueSome state.Chunk.[state.ChunkPos]
                        ChunkPos = state.ChunkPos + 1
                    }
            )
        else
            match SstScan.nextStep state.Scan with
            | SstStepEntries(entries, start, stop, rest) ->
                if start < stop then
                    ret (
                        Some
                            { state with
                                StoreHead = ValueSome entries.[start]
                                Chunk = entries
                                ChunkPos = start + 1
                                ChunkStop = stop
                                Scan = rest
                            }
                    )
                else
                    loadNextStore { state with Scan = rest }
            | SstStepDone -> Ok None
            | SstStepError e -> Error e

    /// 残りスロットだけを出力する状態。
    type private IndexSlotState = { SlotIndex: int }

    /// 残りスロットを出力する1ステップ（storeは尽きている）。
    [<TailCall>]
    let rec private indexSlotLoop (configObj: obj) (config: IndexScanConfig) (slotIndex: int) =
        if slotIndex >= config.SlotCount then
            OpStep.OpDone
        else
            let sk, sv = config.SlotArr.[slotIndex]

            match sv with
            | Some _ ->
                match config.RowOf sk with
                | Ok row -> OpStep.OpRow(row, Op.ofState configObj (box { SlotIndex = slotIndex + 1 }) indexSlotStep)
                | Error e -> OpStep.OpError e
            | None -> indexSlotLoop configObj config (slotIndex + 1)

    /// 残りスロット出力の1ステップ（`Op.ofState` 用）。
    and private indexSlotStep (configObj: obj) (stateObj: obj) =
        let config = unbox<IndexScanConfig> configObj
        let state = unbox<IndexSlotState> stateObj
        indexSlotLoop configObj config state.SlotIndex

    /// storeの走査とスロットをキー順にマージして1ステップ進める。
    /// 先読みしたstoreエントリは `StoreHead` に保持し、スロットが先にあるときも走査を読み戻さない。
    [<TailCall>]
    let rec private indexMergeLoop (configObj: obj) (config: IndexScanConfig) (state: IndexScanState) =
        match state.StoreHead with
        | ValueSome e ->
            if state.SlotIndex >= config.SlotCount then
                if (SstEntry.value e).IsNone then
                    indexMergeLoop configObj config { state with StoreHead = ValueNone }
                else
                    emitIndexRow configObj config { state with StoreHead = ValueNone } (SstEntry.key e)
            else
                let sk, sv = config.SlotArr.[state.SlotIndex]

                match Bytes.compare (SstEntry.key e) sk with
                | c when c < 0 ->
                    if (SstEntry.value e).IsNone then
                        indexMergeLoop configObj config { state with StoreHead = ValueNone }
                    else
                        emitIndexRow configObj config { state with StoreHead = ValueNone } (SstEntry.key e)
                | 0 ->
                    let nextSlotIndex = state.SlotIndex + 1

                    if sv.IsNone then
                        indexMergeLoop
                            configObj
                            config
                            { state with
                                SlotIndex = nextSlotIndex
                                StoreHead = ValueNone
                            }
                    else
                        emitIndexRow
                            configObj
                            config
                            { state with
                                SlotIndex = nextSlotIndex
                                StoreHead = ValueNone
                            }
                            sk
                | _ ->
                    let nextSlotIndex = state.SlotIndex + 1

                    if sv.IsNone then
                        indexMergeLoop configObj config { state with SlotIndex = nextSlotIndex }
                    else
                        emitIndexRow configObj config { state with SlotIndex = nextSlotIndex } sk
        | ValueNone ->
            match loadNextStore state with
            | Ok(Some next) ->
                match next.StoreHead with
                | ValueSome e ->
                    if config.InRange(SstEntry.key e) then
                        indexMergeLoop configObj config next
                    else
                        SstScan.dispose next.Scan
                        indexSlotLoop configObj config next.SlotIndex
                | ValueNone -> indexMergeLoop configObj config next
            | Ok None -> indexSlotLoop configObj config state.SlotIndex
            | Error e ->
                SstScan.dispose state.Scan
                OpStep.OpError e

    /// 索引キーから行を復号して1行返す（失敗時は走査を閉じる）。
    and private emitIndexRow (configObj: obj) (config: IndexScanConfig) (nextState: IndexScanState) (key: byte array) =
        match config.RowOf key with
        | Ok row -> OpStep.OpRow(row, Op.ofState configObj (box nextState) indexMergeStep)
        | Error e ->
            SstScan.dispose nextState.Scan
            OpStep.OpError e

    /// 索引スキャンの1ステップ（`Op.ofState` 用）。
    and private indexMergeStep (configObj: obj) (stateObj: obj) =
        let config = unbox<IndexScanConfig> configObj
        let state = unbox<IndexScanState> stateObj
        indexMergeLoop configObj config state

    /// 索引スキャン。
    /// storeの走査とtransactionのスロットをキーでマージする。
    let opOfIndexScan
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slots: (byte array * Row option) list)
        (scan: SstScan)
        =
        let slotArr, slotCount = slotArrayWithCountOf slots

        let config =
            {
                RowOf = rowOf
                InRange = inRange
                SlotArr = slotArr
                SlotCount = slotCount
            }

        let state =
            {
                SlotIndex = 0
                Scan = scan
                StoreHead = ValueNone
                Chunk = [||]
                ChunkPos = 0
                ChunkStop = 0
            }

        Op.ofState (box config) (box state) indexMergeStep
