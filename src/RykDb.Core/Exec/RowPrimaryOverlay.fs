// ===========================================================================
// RowPrimaryOverlay — 主キー走査のoverlay（txnスロットとストア行のマージ）。
// 依存: Bytes / DbError / Op / RowKey
// ===========================================================================

namespace RykDb.Core

module internal RowPrimaryOverlay =
    /// 主キーoverlayの固定設定（走査中は不変）。
    type private OverlayConfig =
        {
            KeyOf: Row -> DbResult<byte array>
            SlotArr: (byte array * Row option) array
            SlotCount: int
        }

    /// 主キーoverlayのマージ状態。
    type private OverlayMergeState =
        {
            SlotIndex: int
            Cur: Op
            StoreHead: Row voption
        }

    /// storeが尽きたあとに残りスロットだけを出力する状態。
    type private OverlaySlotState = { SlotIndex: int }

    /// 残りスロットを出力する1ステップ（storeは尽きている）。
    [<TailCall>]
    let rec private overlaySlotLoop (configObj: obj) (config: OverlayConfig) (slotIndex: int) =
        if slotIndex >= config.SlotCount then
            OpStep.OpDone
        else
            match config.SlotArr.[slotIndex] with
            | _, Some v ->
                let continuation =
                    if slotIndex + 1 >= config.SlotCount then
                        Op.Empty
                    else
                        Op.ofState configObj (box { SlotIndex = slotIndex + 1 }) overlaySlotStep

                OpStep.OpRow(v, continuation)
            | _, None -> overlaySlotLoop configObj config (slotIndex + 1)

    /// 残りスロット出力の1ステップ（`Op.ofState` 用）。
    and private overlaySlotStep (configObj: obj) (stateObj: obj) =
        let config = unbox<OverlayConfig> configObj
        let state = unbox<OverlaySlotState> stateObj
        overlaySlotLoop configObj config state.SlotIndex

    /// store行とtxnスロットをキー順にマージして1ステップ進める。
    [<TailCall>]
    let rec private overlayMergeLoop
        (configObj: obj)
        (config: OverlayConfig)
        (slotIndex: int)
        (cur: Op)
        (storeHead: Row voption)
        =
        if slotIndex >= config.SlotCount then
            match storeHead with
            | ValueSome row ->
                let nextState =
                    {
                        SlotIndex = slotIndex
                        Cur = cur
                        StoreHead = ValueNone
                    }

                emitOverlayRow configObj config nextState row
            | ValueNone -> Op.next cur
        else
            match storeHead with
            | ValueNone ->
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone -> overlaySlotLoop configObj config slotIndex
                | OpStep.OpRow(row, nxt) -> overlayMergeLoop configObj config slotIndex nxt (ValueSome row)
            | ValueSome row ->
                let sk, sv = config.SlotArr.[slotIndex]

                match config.KeyOf row with
                | DbErr e -> OpStep.OpError e
                | DbOk rk ->
                    match Bytes.compare rk sk with
                    | c when c < 0 ->
                        let nextState =
                            {
                                SlotIndex = slotIndex
                                Cur = cur
                                StoreHead = ValueNone
                            }

                        emitOverlayRow configObj config nextState row
                    | 0 ->
                        match sv with
                        | Some v ->
                            let nextState =
                                {
                                    SlotIndex = slotIndex + 1
                                    Cur = cur
                                    StoreHead = ValueNone
                                }

                            emitOverlayRow configObj config nextState v
                        | None -> overlayMergeLoop configObj config (slotIndex + 1) cur ValueNone
                    | _ ->
                        match sv with
                        | Some v ->
                            let nextState =
                                {
                                    SlotIndex = slotIndex + 1
                                    Cur = cur
                                    StoreHead = ValueSome row
                                }

                            emitOverlayRow configObj config nextState v
                        | None -> overlayMergeLoop configObj config (slotIndex + 1) cur storeHead

    /// 1行を返し、残りスロットとstoreの状態を継続へ埋め込む。
    and private emitOverlayRow (configObj: obj) (config: OverlayConfig) (nextState: OverlayMergeState) (row: Row) =
        let continuation =
            if nextState.SlotIndex >= config.SlotCount && nextState.StoreHead.IsNone then
                nextState.Cur
            else
                Op.ofState configObj (box nextState) overlayMergeStep

        OpStep.OpRow(row, continuation)

    /// 主キーoverlayの1ステップ（`Op.ofState` 用）。
    and private overlayMergeStep (configObj: obj) (stateObj: obj) =
        let config = unbox<OverlayConfig> configObj
        let state = unbox<OverlayMergeState> stateObj
        overlayMergeLoop configObj config state.SlotIndex state.Cur state.StoreHead

    /// 主キーでstore行とtxnスロットを重ねる。
    let overlayWithPk (schema: TableSchema) (slots: (byte array * Row option) list) (rows: Op) =
        if List.isEmpty slots then
            rows
        else
            let slotArr = List.toArray slots

            let config =
                {
                    KeyOf = RowKey.primaryV schema
                    SlotArr = slotArr
                    SlotCount = slotArr.Length
                }

            let state =
                {
                    SlotIndex = 0
                    Cur = rows
                    StoreHead = ValueNone
                }

            Op.ofState (box config) (box state) overlayMergeStep
