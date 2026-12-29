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
        }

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
    /// 先読みしたstoreエントリは `storeHead` に保持し、スロットが先にあるときも走査を読み戻さない。
    [<TailCall>]
    let rec private indexMergeLoop
        (configObj: obj)
        (config: IndexScanConfig)
        (slotIndex: int)
        (scan: SstScan)
        (storeHead: SstEntry voption)
        =
        match storeHead with
        | ValueSome e ->
            if slotIndex >= config.SlotCount then
                if (SstEntry.value e).IsNone then
                    indexMergeLoop configObj config slotIndex scan ValueNone
                else
                    let nextState =
                        {
                            SlotIndex = slotIndex
                            Scan = scan
                            StoreHead = ValueNone
                        }

                    emitIndexRow configObj config nextState (SstEntry.key e)
            else
                let sk, sv = config.SlotArr.[slotIndex]

                match Bytes.compare (SstEntry.key e) sk with
                | c when c < 0 ->
                    if (SstEntry.value e).IsNone then
                        indexMergeLoop configObj config slotIndex scan ValueNone
                    else
                        let nextState =
                            {
                                SlotIndex = slotIndex
                                Scan = scan
                                StoreHead = ValueNone
                            }

                        emitIndexRow configObj config nextState (SstEntry.key e)
                | 0 ->
                    let nextSlotIndex = slotIndex + 1

                    if sv.IsNone then
                        indexMergeLoop configObj config nextSlotIndex scan ValueNone
                    else
                        let nextState =
                            {
                                SlotIndex = nextSlotIndex
                                Scan = scan
                                StoreHead = ValueNone
                            }

                        emitIndexRow configObj config nextState sk
                | _ ->
                    let nextSlotIndex = slotIndex + 1

                    if sv.IsNone then
                        indexMergeLoop configObj config nextSlotIndex scan storeHead
                    else
                        let nextState =
                            {
                                SlotIndex = nextSlotIndex
                                Scan = scan
                                StoreHead = storeHead
                            }

                        emitIndexRow configObj config nextState sk
        | ValueNone ->
            match SstScan.nextStep scan with
            | SstStepEntry(e, rest) ->
                if config.InRange(SstEntry.key e) then
                    indexMergeLoop configObj config slotIndex rest (ValueSome e)
                else
                    SstScan.dispose rest
                    indexSlotLoop configObj config slotIndex
            | SstStepDone -> indexSlotLoop configObj config slotIndex
            | SstStepError e ->
                SstScan.dispose scan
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
        indexMergeLoop configObj config state.SlotIndex state.Scan state.StoreHead

    /// 索引スキャン。
    /// storeの走査とtransactionのスロットをキーでマージする。
    /// <remarks>
    /// 索引値は空なので、行はキーから復号する。
    /// `slots` の値（`Some` / `None`）は存在・削除の区別にだけ使い、中身は読まない。
    /// engineはtombstoneを返さない契約なので、`e.Value.IsNone` は防御分岐。
    /// </remarks>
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
            }

        Op.ofState (box config) (box state) indexMergeStep
