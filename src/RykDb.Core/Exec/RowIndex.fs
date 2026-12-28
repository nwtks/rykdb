// ===========================================================================
// RowIndex — 索引を使った読み取り（prefix・範囲・降順）。
// 依存: Bytes / Cursor / DbError / KeyBuilder / Op / OrderPreserving / RowAccess / RowStore / SqlValue / SstEntry / SstScan / Transaction
// ===========================================================================

namespace RykDb.Core

module internal RowIndex =
    /// 等値prefix内のキーかを判定する関数を作る。
    let private inEqualityPrefixOf (prefix: byte array) =
        let upper = KeyBuilder.equalityPrefixUpper prefix
        fun key -> KeyBuilder.inEqualityPrefix prefix upper key

    /// 等値prefix内のスロットだけを残す。
    let private prefixSlotsOf (inPrefix: byte array -> bool) (slots: (byte array * Row option) list) =
        slots |> List.filter (fun (key, _) -> inPrefix key)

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
    let private opOfIndexScan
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

    /// 索引キーから値を復号する（余分なバイトはCorruptionError）。
    let private decodeIndexKeyOf (mask: Mask) (count: int) (key: byte array) =
        OrderPreserving.readValuesMasked mask count (Cursor.create key)
        >>= fun (values, rest) ->
            if not (Cursor.atEnd rest) then
                DbError.corruption "索引キーに余分なバイトがあります" |> err
            else
                ret values

    /// 復号対象の位置だけを立てたコンパクトなmaskを作る。
    let private compactMaskOf (positions: int array) (mask: Mask) =
        positions |> Array.map (fun p -> p >= 0 && p < mask.Length && mask.[p])

    /// 復号した値を表幅の行へ戻す。
    let private rowFromDecodedOf (schema: TableSchema) (positions: int array) (values: SqlValue array) =
        let row = Array.create schema.Columns.Length SqlValue.Unloaded
        Array.iteri (fun i p -> row.[p] <- values.[i]) positions
        row

    /// 索引キーから表幅の行を組み立てる関数を作る。
    /// `positions` は「索引列 + 主キー列」の表内位置。
    /// mask falseの列は復号せず `Unloaded` のままにする。
    let private indexRowDecoder (schema: TableSchema) (positions: int list) (mask: Mask) (key: byte array) =
        let positions' = Array.ofList positions

        decodeIndexKeyOf (compactMaskOf positions' mask) positions'.Length key
        |> Result.map (rowFromDecodedOf schema positions')

    /// 索引スキャンからLIMIT付きのOpを作る。
    let private indexRowsOf
        (schema: TableSchema)
        (positions: int list)
        (mask: Mask)
        (inRange: byte array -> bool)
        (slots: (byte array * Row option) list)
        (scan: SstScan)
        (limit: int)
        =
        let rowOf = indexRowDecoder schema positions mask
        let rows = opOfIndexScan rowOf inRange slots scan
        if limit > 0 then Op.take limit rows else rows

    /// 絞り込んだ索引スロットを重ね、索引キー範囲をOpにする。
    let private indexScanRowsWithSlotsOf
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (startBytes: byte array)
        (inRange: byte array -> bool)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        result {
            let! positions = RowAccess.indexAndPrimaryIndices schema index

            let! scan =
                RowStoreScan.scanAtRawMasked
                    (RowAccess.indexSpace index)
                    startBytes
                    (RowAccess.storeLimitFor limit slots)
                    [||]
                    visible
                    scope
                    store

            return indexRowsOf schema positions mask inRange slots scan limit
        }

    /// 索引の値に一致する全行を引く（txnのスロットを明示渡し）。
    /// `slots` は文の開始時に1回だけ作った `Transaction.slotsOf` の結果を受け取る。
    /// 文内で追加した行は呼び出し側のガードが別途見る（DmlWriteGuardsのUniqueGuard）。
    let scanByIndexPrefixWithSlots
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (values: SqlValue array)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        result {
            let! prefix = KeyBuilder.ofValues values
            let inPrefix = inEqualityPrefixOf prefix
            let slots = prefixSlotsOf inPrefix slots
            return! indexScanRowsWithSlotsOf store schema index prefix inPrefix limit mask visible scope slots
        }

    /// 索引の値に一致する全行を引く（txnの書き込みを含む）。
    /// 索引値は空で、行は「索引列 + 主キー」のキーから復号する。
    /// 返り値は遅延の `Op`。
    let scanByIndexPrefixWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (values: SqlValue array)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! prefix = KeyBuilder.ofValues values

            Transaction.recordReadRange
                {
                    Keyspace = RowAccess.indexSpace index
                    Lower = KeyBound.Inclusive prefix
                    Upper = KeyBound.Exclusive(KeyBuilder.equalityPrefixUpper prefix)
                }
                txn

            return!
                scanByIndexPrefixWithSlots
                    store
                    schema
                    index
                    values
                    limit
                    mask
                    visible
                    scope
                    (Transaction.slotsOf (RowAccess.indexSpace index) txn)
        }

    /// 索引キーが範囲内か。
    let private inIndexRange (lowerBytes: byte array) (upperBytes: byte array option) (key: byte array) =
        RowAccess.inKeyRange lowerBytes upperBytes key
        || upperBytes |> Option.exists (fun hb -> KeyBuilder.startsWithPrefix key hb)

    /// 範囲内の索引スロットを引く。
    let private indexRangeSlotsOf
        (index: IndexSchema)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (txn: Transaction)
        =
        Transaction.slotsOf (RowAccess.indexSpace index) txn
        |> List.filter (fun (key, _) -> inIndexRange lowerBytes upperBytes key)

    /// 索引の値が範囲 [lower, upper] に入る行を引く（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`。
    let scanByIndexRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! lowerBytes = KeyBuilder.ofValues lower
            let! upperBytes = KeyBuilder.ofOptionalValues upper

            Transaction.recordReadRange
                {
                    Keyspace = RowAccess.indexSpace index
                    Lower = KeyBound.Inclusive lowerBytes
                    Upper =
                        upperBytes
                        |> Option.map (KeyBuilder.equalityPrefixUpper >> KeyBound.Exclusive)
                        |> Option.defaultValue KeyBound.Unbounded
                }
                txn

            let slots = indexRangeSlotsOf index lowerBytes upperBytes txn

            return!
                indexScanRowsWithSlotsOf
                    store
                    schema
                    index
                    lowerBytes
                    (inIndexRange lowerBytes upperBytes)
                    limit
                    mask
                    visible
                    scope
                    slots
        }

    /// txnスロットが無いときの索引降順走査。
    let private indexDescPlainOf
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        =
        result {
            let! positions = RowAccess.indexAndPrimaryIndices schema index

            let! scan =
                RowStoreScan.scanAtRawMaskedDesc (RowAccess.indexSpace index) lower upper limit [||] visible scope store

            return indexRowsOf schema positions mask (fun _ -> true) [] scan limit
        }

    /// txnスロットがあるときの索引降順走査（マージ経路）。
    let private indexDescWithSlotsOf
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        result {
            let! positions = RowAccess.indexAndPrimaryIndices schema index
            let rowOf = indexRowDecoder schema positions mask
            let! lowerLogical, upperExclusive = RowAccess.descBoundsOf lower upper

            let! slotRows =
                slots
                |> List.map (fun (key, value) ->
                    match value with
                    | None -> ret (key, None)
                    | Some _ -> rowOf key |> Result.map (fun row -> key, Some row))
                |> all

            let! scan =
                RowStoreScan.scanAtRawMaskedDesc (RowAccess.indexSpace index) lower upper 0 [||] visible scope store

            return
                RowAccess.mergeDescSlotsOp
                    lowerLogical
                    upperExclusive
                    limit
                    id
                    SstEntry.key
                    (SstEntry.key >> rowOf)
                    slotRows
                    scan
        }

    /// 索引をキー降順で全件走査する（txnの書き込みを含む）。
    /// txnに書き込みがある場合は前方向走査で全件を読み、反転する。
    let scanByIndexDescWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! lowerLogical, upperExclusive = RowAccess.descBoundsOf lower upper

            Transaction.recordReadRange
                {
                    Keyspace = RowAccess.indexSpace index
                    Lower =
                        lowerLogical
                        |> Option.map KeyBound.Inclusive
                        |> Option.defaultValue KeyBound.Unbounded
                    Upper =
                        upperExclusive
                        |> Option.map KeyBound.Exclusive
                        |> Option.defaultValue KeyBound.Unbounded
                }
                txn

            let slots = Transaction.slotsOf (RowAccess.indexSpace index) txn

            if List.isEmpty slots then
                return! indexDescPlainOf store schema index lower upper limit mask visible scope
            else
                return! indexDescWithSlotsOf store schema index lower upper limit mask visible scope slots
        }
