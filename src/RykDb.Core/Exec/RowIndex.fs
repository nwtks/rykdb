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

    /// 索引スロットだけを残り出力する。
    [<TailCall>]
    let rec private indexScanEmitSlots
        (rowOf: byte array -> Result<Row, DbError>)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (i: int)
        =
        if i >= slotCount then
            Op.Empty
        else
            Op.compute (fun () -> indexScanAdvanceSlots rowOf slotArr slotCount i)

    /// 索引スロットの1ステップを進める。
    and private indexScanAdvanceSlots
        (rowOf: byte array -> Result<Row, DbError>)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (j: int)
        =
        if j >= slotCount then
            OpStep.OpDone
        else
            let key, value = slotArr.[j]

            match value with
            | Some _ ->
                match rowOf key with
                | Ok row -> OpStep.OpRow(row, indexScanEmitSlots rowOf slotArr slotCount (j + 1))
                | Error e -> OpStep.OpError e
            | None -> indexScanAdvanceSlots rowOf slotArr slotCount (j + 1)

    /// 読み戻すエントリと残りの走査。
    type private ReplayIndexState = { Entry: SstEntry; Rest: SstScan }

    /// 読み戻したエントリを返す。
    let private replayIndexEntryStep (stateObj: obj) =
        let state = unbox<ReplayIndexState> stateObj
        SstStepEntry(state.Entry, state.Rest)

    /// 読み戻しの残りの走査を閉じる。
    let private replayIndexEntryClose (stateObj: obj) =
        let state = unbox<ReplayIndexState> stateObj
        SstScan.dispose state.Rest

    /// スロットが先にあるとき、読んだ行を戻して再読めるようにする。
    let private replayIndexEntry (e: SstEntry) (rest: SstScan) =
        SstScan.ofObjState (box { Entry = e; Rest = rest }) replayIndexEntryStep replayIndexEntryClose

    /// 索引スキャンを1行ずつ引く。
    [<TailCall>]
    let rec private indexScanPull
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (scan: SstScan)
        (i: int)
        =
        Op.compute (fun () -> indexScanAdvanceScan rowOf inRange slotArr slotCount scan i)

    /// 索引スキャンの1ステップを進め、スロットとマージする。
    and [<TailCall>] private indexScanAdvanceScan
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (scan: SstScan)
        (i: int)
        =
        if i >= slotCount then
            indexScanDrainStep rowOf inRange slotArr slotCount scan i
        else
            match SstScan.nextStep scan with
            | SstStepEntry(e, rest) ->
                if not (inRange (SstEntry.key e)) then
                    SstScan.dispose rest
                    Op.next (indexScanEmitSlots rowOf slotArr slotCount i)
                else
                    indexScanMergeEntryStep rowOf inRange slotArr slotCount e rest i
            | SstStepDone -> Op.next (indexScanEmitSlots rowOf slotArr slotCount i)
            | SstStepError e ->
                SstScan.dispose scan
                OpStep.OpError e

    /// スロットが尽きたあとの索引スキャンの1ステップ。
    and private indexScanDrainStep
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (scan: SstScan)
        (i: int)
        =
        match SstScan.nextStep scan with
        | SstStepEntry(e, rest) ->
            if not (inRange (SstEntry.key e)) then
                SstScan.dispose rest
                OpStep.OpDone
            elif (SstEntry.value e).IsNone then
                indexScanAdvanceScan rowOf inRange slotArr slotCount rest i
            else
                decodedIndexStep rowOf inRange slotArr slotCount rest (SstEntry.key e) i
        | SstStepDone -> OpStep.OpDone
        | SstStepError e ->
            SstScan.dispose scan
            OpStep.OpError e

    /// ストア側エントリとスロットを突き合わせる1ステップ。
    and private indexScanMergeEntryStep
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (e: SstEntry)
        (rest: SstScan)
        (i: int)
        =
        let sk, sv = slotArr.[i]

        match Bytes.compare (SstEntry.key e) sk with
        | c when c < 0 ->
            if (SstEntry.value e).IsNone then
                indexScanAdvanceScan rowOf inRange slotArr slotCount rest i
            else
                decodedIndexStep rowOf inRange slotArr slotCount rest (SstEntry.key e) i
        | 0 ->
            if sv.IsNone then
                indexScanAdvanceScan rowOf inRange slotArr slotCount rest (i + 1)
            else
                decodedIndexStep rowOf inRange slotArr slotCount rest sk (i + 1)
        | _ ->
            let replay = replayIndexEntry e rest

            if sv.IsNone then
                indexScanAdvanceScan rowOf inRange slotArr slotCount replay (i + 1)
            else
                decodedIndexStep rowOf inRange slotArr slotCount replay sk (i + 1)

    /// キーから行を復号してOpStepを作る（失敗時は走査を閉じる）。
    and private decodedIndexStep
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (scan: SstScan)
        (key: byte array)
        (i: int)
        =
        match rowOf key with
        | Ok row -> OpStep.OpRow(row, indexScanPull rowOf inRange slotArr slotCount scan i)
        | Error e ->
            SstScan.dispose scan
            OpStep.OpError e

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
        indexScanPull rowOf inRange slotArr slotCount scan 0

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
