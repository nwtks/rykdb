// ===========================================================================
// RowPrimary — 主キーを使った読み取り（点・範囲・降順）。
// 依存: Bytes / DbError / KeyBuilder / Op / RowAccess / RowKey / RowStore / SqlValue / SstEntry / Transaction
// ===========================================================================

namespace RykDb.Core

module internal RowPrimary =
    /// 符号化済みの主キーで既存行を列マスク付きで取り出す。
    let getByPrimaryKeyBytesWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (key: byte array)
        (mask: Mask)
        (visible: uint64 option)
        (txn: Transaction)
        =
        match Transaction.tryFind (RowAccess.tableSpace schema) key txn with
        | Some slot -> ret (RowAccess.maskedSlotRowOf mask slot)
        | None ->
            Transaction.recordReadKey (RowAccess.tableSpace schema) key txn
            RowStoreScan.getAtMasked (RowAccess.tableSpace schema) key mask visible store

    /// 主キーで既存行を列マスク付きで取り出す。
    let getByPrimaryKeyWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (key: SqlValue array)
        (mask: Mask)
        (visible: uint64 option)
        (txn: Transaction)
        =
        KeyBuilder.ofValues key
        >>= fun bytes -> getByPrimaryKeyBytesWithTxnMask store schema bytes mask visible txn

    /// 1つのキーについてtxnスロットを優先して結果を埋め、ストアから引く必要があるキーを返す。
    let private missingKeyOf
        (keyspace: string)
        (mask: Mask)
        (results: Row option array)
        (txn: Transaction)
        (i: int)
        (key: byte array)
        =
        match Transaction.tryFind keyspace key txn with
        | Some slot ->
            results.[i] <- RowAccess.maskedSlotRowOf mask slot
            None
        | None ->
            Transaction.recordReadKey keyspace key txn
            Some(i, key)

    /// 複数の符号化済み主キーで既存行を列マスク付きで取り出す。
    /// transactionの未commit行を優先し、無いキーだけをストレージへまとめて引く。
    let getManyByPrimaryKeyBytesWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (keys: byte array array)
        (mask: Mask)
        (visible: uint64 option)
        (txn: Transaction)
        =
        let keyspace = RowAccess.tableSpace schema
        let results = Array.zeroCreate<Row option> keys.Length

        let missing =
            keys |> Array.mapi (missingKeyOf keyspace mask results txn) |> Array.choose id

        if Array.isEmpty missing then
            ret results
        else
            let missingKeys = missing |> Array.map snd

            RowStoreScan.getManyAtMasked keyspace missingKeys mask visible store
            |> Result.map (fun rows ->
                missing |> Array.iteri (fun j (i, _) -> results.[i] <- rows.[j])
                results)

    /// 主キー走査をOpへ変換する。
    let private primaryScanOpOf (schema: TableSchema) (scan: SstScan) =
        RowAccess.opOfScan schema.Columns.Length (fun _ -> true) scan

    /// 主キーでprefix走査する（キー昇順）。
    /// 返り値は遅延の `Op`（1行ずつ引くまでstoreを読まない）。
    let private scanByPrimaryKeyScopedMask
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        =
        RowStoreScan.scanAtRawMaskedUnstripped (RowAccess.tableSpace schema) [||] limit mask visible scope store
        |> Result.map (primaryScanOpOf schema)

    /// 主キーでprefix走査する（列マスク付き、スコープなし・txnなし）。
    /// 索引backfillのように一部の列しか使わない走査で復号を減らす。
    let scanByPrimaryKeyMasked
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        =
        scanByPrimaryKeyScopedMask store schema limit mask visible None

    /// LIMITを適用する。
    let private takeLimitOf (limit: int) (op: Op) =
        if limit > 0 then Op.take limit op else op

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

    /// 主キーでstore行とtxnスロットを重ね、LIMITを掛ける。
    let private overlayWithPk (schema: TableSchema) (slots: (byte array * Row option) list) (limit: int) (rows: Op) =
        let rows =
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

        takeLimitOf limit rows

    /// 主キーでprefix走査する（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`（1行ずつ引くまでstoreを読まない）。
    let scanByPrimaryKeyWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        Transaction.recordReadRange
            {
                Keyspace = RowAccess.tableSpace schema
                Lower = KeyBound.Unbounded
                Upper = KeyBound.Unbounded
            }
            txn

        let slots = Transaction.slotsOf (RowAccess.tableSpace schema) txn
        let mask = RowAccess.maskWithSlotsOf mask slots schema.PrimaryKey

        scanByPrimaryKeyScopedMask store schema (RowAccess.storeLimitFor limit slots) mask visible scope
        |> Result.map (overlayWithPk schema slots limit)

    /// 範囲走査のOpを作る（LIMIT付き）。
    let private rangeScanOpOf
        (schema: TableSchema)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (limit: int)
        (scan: SstScan)
        =
        RowAccess.opOfScan
            schema.Columns.Length
            (fun e -> RowAccess.inKeyRange lowerBytes upperBytes (SstEntry.key e))
            scan
        |> takeLimitOf limit

    /// 主キー範囲をストアから走査し、上限チェックとLIMITを掛ける。
    let private scanPrimaryKeyRange
        (store: RowStore)
        (schema: TableSchema)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (limit: int)
        =
        RowStoreScan.scanAtRawMasked (RowAccess.tableSpace schema) lowerBytes limit mask visible scope store
        |> Result.map (rangeScanOpOf schema lowerBytes upperBytes limit)

    /// 符号化済みの主キー範囲を、txnのスロットを重ねて走査する。
    let private pkRangeScanWithTxnOf
        (store: RowStore)
        (schema: TableSchema)
        (startBytes: byte array)
        (endBytes: byte array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        let slots =
            Transaction.slotsOf (RowAccess.tableSpace schema) txn
            |> List.filter (fun (key, _) -> RowAccess.inKeyRange startBytes endBytes key)

        let mask = RowAccess.maskWithSlotsOf mask slots schema.PrimaryKey

        scanPrimaryKeyRange store schema mask visible scope startBytes endBytes (RowAccess.storeLimitFor limit slots)
        |> Result.map (overlayWithPk schema slots limit)

    /// 主キーの範囲走査（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`。
    let scanByPrimaryKeyRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! startBytes = KeyBuilder.ofValues startKey
            let! endBytes = KeyBuilder.ofOptionalValues endKey

            Transaction.recordReadRange
                {
                    Keyspace = RowAccess.tableSpace schema
                    Lower = KeyBound.Inclusive startBytes
                    Upper =
                        endBytes
                        |> Option.map KeyBound.Inclusive
                        |> Option.defaultValue KeyBound.Unbounded
                }
                txn

            return! pkRangeScanWithTxnOf store schema startBytes endBytes limit mask visible scope txn
        }

    /// 主キーの前置範囲走査（txnの書き込みを含む）。
    /// `startKey` / `endKey` は前置を含む値で、両端は包含。
    /// 上限は前置の全キーを含めるため `equalityPrefixUpper` で排他境界にする。
    /// `<` / `>` の厳密さは呼び出し側の Filter が担う。
    let scanByPrimaryKeyPrefixRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! startBytes = KeyBuilder.ofValues startKey
            let! endBytes = KeyBuilder.ofOptionalValues endKey
            let endBytes = endBytes |> Option.map KeyBuilder.equalityPrefixUpper

            Transaction.recordReadRange
                {
                    Keyspace = RowAccess.tableSpace schema
                    Lower = KeyBound.Inclusive startBytes
                    Upper =
                        endBytes
                        |> Option.map KeyBound.Exclusive
                        |> Option.defaultValue KeyBound.Unbounded
                }
                txn

            return! pkRangeScanWithTxnOf store schema startBytes endBytes limit mask visible scope txn
        }

    /// 降順マージでスロット行へ列マスクを適用する。
    let private descMaskRowOf (mask: Mask) (row: Row) =
        if Array.isEmpty mask then row else Row.maskRow mask row

    /// txnスロットがあるときの主キー降順走査（マージ経路）。
    let private primaryDescWithSlotsOf
        (store: RowStore)
        (keyspace: string)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        result {
            let! lowerLogical, upperExclusive = RowAccess.descBoundsOf lower upper

            let! scan =
                RowStoreScan.scanAtRawMaskedDesc keyspace lower upper 0 mask visible scope store

            return
                RowAccess.mergeDescSlotsOp
                    lowerLogical
                    upperExclusive
                    limit
                    (descMaskRowOf mask)
                    SstEntry.key
                    (fun e ->
                        match SstEntry.value e with
                        | ValueSome row -> ret row
                        | ValueNone -> DbError.internalError "主キー走査に値がありません" |> err)
                    slots
                    scan
        }

    /// 主キーをキー降順で走査する（txnの書き込みを含む）。
    /// txnに書き込みがある場合は、ストアの逆順走査とtxnの行をキー降順でマージする。
    let scanByPrimaryKeyDescWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        let keyspace = RowAccess.tableSpace schema

        result {
            let! lowerLogical, upperExclusive = RowAccess.descBoundsOf lower upper

            Transaction.recordReadRange
                {
                    Keyspace = keyspace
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

            let slots = Transaction.slotsOf keyspace txn

            if List.isEmpty slots then
                return!
                    RowStoreScan.scanAtRawMaskedDesc keyspace lower upper limit mask visible scope store
                    |> Result.map (primaryScanOpOf schema)
            else
                return! primaryDescWithSlotsOf store keyspace lower upper limit mask visible scope slots
        }

    /// 主キー前置範囲のOpを作る（LIMIT付き）。
    let private prefixScanOpOf
        (schema: TableSchema)
        (prefix: byte array)
        (upper: byte array)
        (limit: int)
        (scan: SstScan)
        =
        RowAccess.opOfScan
            schema.Columns.Length
            (fun e -> KeyBuilder.inEqualityPrefix prefix upper (SstEntry.key e))
            scan
        |> takeLimitOf limit

    /// 主キー前置一致をストアから走査し、上限チェックとLIMITを掛ける。
    let private scanPrimaryKeyPrefix
        (store: RowStore)
        (schema: TableSchema)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (prefix: byte array)
        (upper: byte array)
        (limit: int)
        =
        RowStoreScan.scanAtRawMasked (RowAccess.tableSpace schema) prefix limit mask visible scope store
        |> Result.map (prefixScanOpOf schema prefix upper limit)

    /// 主キーの前置一致（複合主キーの先頭から連続する等値）を走査する（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`。
    let scanByPrimaryKeyPrefixWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (prefix: SqlValue array)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! startBytes = KeyBuilder.ofValues prefix
            let upper = KeyBuilder.equalityPrefixUpper startBytes
            let inPrefix = KeyBuilder.inEqualityPrefix startBytes upper

            Transaction.recordReadRange
                {
                    Keyspace = RowAccess.tableSpace schema
                    Lower = KeyBound.Inclusive startBytes
                    Upper = KeyBound.Exclusive upper
                }
                txn

            let slots =
                Transaction.slotsOf (RowAccess.tableSpace schema) txn
                |> List.filter (fun (key, _) -> inPrefix key)

            let mask = RowAccess.maskWithSlotsOf mask slots schema.PrimaryKey

            let! rows =
                scanPrimaryKeyPrefix
                    store
                    schema
                    mask
                    visible
                    scope
                    startBytes
                    upper
                    (RowAccess.storeLimitFor limit slots)

            return overlayWithPk schema slots limit rows
        }
