// ===========================================================================
// RowDmlPrimary — 主キーを使った読み取り（点・範囲・降順）。
// 依存: Bytes / DbError / KeyBuilder / Op / RowDmlAccess / RowKey / RowStore / SqlValue / SstEntry / Transaction
// ===========================================================================

namespace RykDb.Core

module internal RowDmlPrimary =
    /// 符号化済みの主キーで既存行を列マスク付きで取り出す。
    let getByPrimaryKeyBytesWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (key: byte array)
        (mask: bool array)
        (visible: uint64 option)
        (txn: Transaction)
        =
        match Transaction.tryFind (RowDmlAccess.tableSpace schema) key txn with
        | Some slot -> ret (RowDmlAccess.maskedSlotRowOf mask slot)
        | None ->
            Transaction.recordReadKey (RowDmlAccess.tableSpace schema) key txn
            RowStore.getAtMasked (RowDmlAccess.tableSpace schema) key mask visible store

    /// 主キーで既存行を列マスク付きで取り出す。
    let getByPrimaryKeyWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (key: SqlValue array)
        (mask: bool array)
        (visible: uint64 option)
        (txn: Transaction)
        =
        KeyBuilder.ofValues key
        >>= fun bytes -> getByPrimaryKeyBytesWithTxnMask store schema bytes mask visible txn

    /// 複数の符号化済み主キーで既存行を列マスク付きで取り出す。
    /// transactionの未commit行を優先し、無いキーだけをストレージへまとめて引く。
    let getManyByPrimaryKeyBytesWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (keys: byte array array)
        (mask: bool array)
        (visible: uint64 option)
        (txn: Transaction)
        =
        let keyspace = RowDmlAccess.tableSpace schema
        let results = Array.zeroCreate<Row option> keys.Length

        let missing =
            keys
            |> Array.mapi (fun i key ->
                match Transaction.tryFind keyspace key txn with
                | Some slot ->
                    results.[i] <- RowDmlAccess.maskedSlotRowOf mask slot
                    None
                | None ->
                    Transaction.recordReadKey keyspace key txn
                    Some(i, key))
            |> Array.choose id

        if Array.isEmpty missing then
            ret results
        else
            let missingKeys = missing |> Array.map snd

            RowStore.getManyAtMasked keyspace missingKeys mask visible store
            |> Result.map (fun rows ->
                missing |> Array.iteri (fun j (i, _) -> results.[i] <- rows.[j])
                results)

    /// 主キー走査をOpへ変換する。
    let private primaryScanOpOf (schema: TableSchema) (scan: SstScan) =
        RowDmlAccess.opOfScan schema.Columns.Length (fun _ -> true) scan

    /// 主キーでprefix走査する（キー昇順）。
    /// 返り値は遅延の `Op`（1行ずつ引くまでstoreを読まない）。
    let private scanByPrimaryKeyScopedMask
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        =
        RowStore.scanAtRawMasked (RowDmlAccess.tableSpace schema) [||] limit mask visible scope store
        |> Result.map (primaryScanOpOf schema)

    /// 主キーでprefix走査する（列マスク付き、スコープなし・txnなし）。
    /// 索引backfillのように一部の列しか使わない走査で復号を減らす。
    let scanByPrimaryKeyMasked
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        =
        scanByPrimaryKeyScopedMask store schema limit mask visible None

    /// LIMITを適用する。
    let private takeLimitOf (limit: int) (op: Op) =
        if limit > 0 then Op.take limit op else op

    /// 残りのtxnスロットを順に出力する遅延Op。
    let rec private overlayEmitRemaining (slotArr: (byte array * Row option) array) (i: int) =
        if i >= slotArr.Length then
            Op.Empty
        else
            Op.compute (fun () ->
                match slotArr.[i] with
                | _, Some v -> OpStep.OpRow(v, overlayEmitRemaining slotArr (i + 1))
                | _, None -> Op.next (overlayEmitRemaining slotArr (i + 1)))

    /// store行とslotの突き合わせ結果。
    type private OverlayAction =
        | OverlayEmit of Row * Op * int
        | OverlayEmitThen of Row * Row * Op * int
        | OverlaySkip of Op * int

    /// store行とslotの比較から次の動作を決める（再帰は呼び出し側へ残す）。
    let private overlayActionOf
        (keyOf: Row -> DbResult<byte array>)
        (row: Row)
        (nxt: Op)
        (sk: byte array)
        (sv: Row option)
        (i: int)
        =
        match keyOf row with
        | DbErr e -> Error e
        | DbOk rk ->
            match Bytes.compare rk sk with
            | c when c < 0 -> Ok(OverlayEmit(row, nxt, i))
            | 0 ->
                match sv with
                | Some v -> Ok(OverlayEmit(v, nxt, i + 1))
                | None -> Ok(OverlaySkip(nxt, i + 1))
            | _ ->
                match sv with
                | Some v -> Ok(OverlayEmitThen(v, row, nxt, i + 1))
                | None -> Ok(OverlayEmit(row, nxt, i + 1))

    /// store行とtxnスロットをキー順にマージする遅延Op。
    let rec private overlayMerge
        (keyOf: Row -> DbResult<byte array>)
        (slotArr: (byte array * Row option) array)
        (cur: Op)
        (i: int)
        =
        if i >= slotArr.Length then
            cur
        else
            Op.compute (fun () ->
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone -> Op.next (overlayEmitRemaining slotArr i)
                | OpStep.OpRow(row, nxt) ->
                    let sk, sv = slotArr.[i]

                    match overlayActionOf keyOf row nxt sk sv i with
                    | Error e -> OpStep.OpError e
                    | Ok(OverlayEmit(r, next, j)) -> OpStep.OpRow(r, overlayMerge keyOf slotArr next j)
                    | Ok(OverlayEmitThen(r1, r2, next, j)) ->
                        OpStep.OpRow(r1, Op.emit r2 (overlayMerge keyOf slotArr next j))
                    | Ok(OverlaySkip(next, j)) -> Op.next (overlayMerge keyOf slotArr next j))

    /// storeの行にtxnの書き込みを重ねる（ストリーミング）。
    /// <remarks>
    /// storeの行も `Transaction.slotsOf` も同じLSMキー昇順なので、
    /// 両者を突き合わせながら1行ずつ合成できる。
    /// store側は1行だけ、slot側はtxnのバッファぶんだけしか持たない。
    /// slotは1回ずつしか消費されない（store行と突き合わせたとき、あるいはstoreが尽きたとき）。
    /// </remarks>
    let private overlayRows (keyOf: Row -> DbResult<byte array>) (slots: (byte array * Row option) list) (rows: Op) =
        if List.isEmpty slots then
            rows
        else
            overlayMerge keyOf (List.toArray slots) rows 0

    /// 主キーでstore行とtxnスロットを重ね、LIMITを掛ける。
    let private overlayWithPk (schema: TableSchema) (slots: (byte array * Row option) list) (limit: int) (rows: Op) =
        overlayRows (RowKey.primaryV schema) slots rows |> takeLimitOf limit

    /// 主キーでprefix走査する（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`（1行ずつ引くまでstoreを読まない）。
    let scanByPrimaryKeyWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        Transaction.recordReadRange
            {
                Keyspace = RowDmlAccess.tableSpace schema
                Lower = KeyBound.Unbounded
                Upper = KeyBound.Unbounded
            }
            txn

        let slots = Transaction.slotsOf (RowDmlAccess.tableSpace schema) txn
        let mask = RowDmlAccess.maskWithSlotsOf mask slots schema.PrimaryKey

        scanByPrimaryKeyScopedMask store schema (RowDmlAccess.storeLimitFor limit slots) mask visible scope
        |> Result.map (overlayWithPk schema slots limit)

    /// 範囲内のtxnスロットだけを残す。
    let private slotsInPkRangeOf
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (slots: (byte array * Row option) list)
        =
        slots
        |> List.filter (fun (key, _) -> RowDmlAccess.inKeyRange lowerBytes upperBytes key)

    /// 範囲内のstore行をOpにする。
    let private rangeRowsOf
        (schema: TableSchema)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (scan: SstScan)
        =
        RowDmlAccess.opOfScan
            schema.Columns.Length
            (fun e -> RowDmlAccess.inKeyRange lowerBytes upperBytes (SstEntry.key e))
            scan

    /// 範囲走査のOpを作る（LIMIT付き）。
    let private rangeScanOpOf
        (schema: TableSchema)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (limit: int)
        (scan: SstScan)
        =
        rangeRowsOf schema lowerBytes upperBytes scan |> takeLimitOf limit

    /// 主キー範囲をストアから走査し、上限チェックとLIMITを掛ける。
    let private scanPrimaryKeyRange
        (store: RowStore)
        (schema: TableSchema)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (limit: int)
        =
        RowStore.scanAtRawMasked (RowDmlAccess.tableSpace schema) lowerBytes limit mask visible scope store
        |> Result.map (rangeScanOpOf schema lowerBytes upperBytes limit)

    /// 符号化済みの主キー範囲を、txnのスロットを重ねて走査する。
    let private pkRangeScanWithTxnOf
        (store: RowStore)
        (schema: TableSchema)
        (startBytes: byte array)
        (endBytes: byte array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        let slots =
            slotsInPkRangeOf startBytes endBytes (Transaction.slotsOf (RowDmlAccess.tableSpace schema) txn)

        let mask = RowDmlAccess.maskWithSlotsOf mask slots schema.PrimaryKey

        scanPrimaryKeyRange store schema mask visible scope startBytes endBytes (RowDmlAccess.storeLimitFor limit slots)
        |> Result.map (overlayWithPk schema slots limit)

    /// 主キーの範囲走査（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`。
    let scanByPrimaryKeyRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! startBytes = KeyBuilder.ofValues startKey
            let! endBytes = KeyBuilder.ofOptionalValues endKey

            Transaction.recordReadRange
                {
                    Keyspace = RowDmlAccess.tableSpace schema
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
        (mask: bool array)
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
                    Keyspace = RowDmlAccess.tableSpace schema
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
    let private descMaskRowOf (mask: bool array) (row: Row) =
        if Array.isEmpty mask then
            row
        else
            SqlValue.maskRow mask row

    /// txnスロットがあるときの主キー降順走査（マージ経路）。
    let private primaryDescWithSlotsOf
        (store: RowStore)
        (keyspace: string)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        result {
            let! lowerLogical, upperExclusive = RowDmlAccess.descBoundsOf lower upper

            let! scan =
                RowStore.scanAtRawMaskedDesc keyspace lower upper 0 mask visible scope store

            return
                RowDmlAccess.mergeDescSlotsOp
                    lowerLogical
                    upperExclusive
                    limit
                    (descMaskRowOf mask)
                    SstEntry.key
                    (fun e ->
                        match SstEntry.value e with
                        | Some row -> ret row
                        | None -> err (DbError.internalError "主キー走査に値がありません"))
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
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        let keyspace = RowDmlAccess.tableSpace schema

        result {
            let! lowerLogical, upperExclusive = RowDmlAccess.descBoundsOf lower upper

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
                    RowStore.scanAtRawMaskedDesc keyspace lower upper limit mask visible scope store
                    |> Result.map (primaryScanOpOf schema)
            else
                return! primaryDescWithSlotsOf store keyspace lower upper limit mask visible scope slots
        }

    /// 主キー前置範囲の行をOpにする（上限は排他）。
    let private prefixRowsOf (schema: TableSchema) (prefix: byte array) (upper: byte array) (scan: SstScan) =
        RowDmlAccess.opOfScan
            schema.Columns.Length
            (fun e -> KeyBuilder.inEqualityPrefix prefix upper (SstEntry.key e))
            scan

    /// 主キー前置範囲のOpを作る（LIMIT付き）。
    let private prefixScanOpOf
        (schema: TableSchema)
        (prefix: byte array)
        (upper: byte array)
        (limit: int)
        (scan: SstScan)
        =
        prefixRowsOf schema prefix upper scan |> takeLimitOf limit

    /// 主キー前置一致をストアから走査し、上限チェックとLIMITを掛ける。
    let private scanPrimaryKeyPrefix
        (store: RowStore)
        (schema: TableSchema)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (prefix: byte array)
        (upper: byte array)
        (limit: int)
        =
        RowStore.scanAtRawMasked (RowDmlAccess.tableSpace schema) prefix limit mask visible scope store
        |> Result.map (prefixScanOpOf schema prefix upper limit)

    /// 主キーの前置一致（複合主キーの先頭から連続する等値）を走査する（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`。
    let scanByPrimaryKeyPrefixWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (prefix: SqlValue array)
        (limit: int)
        (mask: bool array)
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
                    Keyspace = RowDmlAccess.tableSpace schema
                    Lower = KeyBound.Inclusive startBytes
                    Upper = KeyBound.Exclusive upper
                }
                txn

            let slots =
                Transaction.slotsOf (RowDmlAccess.tableSpace schema) txn
                |> List.filter (fun (key, _) -> inPrefix key)

            let mask = RowDmlAccess.maskWithSlotsOf mask slots schema.PrimaryKey

            let! rows =
                scanPrimaryKeyPrefix
                    store
                    schema
                    mask
                    visible
                    scope
                    startBytes
                    upper
                    (RowDmlAccess.storeLimitFor limit slots)

            return overlayWithPk schema slots limit rows
        }
