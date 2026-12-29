// ===========================================================================
// RowPrimary — 主キーを使った読み取り（点・範囲・降順）。
// 依存: Bytes / DbError / KeyBuilder / Op / RowAccess / RowPrimaryOverlay / RowPrimaryScan / RowStore / SqlValue / Transaction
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

    /// 主キーでprefix走査する（列マスク付き、スコープなし・txnなし）。
    /// 索引backfillのように一部の列しか使わない走査で復号を減らす。
    let scanByPrimaryKeyMasked
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        =
        RowPrimaryScan.scanByPrimaryKeyScopedMask store schema limit mask visible None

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

        RowPrimaryScan.scanByPrimaryKeyScopedMask store schema (RowAccess.storeLimitFor limit slots) mask visible scope
        |> Result.map (fun rows ->
            RowPrimaryOverlay.overlayWithPk schema slots rows
            |> RowPrimaryScan.takeLimitOf limit)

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

        RowPrimaryScan.scanPrimaryKeyRange
            store
            schema
            mask
            visible
            scope
            startBytes
            endBytes
            (RowAccess.storeLimitFor limit slots)
        |> Result.map (fun rows ->
            RowPrimaryOverlay.overlayWithPk schema slots rows
            |> RowPrimaryScan.takeLimitOf limit)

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
                    |> Result.map (RowPrimaryScan.primaryScanOpOf schema)
            else
                return! RowPrimaryScan.primaryDescWithSlotsOf store keyspace lower upper limit mask visible scope slots
        }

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
                RowPrimaryScan.scanPrimaryKeyPrefix
                    store
                    schema
                    mask
                    visible
                    scope
                    startBytes
                    upper
                    (RowAccess.storeLimitFor limit slots)

            return
                RowPrimaryOverlay.overlayWithPk schema slots rows
                |> RowPrimaryScan.takeLimitOf limit
        }
