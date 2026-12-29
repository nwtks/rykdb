// ===========================================================================
// RowPrimaryScan — 主キー走査の低レベルOp構築（範囲・前置・降順・LIMIT）。
// 依存: KeyBuilder / Op / RowAccess / RowStoreScan / SqlValue / SstEntry / SstScan
// ===========================================================================

namespace RykDb.Core

module internal RowPrimaryScan =
    /// LIMITを適用する。
    let takeLimitOf (limit: int) (op: Op) =
        if limit > 0 then Op.take limit op else op

    /// 主キー走査をOpへ変換する。
    let primaryScanOpOf (schema: TableSchema) (scan: SstScan) =
        RowAccess.opOfScan schema.Columns.Length (fun _ -> true) scan

    /// 主キーでprefix走査する（キー昇順）。
    /// 返り値は遅延の `Op`（1行ずつ引くまでstoreを読まない）。
    let scanByPrimaryKeyScopedMask
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        =
        RowStoreScan.scanAtRawMaskedUnstripped (RowAccess.tableSpace schema) [||] limit mask visible scope store
        |> Result.map (primaryScanOpOf schema)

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
    let scanPrimaryKeyRange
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

    /// 降順マージでスロット行へ列マスクを適用する。
    let private descMaskRowOf (mask: Mask) (row: Row) =
        if Array.isEmpty mask then row else Row.maskRow mask row

    /// txnスロットがあるときの主キー降順走査（マージ経路）。
    let primaryDescWithSlotsOf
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
    let scanPrimaryKeyPrefix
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
