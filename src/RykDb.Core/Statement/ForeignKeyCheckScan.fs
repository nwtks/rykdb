// ===========================================================================
// ForeignKeyCheckScan — 親削除検査・子行収集で共有するスキャン補助。
// 依存: ForeignKeyShared / KeyBuilder / Op / RowAccess / RowIndex / RowPrimary / SqlValue / SqlValueCompare / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal ForeignKeyCheckScan =
    /// NULLを含まない親キーだけを残す。
    let private nonNullKeys = List.filter (Array.exists SqlValue.isNull >> not)

    /// 親キー（NULLを含む行は対象外）を集合にする。
    let parentKeySet (check: ParentDeleteCheck) (rows: Row list) =
        result {
            let! values =
                rows |> List.map (ForeignKeyShared.valuesAt check.ParentPositions) |> all

            let! keys = values |> nonNullKeys |> List.map KeyBuilder.ofValues |> all
            return Set.ofList keys
        }

    /// 子を1回だけ走査するOpを作る。
    let childScanOpOf
        (store: RowStore)
        (check: ParentDeleteCheck)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        =
        match check.Index with
        | Some idx ->
            RowIndex.scanByIndexPrefixWithTxnMask store check.Child idx [||] 0 check.ScanMask visible (Some scope) txn
        | None -> RowPrimary.scanByPrimaryKeyWithTxnMask store check.Child 0 check.ScanMask visible (Some scope) txn

    /// 子行のキーが削除対象の親キー集合に含まれるか。
    let childKeyInSet (check: ParentDeleteCheck) (keys: Set<byte array>) (row: Row) =
        match ForeignKeyShared.valuesAt check.ChildPositions row with
        | Ok values ->
            match KeyBuilder.ofValues values with
            | Ok key -> DbOk(Set.contains key keys)
            | Error e -> DbErr e
        | Error e -> DbErr e

    /// 1行の一致判定を結果へ変換する（Some trueで打ち切り）。
    let private anyRowStep (matches: Row -> DbResult<bool>) (row: Row) =
        match matches row with
        | DbOk true -> ret (Some true)
        | DbOk false -> ret None
        | DbErr e -> err e

    /// Opの行を先頭から調べ、`matches` が真になった時点で打ち切る。
    /// Opはone-shotなので途中で捨てた走査はScopeのDisposeAllで閉じる。
    [<TailCall>]
    let rec anyRow (matches: Row -> DbResult<bool>) (current: Op) =
        match Op.next current with
        | OpStep.OpRow(row, next) ->
            match anyRowStep matches row with
            | Ok(Some _) -> OkTrue
            | Ok None -> anyRow matches next
            | Error e -> err e
        | OpStep.OpDone -> OkFalse
        | OpStep.OpError e -> err e

    /// 子を索引prefixで1行だけ引く。
    let private childRowExistsByIndex
        (store: RowStore)
        (check: ParentDeleteCheck)
        (values: SqlValue array)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (idx: IndexSchema)
        =
        result {
            let! op =
                RowIndex.scanByIndexPrefixWithTxnMask
                    store
                    check.Child
                    idx
                    values
                    1
                    check.ProbeMask
                    visible
                    (Some scope)
                    txn

            return! anyRow (fun _ -> DbOk true) op
        }

    /// 子を主キー範囲で1行だけ引く。
    let private childRowExistsByPrimaryKey
        (store: RowStore)
        (check: ParentDeleteCheck)
        (values: SqlValue array)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        =
        result {
            let! op =
                RowPrimary.scanByPrimaryKeyRangeWithTxnMask
                    store
                    check.Child
                    values
                    (Some values)
                    1
                    check.ProbeMask
                    visible
                    (Some scope)
                    txn

            return! anyRow (fun _ -> DbOk true) op
        }

    /// 2つの値がSQLの等値か。
    let private sameValue (a: SqlValue) (b: SqlValue) =
        match SqlValueCompare.compareValuesV a b with
        | DbOk 0 -> true
        | _ -> false

    /// 指定位置の値が一致する行か。
    let private rowMatches (positions: int list) (values: SqlValue array) (row: Row) =
        positions
        |> List.mapi (fun i p -> sameValue row.[p] values.[i])
        |> List.forall id

    /// 子を全走査して外部キー列の一致を探す。
    let private childRowExistsByScan
        (store: RowStore)
        (check: ParentDeleteCheck)
        (values: SqlValue array)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        =
        result {
            let! op =
                RowPrimary.scanByPrimaryKeyWithTxnMask store check.Child 0 check.ScanMask visible (Some scope) txn

            return! anyRow (fun row -> DbOk(rowMatches check.ChildPositions values row)) op
        }

    /// 子テーブルに、外部キー列が `values` と一致する行があるか。
    let childRowExists
        (store: RowStore)
        (check: ParentDeleteCheck)
        (values: SqlValue array)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        =
        match check.Index with
        | Some idx -> childRowExistsByIndex store check values visible scope txn idx
        | None ->
            if check.PrimaryKeyMatches then
                childRowExistsByPrimaryKey store check values visible scope txn
            else
                childRowExistsByScan store check values visible scope txn
