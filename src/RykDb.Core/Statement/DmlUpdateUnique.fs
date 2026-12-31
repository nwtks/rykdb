// ===========================================================================
// DmlUpdateUnique — UPDATE前後のUNIQUE索引キー検査。
// 依存: DmlWriteGuards / KeyBuilder / Op / RowIndex / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal DmlUpdateUnique =
    /// UNIQUE検査用の更新PK集合・対象位置・PKマスクを作る。
    let private uniqueUpdateContext (schema: TableSchema) (targets: int list) (updates: (Row * Row) list) =
        let updatedPks =
            updates
            |> List.map (fun (_, newRow) -> TableSchema.primaryKeyOf schema newRow)
            |> Set.ofList

        let targetPositions = Set.ofList targets
        let pkMask = DmlWriteGuards.primaryKeyMask schema
        updatedPks, targetPositions, pkMask

    /// 索引のキー列位置を求める。
    let private indexPositionsOf (schema: TableSchema) (idx: IndexSchema) =
        idx.Columns |> List.map (TableSchema.requireIndexOf schema) |> all

    /// 位置列から索引キーのバイト列を作る（NULLは対象外）。
    let private encodeKeyValues (positions: int list) (row: Row) =
        let values = positions |> List.map (fun i -> row.[i]) |> List.toArray

        if values |> Array.exists SqlValue.isNull then
            Ok None
        else
            KeyBuilder.ofValues values |> Result.map Some

    /// 1つの更新について新しいキーを検査し、値が変わった行を記録する。
    let private collectOneChangedRow
        (idx: IndexSchema)
        (positions: int list)
        (seen: Set<byte array>)
        (changed: Row list)
        (oldRow: Row)
        (newRow: Row)
        =
        result {
            let! newKey = encodeKeyValues positions newRow

            match newKey with
            | Some key ->
                if Set.contains key seen then
                    return! sprintf "UNIQUE制約に違反: %s" idx.Name |> DbError.constraintViolation |> err
                else
                    let! oldKey = encodeKeyValues positions oldRow
                    let changed = if oldKey = newKey then changed else newRow :: changed
                    return Set.add key seen, changed
            | None -> return seen, changed
        }

    /// 更新後のキー集合に重複が無いか検査し、値が変わった行を集める。
    let private collectChangedRows (idx: IndexSchema) (positions: int list) (updates: (Row * Row) list) =
        updates
        |> foldOk
            (fun (seen, changed) (oldRow, newRow) -> collectOneChangedRow idx positions seen changed oldRow newRow)
            (Set.empty, [])

    /// 文開始時のスロットを索引名で引く（無ければ内部エラー）。
    let private baseSlotsFor (baseSlots: Map<string, (byte array * Row option) list>) (idx: IndexSchema) =
        match Map.tryFind idx.Name baseSlots with
        | Some slots -> ret slots
        | None -> sprintf "UNIQUE索引%sの文開始スロットがありません" idx.Name |> DbError.internalError |> err

    /// 更新対象外の主キーが1行でもあればtrue（先頭で打ち切る）。
    [<TailCall>]
    let rec private existsOutsidePks (schema: TableSchema) (updatedPks: Set<SqlValue array>) (cur: Op) =
        match Op.next cur with
        | OpStep.OpRow(row, next) ->
            if Set.contains (TableSchema.primaryKeyOf schema row) updatedPks then
                existsOutsidePks schema updatedPks next
            else
                OkTrue
        | OpStep.OpDone -> OkFalse
        | OpStep.OpError e -> err e

    /// 更新後のUNIQUE索引に他行が残っていないか検査する。
    /// `slots` は文開始時に1回だけ変換したtransactionのスロット。
    let private checkExistingUpdated
        (schema: TableSchema)
        (updatedPks: Set<SqlValue array>)
        (slots: (byte array * Row option) list)
        (pkMask: Mask)
        (idx: IndexSchema)
        (values: SqlValue array)
        (ctx: ExecContext)
        =
        result {
            let! scan =
                RowIndex.scanByIndexPrefixWithSlots
                    ctx.Store
                    schema
                    idx
                    values
                    0
                    pkMask
                    ctx.Visible
                    (Some ctx.Scope)
                    slots

            match existsOutsidePks schema updatedPks scan with
            | Ok true -> return! sprintf "UNIQUE制約に違反: %s" idx.Name |> DbError.constraintViolation |> err
            | Ok false -> return ()
            | Error e -> return! err e
        }

    /// 値が変わった行の既存キーを検査する。
    let private checkChangedRows
        (schema: TableSchema)
        (updatedPks: Set<SqlValue array>)
        (slots: (byte array * Row option) list)
        (pkMask: Mask)
        (idx: IndexSchema)
        (positions: int list)
        (changed: Row list)
        (ctx: ExecContext)
        =
        changed
        |> List.fold
            (fun acc newRow ->
                result {
                    do! acc
                    let values = positions |> List.map (fun i -> newRow.[i]) |> List.toArray
                    return! checkExistingUpdated schema updatedPks slots pkMask idx values ctx
                })
            OkUnit

    /// 1つのUNIQUE索引について更新前後のキーを検査する。
    /// `baseSlots` は文開始時のtransactionスロット（索引名 -> スロット）。
    let private checkIndexUpdates
        (schema: TableSchema)
        (baseSlots: Map<string, (byte array * Row option) list>)
        (updatedPks: Set<SqlValue array>)
        (targetPositions: Set<int>)
        (pkMask: Mask)
        (updates: (Row * Row) list)
        (idx: IndexSchema)
        (ctx: ExecContext)
        =
        result {
            let! positions = indexPositionsOf schema idx

            if not (positions |> List.exists (fun p -> Set.contains p targetPositions)) then
                return ()
            else
                let! _, changed = collectChangedRows idx positions updates
                let! slots = baseSlotsFor baseSlots idx
                return! checkChangedRows schema updatedPks slots pkMask idx positions changed ctx
        }

    /// 更新される全UNIQUE索引をまとめて検査する。
    /// `baseSlots` は更新対象の列を含むUNIQUE索引の文開始スロット。
    let validateUniqueUpdates
        (schema: TableSchema)
        (baseSlots: Map<string, (byte array * Row option) list>)
        (targets: int list)
        (updates: (Row * Row) list)
        (ctx: ExecContext)
        =
        let updatedPks, targetPositions, pkMask = uniqueUpdateContext schema targets updates

        schema.Indexes
        |> List.filter _.Unique
        |> foldOk
            (fun () idx -> checkIndexUpdates schema baseSlots updatedPks targetPositions pkMask updates idx ctx)
            ()
