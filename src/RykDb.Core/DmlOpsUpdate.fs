// ===========================================================================
// DmlOpsUpdate — UPDATE の実装。
// ===========================================================================

namespace RykDb.Core

module internal DmlOpsUpdate =
    //open DmlOpsShared

    /// 値式を列位置へ対応付ける再帰本体（アキュムレータを明示する）。
    [<TailCall>]
    let rec private gatherWithLoop
        (acc: (int * SqlValue) list)
        (evalOne: Expr -> DbResult<SqlValue>)
        (schema: TableSchema)
        (vs: Expr list)
        (ixs: int list)
        =
        match vs, ixs with
        | [], [] -> DbOk acc
        | v :: rest, i :: restIdx ->
            match evalOne v with
            | DbErr e -> DbErr e
            | DbOk value ->
                let colDef = schema.Columns.[i]

                match SqlValue.coerce colDef.DataType value with
                | Error e -> DbErr e
                | Ok coerced -> gatherWithLoop ((i, coerced) :: acc) evalOne schema rest restIdx
        | _ -> DbOk acc

    /// 値式を列位置に対応付け、型強制して(位置, 値)のリストにする。
    /// UPDATEの現在行を使った評価を受け取る
    /// （INSERTは `evalValues` → `assembleRow` の別経路）。
    let private gatherWith = gatherWithLoop []

    /// 更新対象行の新しい行を作る。
    let private updateAssign
        (resolve: Prepared)
        (schema: TableSchema)
        (assignExprs: Expr list)
        (targets: int list)
        (row: SqlValue array)
        =
        gatherWith (Eval.evalWithV resolve row) schema assignExprs targets
        |> DbResult.map (fun filled -> DmlOpsShared.scatter row.Length filled (fun i -> row.[i]))

    /// 更新対象外の主キーが1行でもあればtrue（先頭で打ち切る）。
    [<TailCall>]
    let rec private existsOutsidePks (schema: TableSchema) (updatedPks: Set<SqlValue array>) (cur: Op) =
        match Op.next cur with
        | OpStep.OpError e -> Error e
        | OpStep.OpDone -> Ok false
        | OpStep.OpRow(row, next) ->
            if Set.contains (TableSchema.primaryKeyOf schema row) updatedPks then
                existsOutsidePks schema updatedPks next
            else
                Ok true

    /// 更新後のUNIQUE索引に他行が残っていないか検査する。
    /// `slots` は文開始時に1回だけ変換したtransactionのスロット。
    let private checkExistingUpdated
        (ctx: ExecContext)
        (schema: TableSchema)
        (updatedPks: Set<SqlValue array>)
        (slots: (byte array * SqlValue array option) list)
        (pkMask: bool array)
        (idx: IndexSchema)
        (values: SqlValue array)
        =
        result {
            let! scan =
                Dml.scanByIndexPrefixWithSlots ctx.Store schema idx values 0 pkMask ctx.Visible (Some ctx.Scope) slots

            match existsOutsidePks schema updatedPks scan with
            | Error e -> return! err e
            | Ok true -> return! err (DbError.constraintViolation (sprintf "UNIQUE 制約に違反: %s" idx.Name))
            | Ok false -> return ()
        }

    /// 位置列から索引キーのバイト列を作る（NULLは対象外）。
    let private encodeKeyValues (positions: int list) (row: SqlValue array) =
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
        (changed: SqlValue array list)
        (oldRow: SqlValue array)
        (newRow: SqlValue array)
        =
        result {
            let! newKey = encodeKeyValues positions newRow

            match newKey with
            | None -> return seen, changed
            | Some key ->
                if Set.contains key seen then
                    return! err (DbError.constraintViolation (sprintf "UNIQUE 制約に違反: %s" idx.Name))
                else
                    let! oldKey = encodeKeyValues positions oldRow
                    let changed = if oldKey = newKey then changed else newRow :: changed
                    return Set.add key seen, changed
        }

    /// 更新後のキー集合に重複が無いか検査し、値が変わった行を集める。
    let private collectChangedRows
        (idx: IndexSchema)
        (positions: int list)
        (updates: (SqlValue array * SqlValue array) list)
        =
        updates
        |> foldOk
            (fun (seen, changed) (oldRow, newRow) -> collectOneChangedRow idx positions seen changed oldRow newRow)
            (Set.empty, [])

    /// 値が変わった行の既存キーを検査する。
    let private checkChangedRows
        (ctx: ExecContext)
        (schema: TableSchema)
        (updatedPks: Set<SqlValue array>)
        (slots: (byte array * SqlValue array option) list)
        (pkMask: bool array)
        (idx: IndexSchema)
        (positions: int list)
        (changed: SqlValue array list)
        =
        changed
        |> List.fold
            (fun acc newRow ->
                acc
                >>= fun () ->
                    let values = positions |> List.map (fun i -> newRow.[i]) |> List.toArray
                    checkExistingUpdated ctx schema updatedPks slots pkMask idx values)
            (ret ())

    /// 文開始時のスロットを索引名で引く（無ければ内部エラー）。
    let private baseSlotsFor (baseSlots: Map<string, (byte array * SqlValue array option) list>) (idx: IndexSchema) =
        match Map.tryFind idx.Name baseSlots with
        | Some slots -> ret slots
        | None -> err (DbError.internalError (sprintf "UNIQUE 索引 %s の文開始スロットがありません" idx.Name))

    /// 1つのUNIQUE索引について更新前後のキーを検査する。
    /// `baseSlots` は文開始時のtransactionスロット（索引名 -> スロット）。
    let private checkIndexUpdates
        (ctx: ExecContext)
        (schema: TableSchema)
        (baseSlots: Map<string, (byte array * SqlValue array option) list>)
        (updatedPks: Set<SqlValue array>)
        (targetPositions: Set<int>)
        (pkMask: bool array)
        (updates: (SqlValue array * SqlValue array) list)
        (idx: IndexSchema)
        =
        result {
            let! positions = idx.Columns |> List.map (TableSchema.requireIndexOf schema) |> all

            if not (positions |> List.exists (fun p -> Set.contains p targetPositions)) then
                return ()
            else
                let! _, changed = collectChangedRows idx positions updates
                let! slots = baseSlotsFor baseSlots idx
                return! checkChangedRows ctx schema updatedPks slots pkMask idx positions changed
        }

    /// UNIQUE検査用の更新PK集合・対象位置・PK マスクを作る。
    let private uniqueUpdateContext
        (schema: TableSchema)
        (targets: int list)
        (updates: (SqlValue array * SqlValue array) list)
        =
        let updatedPks =
            updates
            |> List.map (fun (_, newRow) -> TableSchema.primaryKeyOf schema newRow)
            |> Set.ofList

        let targetPositions = Set.ofList targets
        let pkMask = DmlOpsShared.primaryKeyMask schema
        updatedPks, targetPositions, pkMask

    /// 更新対象の列を含むUNIQUE索引の、文開始時のスロット。
    let private uniqueSlotsForTargets (ctx: ExecContext) (schema: TableSchema) (targets: int list) =
        let targetSet = Set.ofList targets

        schema.Indexes
        |> List.filter (fun idx ->
            idx.Unique
            && idx.Columns
               |> List.exists (fun name ->
                   match TableSchema.indexOf schema name with
                   | Some i -> Set.contains i targetSet
                   | None -> false))
        |> DmlOpsShared.baseSlotsOf ctx

    /// 更新される全UNIQUE索引をまとめて検査する。
    /// `baseSlots` は更新対象の列を含むUNIQUE索引の文開始スロット。
    let private validateUniqueUpdates
        (ctx: ExecContext)
        (schema: TableSchema)
        (baseSlots: Map<string, (byte array * SqlValue array option) list>)
        (targets: int list)
        (updates: (SqlValue array * SqlValue array) list)
        =
        let updatedPks, targetPositions, pkMask = uniqueUpdateContext schema targets updates

        schema.Indexes
        |> List.filter _.Unique
        |> foldOk
            (fun () idx -> checkIndexUpdates ctx schema baseSlots updatedPks targetPositions pkMask updates idx)
            ()

    /// 更新対象行の新しい行を作り、追加のバイト数を返す。
    let private updateRowWithBytes
        (resolve: Prepared)
        (schema: TableSchema)
        (assignExprs: Expr list)
        (targets: int list)
        (row: SqlValue array)
        =
        match updateAssign resolve schema assignExprs targets row with
        | DbErr e -> DbErr e
        | DbOk newRow -> DbOk(newRow, DmlOpsShared.rowByteCount row + DmlOpsShared.rowByteCount newRow + 24L)

    /// UPDATEの対象行を走査して収集する（末尾再帰）。
    [<TailCall>]
    let rec private collectUpdateRow
        (resolve: Prepared)
        (where: Expr option)
        (schema: TableSchema)
        (assignExprs: Expr list)
        (limitBytes: int64)
        (targets: int list)
        (acc: (SqlValue array * SqlValue array) list)
        (bytes: int64)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (List.rev acc)
        | OpStep.OpRow(row, next) ->
            match DmlOpsShared.matchesWhere resolve row where with
            | DbErr e -> err e
            | DbOk false -> collectUpdateRow resolve where schema assignExprs limitBytes targets acc bytes next
            | DbOk true ->
                match updateRowWithBytes resolve schema assignExprs targets row with
                | DbErr e -> err e
                | DbOk(newRow, addedBytes) ->
                    let bytes = bytes + addedBytes

                    match DmlOpsShared.checkRowLimit "UPDATE" limitBytes bytes with
                    | Error e -> err e
                    | Ok() ->
                        collectUpdateRow
                            resolve
                            where
                            schema
                            assignExprs
                            limitBytes
                            targets
                            ((row, newRow) :: acc)
                            bytes
                            next

    /// UPDATEの対象行を開いて収集する。
    let private collectUpdates
        (scan: bool array -> Result<Op, DbError>)
        (ctx: ExecContext)
        (schema: TableSchema)
        (resolve: Prepared)
        (assignExprs: Expr list)
        (where: Expr option)
        (targets: int list)
        =
        result {
            let! scan = scan (Array.create schema.Columns.Length true)
            return! collectUpdateRow resolve where schema assignExprs ctx.Txn.LimitBytes targets [] 0L scan
        }

    /// 収集した更新をtransactionへ適用する（行ごとに外部キーを検査する）。
    let private applyUpdates
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: Dml.IndexAccess list)
        (checks: ChildCheck list)
        (updates: (SqlValue array * SqlValue array) list)
        (txn: Transaction)
        =
        updates
        |> foldOk
            (fun current (oldRow, newRow) ->
                Dml.updateRowPrepared current schema accesses oldRow newRow
                >>= fun next ->
                    ForeignKey.checkChildRow ctx.Store ctx.Visible next schema checks newRow
                    |> Result.map (fun () -> next))
            txn

    /// UPDATEの代入式とWHEREの型を検査する
    /// （WHEREが修飾済みなら比較型の検査はそこで済んでいる）。
    let private checkUpdateTypes
        (targetSchema: Schema)
        (assignExprs: Expr list)
        (where: Expr option)
        (qualifiedWhere: Expr option)
        =
        match qualifiedWhere with
        | Some _ -> ret ()
        | None ->
            assignExprs @ Option.toList where
            |> foldOk (fun () e -> Eval.checkComparableTypes targetSchema e) ()

    /// UPDATEの代入列を解決する（重複と未知列を検査）。
    let private updateTargets (schema: TableSchema) (assignments: (string * Expr) list) =
        match assignments |> List.map fst |> SqlName.duplicate with
        | Some name -> err (DbError.name (sprintf "UPDATE の列 %s が重複しています" name))
        | None ->
            assignments
            |> List.map (fun (name, _) -> TableSchema.requireIndexOf schema name)
            |> all

    /// 収集した更新を検査して適用する。
    let private validateAndApplyUpdates
        (ctx: ExecContext)
        (schema: TableSchema)
        (uniqueSlots: Map<string, (byte array * SqlValue array option) list>)
        (targets: int list)
        (updates: (SqlValue array * SqlValue array) list)
        =
        result {
            do! validateUniqueUpdates ctx schema uniqueSlots targets updates
            let! accesses = Dml.prepareIndexAccess schema
            let! checks = ForeignKey.prepareChildChecks ctx.Catalog schema
            let! txn2 = applyUpdates ctx schema accesses checks updates ctx.Txn
            return txn2
        }

    /// UPDATE。
    /// assignmentsの右辺は現在行で評価する。
    /// 検索キーは更新前の行の主キー。
    /// 主キー列の変更は `Dml.updateRow` がConstraintViolationで拒否する
    /// （DELETE + INSERTを使う）。
    /// `scan` は候補行を開く関数（列マスクを受ける）。
    /// WHEREは行ごとに再評価するので、候補が広めでも正しさは変わらない。
    let updateWith
        (scan: bool array -> Result<Op, DbError>)
        (ctx: ExecContext)
        (schema: TableSchema)
        (assignments: (string * Expr) list)
        (where: Expr option)
        (evalWhere: Expr option)
        (qualifiedWhere: Expr option)
        =
        let targetSchema = DmlOpsShared.targetSchemaOf schema
        let assignExprs = List.map snd assignments
        let resolve = Eval.prepare targetSchema (assignExprs @ Option.toList evalWhere)

        updateTargets schema assignments
        >>= fun targets ->
            result {
                do! Eval.checkPrepared resolve
                do! checkUpdateTypes targetSchema assignExprs where qualifiedWhere
                let uniqueSlots = uniqueSlotsForTargets ctx schema targets
                let! updates = collectUpdates scan ctx schema resolve assignExprs evalWhere targets
                let! txn2 = validateAndApplyUpdates ctx schema uniqueSlots targets updates
                return txn2, List.length updates
            }
