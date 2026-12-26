// ===========================================================================
// DmlUpdate — UPDATEの実装。
// 依存: Catalog / DbError / DbResult / DmlWriteGuards / Eval / EvalPrepare / ForeignKey / KeyBuilder / Op / RowAccess / RowIndex / RowKey / Schema / SqlName / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal DmlUpdate =
    /// 代入列の重複を検査する。
    let private checkDuplicateTargets (assignments: (string * Expr) list) =
        match assignments |> List.map fst |> SqlName.duplicate with
        | Some name -> err (DbError.name (sprintf "UPDATEの列%sが重複しています" name))
        | None -> ret ()

    /// 代入列を列位置へ解決する。
    let private resolveTargetPositions (schema: TableSchema) (assignments: (string * Expr) list) =
        assignments
        |> List.map (fun (name, _) -> TableSchema.requireIndexOf schema name)
        |> all

    /// UPDATEの代入列を解決する（重複と未知列を検査）。
    let private updateTargets (schema: TableSchema) (assignments: (string * Expr) list) =
        result {
            do! checkDuplicateTargets assignments
            return! resolveTargetPositions schema assignments
        }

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
            |> foldOk (fun () e -> EvalPrepare.checkComparableTypes targetSchema e) ()

    /// 索引が更新対象列を含むか。
    let private indexTouchesTargets (schema: TableSchema) (targetSet: Set<int>) (idx: IndexSchema) =
        idx.Unique
        && idx.Columns
           |> List.exists (fun name ->
               match TableSchema.indexOf schema name with
               | Some i -> Set.contains i targetSet
               | None -> false)

    /// 更新対象の列を含むUNIQUE索引の、文開始時のスロット。
    let private uniqueSlotsForTargets (schema: TableSchema) (targets: int list) (ctx: ExecContext) =
        let targetSet = Set.ofList targets

        schema.Indexes
        |> List.filter (indexTouchesTargets schema targetSet)
        |> DmlWriteGuards.baseSlotsOf ctx

    /// UPDATEの検査と準備（対象位置・式・型・UNIQUEスロット）。
    let private prepareUpdate
        (schema: TableSchema)
        (assignments: (string * Expr) list)
        (where: Expr option)
        (evalWhere: Expr option)
        (qualifiedWhere: Expr option)
        (ctx: ExecContext)
        =
        result {
            let targetSchema = DmlWriteGuards.targetSchemaOf schema
            let assignExprs = List.map snd assignments

            let resolve =
                EvalPrepare.prepare targetSchema (assignExprs @ Option.toList evalWhere)

            let! targets = updateTargets schema assignments
            do! EvalPrepare.checkPrepared resolve
            do! checkUpdateTypes targetSchema assignExprs where qualifiedWhere
            let uniqueSlots = uniqueSlotsForTargets schema targets ctx
            return assignExprs, resolve, targets, uniqueSlots
        }

    /// 値式を列位置へ対応付ける再帰本体（アキュムレータを明示する）。
    [<TailCall>]
    let rec private gatherWithLoop
        (acc: (int * SqlValue) list)
        (schema: TableSchema)
        (vs: Expr list)
        (ixs: int list)
        (evalOne: Expr -> DbResult<SqlValue>)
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
                | Ok coerced ->
                    match TableSchema.checkTypeArguments colDef coerced with
                    | Error e -> DbErr e
                    | Ok() -> gatherWithLoop ((i, coerced) :: acc) schema rest restIdx evalOne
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
        (row: Row)
        =
        match gatherWith schema assignExprs targets (Eval.evalWithV resolve row) with
        | DbOk filled -> DmlWriteGuards.scatter row.Length filled (fun i -> row.[i]) |> DbOk
        | DbErr e -> DbErr e

    /// 更新対象行の新しい行を作り、追加のバイト数を返す。
    let private updateRowWithBytes
        (resolve: Prepared)
        (schema: TableSchema)
        (assignExprs: Expr list)
        (targets: int list)
        (row: Row)
        =
        match updateAssign resolve schema assignExprs targets row with
        | DbErr e -> DbErr e
        | DbOk newRow ->
            DbOk(
                newRow,
                DmlWriteGuards.rowByteCount row
                + DmlWriteGuards.rowByteCount newRow
                + DmlWriteGuards.RowOverheadBytes
            )

    /// UPDATEの対象行を走査して収集する（末尾再帰）。
    [<TailCall>]
    let rec private collectUpdateRow
        (schema: TableSchema)
        (resolve: Prepared)
        (assignExprs: Expr list)
        (where: Expr option)
        (targets: int list)
        (limitBytes: int64)
        (acc: (Row * Row) list)
        (bytes: int64)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (List.rev acc)
        | OpStep.OpRow(row, next) ->
            match DmlWriteGuards.matchesWhere resolve row where with
            | DbErr e -> err e
            | DbOk false -> collectUpdateRow schema resolve assignExprs where targets limitBytes acc bytes next
            | DbOk true ->
                match updateRowWithBytes resolve schema assignExprs targets row with
                | DbErr e -> err e
                | DbOk(newRow, addedBytes) ->
                    let bytes = bytes + addedBytes

                    match DmlWriteGuards.checkRowLimit "UPDATE" limitBytes bytes with
                    | Error e -> err e
                    | Ok() ->
                        collectUpdateRow
                            schema
                            resolve
                            assignExprs
                            where
                            targets
                            limitBytes
                            ((row, newRow) :: acc)
                            bytes
                            next

    /// UPDATEの対象行を開いて収集する。
    let private collectUpdates
        (schema: TableSchema)
        (resolve: Prepared)
        (assignExprs: Expr list)
        (where: Expr option)
        (targets: int list)
        (ctx: ExecContext)
        (scan: Mask -> Result<Op, DbError>)
        =
        result {
            let! scan = scan (Array.create schema.Columns.Length true)
            return! collectUpdateRow schema resolve assignExprs where targets ctx.Txn.LimitBytes [] 0L scan
        }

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
            | None -> return seen, changed
            | Some key ->
                if Set.contains key seen then
                    return! err (DbError.constraintViolation (sprintf "UNIQUE制約に違反: %s" idx.Name))
                else
                    let! oldKey = encodeKeyValues positions oldRow
                    let changed = if oldKey = newKey then changed else newRow :: changed
                    return Set.add key seen, changed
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
        | None -> err (DbError.internalError (sprintf "UNIQUE索引%sの文開始スロットがありません" idx.Name))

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
            | Error e -> return! err e
            | Ok true -> return! err (DbError.constraintViolation (sprintf "UNIQUE制約に違反: %s" idx.Name))
            | Ok false -> return ()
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
                acc
                >>= fun () ->
                    let values = positions |> List.map (fun i -> newRow.[i]) |> List.toArray
                    checkExistingUpdated schema updatedPks slots pkMask idx values ctx)
            (ret ())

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
    let private validateUniqueUpdates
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

    /// 更新前後で主キーが同じか。
    let private primaryKeyEqualOf (schema: TableSchema) (oldRow: Row) (newRow: Row) =
        Array.forall2 (=) (TableSchema.primaryKeyOf schema oldRow) (TableSchema.primaryKeyOf schema newRow)

    /// 主キー列が更新前後で同じか検査する。
    let private ensureSamePrimaryKey (schema: TableSchema) (oldRow: Row) (newRow: Row) =
        if primaryKeyEqualOf schema oldRow newRow then
            OkUnit
        else
            sprintf "テーブル%sの主キー列は更新できません（DELETE + INSERTを使ってください）" schema.Name
            |> DbError.constraintViolation
            |> err

    /// 準備済み索引アクセスで走査済みの行を更新する（ホットパス用）。
    let private updateRowPrepared
        (txn: Transaction)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (oldRow: Row)
        (newRow: Row)
        =
        result {
            do! TableSchema.validateRow schema newRow
            do! ensureSamePrimaryKey schema oldRow newRow
            let! key = RowKey.primary schema newRow
            let afterMain = Transaction.put (RowAccess.tableSpace schema) key newRow txn
            return! DmlWriteGuards.applyAndCheckOf afterMain accesses (Some oldRow) (Some newRow)
        }

    /// 1行を更新し、子の外部キーを検査する。
    let private applyOneUpdate
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (ctx: ExecContext)
        (current: Transaction)
        (oldRow: Row, newRow: Row)
        =
        result {
            let checksExprs =
                Catalog.findTable schema.Name ctx.Catalog
                |> Option.map (fun defn -> defn.Checks)
                |> Option.defaultValue []

            do! DmlWriteGuards.checkConstraints checksExprs (Schema.ofTable schema.Name None schema) newRow
            let! next = updateRowPrepared current schema accesses oldRow newRow
            return! ForeignKeyCheck.checkChildRow ctx.Store ctx.Visible next schema checks newRow
        }

    /// 収集した更新をtransactionへ適用する（行ごとに外部キーを検査する）。
    let private applyUpdates
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (updates: (Row * Row) list)
        (txn: Transaction)
        (ctx: ExecContext)
        =
        updates |> foldOk (applyOneUpdate schema accesses checks ctx) txn

    /// 収集した更新を検査して適用する。
    let private validateAndApplyUpdates
        (schema: TableSchema)
        (uniqueSlots: Map<string, (byte array * Row option) list>)
        (targets: int list)
        (updates: (Row * Row) list)
        (ctx: ExecContext)
        =
        result {
            do! validateUniqueUpdates schema uniqueSlots targets updates ctx
            let! accesses = RowAccess.prepareIndexAccess schema
            let! checks = ForeignKeyCheck.prepareChildChecks ctx.Catalog schema
            let! txn2 = applyUpdates schema accesses checks updates ctx.Txn ctx
            return txn2
        }

    /// 収集・検査・適用して影響行数を返す。
    let private finishUpdate
        (schema: TableSchema)
        (assignExprs: Expr list)
        (resolve: Prepared)
        (evalWhere: Expr option)
        (targets: int list)
        (uniqueSlots: Map<string, (byte array * Row option) list>)
        (ctx: ExecContext)
        (scan: Mask -> Result<Op, DbError>)
        =
        result {
            let! updates = collectUpdates schema resolve assignExprs evalWhere targets ctx scan
            let! txn2 = validateAndApplyUpdates schema uniqueSlots targets updates ctx
            return txn2, List.length updates
        }

    /// UPDATE。
    /// assignmentsの右辺は現在行で評価する。
    /// 検索キーは更新前の行の主キー。
    /// 主キー列の変更は `RowDml.updateRow` がConstraintViolationで拒否する
    /// （DELETE + INSERTを使う）。
    /// `scan` は候補行を開く関数（列マスクを受ける）。
    /// WHEREは行ごとに再評価するので、候補が広めでも正しさは変わらない。
    let updateWith
        (schema: TableSchema)
        (assignments: (string * Expr) list)
        (where: Expr option)
        (evalWhere: Expr option)
        (qualifiedWhere: Expr option)
        (ctx: ExecContext)
        (scan: Mask -> Result<Op, DbError>)
        =
        result {
            let! assignExprs, resolve, targets, uniqueSlots =
                prepareUpdate schema assignments where evalWhere qualifiedWhere ctx

            return! finishUpdate schema assignExprs resolve evalWhere targets uniqueSlots ctx scan
        }
