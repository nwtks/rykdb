// ===========================================================================
// InsertConflictResolve — 衝突行の検索とON CONFLICT動作（DO NOTHING / DO UPDATE）の適用。
// 依存: Catalog / DbError / DmlWriteGuards / Eval / EvalPrepare / Expr / ForeignKeyCheckChild / InsertConflictTarget / InsertUnique / KeyBuilder / Op / RowAccess / RowIndex / RowKey / RowPrimary / Schema / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal InsertConflictResolve =
    /// Opから先頭 limit 行を取る（limitを超える行は読まない）。
    [<TailCall>]
    let rec private takeOpRows (limit: int) (acc: Row list) (op: Op) =
        if limit <= 0 then
            ret (List.rev acc)
        else
            match Op.next op with
            | OpStep.OpError e -> err e
            | OpStep.OpDone -> ret (List.rev acc)
            | OpStep.OpRow(row, next) -> takeOpRows (limit - 1) (row :: acc) next

    /// 索引prefixに一致する行を最大 limit 件読む（txnの書き込みを含む）。
    let private indexRowsByPrefix
        (ctx: ExecContext)
        (schema: TableSchema)
        (idx: IndexSchema)
        (values: SqlValue array)
        (limit: int)
        (txn: Transaction)
        =
        result {
            let! scan =
                RowIndex.scanByIndexPrefixWithTxnMask
                    ctx.Store
                    schema
                    idx
                    values
                    limit
                    (Array.create schema.Columns.Length true)
                    ctx.Visible
                    (Some ctx.Scope)
                    txn

            return! takeOpRows limit [] scan
        }

    /// UNIQUE索引の衝突行を探す（最初に一致したもの）。
    [<TailCall>]
    let rec private findUniqueConflict
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (txn: Transaction)
        (row: Row)
        =
        match accesses with
        | [] -> ret None
        | access :: rest ->
            let values = InsertUnique.uniqueValuesOf row access

            if values |> Array.exists SqlValue.isNull then
                findUniqueConflict ctx schema rest txn row
            else
                match indexRowsByPrefix ctx schema access.Index values 1 txn with
                | Ok [] -> findUniqueConflict ctx schema rest txn row
                | Ok(existing :: _) -> ret (Some(InsertConflictTarget.ConflictIndex access.Index, existing))
                | Error e -> err e

    /// `excluded.列` を挿入予定行の値へ置き換える。
    let private substituteExcluded (schema: TableSchema) (excludedRow: Row) (e: Expr) =
        Expr.rewrite
            (fun node ->
                match node with
                | Expr.Column c when
                    (match c.Qualifier with
                     | Some q -> SqlName.equal q "excluded"
                     | None -> false)
                    ->
                    match TableSchema.indexOf schema c.Name with
                    | Some i -> Expr.Value excludedRow.[i]
                    | None -> node
                | _ -> node)
            e

    /// DO UPDATEの代入列を検証し、位置へ解決する。
    let conflictAssignmentTargets (schema: TableSchema) (assignments: (string * Expr) list) =
        result {
            do!
                match assignments |> List.map fst |> SqlName.duplicate with
                | Some name -> sprintf "ON CONFLICT DO UPDATEの列%sが重複しています" name |> DbError.name |> err
                | None -> OkUnit

            return!
                assignments
                |> List.map (fun (name, _) -> TableSchema.requireIndexOf schema name)
                |> all
        }

    /// DO UPDATEの値式を1つ評価し、列型と型引数へ検査する。
    let private evalConflictValue (schema: TableSchema) (prepared: Prepared) (existing: Row) (i: int) (e: Expr) =
        result {
            let! value = Eval.evalWith prepared existing e
            let col = schema.Columns.[i]
            let! coerced = SqlValue.coerce col.DataType value
            do! TableSchema.checkTypeArguments col coerced
            return coerced
        }

    /// DO UPDATE後の行が他の行とUNIQUEで競合しないか検査する。
    let private checkConflictUpdateUnique
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (newRow: Row)
        (txn: Transaction)
        =
        let newPk = TableSchema.primaryKeyOf schema newRow

        InsertUnique.uniqueAccesses accesses
        |> List.map (fun access ->
            let values = InsertUnique.uniqueValuesOf newRow access

            if values |> Array.exists SqlValue.isNull then
                OkUnit
            else
                result {
                    let! rows = indexRowsByPrefix ctx schema access.Index values 2 txn

                    let conflict =
                        rows
                        |> List.exists (fun other ->
                            not (Array.forall2 (=) (TableSchema.primaryKeyOf schema other) newPk))

                    if conflict then
                        return!
                            sprintf "UNIQUE制約に違反: %s" access.Index.Name
                            |> DbError.constraintViolation
                            |> err
                    else
                        return ()
                })
        |> all
        |> Result.map ignore

    /// ON CONFLICT DO UPDATEの1行を既存行へ適用する。
    let private applyConflictUpdate
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (assignments: (string * Expr) list)
        (existing: Row)
        (excludedRow: Row)
        (txn: Transaction)
        =
        result {
            let! targets = conflictAssignmentTargets schema assignments

            let! substituted =
                assignments
                |> List.map (fun (_, e) -> substituteExcluded schema excludedRow e)
                |> all

            let targetSchema = Schema.ofTable schema.Name None schema
            let prepared = EvalPrepare.prepare targetSchema substituted
            do! EvalPrepare.checkPrepared prepared

            let! filled =
                List.zip targets substituted
                |> List.map (fun (i, e) -> evalConflictValue schema prepared existing i e |> Result.map (fun v -> i, v))
                |> all

            let newRow = DmlWriteGuards.scatter existing.Length filled (fun i -> existing.[i])
            do! TableSchema.validateRow schema newRow

            let changedPk =
                not (
                    Array.forall2
                        (=)
                        (TableSchema.primaryKeyOf schema existing)
                        (TableSchema.primaryKeyOf schema newRow)
                )

            if changedPk then
                return!
                    sprintf "テーブル%sの主キー列は更新できません（DELETE + INSERTを使ってください）" schema.Name
                    |> DbError.constraintViolation
                    |> err
            else
                let checksExprs =
                    Catalog.findTable schema.Name ctx.Catalog
                    |> Option.map (fun defn -> defn.Checks)
                    |> Option.defaultValue []

                do! DmlWriteGuards.checkConstraints checksExprs targetSchema newRow
                do! checkConflictUpdateUnique ctx schema accesses newRow txn
                let! key = RowKey.primary schema newRow
                let afterMain = Transaction.put (RowAccess.tableSpace schema) key newRow txn

                let! afterIdx =
                    DmlWriteGuards.applyAndCheckOf afterMain accesses (Some existing) (Some newRow)

                return! ForeignKeyCheckChild.checkChildRow ctx.Store ctx.Visible afterIdx schema checks newRow
        }

    /// 衝突した行にON CONFLICTの動作を適用する。
    let private handleConflict
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (source: InsertConflictTarget.ConflictSource)
        (existing: Row)
        (txn: Transaction)
        (excludedRow: Row)
        =
        if not (InsertConflictTarget.conflictTargetMatches schema conflict.Target source) then
            InsertConflictTarget.conflictViolation schema source |> err
        else
            match conflict.Action with
            | ConflictAction.DoNothing -> ret (txn, 0)
            | ConflictAction.DoUpdate assignments ->
                applyConflictUpdate ctx schema accesses checks assignments existing excludedRow txn
                |> Result.map (fun next -> next, 1)

    /// ON CONFLICT付きで1行を挿入する（衝突すればDO NOTHING / DO UPDATE）。
    let insertRowConflict
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (txn: Transaction)
        (row: Row)
        =
        result {
            let! pkBytes = KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row)
            let fullMask = Array.create schema.Columns.Length true

            let! existingPk =
                RowPrimary.getByPrimaryKeyBytesWithTxnMask ctx.Store schema pkBytes fullMask ctx.Visible txn

            match existingPk with
            | Some existing ->
                return!
                    handleConflict ctx schema accesses checks conflict InsertConflictTarget.ConflictPk existing txn row
            | None ->
                let! conflict' =
                    findUniqueConflict ctx schema (InsertUnique.uniqueAccesses accesses) txn row

                match conflict' with
                | Some(source, existing) ->
                    return! handleConflict ctx schema accesses checks conflict source existing txn row
                | None ->
                    let! next =
                        InsertUnique.insertWithKeyAndFk ctx schema accesses checks txn pkBytes row

                    return next, 1
        }
