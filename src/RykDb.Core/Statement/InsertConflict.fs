// ===========================================================================
// InsertConflict — ON CONFLICTを含むINSERT行ループとINSERT ... SELECT。
// 依存: Catalog / DbError / DmlWriteGuards / Eval / EvalPrepare / Expr / ForeignKey / InsertUnique / InsertValues / KeyBuilder / Op / RowAccess / RowIndex / RowKey / RowPrimary / Schema / SqlName / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal InsertConflict =
    open InsertValues
    open InsertUnique

    /// INSERTの索引アクセス・FK検査・UNIQUEガードを準備する。
    let private prepareInsert (schema: TableSchema) (ctx: ExecContext) =
        result {
            let! accesses = RowAccess.prepareIndexAccess schema
            let! checks = ForeignKeyCheck.prepareChildChecks ctx.Catalog schema
            return accesses, checks, uniqueGuardOf accesses ctx
        }

    /// INSERTの列位置・既定値・索引アクセス・FK検査を準備する。
    let private prepareInsertValues (schema: TableSchema) (columns: string list option) (ctx: ExecContext) =
        result {
            let! idxs = insertTargets schema columns
            let! accesses, checks, guard = prepareInsert schema ctx
            let! defaults = defaultValuesOf schema (Set.ofList idxs)
            return idxs, defaults, accesses, checks, guard
        }

    /// ON CONFLICTが扱う衝突元。
    type private ConflictSource =
        | ConflictPk
        | ConflictIndex of IndexSchema

    /// 列名リストの一致（大文字小文字を無視）。
    let private sameColumnNames (a: string list) (b: string list) =
        a.Length = b.Length && List.forall2 SqlName.equal a b

    /// ON CONFLICTの対象が衝突元に一致するか。
    let private conflictTargetMatches (schema: TableSchema) (target: string list option) (source: ConflictSource) =
        match target with
        | None -> true
        | Some cols ->
            match source with
            | ConflictPk -> sameColumnNames cols (TableSchema.primaryKeyColumns schema |> List.ofArray)
            | ConflictIndex idx -> sameColumnNames cols idx.Columns

    /// ON CONFLICTの対象列を検証する（行を処理する前に呼ぶ）。
    let private validateConflictTarget (schema: TableSchema) (conflict: ConflictClause) =
        match conflict.Target with
        | None -> ret ()
        | Some cols ->
            result {
                do!
                    match SqlName.duplicate cols with
                    | Some name -> err (DbError.name (sprintf "ON CONFLICTの列%sが重複しています" name))
                    | None -> ret ()

                do! cols |> List.map (TableSchema.requireIndexOf schema) |> all |> Result.map ignore

                let matchesPk =
                    sameColumnNames cols (TableSchema.primaryKeyColumns schema |> List.ofArray)

                let matchesUnique =
                    schema.Indexes
                    |> List.exists (fun idx -> idx.Unique && sameColumnNames cols idx.Columns)

                if matchesPk || matchesUnique then
                    return ()
                else
                    return!
                        sprintf "ON CONFLICTの対象（%s）に一致する主キーまたはUNIQUE制約がありません" (System.String.Join(", ", cols))
                        |> DbError.constraintViolation
                        |> err
            }

    /// 衝突した制約の違反エラー。
    let private conflictViolation (schema: TableSchema) =
        function
        | ConflictPk -> sprintf "PRIMARY KEY制約に違反: %s" schema.Name |> DbError.constraintViolation
        | ConflictIndex idx -> sprintf "UNIQUE制約に違反: %s" idx.Name |> DbError.constraintViolation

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
            let values = uniqueValuesOf row access

            if values |> Array.exists SqlValue.isNull then
                findUniqueConflict ctx schema rest txn row
            else
                match indexRowsByPrefix ctx schema access.Index values 1 txn with
                | Error e -> err e
                | Ok [] -> findUniqueConflict ctx schema rest txn row
                | Ok(existing :: _) -> ret (Some(ConflictIndex access.Index, existing))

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
    let private conflictAssignmentTargets (schema: TableSchema) (assignments: (string * Expr) list) =
        result {
            do!
                match assignments |> List.map fst |> SqlName.duplicate with
                | Some name -> sprintf "ON CONFLICT DO UPDATEの列%sが重複しています" name |> DbError.name |> err
                | None -> ret ()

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

        uniqueAccesses accesses
        |> List.map (fun access ->
            let values = uniqueValuesOf newRow access

            if values |> Array.exists SqlValue.isNull then
                ret ()
            else
                result {
                    let! rows = indexRowsByPrefix ctx schema access.Index values 2 txn

                    let conflict =
                        rows
                        |> List.exists (fun other ->
                            not (Array.forall2 (=) (TableSchema.primaryKeyOf schema other) newPk))

                    if conflict then
                        return! err (DbError.constraintViolation (sprintf "UNIQUE制約に違反: %s" access.Index.Name))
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

                return! ForeignKeyCheck.checkChildRow ctx.Store ctx.Visible afterIdx schema checks newRow
        }

    /// 衝突した行にON CONFLICTの動作を適用する。
    let private handleConflict
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (source: ConflictSource)
        (existing: Row)
        (txn: Transaction)
        (excludedRow: Row)
        =
        if not (conflictTargetMatches schema conflict.Target source) then
            conflictViolation schema source |> err
        else
            match conflict.Action with
            | ConflictAction.DoNothing -> ret (txn, 0)
            | ConflictAction.DoUpdate assignments ->
                applyConflictUpdate ctx schema accesses checks assignments existing excludedRow txn
                |> Result.map (fun next -> next, 1)

    /// ON CONFLICT付きで1行を挿入する（衝突すればDO NOTHING / DO UPDATE）。
    let private insertRowConflict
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
                match RowPrimary.getByPrimaryKeyBytesWithTxnMask ctx.Store schema pkBytes fullMask ctx.Visible txn with
                | Ok v -> ret v
                | Error e -> err e

            match existingPk with
            | Some existing -> return! handleConflict ctx schema accesses checks conflict ConflictPk existing txn row
            | None ->
                match findUniqueConflict ctx schema (uniqueAccesses accesses) txn row with
                | Error e -> return! err e
                | Ok(Some(source, existing)) ->
                    return! handleConflict ctx schema accesses checks conflict source existing txn row
                | Ok None ->
                    let! next = insertWithKeyAndFk ctx schema accesses checks txn pkBytes row
                    return next, 1
        }

    /// 1行を制約検査してtransactionへ積む。
    /// 外部キーの検査は `insert` / `insertSelect` が文単位で準備したものを使う。
    /// <remarks>
    /// 外部キーは行を積んだ後の状態で検査する。
    /// 先に検査すると、自分自身を参照する行（例 `(1, 1)`）を入れられない。
    /// 失敗したら文全体がErrorになり、バッファごと捨てられるので残留しない。
    /// </remarks>
    let private insertRow
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (txn: Transaction)
        (guard: UniqueGuard)
        (row: Row)
        =
        checkUnique schema row guard accesses txn ctx
        >>= fun (pkBytes, guard') ->
            insertWithKeyAndFk ctx schema accesses checks txn pkBytes row
            |> Result.map (fun next -> next, guard')

    /// `INSERT ... DEFAULT VALUES` の1行を挿入する。
    let private insertDefaultRow
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        (ctx: ExecContext)
        =
        result {
            let! row = defaultValuesOf schema Set.empty
            let! row = fillIdentityValues ctx ctx.Txn schema Set.empty row
            let! txn, _ = insertRow ctx schema accesses checks ctx.Txn guard row
            return txn, 1
        }

    /// INSERTの1行を評価・組立・挿入する。
    let private insertOneRow
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        (values: Expr list)
        (evalConstant: Expr -> Result<SqlValue, DbError>)
        (txn: Transaction)
        (ctx: ExecContext)
        =
        result {
            let! provided = insertEvalValues schema idxs values evalConstant
            let! row = assembleRow schema idxs defaults provided
            let! row = fillIdentityValues ctx txn schema (Set.ofList idxs) row
            let! txn2, guard2 = insertRow ctx schema accesses checks txn guard row
            return txn2, guard2
        }

    /// INSERTの複数行を順に挿入する。
    let private insertRows
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        (rows: Expr list list)
        (ctx: ExecContext)
        =
        let evalConstant = Eval.eval Schema.Empty [||]

        rows
        |> foldOk
            (fun (txnAcc, guardAcc, count) values ->
                insertOneRow schema idxs defaults accesses checks guardAcc values evalConstant txnAcc ctx
                |> Result.map (fun (txn2, guard2) -> txn2, guard2, count + 1))
            (ctx.Txn, guard, 0)
        |> Result.map (fun (txn, _, count) -> txn, count)

    /// ON CONFLICT付きでINSERTの複数行を衝突処理しながら挿入する。
    let private insertRowsConflict
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (rows: Expr list list)
        (ctx: ExecContext)
        =
        let evalConstant = Eval.eval Schema.Empty [||]

        rows
        |> foldOk
            (fun (txnAcc, count) values ->
                result {
                    let! provided = insertEvalValues schema idxs values evalConstant
                    let! row = assembleRow schema idxs defaults provided
                    let! row = fillIdentityValues ctx txnAcc schema (Set.ofList idxs) row
                    let! txn2, added = insertRowConflict ctx schema accesses checks conflict txnAcc row
                    return txn2, count + added
                })
            (ctx.Txn, 0)

    /// ON CONFLICT付きのINSERT（VALUES）。
    /// 列リスト省略時は表の列順。
    let insertWithConflict
        (schema: TableSchema)
        (columns: string list option)
        (conflict: ConflictClause option)
        (rows: Expr list list)
        (ctx: ExecContext)
        =
        result {
            let! idxs, defaults, accesses, checks, guard = prepareInsertValues schema columns ctx

            match conflict with
            | None ->
                match columns, rows with
                | None, [ [] ] -> return! insertDefaultRow schema accesses checks guard ctx
                | _ -> return! insertRows schema idxs defaults accesses checks guard rows ctx
            | Some conflict ->
                do! validateConflictTarget schema conflict

                let! () =
                    match conflict.Action with
                    | ConflictAction.DoNothing -> ret ()
                    | ConflictAction.DoUpdate assignments ->
                        conflictAssignmentTargets schema assignments |> Result.map ignore

                match columns, rows with
                | None, [ [] ] ->
                    let! row = defaultValuesOf schema Set.empty
                    let! row = fillIdentityValues ctx ctx.Txn schema Set.empty row
                    return! insertRowConflict ctx schema accesses checks conflict ctx.Txn row
                | _ -> return! insertRowsConflict schema idxs defaults accesses checks conflict rows ctx
        }

    /// INSERT ... SELECTの1行を組立・挿入する。
    let private insertSelectOne
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (txn: Transaction)
        (guard: UniqueGuard)
        (row: Row)
        (ctx: ExecContext)
        =
        result {
            let! row = assembleRow schema idxs defaults row
            let! row = fillIdentityValues ctx txn schema (Set.ofList idxs) row
            return! insertRow ctx schema accesses checks txn guard row
        }

    /// INSERT ... SELECTの選択結果を1行ずつ挿入する再帰本体。
    [<TailCall>]
    let rec private insertSelectLoop
        (schema: TableSchema)
        (ctx: ExecContext)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (cur: Op)
        (txn: Transaction)
        (guard: UniqueGuard)
        (count: int)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (txn, count)
        | OpStep.OpRow(row, nxt) ->
            match insertSelectOne schema idxs defaults accesses checks txn guard row ctx with
            | Ok(next, guard') -> insertSelectLoop schema ctx idxs defaults accesses checks nxt next guard' (count + 1)
            | Error e -> err e

    /// ON CONFLICT付きでINSERT ... SELECTの1行を挿入する再帰本体。
    [<TailCall>]
    let rec private insertSelectLoopConflict
        (schema: TableSchema)
        (ctx: ExecContext)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (cur: Op)
        (txn: Transaction)
        (count: int)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (txn, count)
        | OpStep.OpRow(row, nxt) ->
            let inserted =
                result {
                    let! assembled = assembleRow schema idxs defaults row
                    let! assembled = fillIdentityValues ctx txn schema (Set.ofList idxs) assembled

                    let! txn2, added =
                        insertRowConflict ctx schema accesses checks conflict txn assembled

                    return txn2, added
                }

            match inserted with
            | Error e -> err e
            | Ok(next, added) ->
                insertSelectLoopConflict schema ctx idxs defaults accesses checks conflict nxt next (count + added)

    /// INSERT ... SELECT。
    /// 選択結果のOpを行ごとに変換して挿入する。
    /// 選択結果の列数は、行を1つも消費する前に検査する
    /// （0行のときに列数不一致が黙って成功しないようにするため）。
    let insertSelectWithConflict
        (schema: TableSchema)
        (columns: string list option)
        (conflict: ConflictClause option)
        (sourceWidth: int)
        (source: Op)
        (ctx: ExecContext)
        =
        result {
            let! idxs, defaults, accesses, checks, guard = prepareInsertValues schema columns ctx
            do! checkInsertSelectWidth idxs sourceWidth

            match conflict with
            | None -> return! insertSelectLoop schema ctx idxs defaults accesses checks source ctx.Txn guard 0
            | Some conflict ->
                do! validateConflictTarget schema conflict

                let! () =
                    match conflict.Action with
                    | ConflictAction.DoNothing -> ret ()
                    | ConflictAction.DoUpdate assignments ->
                        conflictAssignmentTargets schema assignments |> Result.map ignore

                return! insertSelectLoopConflict schema ctx idxs defaults accesses checks conflict source ctx.Txn 0
        }
