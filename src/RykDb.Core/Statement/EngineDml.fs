// ===========================================================================
// EngineDml — INSERT / UPDATE / DELETE / RETURNING の実行とDDL補助。
// 依存: DbError / DmlCandidateScan / DmlDelete / DmlUpdate / EngineSelect / Eval / EvalPrepare / ExecContext / ExecState / Expr / InsertConflict / KeyBuilder / Op / Plan / RowPrimary / Schema / StatementResult / TableSchema
// ===========================================================================

namespace RykDb.Core

/// DMLの共通部分: 文脈を作り、変更をpending transactionに畳んで影響行数を返す。
/// RETURNINGの対象行をどう選ぶか。
[<RequireQualifiedAccess>]
type internal ReturningMode =
    | ReturnInserted
    | ReturnUpdated
    | ReturnDeleted

module internal EngineDml =
    /// VALUESの式を解決する。
    let private resolveInsertValues (rows: Expr list list) (ctx: ExecContext) =
        rows
        |> List.map (fun row -> row |> List.map (Plan.resolveDmlExpr ctx) |> all)
        |> all

    /// ON CONFLICT DO UPDATEの代入式を解決する。
    let private resolveConflictClause (schema: TableSchema) (conflict: ConflictClause option) (ctx: ExecContext) =
        match conflict with
        | None -> ret None
        | Some c ->
            match c.Action with
            | ConflictAction.DoNothing -> ret (Some c)
            | ConflictAction.DoUpdate assignments ->
                let target = Schema.ofTable schema.Name None schema

                assignments
                |> List.map (fun (name, e) -> Plan.resolveDmlExprWith target ctx e |> Result.map (fun e2 -> name, e2))
                |> all
                |> Result.map (fun resolved ->
                    Some
                        { c with
                            Action = ConflictAction.DoUpdate resolved
                        })

    /// INSERTを実行する。
    let runInsert (stmt: InsertStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let! conflict = resolveConflictClause schema stmt.Conflict ctx

            return!
                match stmt.Source with
                | InsertSource.Values rows ->
                    result {
                        let! resolved = resolveInsertValues rows ctx
                        return! InsertConflict.insertWithConflict schema stmt.Columns conflict resolved ctx
                    }
                | InsertSource.Select sel ->
                    result {
                        let! sourceColumns, op = Plan.runSelect sel ctx

                        return!
                            InsertConflict.insertSelectWithConflict
                                schema
                                stmt.Columns
                                conflict
                                sourceColumns.Length
                                op
                                ctx
                    }
        }

    /// UPDATEを実行する。
    let runUpdate (stmt: UpdateStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let target = Schema.ofTable schema.Name None schema

            let! assignments =
                stmt.Assignments
                |> List.map (fun (name, e) -> Plan.resolveDmlExprWith target ctx e |> Result.map (fun e2 -> name, e2))
                |> all

            let! whereE, evalWhere, qualifiedWhere, scan =
                DmlCandidateScan.prepare schema target stmt.Where ctx

            return! DmlUpdate.updateWith schema assignments whereE evalWhere qualifiedWhere ctx scan
        }

    /// DELETEを実行する。
    let runDelete (stmt: DeleteStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let target = Schema.ofTable schema.Name None schema

            let! whereE, evalWhere, qualifiedWhere, scan =
                DmlCandidateScan.prepare schema target stmt.Where ctx

            return! DmlDelete.deleteWith schema whereE evalWhere qualifiedWhere ctx scan
        }

    /// RETURNINGの式を、変更後の行を走査して評価する。
    /// INSERTは before に無い主キー、UPDATEは before にある主キー、
    /// DELETEは before の行そのものを評価する。
    let private returningResult
        (ctx: ExecContext)
        (schema: TableSchema)
        (items: Expr list)
        (mode: ReturningMode)
        (beforeRows: Row array)
        (txn: Transaction)
        =
        result {
            let target = Schema.ofTable schema.Name None schema
            let prepared = EvalPrepare.prepare target items

            let! op =
                RowPrimary.scanByPrimaryKeyWithTxnMask
                    ctx.Store
                    schema
                    -1
                    (Array.create schema.Columns.Length true)
                    ctx.Visible
                    (Some ctx.Scope)
                    txn

            let! rows = Op.toArrayLimited -1L -1L op

            let beforeKeys =
                beforeRows
                |> Array.map (TableSchema.primaryKeyOf schema >> KeyBuilder.ofValues)
                |> Array.choose (function
                    | Ok k -> Some k
                    | Error _ -> None)
                |> Set.ofArray

            let beforeByKey =
                beforeRows
                |> Array.choose (fun row ->
                    match KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) with
                    | Ok k -> Some(k, row)
                    | Error _ -> None)
                |> Map.ofArray

            let rows =
                match mode with
                | ReturningMode.ReturnInserted ->
                    rows
                    |> Array.filter (fun row ->
                        match KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) with
                        | Ok k ->
                            match Map.tryFind k beforeByKey with
                            | None -> true
                            | Some beforeRow -> not (Array.forall2 (=) beforeRow row)
                        | Error _ -> false)
                | ReturningMode.ReturnUpdated ->
                    rows
                    |> Array.filter (fun row ->
                        match KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) with
                        | Ok k -> Set.contains k beforeKeys
                        | Error _ -> false)
                | ReturningMode.ReturnDeleted -> beforeRows

            let evaluated =
                rows
                |> Array.map (fun row ->
                    items
                    |> List.map (fun e -> Eval.evalWith prepared row e)
                    |> all
                    |> Result.map List.toArray)

            let! values = evaluated |> all
            let columns = items |> List.map Expr.toDisplayString |> List.toArray
            return! StatementResult.ofRows values.Length columns (List.toArray values)
        }

    /// RETURNING用に、文の実行前の行を走査する。
    let returningBeforeRows (ctx: ExecContext) (where: Expr option) (schema: TableSchema) =
        result {
            let target = Schema.ofTable schema.Name None schema
            let! whereE, evalWhere, _, scan = DmlCandidateScan.prepare schema target where ctx
            let! rows = scan (Array.create schema.Columns.Length true)
            let! rows = Op.toArrayLimited -1L -1L rows
            let resolve = EvalPrepare.prepare target (whereE |> Option.toList)

            return
                rows
                |> Array.choose (fun row ->
                    match evalWhere with
                    | Some e ->
                        match Eval.matchesWithV resolve row e with
                        | DbOk true -> Some row
                        | _ -> None
                    | None -> Some row)
        }

    /// DMLの実行文脈を用意し、RETURNINGと統計差分を処理して(状態, 結果)を返す。
    let runDml
        (returning: Expr list option)
        (returningMode: ReturningMode)
        (returningRows: ExecContext -> Result<Row array, DbError>)
        (run: ExecContext -> Result<(Transaction * int), DbError>)
        (rowDeltaOf: int -> int)
        (limits: ResultLimits)
        (table: string)
        (txn: Transaction)
        (state: ExecState)
        =
        EngineSelect.contextOf limits.Budget limits.Cancel limits.Decorrelate txn state
        >>= fun ctx ->
            try
                result {
                    match returning with
                    | Some items ->
                        let! beforeRows = returningRows ctx
                        let! outcome = run ctx
                        let txn2, n = outcome

                        let next =
                            { state with
                                Txn = { state.Txn with Pending = Some txn2 }
                            }

                        let! schema = ExecContext.schemaOf table ctx
                        let! result = returningResult ctx schema items returningMode beforeRows txn2
                        return ExecState.addStatsDelta table n (rowDeltaOf n) next, result
                    | None ->
                        let! outcome = run ctx
                        let txn2, n = outcome

                        let next =
                            { state with
                                Txn = { state.Txn with Pending = Some txn2 }
                            }

                        return ExecState.addStatsDelta table n (rowDeltaOf n) next, StatementResult.affected n
                }
            finally
                ctx.Scope.DisposeAll()
