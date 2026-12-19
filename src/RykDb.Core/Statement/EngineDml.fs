// ===========================================================================
// EngineDml — INSERT / UPDATE / DELETE / RETURNING の実行とDDL補助。
// 依存: DbError / DmlCandidateScan / DmlOpsDelete / DmlOpsInsert / DmlOpsUpdate / EngineSelect / Eval / EvalPrepare / ExecContext / ExecState / Expr / KeyBuilder / Op / Plan / RowDml / Schema / StatementResult / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal EngineDml =
    open EngineSelect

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

    /// INSERT ... SELECTの入力を開いて挿入する。
    let private insertSelectRows
        (schema: TableSchema)
        (columns: string list option)
        (conflict: ConflictClause option)
        (sel: SelectStatement)
        (ctx: ExecContext)
        =
        result {
            let! sourceColumns, op = Plan.runSelect sel ctx
            return! DmlOpsInsert.insertSelectWithConflict schema columns conflict sourceColumns.Length op ctx
        }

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
                        return! DmlOpsInsert.insertWithConflict schema stmt.Columns conflict resolved ctx
                    }
                | InsertSource.Select sel -> insertSelectRows schema stmt.Columns conflict sel ctx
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

            return! DmlOpsUpdate.updateWith schema assignments whereE evalWhere qualifiedWhere ctx scan
        }

    /// DELETEを実行する。
    let runDelete (stmt: DeleteStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let target = Schema.ofTable schema.Name None schema

            let! whereE, evalWhere, qualifiedWhere, scan =
                DmlCandidateScan.prepare schema target stmt.Where ctx

            return! DmlOpsDelete.deleteWith schema whereE evalWhere qualifiedWhere ctx scan
        }

    /// DMLの共通部分: 文脈を作り、変更をpending transactionに畳んで影響行数を返す。
    /// RETURNINGの対象行をどう選ぶか。
    type ReturningMode =
        | ReturnInserted
        | ReturnUpdated
        | ReturnDeleted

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

            let! rows =
                match
                    RowDml.scanByPrimaryKeyWithTxnMask
                        ctx.Store
                        schema
                        -1
                        (Array.create schema.Columns.Length true)
                        ctx.Visible
                        (Some ctx.Scope)
                        txn
                with
                | Error e -> Error e
                | Ok op -> Op.toArrayLimited -1L -1L op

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
                | ReturnDeleted -> beforeRows
                | ReturnInserted ->
                    rows
                    |> Array.filter (fun row ->
                        match KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) with
                        | Ok k ->
                            match Map.tryFind k beforeByKey with
                            | None -> true
                            | Some beforeRow -> not (Array.forall2 (=) beforeRow row)
                        | Error _ -> false)
                | ReturnUpdated ->
                    rows
                    |> Array.filter (fun row ->
                        match KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) with
                        | Ok k -> Set.contains k beforeKeys
                        | Error _ -> false)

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
    let returningBeforeRows (ctx: ExecContext) (schema: TableSchema) (where: Expr option) =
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

    let runDml
        (limits: ResultLimits)
        (table: string)
        (txn: Transaction)
        (state: ExecState)
        (rowDeltaOf: int -> int)
        (returning: Expr list option)
        (returningMode: ReturningMode)
        (returningRows: ExecContext -> Result<Row array, DbError>)
        (run: ExecContext -> Result<(Transaction * int), DbError>)
        =
        contextOf limits.Budget limits.Cancel limits.Decorrelate state txn
        >>= fun ctx ->
            try
                result {
                    match returning with
                    | None ->
                        let! outcome = run ctx
                        let txn2, n = outcome

                        let next =
                            { state with
                                Txn = { state.Txn with Pending = Some txn2 }
                            }

                        return ExecState.addStatsDelta table n (rowDeltaOf n) next, StatementResult.affected n
                    | Some items ->
                        let! beforeRows = returningRows ctx
                        let! outcome = run ctx
                        let txn2, n = outcome

                        let next =
                            { state with
                                Txn = { state.Txn with Pending = Some txn2 }
                            }

                        let! result =
                            match ExecContext.schemaOf table ctx with
                            | Error e -> Error e
                            | Ok schema -> returningResult ctx schema items returningMode beforeRows txn2

                        return ExecState.addStatsDelta table n (rowDeltaOf n) next, result
                }
            finally
                ctx.Scope.DisposeAll()

    /// DDLを実行し、(状態, 結果) を返す。
    let runDdlWithState (state: ExecState) (run: ExecState -> Result<ExecState * StatementResult, DbError>) =
        if state.Active.IsSome then
            DbError.create
                ErrorKind.SyntaxError
                "トランザクション中はDDL（CREATE / DROP / ALTER）を実行できません。COMMITまたはROLLBACKしてから実行してください"
            |> err
        else
            run state

    /// DDLを実行する（結果は空）。
    let runDdl (state: ExecState) (run: ExecState -> Result<ExecState, DbError>) =
        runDdlWithState state (run >> Result.map (fun next -> next, StatementResult.Empty))
