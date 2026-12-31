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

    /// VALUESの式を解決する。
    let private resolveInsertValues (rows: Expr list list) (ctx: ExecContext) =
        rows
        |> List.map (fun row -> row |> List.map (Plan.resolveDmlExpr ctx) |> all)
        |> all

    /// 代入式を対象スキーマと文脈で解決する。
    let private resolveAssignments (target: Schema) (assignments: (string * Expr) list) (ctx: ExecContext) =
        assignments
        |> List.map (fun (name, e) ->
            result {
                let! e2 = Plan.resolveDmlExprWith target ctx e
                return name, e2
            })
        |> all

    /// ON CONFLICT DO UPDATEの代入式を解決する。
    let private resolveConflictClause (schema: TableSchema) (conflict: ConflictClause option) (ctx: ExecContext) =
        result {
            match conflict with
            | Some c ->
                match c.Action with
                | ConflictAction.DoNothing -> return Some c
                | ConflictAction.DoUpdate assignments ->
                    let target = Schema.ofTable schema.Name None schema
                    let! resolved = resolveAssignments target assignments ctx

                    return
                        Some
                            { c with
                                Action = ConflictAction.DoUpdate resolved
                            }
            | None -> return None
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
            let! assignments = resolveAssignments target stmt.Assignments ctx

            let! whereE, evalWhere, qualifiedWhere, scan =
                DmlCandidateScan.prepare schema target stmt.Where ctx

            return! DmlUpdate.updateWith scan schema assignments whereE evalWhere qualifiedWhere ctx
        }

    /// DELETEを実行する。
    let runDelete (stmt: DeleteStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let target = Schema.ofTable schema.Name None schema

            let! whereE, evalWhere, qualifiedWhere, scan =
                DmlCandidateScan.prepare schema target stmt.Where ctx

            return! DmlDelete.deleteWith scan schema whereE evalWhere qualifiedWhere ctx
        }

    /// 変更後の全行を主キー走査で取り出す。
    let private scanReturningRows (ctx: ExecContext) (schema: TableSchema) (txn: Transaction) =
        result {
            let! op =
                RowPrimary.scanByPrimaryKeyWithTxnMask
                    ctx.Store
                    schema
                    -1
                    (Array.create schema.Columns.Length true)
                    ctx.Visible
                    (Some ctx.Scope)
                    txn

            return! Op.toArrayLimited -1L -1L op
        }

    /// 変更前の行から、主キー集合と主キー別の行を作る。
    let private beforeRowsIndex (schema: TableSchema) (beforeRows: Row array) =
        let keyed =
            beforeRows
            |> Array.choose (fun row ->
                match KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) with
                | Ok k -> Some(k, row)
                | Error _ -> None)

        keyed |> Array.map fst |> Set.ofArray, keyed |> Map.ofArray

    /// RETURNING対象の行を実行モードに合わせて選ぶ。
    let private selectReturningRows
        (schema: TableSchema)
        (mode: ReturningMode)
        (beforeRows: Row array)
        (beforeKeys: Set<byte array>)
        (beforeByKey: Map<byte array, Row>)
        (rows: Row array)
        =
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

    /// RETURNING式を評価して結果表を作る。
    let private evaluateReturningRows (items: Expr list) (prepared: Prepared) (rows: Row array) =
        result {
            let! values =
                rows
                |> Array.map (fun row ->
                    result {
                        let! evaluated = items |> List.map (fun e -> Eval.evalWith prepared row e) |> all

                        return List.toArray evaluated
                    })
                |> all

            let columns = items |> List.map Expr.toDisplayString |> List.toArray
            return! StatementResult.ofRows values.Length columns (List.toArray values)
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
            let! rows = scanReturningRows ctx schema txn
            let beforeKeys, beforeByKey = beforeRowsIndex schema beforeRows
            let rows = selectReturningRows schema mode beforeRows beforeKeys beforeByKey rows
            return! evaluateReturningRows items prepared rows
        }

    /// DMLの実行結果を接続ローカルのPendingへ反映する。
    let private withPending (state: ExecState) (txn2: Transaction) =
        { state with
            Txn = { state.Txn with Pending = Some txn2 }
        }

    /// RETURNING付きのDMLを実行し、更新後状態と結果を返す。
    let private runWithReturning
        (items: Expr list)
        (returningMode: ReturningMode)
        (returningRows: ExecContext -> Result<Row array, DbError>)
        (run: ExecContext -> Result<(Transaction * int), DbError>)
        (rowDeltaOf: int -> int)
        (table: string)
        (state: ExecState)
        (ctx: ExecContext)
        =
        result {
            let! beforeRows = returningRows ctx
            let! outcome = run ctx
            let txn2, n = outcome
            let next = withPending state txn2
            let! schema = ExecContext.schemaOf table ctx
            let! result = returningResult ctx schema items returningMode beforeRows txn2
            return ExecState.addStatsDelta table n (rowDeltaOf n) next, result
        }

    /// RETURNINGなしのDMLを実行し、更新後状態と結果を返す。
    let private runWithoutReturning
        (run: ExecContext -> Result<(Transaction * int), DbError>)
        (rowDeltaOf: int -> int)
        (table: string)
        (state: ExecState)
        (ctx: ExecContext)
        =
        result {
            let! outcome = run ctx
            let txn2, n = outcome
            let next = withPending state txn2
            return ExecState.addStatsDelta table n (rowDeltaOf n) next, StatementResult.affected n
        }

    let private runWithContext
        (returning: Expr list option)
        (returningMode: ReturningMode)
        (returningRows: ExecContext -> Result<Row array, DbError>)
        (run: ExecContext -> Result<(Transaction * int), DbError>)
        (rowDeltaOf: int -> int)
        (table: string)
        (state: ExecState)
        (ctx: ExecContext)
        =
        try
            match returning with
            | Some items -> runWithReturning items returningMode returningRows run rowDeltaOf table state ctx
            | None -> runWithoutReturning run rowDeltaOf table state ctx
        finally
            ctx.Scope.DisposeAll()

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
        result {
            let! ctx =
                EngineSelect.contextOf limits.Budget limits.Cancel limits.Decorrelate txn state

            return! runWithContext returning returningMode returningRows run rowDeltaOf table state ctx
        }
