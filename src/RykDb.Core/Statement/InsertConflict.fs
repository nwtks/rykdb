// ===========================================================================
// InsertConflict — INSERT（VALUES / SELECT）の行実行とON CONFLICT付きINSERTの公開入口。
// 依存: Eval / Expr / ForeignKeyCheckChild / ForeignKeyShared / InsertConflictResolve / InsertConflictTarget / InsertUnique / InsertValues / Op / RowAccess / SqlValue / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal InsertConflict =
    /// INSERTの索引アクセス・FK検査・UNIQUEガードを準備する。
    let private prepareInsert (schema: TableSchema) (ctx: ExecContext) =
        result {
            let! accesses = RowAccess.prepareIndexAccess schema
            let! checks = ForeignKeyCheckChild.prepareChildChecks ctx.Catalog schema
            return accesses, checks, InsertUnique.uniqueGuardOf accesses ctx
        }

    /// INSERTの列位置・既定値・索引アクセス・FK検査を準備する。
    let private prepareInsertValues (schema: TableSchema) (columns: string list option) (ctx: ExecContext) =
        result {
            let! idxs = InsertValues.insertTargets schema columns
            let! accesses, checks, guard = prepareInsert schema ctx
            let! defaults = InsertValues.defaultValuesOf schema (Set.ofList idxs)
            return idxs, defaults, accesses, checks, guard
        }

    /// 1行を制約検査してtransactionへ積む。
    /// 外部キーの検査は `insert` / `insertSelect` が文単位で準備したものを使う。
    let private insertRow
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (txn: Transaction)
        (guard: UniqueGuard)
        (row: Row)
        =
        result {
            let! pkBytes, guard' = InsertUnique.checkUnique schema row guard accesses txn ctx

            let! next =
                InsertUnique.insertWithKeyAndFk ctx schema accesses checks txn pkBytes row

            return next, guard'
        }

    /// `INSERT ... DEFAULT VALUES` の1行を挿入する。
    let private insertDefaultRow
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        (ctx: ExecContext)
        =
        result {
            let! row = InsertValues.defaultValuesOf schema Set.empty
            let! row = InsertValues.fillIdentityValues ctx ctx.Txn schema Set.empty row
            let! txn, _ = insertRow ctx schema accesses checks ctx.Txn guard row
            return txn, 1
        }

    /// INSERTの1行を評価・組立・挿入する。
    let private insertOneRow
        (evalConstant: Expr -> Result<SqlValue, DbError>)
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        (values: Expr list)
        (txn: Transaction)
        (ctx: ExecContext)
        =
        result {
            let! provided = InsertValues.insertEvalValues evalConstant schema idxs values
            let! row = InsertValues.assembleRow schema idxs defaults provided
            let! row = InsertValues.fillIdentityValues ctx txn schema (Set.ofList idxs) row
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
        result {
            let resolve = EvalPrepare.prepare Schema.Empty []
            let evalConstant = Eval.evalWith resolve [||]

            let! txn, _, count =
                rows
                |> foldOk
                    (fun (txnAcc, guardAcc, count) values ->
                        result {
                            let! txn2, guard2 =
                                insertOneRow
                                    evalConstant
                                    schema
                                    idxs
                                    defaults
                                    accesses
                                    checks
                                    guardAcc
                                    values
                                    txnAcc
                                    ctx

                            return txn2, guard2, count + 1
                        })
                    (ctx.Txn, guard, 0)

            return txn, count
        }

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
        let resolve = EvalPrepare.prepare Schema.Empty []
        let evalConstant = Eval.evalWith resolve [||]

        rows
        |> foldOk
            (fun (txnAcc, count) values ->
                result {
                    let! provided = InsertValues.insertEvalValues evalConstant schema idxs values
                    let! row = InsertValues.assembleRow schema idxs defaults provided
                    let! row = InsertValues.fillIdentityValues ctx txnAcc schema (Set.ofList idxs) row

                    let! txn2, added =
                        InsertConflictResolve.insertRowConflict ctx schema accesses checks conflict txnAcc row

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
            | Some conflict ->
                do! InsertConflictTarget.validateConflictTarget schema conflict

                let! () =
                    match conflict.Action with
                    | ConflictAction.DoNothing -> OkUnit
                    | ConflictAction.DoUpdate assignments ->
                        InsertConflictResolve.conflictAssignmentTargets schema assignments
                        |> Result.map ignore

                match columns, rows with
                | None, [ [] ] ->
                    let! row = InsertValues.defaultValuesOf schema Set.empty
                    let! row = InsertValues.fillIdentityValues ctx ctx.Txn schema Set.empty row
                    return! InsertConflictResolve.insertRowConflict ctx schema accesses checks conflict ctx.Txn row
                | _ -> return! insertRowsConflict schema idxs defaults accesses checks conflict rows ctx
            | None ->
                match columns, rows with
                | None, [ [] ] -> return! insertDefaultRow schema accesses checks guard ctx
                | _ -> return! insertRows schema idxs defaults accesses checks guard rows ctx
        }

    /// ON CONFLICT付きでINSERT ... SELECTの1行を組立・挿入する。
    let private insertSelectConflictOne
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (txn: Transaction)
        (row: Row)
        (ctx: ExecContext)
        =
        result {
            let! assembled = InsertValues.assembleRow schema idxs defaults row

            let! assembled =
                InsertValues.fillIdentityValues ctx txn schema (Set.ofList idxs) assembled

            return! InsertConflictResolve.insertRowConflict ctx schema accesses checks conflict txn assembled
        }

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
        | OpStep.OpRow(row, nxt) ->
            let inserted =
                insertSelectConflictOne schema idxs defaults accesses checks conflict txn row ctx

            match inserted with
            | Ok(next, added) ->
                insertSelectLoopConflict schema ctx idxs defaults accesses checks conflict nxt next (count + added)
            | Error e -> err e
        | OpStep.OpDone -> ret (txn, count)
        | OpStep.OpError e -> err e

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
            let! row = InsertValues.assembleRow schema idxs defaults row
            let! row = InsertValues.fillIdentityValues ctx txn schema (Set.ofList idxs) row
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
        | OpStep.OpRow(row, nxt) ->
            match insertSelectOne schema idxs defaults accesses checks txn guard row ctx with
            | Ok(next, guard') -> insertSelectLoop schema ctx idxs defaults accesses checks nxt next guard' (count + 1)
            | Error e -> err e
        | OpStep.OpDone -> ret (txn, count)
        | OpStep.OpError e -> err e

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
            do! InsertValues.checkInsertSelectWidth idxs sourceWidth

            match conflict with
            | Some conflict ->
                do! InsertConflictTarget.validateConflictTarget schema conflict

                let! () =
                    match conflict.Action with
                    | ConflictAction.DoNothing -> OkUnit
                    | ConflictAction.DoUpdate assignments ->
                        InsertConflictResolve.conflictAssignmentTargets schema assignments
                        |> Result.map ignore

                return! insertSelectLoopConflict schema ctx idxs defaults accesses checks conflict source ctx.Txn 0
            | None -> return! insertSelectLoop schema ctx idxs defaults accesses checks source ctx.Txn guard 0
        }
