// ===========================================================================
// DmlOpsDelete — DELETEの実装（候補収集と親検査）。
// 依存: Catalog / DmlWriteGuards / EvalPrepare / Expr / ForeignKey / Op / RowDml / RowKey / Schema / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal DmlOpsDelete =
    /// DELETEのWHEREの比較型を検査する（修飾済みなら不要）。
    let private checkDeleteTypes (targetSchema: Schema) (where: Expr option) (qualifiedWhere: Expr option) =
        match qualifiedWhere with
        | Some _ -> ret ()
        | None ->
            where
            |> Option.toList
            |> foldOk (fun () e -> EvalPrepare.checkComparableTypes targetSchema e) ()

    /// WHERE式から列参照を集める。
    let private whereRefs =
        Expr.fold
            (fun acc x ->
                match x with
                | Expr.Column c -> c :: acc
                | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                | _ -> acc)
            []

    /// 列参照を位置へ解決する（修飾付きが駄目なら非修飾で再試行）。
    let private resolveWhereRef (targetSchema: Schema) (r: ColumnRef) =
        match Schema.resolve r targetSchema with
        | Ok i -> Some i
        | Error _ ->
            match Schema.resolve { Qualifier = None; Name = r.Name } targetSchema with
            | Ok i -> Some i
            | Error _ -> None

    /// WHERE式の列参照を解決する（解決不能はNone）。
    let private resolveWhereRefs (targetSchema: Schema) (w: Expr) =
        w |> whereRefs |> List.map (resolveWhereRef targetSchema)

    /// 解決済みの列位置からマスクを作る。
    let private resolvedColumnsMask (width: int) (resolved: int option list) =
        let mask = Array.create width false

        for i in resolved |> List.choose id do
            if i >= 0 && i < width then
                mask.[i] <- true

        mask

    /// WHEREの参照列のマスクを作る（サブクエリ・解決不能な列は全列）。
    let private whereColumnsMask (targetSchema: Schema) (width: int) (where: Expr option) =
        let allColumns = Array.create width true

        match where with
        | None -> Array.create width false
        | Some w when Expr.hasAnySubquery w -> allColumns
        | Some w ->
            let resolved = resolveWhereRefs targetSchema w

            if List.exists Option.isNone resolved then
                allColumns
            else
                resolvedColumnsMask width resolved

    /// 主キー列をマスクへ含める。
    let private markPrimaryKeyColumns (schema: TableSchema) (mask: bool array) =
        for i in schema.PrimaryKey do
            if i >= 0 && i < mask.Length then
                mask.[i] <- true

    /// 索引列をマスクへ含める。
    let private markIndexColumns (schema: TableSchema) (mask: bool array) =
        for idx in schema.Indexes do
            for name in idx.Columns do
                match TableSchema.indexOf schema name with
                | Some i when i >= 0 && i < mask.Length -> mask.[i] <- true
                | _ -> ()

    /// 親削除検査で使う列をマスクへ含める。
    let private markParentCheckColumns (checks: ParentDeleteCheck list) (mask: bool array) =
        for check in checks do
            for i in check.ParentPositions do
                if i >= 0 && i < mask.Length then
                    mask.[i] <- true

    /// 主キー・索引・FK親検査に必要な列をマスクへ含める。
    let private markRequiredColumns (schema: TableSchema) (checks: ParentDeleteCheck list) (mask: bool array) =
        markPrimaryKeyColumns schema mask
        markIndexColumns schema mask
        markParentCheckColumns checks mask

    /// DELETEで読み直す必要のある列だけを残す列マスクを作る。
    let private deleteMaskFor
        (targetSchema: Schema)
        (schema: TableSchema)
        (where: Expr option)
        (checks: ParentDeleteCheck list)
        =
        let width = schema.Columns.Length
        let whereMask = whereColumnsMask targetSchema width where

        if Array.forall id whereMask then
            whereMask
        else
            let mask = Array.copy whereMask
            markRequiredColumns schema checks mask
            mask

    /// DELETEの検査と走査準備をまとめる。
    let private prepareDelete
        (schema: TableSchema)
        (where: Expr option)
        (evalWhere: Expr option)
        (qualifiedWhere: Expr option)
        (ctx: ExecContext)
        =
        result {
            let targetSchema = DmlWriteGuards.targetSchemaOf schema
            let resolve = EvalPrepare.prepare targetSchema (Option.toList evalWhere)
            do! EvalPrepare.checkPrepared resolve
            do! checkDeleteTypes targetSchema where qualifiedWhere
            let! accesses = RowDml.prepareIndexAccess schema
            let! checks = ForeignKey.prepareParentDeleteChecks ctx.Catalog schema
            let mask = deleteMaskFor targetSchema schema where checks
            return resolve, accesses, checks, mask
        }

    /// DELETEの候補行を集める再帰本体。
    /// 候補を溜め込むメモリをtransactionの上限へ計上する
    /// （FKの親検査は候補を揃えてから1回で行うため、収集段階で上限を検査する）。
    [<TailCall>]
    let rec private collectDeleteRow
        (acc: Row list)
        (bytes: int64)
        (cur: Op)
        (limitBytes: int64)
        (matched: Row -> DbResult<bool>)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (List.rev acc)
        | OpStep.OpRow(row, next) ->
            match matched row with
            | DbErr e -> err e
            | DbOk false -> collectDeleteRow acc bytes next limitBytes matched
            | DbOk true ->
                let bytes =
                    bytes + DmlWriteGuards.rowByteCount row + DmlWriteGuards.RowOverheadBytes

                match DmlWriteGuards.checkRowLimit "DELETE" limitBytes bytes with
                | Error e -> err e
                | Ok() -> collectDeleteRow (row :: acc) bytes next limitBytes matched

    /// DELETEの候補行を開いて集める。
    let private collectDeleteRows
        (limitBytes: int64)
        (mask: bool array)
        (scan: bool array -> Result<Op, DbError>)
        (matched: Row -> DbResult<bool>)
        =
        result {
            let! scanOp = scan mask
            return! collectDeleteRow [] 0L scanOp limitBytes matched
        }

    /// 主キーから行を削除する。
    let private removeMainRowOf (schema: TableSchema) (key: byte array) (txn: Transaction) =
        Transaction.remove (RowDml.tableSpace schema) key txn

    /// 準備済み索引アクセスで走査済みの行を削除する（ホットパス用）。
    let private deleteRowPrepared (txn: Transaction) (schema: TableSchema) (accesses: IndexAccess list) (oldRow: Row) =
        result {
            let! key = RowKey.primary schema oldRow
            let next = removeMainRowOf schema key txn
            return! DmlWriteGuards.applyAndCheckOf next accesses (Some oldRow) None
        }

    /// 収集した行をtombstoneで削除する。
    let private applyDeletes (schema: TableSchema) (accesses: IndexAccess list) (rows: Row list) (txn: Transaction) =
        rows
        |> foldOk (fun current row -> deleteRowPrepared current schema accesses row) txn

    /// 子行を主キーと全索引のtombstoneで削除する。
    let private deleteChildRows (txn: Transaction) (child: TableSchema) (accesses: IndexAccess list) (rows: Row list) =
        rows
        |> foldOk
            (fun current row ->
                result {
                    let! key = RowKey.primary child row
                    let afterMain = Transaction.remove (RowDml.tableSpace child) key current
                    return! DmlWriteGuards.applyAndCheckOf afterMain accesses (Some row) None
                })
            txn

    /// 子行の外部キー列をNULLへ更新する（SET NULL）。
    let private setNullChildRow
        (ctx: ExecContext)
        (child: TableSchema)
        (check: ParentDeleteCheck)
        (accesses: IndexAccess list)
        (txn: Transaction)
        (row: Row)
        =
        let values = Array.copy row

        for p in check.ChildPositions do
            values.[p] <- SqlValue.Null

        result {
            do! TableSchema.validateRow child values

            let checksExprs =
                Catalog.findTable child.Name ctx.Catalog
                |> Option.map (fun defn -> defn.Checks)
                |> Option.defaultValue []

            do! DmlWriteGuards.checkConstraints checksExprs (Schema.ofTable child.Name None child) values
            let! key = RowKey.primary child values
            let afterMain = Transaction.put (RowDml.tableSpace child) key values txn
            return! DmlWriteGuards.applyAndCheckOf afterMain accesses (Some row) (Some values)
        }

    /// CASCADE / SET NULLの1検査を適用する（CASCADEは子の処理タスクを返す）。
    let private applyActionCheck (ctx: ExecContext) (txn: Transaction) (check: ParentDeleteCheck) (rows: Row list) =
        result {
            let! children =
                ForeignKey.collectReferencingChildren ctx.Store ctx.Visible ctx.Scope txn check rows

            match check.Action with
            | ReferentialAction.Cascade ->
                if List.isEmpty children then
                    return txn, []
                else
                    let! accesses = RowDml.prepareIndexAccess check.Child
                    let! afterDelete = deleteChildRows txn check.Child accesses children
                    let! childChecks = ForeignKey.prepareParentDeleteChecks ctx.Catalog check.Child
                    return afterDelete, [ (check.Child, childChecks, children) ]
            | ReferentialAction.SetNull ->
                if List.isEmpty children then
                    return txn, []
                else
                    let! accesses = RowDml.prepareIndexAccess check.Child

                    let! after =
                        children
                        |> foldOk (fun current row -> setNullChildRow ctx check.Child check accesses current row) txn

                    return after, []
            | _ -> return txn, []
        }

    /// 参照アクションのタスク1件を処理する。
    let private processParentDeleteTask
        (ctx: ExecContext)
        (txn: Transaction)
        (schema: TableSchema, checks: ParentDeleteCheck list, rows: Row list)
        =
        if List.isEmpty rows || List.isEmpty checks then
            ret (txn, [])
        else
            let restrictChecks =
                checks
                |> List.filter (fun c -> c.Action = ReferentialAction.NoAction || c.Action = ReferentialAction.Restrict)

            let actionChecks =
                checks
                |> List.filter (fun c -> c.Action = ReferentialAction.Cascade || c.Action = ReferentialAction.SetNull)

            result {
                let! txn1 =
                    ForeignKey.checkRestrictParentDeletes ctx.Store ctx.Visible ctx.Scope txn schema restrictChecks rows

                let txnWithRanges =
                    actionChecks
                    |> List.fold
                        (fun current check ->
                            Transaction.addReadRange
                                {
                                    Keyspace = check.Child.Storage
                                    Lower = KeyBound.Unbounded
                                    Upper = KeyBound.Unbounded
                                }
                                current)
                        txn1

                let! txnAfter, tasks =
                    actionChecks
                    |> foldOk
                        (fun (current, acc) check ->
                            applyActionCheck ctx current check rows
                            |> Result.map (fun (next, added) -> next, acc @ added))
                        (txnWithRanges, [])

                return txnAfter, tasks
            }

    /// 参照アクションのタスクをスタックで処理する。
    [<TailCall>]
    let rec private applyParentDeleteLoop (ctx: ExecContext) (txn: Transaction) =
        function
        | [] -> ret txn
        | task :: rest ->
            match processParentDeleteTask ctx txn task with
            | Error e -> err e
            | Ok(txn2, added) -> applyParentDeleteLoop ctx txn2 (added @ rest)

    /// 親行を削除してから参照アクション（RESTRICT / CASCADE / SET NULL）を適用する。
    let private finishDelete
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ParentDeleteCheck list)
        (rows: Row list)
        (ctx: ExecContext)
        =
        result {
            let! txn2 = applyDeletes schema accesses rows ctx.Txn
            let! txn3 = applyParentDeleteLoop ctx txn2 [ (schema, checks, rows) ]
            return txn3, List.length rows
        }

    /// DELETE。
    /// WHEREに合う行を主キー + 全索引にtombstoneで消す。
    /// `scan` は候補行を開く関数（列マスクを受ける）。
    /// 外部キーの親検査は候補行を揃えてから1回だけ行う（子の全走査を繰り返さない）。
    let deleteWith
        (schema: TableSchema)
        (where: Expr option)
        (evalWhere: Expr option)
        (qualifiedWhere: Expr option)
        (ctx: ExecContext)
        (scan: bool array -> Result<Op, DbError>)
        =
        result {
            let! resolve, accesses, checks, mask =
                prepareDelete schema where evalWhere qualifiedWhere ctx

            let! rows =
                collectDeleteRows ctx.Txn.LimitBytes mask scan (fun row ->
                    DmlWriteGuards.matchesWhere resolve row evalWhere)

            return! finishDelete schema accesses checks rows ctx
        }
