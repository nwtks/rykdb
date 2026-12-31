// ===========================================================================
// DmlDelete — DELETEの実装（候補収集と親検査）。
// 依存: Catalog / DmlWriteGuards / EvalPrepare / Expr / ForeignKey / Op / RowAccess / RowKey / Schema / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal DmlDelete =
    /// DELETEのWHEREの比較型を検査する（修飾済みなら不要）。
    let private checkDeleteTypes (targetSchema: Schema) (where: Expr option) =
        function
        | Some _ -> OkUnit
        | None ->
            where
            |> Option.toList
            |> foldOk (fun () e -> EvalPrepare.checkComparableTypes targetSchema e) ()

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
        w |> Expr.columnRefsWithNames |> List.map (resolveWhereRef targetSchema)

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
        | Some w when Expr.hasAnySubquery w -> allColumns
        | Some w ->
            let resolved = resolveWhereRefs targetSchema w

            if List.exists Option.isNone resolved then
                allColumns
            else
                resolvedColumnsMask width resolved
        | None -> Array.create width false

    /// 主キー列をマスクへ含める。
    let private markPrimaryKeyColumns (schema: TableSchema) (mask: Mask) =
        for i in schema.PrimaryKey do
            if i >= 0 && i < mask.Length then
                mask.[i] <- true

    /// 索引列をマスクへ含める。
    let private markIndexColumns (schema: TableSchema) (mask: Mask) =
        for idx in schema.Indexes do
            for name in idx.Columns do
                match TableSchema.indexOf schema name with
                | Some i when i >= 0 && i < mask.Length -> mask.[i] <- true
                | _ -> ()

    /// 親削除検査で使う列をマスクへ含める。
    let private markParentCheckColumns (checks: ParentDeleteCheck list) (mask: Mask) =
        for check in checks do
            for i in check.ParentPositions do
                if i >= 0 && i < mask.Length then
                    mask.[i] <- true

    /// 主キー・索引・FK親検査に必要な列をマスクへ含める。
    let private markRequiredColumns (schema: TableSchema) (checks: ParentDeleteCheck list) (mask: Mask) =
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
            let! accesses = RowAccess.prepareIndexAccess schema
            let! checks = ForeignKeyCheckParent.prepareParentDeleteChecks ctx.Catalog schema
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
        | OpStep.OpRow(row, next) ->
            match matched row with
            | DbOk true ->
                let bytes =
                    bytes + DmlWriteGuards.rowByteCount row + DmlWriteGuards.RowOverheadBytes

                match DmlWriteGuards.checkRowLimit "DELETE" limitBytes bytes with
                | DbOk() -> collectDeleteRow (row :: acc) bytes next limitBytes matched
                | DbErr e -> err e
            | DbOk false -> collectDeleteRow acc bytes next limitBytes matched
            | DbErr e -> err e
        | OpStep.OpDone -> ret (List.rev acc)
        | OpStep.OpError e -> err e

    /// DELETEの候補行を開いて集める。
    let private collectDeleteRows
        (limitBytes: int64)
        (mask: Mask)
        (scan: Mask -> Result<Op, DbError>)
        (matched: Row -> DbResult<bool>)
        =
        result {
            let! scanOp = scan mask
            return! collectDeleteRow [] 0L scanOp limitBytes matched
        }

    /// 準備済み索引アクセスで走査済みの行を削除する（ホットパス用）。
    let private deleteRowPrepared (txn: Transaction) (schema: TableSchema) (accesses: IndexAccess list) (oldRow: Row) =
        result {
            let! key = RowKey.primary schema oldRow
            let next = Transaction.remove (RowAccess.tableSpace schema) key txn
            return! DmlWriteGuards.applyAndCheckOf next accesses (Some oldRow) None
        }

    /// 収集した行をtombstoneで削除する。
    let private applyDeletes (schema: TableSchema) (accesses: IndexAccess list) (rows: Row list) (txn: Transaction) =
        rows
        |> foldOk (fun current row -> deleteRowPrepared current schema accesses row) txn

    /// 参照アクションの検査をRESTRICT系と作用系に分ける。
    let private splitParentDeleteChecks (checks: ParentDeleteCheck list) =
        let restrictChecks =
            checks
            |> List.filter (fun c -> c.Action = ReferentialAction.NoAction || c.Action = ReferentialAction.Restrict)

        let actionChecks =
            checks
            |> List.filter (fun c -> c.Action = ReferentialAction.Cascade || c.Action = ReferentialAction.SetNull)

        restrictChecks, actionChecks

    /// 作用系チェックの子テーブルを読み取り範囲へ登録する。
    let private addActionReadRanges (actionChecks: ParentDeleteCheck list) (txn: Transaction) =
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
            txn

    /// 子行を主キーと全索引のtombstoneで削除する。
    let private deleteChildRows (txn: Transaction) (child: TableSchema) (accesses: IndexAccess list) (rows: Row list) =
        rows
        |> foldOk
            (fun current row ->
                result {
                    let! key = RowKey.primary child row
                    let afterMain = Transaction.remove (RowAccess.tableSpace child) key current
                    return! DmlWriteGuards.applyAndCheckOf afterMain accesses (Some row) None
                })
            txn

    /// CASCADEで子行を削除し、子孫の検査タスクを返す。
    let private applyCascadeCheck
        (ctx: ExecContext)
        (txn: Transaction)
        (check: ParentDeleteCheck)
        (children: Row list)
        =
        result {
            let! accesses = RowAccess.prepareIndexAccess check.Child
            let! afterDelete = deleteChildRows txn check.Child accesses children

            let! childChecks =
                ForeignKeyCheckParent.prepareParentDeleteChecks ctx.Catalog check.Child

            return afterDelete, [ (check.Child, childChecks, children) ]
        }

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
            let afterMain = Transaction.put (RowAccess.tableSpace child) key values txn
            return! DmlWriteGuards.applyAndCheckOf afterMain accesses (Some row) (Some values)
        }

    /// SET NULLで子行の外部キー列をNULLへ更新する。
    let private applySetNullCheck
        (ctx: ExecContext)
        (txn: Transaction)
        (check: ParentDeleteCheck)
        (children: Row list)
        =
        result {
            let! accesses = RowAccess.prepareIndexAccess check.Child

            return!
                children
                |> foldOk (fun current row -> setNullChildRow ctx check.Child check accesses current row) txn
        }

    /// CASCADE / SET NULLの1検査を適用する（CASCADEは子の処理タスクを返す）。
    let private applyActionCheck (ctx: ExecContext) (txn: Transaction) (check: ParentDeleteCheck) (rows: Row list) =
        result {
            let! children =
                ForeignKeyCheckParent.collectReferencingChildren ctx.Store ctx.Visible ctx.Scope txn check rows

            match check.Action with
            | ReferentialAction.Cascade ->
                if List.isEmpty children then
                    return txn, []
                else
                    return! applyCascadeCheck ctx txn check children
            | ReferentialAction.SetNull ->
                if List.isEmpty children then
                    return txn, []
                else
                    let! after = applySetNullCheck ctx txn check children
                    return after, []
            | _ -> return txn, []
        }

    /// 作用系チェックを順に適用し、生成された子タスクを返す。
    let private applyActionChecks
        (ctx: ExecContext)
        (actionChecks: ParentDeleteCheck list)
        (rows: Row list)
        (txn: Transaction)
        =
        actionChecks
        |> foldOk
            (fun (current, acc) check ->
                result {
                    let! next, added = applyActionCheck ctx current check rows
                    return next, acc @ added
                })
            (txn, [])

    /// 参照アクションのタスク1件を処理する。
    let private processParentDeleteTask
        (ctx: ExecContext)
        (txn: Transaction)
        (schema: TableSchema, checks: ParentDeleteCheck list, rows: Row list)
        =
        result {
            if List.isEmpty rows || List.isEmpty checks then
                return txn, []
            else
                let restrictChecks, actionChecks = splitParentDeleteChecks checks

                let! txn1 =
                    ForeignKeyCheckParent.checkRestrictParentDeletes
                        ctx.Store
                        ctx.Visible
                        ctx.Scope
                        txn
                        schema
                        restrictChecks
                        rows

                let txnWithRanges = addActionReadRanges actionChecks txn1
                return! applyActionChecks ctx actionChecks rows txnWithRanges
        }

    /// 参照アクションのタスクをスタックで処理する。
    [<TailCall>]
    let rec private applyParentDeleteLoop (ctx: ExecContext) (txn: Transaction) =
        function
        | [] -> ret txn
        | task :: rest ->
            match processParentDeleteTask ctx txn task with
            | Ok(txn2, added) -> applyParentDeleteLoop ctx txn2 (added @ rest)
            | Error e -> err e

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
        (scan: Mask -> Result<Op, DbError>)
        (schema: TableSchema)
        (where: Expr option)
        (evalWhere: Expr option)
        (qualifiedWhere: Expr option)
        (ctx: ExecContext)
        =
        result {
            let! resolve, accesses, checks, mask =
                prepareDelete schema where evalWhere qualifiedWhere ctx

            let! rows =
                collectDeleteRows ctx.Txn.LimitBytes mask scan (fun row ->
                    DmlWriteGuards.matchesWhere resolve row evalWhere)

            return! finishDelete schema accesses checks rows ctx
        }
