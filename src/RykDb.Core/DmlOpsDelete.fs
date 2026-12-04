// ===========================================================================
// DmlOpsDelete — DELETE の実装（候補収集と親検査）。
// ===========================================================================

namespace RykDb.Core

module internal DmlOpsDelete =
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

    /// WHERE式の列参照を解決する（解決不能はNone）。
    let private resolveWhereRefs (targetSchema: Schema) (w: Expr) =
        let refs =
            Expr.fold
                (fun acc x ->
                    match x with
                    | Expr.Column c -> c :: acc
                    | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                    | _ -> acc)
                []
                w

        refs
        |> List.map (fun r ->
            match Schema.resolve r targetSchema with
            | Ok i -> Some i
            | Error _ ->
                match Schema.resolve { Qualifier = None; Name = r.Name } targetSchema with
                | Ok i -> Some i
                | Error _ -> None)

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
                let mask = Array.create width false

                for i in resolved |> List.choose id do
                    if i >= 0 && i < width then
                        mask.[i] <- true

                mask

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
            markPrimaryKeyColumns schema mask
            markIndexColumns schema mask
            markParentCheckColumns checks mask
            mask

    /// DELETEの候補行を集める再帰本体。
    /// 候補を溜め込むメモリをtransactionの上限へ計上する
    /// （FKの親検査は候補を揃えてから1回で行うため、収集段階で上限を検査する）。
    [<TailCall>]
    let rec private collectDeleteRow
        (matched: SqlValue array -> DbResult<bool>)
        (limitBytes: int64)
        (acc: SqlValue array list)
        (bytes: int64)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (List.rev acc)
        | OpStep.OpRow(row, next) ->
            match matched row with
            | DbErr e -> err e
            | DbOk false -> collectDeleteRow matched limitBytes acc bytes next
            | DbOk true ->
                let bytes = bytes + DmlOpsShared.rowByteCount row + 24L

                match DmlOpsShared.checkRowLimit "DELETE" limitBytes bytes with
                | Error e -> err e
                | Ok() -> collectDeleteRow matched limitBytes (row :: acc) bytes next

    /// DELETEの候補行を開いて集める。
    let private collectDeleteRows
        (scan: bool array -> Result<Op, DbError>)
        (limitBytes: int64)
        (mask: bool array)
        (matched: SqlValue array -> DbResult<bool>)
        =
        result {
            let! scan = scan mask
            return! collectDeleteRow matched limitBytes [] 0L scan
        }

    /// DELETEのWHEREの比較型を検査する（修飾済みなら不要）。
    let private checkDeleteTypes (targetSchema: Schema) (where: Expr option) (qualifiedWhere: Expr option) =
        match qualifiedWhere with
        | Some _ -> ret ()
        | None ->
            where
            |> Option.toList
            |> foldOk (fun () e -> Eval.checkComparableTypes targetSchema e) ()

    /// 収集した行をtombstoneで削除する。
    let private applyDeletes
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: Dml.IndexAccess list)
        (rows: SqlValue array list)
        =
        rows
        |> foldOk (fun txn row -> Dml.deleteRowPrepared txn schema accesses row) ctx.Txn

    /// DELETE。
    /// WHEREに合う行を主キー + 全索引にtombstoneで消す。
    /// `scan` は候補行を開く関数（列マスクを受ける）。
    /// 外部キーの親検査は候補行を揃えてから1回だけ行う（子の全走査を繰り返さない）。
    let deleteWith
        (scan: bool array -> Result<Op, DbError>)
        (ctx: ExecContext)
        (schema: TableSchema)
        (where: Expr option)
        (evalWhere: Expr option)
        (qualifiedWhere: Expr option)
        =
        let targetSchema = DmlOpsShared.targetSchemaOf schema
        let resolve = Eval.prepare targetSchema (Option.toList evalWhere)

        result {
            do! Eval.checkPrepared resolve
            do! checkDeleteTypes targetSchema where qualifiedWhere
            let! accesses = Dml.prepareIndexAccess schema
            let! checks = ForeignKey.prepareParentDeleteChecks ctx.Catalog schema
            let mask = deleteMaskFor targetSchema schema where checks

            let! rows =
                collectDeleteRows scan ctx.Txn.LimitBytes mask (fun row ->
                    DmlOpsShared.matchesWhere resolve row evalWhere)

            do! ForeignKey.checkParentDeletes ctx.Store ctx.Visible ctx.Scope ctx.Txn schema checks rows
            let! txn2 = applyDeletes ctx schema accesses rows
            return txn2, List.length rows
        }
