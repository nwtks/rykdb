// ===========================================================================
// DmlUpdateRows — UPDATEの値式評価・新行生成・対象行収集。
// 依存: DmlWriteGuards / Eval / Op / SqlValue / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal DmlUpdateRows =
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
            | DbOk value ->
                let colDef = schema.Columns.[i]

                match SqlValue.coerce colDef.DataType value with
                | Ok coerced ->
                    match TableSchema.checkTypeArguments colDef coerced with
                    | Ok() -> gatherWithLoop ((i, coerced) :: acc) schema rest restIdx evalOne
                    | Error e -> DbErr e
                | Error e -> DbErr e
            | DbErr e -> DbErr e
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
        | DbOk newRow ->
            DbOk(
                newRow,
                DmlWriteGuards.rowByteCount row
                + DmlWriteGuards.rowByteCount newRow
                + DmlWriteGuards.RowOverheadBytes
            )
        | DbErr e -> DbErr e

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
        | OpStep.OpRow(row, next) ->
            match DmlWriteGuards.matchesWhere resolve row where with
            | DbOk true ->
                match updateRowWithBytes resolve schema assignExprs targets row with
                | DbOk(newRow, addedBytes) ->
                    let bytes = bytes + addedBytes

                    match DmlWriteGuards.checkRowLimit "UPDATE" limitBytes bytes with
                    | DbOk() ->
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
                    | DbErr e -> err e
                | DbErr e -> err e
            | DbOk false -> collectUpdateRow schema resolve assignExprs where targets limitBytes acc bytes next
            | DbErr e -> err e
        | OpStep.OpDone -> ret (List.rev acc)
        | OpStep.OpError e -> err e

    /// UPDATEの対象行を開いて収集する。
    let collectUpdates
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
