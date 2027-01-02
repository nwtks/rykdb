// ===========================================================================
// DdlAlterConstraint — ALTER TABLEの列制約（DEFAULT・NOT NULL）操作。
// 依存: Catalog / DbError / DdlDefault / ExecState / RowStore / RowStoreScan / SqlName / SqlValue / SstEntry / SstScan / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal DdlAlterConstraint =
    /// 列定義を名前で置き換える。
    let private mapColumnDefinition (name: string) (f: ColumnDefinition -> ColumnDefinition) (defn: TableDefinition) =
        { defn with
            Columns = defn.Columns |> List.map (fun c -> if SqlName.equal c.Name name then f c else c)
        }

    /// 列の制約だけを差し替えたテーブル定義を作る。
    let private columnWithConstraintOf
        (name: string)
        (update: ColumnConstraint -> ColumnConstraint)
        (defn: TableDefinition)
        =
        mapColumnDefinition
            name
            (fun c ->
                { c with
                    Constraint = update c.Constraint
                })
            defn

    /// 列の制約だけをカタログで更新する（行は書き換えない）。
    let private saveColumnDefinition (next: TableDefinition) (state: ExecState) =
        ExecState.saved (Catalog.addTable next state.Catalog) state

    /// `ALTER [COLUMN] 列SET DEFAULT式`。
    let alterSetDefault (defn: TableDefinition) (schema: TableSchema) (name: string) (value: Expr) (state: ExecState) =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            let col = schema.Columns.[pos]

            let col' =
                { col with
                    Constraint =
                        { col.Constraint with
                            Default = Some value
                        }
                }

            do! DdlDefault.validateColumnDefault col'
            let next = mapColumnDefinition name (fun _ -> col') defn
            return! saveColumnDefinition next state
        }

    /// `ALTER [COLUMN] 列DROP DEFAULT`。
    let alterDropDefault (defn: TableDefinition) (schema: TableSchema) (name: string) (state: ExecState) =
        result {
            let! _ = TableSchema.requireIndexOf schema name
            let next = columnWithConstraintOf name (fun c -> { c with Default = None }) defn
            return! saveColumnDefinition next state
        }

    /// チャンク内の行を検査し、位置 `pos` の列値がNULLならエラーにする。
    [<TailCall>]
    let rec private checkNoNullChunk
        (cancel: System.Threading.CancellationToken)
        (pos: int)
        (name: string)
        (entries: SstEntry array)
        (i: int)
        (stop: int)
        =
        if cancel.IsCancellationRequested then
            DbError.cancelled "ALTER TABLEはキャンセルされました" |> err
        elif i >= stop then
            OkUnit
        else
            match SstEntry.value entries.[i] with
            | ValueSome row when row.Length > pos && SqlValue.isNull row.[pos] ->
                sprintf "列%sにNULLの行があるためNOT NULLにできません" name
                |> DbError.constraintViolation
                |> err
            | _ -> checkNoNullChunk cancel pos name entries (i + 1) stop

    /// 走査で位置 `pos` の列値がNULLの行を見つけたらエラーにする。
    [<TailCall>]
    let rec private checkNoNullRows
        (cancel: System.Threading.CancellationToken)
        (pos: int)
        (name: string)
        (scan: SstScan)
        =
        if cancel.IsCancellationRequested then
            DbError.cancelled "ALTER TABLEはキャンセルされました" |> err
        else
            match SstScan.nextStep scan with
            | SstStepEntries(entries, start, stop, rest) ->
                match checkNoNullChunk cancel pos name entries start stop with
                | Ok() -> checkNoNullRows cancel pos name rest
                | Error e -> err e
            | SstStepDone -> OkUnit
            | SstStepError e -> err e

    /// 既存行の列位置 `pos` にNULLが無いことを確かめる（その列だけを復号する）。
    let private checkNoNulls (schema: TableSchema) (pos: int) (name: string) (state: ExecState) =
        result {
            let mask = Array.init schema.Columns.Length (fun i -> i = pos)

            let! scan =
                RowStoreScan.scanAtRawMasked schema.Storage [||] 0 mask None None state.Store

            return! SstScan.withScan (checkNoNullRows state.Cancel pos name) scan
        }

    /// `ALTER [COLUMN] 列SET NOT NULL`（既存行のNULLとNULLを返すDEFAULTを拒否する）。
    let alterSetNotNull (defn: TableDefinition) (schema: TableSchema) (name: string) (state: ExecState) =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            let col = schema.Columns.[pos]

            let col' =
                { col with
                    Constraint = { col.Constraint with NotNull = true }
                }

            do! DdlDefault.validateDefaultValue col'

            do!
                if col.Constraint.NotNull then
                    OkUnit
                else
                    checkNoNulls schema pos name state

            let next = columnWithConstraintOf name (fun c -> { c with NotNull = true }) defn
            return! saveColumnDefinition next state
        }

    /// `ALTER [COLUMN] 列DROP NOT NULL`（主キー列は拒否する）。
    let alterDropNotNull (defn: TableDefinition) (schema: TableSchema) (name: string) (state: ExecState) =
        result {
            let! pos = TableSchema.requireIndexOf schema name

            do!
                if schema.PrimaryKey |> List.contains pos then
                    sprintf "主キー列%sのNOT NULLは外せません" name |> DbError.constraintViolation |> err
                else
                    OkUnit

            let next = columnWithConstraintOf name (fun c -> { c with NotNull = false }) defn
            return! saveColumnDefinition next state
        }
