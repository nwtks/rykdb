// ===========================================================================
// DdlAlterColumn — ALTER TABLE の列操作（追加・削除・DEFAULT・NOT NULL）と共通基盤。
// 依存: Catalog / DbError / DdlDefault / Eval / ExecState / RowStore / Schema / SqlName / SqlValue / SstEntry / SstScan / TableSchema / Transaction / TransactionManager
// ===========================================================================

namespace RykDb.Core

module internal DdlAlterColumn =
    /// ALTERの行書き換えが1transactionの上限を超える見込みか。
    /// 統計（ANALYZE）があるときだけ判定する。
    let alterEstimateExceedsLimit =
        function
        | Some s when s.RowCount > 0L && s.RowBytes > 0.0 ->
            float s.RowCount * s.RowBytes >= float Transaction.DefaultLimitBytes
        | _ -> false

    /// ALTERの上限超過メッセージ。
    let alterCapacityError (tableName: string) =
        sprintf
            "ALTER TABLEは全行を1つのtransactionで書き換えます。テーブル%sは上限（%dMiB）を超える見込みです（ANALYZEの統計による見積り）"
            tableName
            (Transaction.DefaultLimitBytes / (1024L * 1024L))
        |> DbError.capacity

    /// ALTERで行数を合わせるときの、想定外の列数のエラー。
    let private widthError (schema: TableSchema) (row: Row) (expected: int) =
        sprintf "テーブル%sの行の列数が想定外です（%d列、期待%d列）" schema.Name row.Length expected
        |> DbError.corruption
        |> err

    /// keyspaceの走査を畳み込んでtransactionに積む。
    [<TailCall>]
    let rec private rewriteSpaceLoop
        (cancel: System.Threading.CancellationToken)
        (space: string)
        (transform: Row -> Result<Row option, DbError>)
        (txn: Transaction)
        (scan: SstScan)
        =
        if cancel.IsCancellationRequested then
            DbError.cancelled "ALTER TABLEはキャンセルされました" |> err
        else
            match SstScan.nextStep scan with
            | SstStepEntry(e, rest) ->
                match SstEntry.value e with
                | ValueNone -> rewriteSpaceLoop cancel space transform txn rest
                | ValueSome row ->
                    match transform row with
                    | Ok(Some next) ->
                        match Transaction.put space (SstEntry.key e) next txn |> Transaction.checkLimit with
                        | Ok txn2 -> rewriteSpaceLoop cancel space transform txn2 rest
                        | Error e -> err e
                    | Ok None -> rewriteSpaceLoop cancel space transform txn rest
                    | Error e -> err e
            | SstStepDone -> ret txn
            | SstStepError e -> err e

    /// keyspaceの全行を変換してtransactionに積む。
    /// `transform` がNoneを返した行は書き換えない（対象外・変換済み）。
    let private rewriteSpace
        (cancel: System.Threading.CancellationToken)
        (space: string)
        (transform: Row -> Result<Row option, DbError>)
        (txn: Transaction)
        (store: RowStore)
        =
        RowStoreScan.scan space [||] 0 store
        >>= SstScan.withScan (rewriteSpaceLoop cancel space transform txn)

    /// テーブルkeyspaceの行変換器を作る。
    let private rewriteTableOf (cancel: System.Threading.CancellationToken) (schema: TableSchema) =
        rewriteSpace cancel schema.Storage

    /// 上限超過エラーにALTER用の説明を足す。
    let private alterCapacityOf (e: DbError) =
        if e.Kind = ErrorKind.CapacityError then
            { e with
                Message =
                    sprintf
                        "ALTER TABLEは全行を1つのtransactionで書き換えます（上限%dMiB）。%s"
                        (Transaction.DefaultLimitBytes / (1024L * 1024L))
                        e.Message
            }
        else
            e

    /// commit後の状態を作る。
    let private committedStateOf (catalog: Catalog) (store: RowStore) (mgr: TransactionManager) (state: ExecState) =
        { state with
            Committed =
                { state.Committed with
                    Store = store
                    Manager = mgr
                    Catalog = catalog
                }
        }

    /// 行の書き換えとカタログ更新を1 transactionでcommitする。
    let commitRewrite (catalog: Catalog) (build: Transaction -> Result<Transaction, DbError>) (state: ExecState) =
        result {
            let! mgr, txn = TransactionManager.beginTxnChecked state.Manager
            let! txn2 = build txn

            let! store, mgr2 =
                RowStoreWrite.commitToStoreWith
                    state.DeferDurability
                    state.Root
                    state.ActiveRegistration
                    mgr
                    txn2
                    state.Store
                |> Result.mapError alterCapacityOf

            return committedStateOf catalog store mgr2 state
        }

    /// 条件が真なら指定のエラーを返す。
    let rejectIfWith (error: unit -> DbError) (condition: bool) =
        if condition then err (error ()) else ret ()

    /// 条件が真なら制約違反エラーを返す。
    let private rejectIf (message: string) (condition: bool) =
        rejectIfWith (fun () -> DbError.constraintViolation message) condition

    /// ADD COLUMNで指定できない制約を拒否する。
    let private validateAddedColumnFlags (col: ColumnDefinition) =
        result {
            do! rejectIf "ALTER TABLE ... ADD COLUMNでPRIMARY KEYは指定できません" col.Constraint.PrimaryKey

            do!
                rejectIf
                    "ALTER TABLE ... ADD COLUMNでREFERENCESは指定できません（テーブルを作り直してください）"
                    col.Constraint.References.IsSome

            do! rejectIf "ALTER TABLE ... ADD COLUMNでUNIQUEは指定できません（CREATE UNIQUE INDEXを使ってください）" col.Constraint.Unique
            do! rejectIf "ALTER TABLE ... ADD COLUMNでCHECKは指定できません（テーブルを作り直してください）" col.Constraint.Check.IsSome

            do!
                rejectIf
                    "ALTER TABLE ... ADD COLUMNでIDENTITYは指定できません（CREATE TABLEで指定してください）"
                    col.Constraint.Identity.IsSome
        }

    /// ADD COLUMNの制約を検証する。
    let private validateAddedColumn (schema: TableSchema) (col: ColumnDefinition) =
        result {
            do! DdlDefault.validateColumnDefault col

            do!
                rejectIfWith
                    (fun () -> DbError.name (sprintf "列%sは既に存在します" col.Name))
                    (TableSchema.indexOf schema col.Name).IsSome

            do! validateAddedColumnFlags col

            do!
                rejectIf
                    (sprintf "NOT NULL列%sを追加するにはDEFAULTが必要です" col.Name)
                    (col.Constraint.NotNull && col.Constraint.Default.IsNone)
        }

    /// 列を追加するときの既存行の値。
    /// DEFAULTを評価して列の型へ強制する（無ければNULL）。
    let private addedColumnValue (col: ColumnDefinition) =
        match col.Constraint.Default with
        | Some d ->
            Eval.eval Schema.Empty [||] d
            >>= fun value -> SqlValue.coerce col.DataType value
        | None -> ret SqlValue.Null

    /// 行幅を検査して変換を適用する（想定外の幅はCorruptionError）。
    let private widthCheckedTransformOf
        (schema: TableSchema)
        (oldWidth: int)
        (newWidth: int)
        (transform: Row -> Row)
        (row: Row)
        =
        if row.Length = newWidth then ret None
        elif row.Length = oldWidth then ret (Some(transform row))
        else widthError schema row oldWidth

    /// 列追加時に既存行へ既定値を付ける。
    let private addColumnTransform (schema: TableSchema) (oldWidth: int) (newWidth: int) (pad: SqlValue) =
        widthCheckedTransformOf schema oldWidth newWidth (fun row -> Array.append row [| pad |])

    /// 行を書き換えてカタログと統計をtransactionへ記録する。
    let private rewriteAndRecord
        (tableName: string)
        (schema: TableSchema)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        rewriteTableOf state.Cancel schema transform txn state.Store
        |> Result.map (fun txn ->
            txn
            |> CatalogStore.putTableInTxn nextDefn
            |> CatalogStore.removeStatsInTxn tableName)

    /// 行書き換えtransactionを組み立てる（ADD / DROP COLUMNで共有）。
    let private rewriteBuildOf
        (tableName: string)
        (withIndexes: TableSchema)
        (columns: ColumnDefinition list)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        let nextSchema = { withIndexes with Columns = columns }
        rewriteAndRecord tableName nextSchema nextDefn transform state txn

    /// 列追加の行書き換えtransactionを組み立てる。
    let private addColumnBuild
        (tableName: string)
        (withIndexes: TableSchema)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        rewriteBuildOf tableName withIndexes nextDefn.Columns nextDefn transform state txn

    /// 列を追加し、既存行へ既定値を付ける。
    let alterAddColumn
        (defn: TableDefinition)
        (schema: TableSchema)
        (withIndexes: TableSchema)
        (col: ColumnDefinition)
        (state: ExecState)
        =
        result {
            do! validateAddedColumn schema col
            let! pad = addedColumnValue col
            let oldWidth = schema.Columns.Length
            let newWidth = oldWidth + 1

            let nextDefn =
                { defn with
                    Columns = defn.Columns @ [ col ]
                }

            let transform = addColumnTransform schema oldWidth newWidth pad
            let build = addColumnBuild defn.Name withIndexes nextDefn transform state
            return! commitRewrite (Catalog.addTable nextDefn (Catalog.removeStats defn.Name state.Catalog)) build state
        }

    /// 削除する列が外部キーで使われていないことを検査する。
    let private validateDropColumnForeignKeys (defn: TableDefinition) (name: string) (state: ExecState) =
        result {
            do!
                rejectIf
                    (sprintf "列%sは外部キーで使われているため削除できません" name)
                    (defn.ForeignKeys
                     |> List.exists (fun fk -> fk.Columns |> List.exists (SqlName.equal name)))

            do!
                rejectIf
                    (sprintf "列%sは外部キーの参照先になっているため削除できません" name)
                    (state.Catalog.Tables
                     |> List.exists (fun t ->
                         t.ForeignKeys
                         |> List.exists (fun fk ->
                             SqlName.equal fk.ParentTable defn.Name
                             && fk.ParentColumns |> List.exists (SqlName.equal name))))
        }

    /// 削除する列が索引で使われていないことを検査する。
    let private validateDropColumnIndex (withIndexes: TableSchema) (name: string) =
        match
            withIndexes.Indexes
            |> List.tryFind (fun idx -> idx.Columns |> List.exists (SqlName.equal name))
        with
        | Some idx when Catalog.isReservedIndexName idx.Name ->
            err (DbError.constraintViolation (sprintf "列%sはUNIQUE制約で使われているため削除できません" name))
        | Some idx -> err (DbError.constraintViolation (sprintf "列%sは索引%sで使われているため削除できません" name idx.Name))
        | None -> ret ()

    /// DROP COLUMNの制約を検証する。
    let private validateDropColumn
        (defn: TableDefinition)
        (schema: TableSchema)
        (withIndexes: TableSchema)
        (pos: int)
        (name: string)
        (state: ExecState)
        =
        result {
            do! rejectIf (sprintf "主キー列%sは削除できません（主キーはLSMのキーに使われています）" name) (schema.PrimaryKey |> List.contains pos)
            do! validateDropColumnForeignKeys defn name state
            do! validateDropColumnIndex withIndexes name
        }

    /// 列削除時に既存行から1列を除く。
    let private dropColumnTransform (schema: TableSchema) (oldWidth: int) (newWidth: int) (pos: int) =
        widthCheckedTransformOf schema oldWidth newWidth (fun row ->
            Array.init newWidth (fun i -> row.[if i < pos then i else i + 1]))

    /// 列削除の行書き換えtransactionを組み立てる。
    let private dropColumnBuild
        (tableName: string)
        (withIndexes: TableSchema)
        (newColumns: ColumnDefinition list)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        rewriteBuildOf tableName withIndexes newColumns nextDefn transform state txn

    /// 列を削除し、既存行から値を取り除く。
    let alterDropColumn
        (defn: TableDefinition)
        (schema: TableSchema)
        (withIndexes: TableSchema)
        (name: string)
        (state: ExecState)
        =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            do! validateDropColumn defn schema withIndexes pos name state
            let oldWidth = schema.Columns.Length
            let newWidth = oldWidth - 1

            let newColumns =
                schema.Columns
                |> List.indexed
                |> List.choose (fun (i, c) -> if i = pos then None else Some c)

            let nextDefn = { defn with Columns = newColumns }
            let transform = dropColumnTransform schema oldWidth newWidth pos

            let build =
                dropColumnBuild defn.Name withIndexes newColumns nextDefn transform state

            return! commitRewrite (Catalog.addTable nextDefn (Catalog.removeStats defn.Name state.Catalog)) build state
        }

    /// 列定義を名前で置き換える。
    let private mapColumnDefinition (name: string) (f: ColumnDefinition -> ColumnDefinition) (defn: TableDefinition) =
        { defn with
            Columns = defn.Columns |> List.map (fun c -> if SqlName.equal c.Name name then f c else c)
        }

    /// 列の制約だけをカタログで更新する（行は書き換えない）。
    let private saveColumnDefinition (next: TableDefinition) (state: ExecState) =
        ExecState.saved (Catalog.addTable next state.Catalog) state

    /// 列の制約だけを差し替えたテーブル定義を作る。
    let private columnWithConstraintOf name update (defn: TableDefinition) =
        mapColumnDefinition
            name
            (fun c ->
                { c with
                    Constraint = update c.Constraint
                })
            defn

    /// `ALTER [COLUMN] 列SET DEFAULT式`。
    let alterSetDefault (defn: TableDefinition) (schema: TableSchema) (name: string) (value: Expr) (state: ExecState) =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            let col = schema.Columns.[pos]

            let next =
                { col with
                    Constraint =
                        { col.Constraint with
                            Default = Some value
                        }
                }

            do! DdlDefault.validateColumnDefault next
            return! saveColumnDefinition (mapColumnDefinition name (fun _ -> next) defn) state
        }

    /// `ALTER [COLUMN] 列DROP DEFAULT`。
    let alterDropDefault (defn: TableDefinition) (schema: TableSchema) (name: string) (state: ExecState) =
        result {
            let! _ = TableSchema.requireIndexOf schema name
            let next = columnWithConstraintOf name (fun c -> { c with Default = None }) defn
            return! saveColumnDefinition next state
        }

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
            | SstStepEntry(e, rest) ->
                match SstEntry.value e with
                | ValueSome row when row.Length > pos && SqlValue.isNull row.[pos] ->
                    sprintf "列%sにNULLの行があるためNOT NULLにできません" name
                    |> DbError.constraintViolation
                    |> err
                | _ -> checkNoNullRows cancel pos name rest
            | SstStepDone -> ret ()
            | SstStepError e -> err e

    /// 既存行の列位置 `pos` にNULLが無いことを確かめる（その列だけを復号する）。
    let private checkNoNulls (schema: TableSchema) (pos: int) (name: string) (state: ExecState) =
        let mask = Array.init schema.Columns.Length (fun i -> i = pos)

        RowStoreScan.scanAtRawMasked schema.Storage [||] 0 mask None None state.Store
        >>= SstScan.withScan (checkNoNullRows state.Cancel pos name)

    /// `ALTER [COLUMN] 列SET NOT NULL`（既存行のNULLとNULLを返すDEFAULTを拒否する）。
    let alterSetNotNull (defn: TableDefinition) (schema: TableSchema) (name: string) (state: ExecState) =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            let col = schema.Columns.[pos]

            let next =
                { col with
                    Constraint = { col.Constraint with NotNull = true }
                }

            do! DdlDefault.validateDefaultValue next

            do!
                if col.Constraint.NotNull then
                    ret ()
                else
                    checkNoNulls schema pos name state

            return! saveColumnDefinition (columnWithConstraintOf name (fun c -> { c with NotNull = true }) defn) state
        }

    /// `ALTER [COLUMN] 列DROP NOT NULL`（主キー列は拒否する）。
    let alterDropNotNull (defn: TableDefinition) (schema: TableSchema) (name: string) (state: ExecState) =
        result {
            let! pos = TableSchema.requireIndexOf schema name

            do!
                if schema.PrimaryKey |> List.contains pos then
                    err (DbError.constraintViolation (sprintf "主キー列%sのNOT NULLは外せません" name))
                else
                    ret ()

            let next = columnWithConstraintOf name (fun c -> { c with NotNull = false }) defn
            return! saveColumnDefinition next state
        }

    /// 行書き換えを伴う操作が上限を見込んで超えるならエラーにする。
    let checkAlterEstimate (a: AlterTable) (state: ExecState) =
        match a.Action with
        | AlterTableAction.RenameColumn _
        | AlterTableAction.RenameTable _
        | AlterTableAction.SetDefault _
        | AlterTableAction.DropDefault _
        | AlterTableAction.SetNotNull _
        | AlterTableAction.DropNotNull _ -> ret ()
        | _ when alterEstimateExceedsLimit (Catalog.findStats a.Table state.Catalog) -> err (alterCapacityError a.Table)
        | _ -> ret ()
