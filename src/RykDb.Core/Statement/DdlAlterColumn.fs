// ===========================================================================
// DdlAlterColumn — ALTER TABLEの列追加・削除とALTER列操作の公開入口。
// 依存: Catalog / DbError / DdlAlterConstraint / DdlAlterShared / DdlDefault / Eval / ExecState / Schema / SqlName / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal DdlAlterColumn =
    /// ADD COLUMNで指定できない制約を拒否する。
    let private validateAddedColumnFlags (col: ColumnDefinition) =
        result {
            do! DdlAlterShared.rejectIf "ALTER TABLE ... ADD COLUMNでPRIMARY KEYは指定できません" col.Constraint.PrimaryKey

            do!
                DdlAlterShared.rejectIf
                    "ALTER TABLE ... ADD COLUMNでREFERENCESは指定できません（テーブルを作り直してください）"
                    col.Constraint.References.IsSome

            do!
                DdlAlterShared.rejectIf
                    "ALTER TABLE ... ADD COLUMNでUNIQUEは指定できません（CREATE UNIQUE INDEXを使ってください）"
                    col.Constraint.Unique

            do!
                DdlAlterShared.rejectIf
                    "ALTER TABLE ... ADD COLUMNでCHECKは指定できません（テーブルを作り直してください）"
                    col.Constraint.Check.IsSome

            do!
                DdlAlterShared.rejectIf
                    "ALTER TABLE ... ADD COLUMNでIDENTITYは指定できません（CREATE TABLEで指定してください）"
                    col.Constraint.Identity.IsSome
        }

    /// ADD COLUMNの制約を検証する。
    let private validateAddedColumn (schema: TableSchema) (col: ColumnDefinition) =
        result {
            do! DdlDefault.validateColumnDefault col

            do!
                DdlAlterShared.rejectIfWith
                    (fun () -> DbError.name (sprintf "列%sは既に存在します" col.Name))
                    (TableSchema.indexOf schema col.Name).IsSome

            do! validateAddedColumnFlags col

            do!
                DdlAlterShared.rejectIf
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

    /// 列追加時に既存行へ既定値を付ける。
    let private addColumnTransform (schema: TableSchema) (oldWidth: int) (newWidth: int) (pad: SqlValue) =
        DdlAlterShared.widthCheckedTransformOf schema oldWidth newWidth (fun row -> Array.append row [| pad |])

    /// 列追加の行書き換えtransactionを組み立てる。
    let private addColumnBuild
        (tableName: string)
        (withIndexes: TableSchema)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        DdlAlterShared.rewriteBuildOf tableName withIndexes nextDefn.Columns nextDefn transform txn state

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

            return!
                DdlAlterShared.commitRewrite
                    (Catalog.addTable nextDefn (Catalog.removeStats defn.Name state.Catalog))
                    build
                    state
        }

    /// 削除する列が外部キーで使われていないことを検査する。
    let private validateDropColumnForeignKeys (defn: TableDefinition) (name: string) (state: ExecState) =
        result {
            do!
                DdlAlterShared.rejectIf
                    (sprintf "列%sは外部キーで使われているため削除できません" name)
                    (defn.ForeignKeys
                     |> List.exists (fun fk -> fk.Columns |> List.exists (SqlName.equal name)))

            do!
                DdlAlterShared.rejectIf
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
            sprintf "列%sはUNIQUE制約で使われているため削除できません" name
            |> DbError.constraintViolation
            |> err
        | Some idx ->
            sprintf "列%sは索引%sで使われているため削除できません" name idx.Name
            |> DbError.constraintViolation
            |> err
        | None -> OkUnit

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
            do!
                DdlAlterShared.rejectIf
                    (sprintf "主キー列%sは削除できません（主キーはLSMのキーに使われています）" name)
                    (schema.PrimaryKey |> List.contains pos)

            do! validateDropColumnForeignKeys defn name state
            do! validateDropColumnIndex withIndexes name
        }

    /// 列削除時に既存行から1列を除く。
    let private dropColumnTransform (schema: TableSchema) (oldWidth: int) (newWidth: int) (pos: int) =
        DdlAlterShared.widthCheckedTransformOf schema oldWidth newWidth (fun row ->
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
        DdlAlterShared.rewriteBuildOf tableName withIndexes newColumns nextDefn transform txn state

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

            return!
                DdlAlterShared.commitRewrite
                    (Catalog.removeStats defn.Name state.Catalog |> Catalog.addTable nextDefn)
                    build
                    state
        }
