// ===========================================================================
// DdlAlterRename — ALTER TABLE RENAME / ALTER INDEX RENAME と参照の張り替え。
// 依存: Catalog / DbError / DdlAlterColumn / ExecState / Keyspace / SqlName / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal DdlAlterRename =
    /// 新しい列名が別の列と衝突するか。
    let private duplicateColumnNameOf (schema: TableSchema) (pos: int) (newName: string) =
        schema.Columns
        |> List.indexed
        |> List.exists (fun (i, c) -> i <> pos && SqlName.equal c.Name newName)

    /// 列名の変更を1列へ適用する。
    let private renameColumn (oldName: string) (newName: string) (column: string) =
        if SqlName.equal column oldName then newName else column

    /// 外部キー定義の列名を変更する（参照先が自テーブルの場合だけ親側も変える）。
    let private renameForeignKeyLocal (selfName: string) (rename: string -> string) (fk: ForeignKeyDefinition) =
        { fk with
            Columns = fk.Columns |> List.map rename
            ParentColumns =
                if SqlName.equal fk.ParentTable selfName then
                    fk.ParentColumns |> List.map rename
                else
                    fk.ParentColumns
        }

    /// 列名を変更し、主キー・外部キー・索引定義を追随させる。
    /// 列名の変更に合わせて定義と索引を書き換える。
    let private renamedColumnParts
        (defn: TableDefinition)
        (schema: TableSchema)
        (pos: int)
        (oldName: string)
        (newName: string)
        (state: ExecState)
        =
        let rename = renameColumn oldName newName
        let renameLocal = renameForeignKeyLocal defn.Name rename

        let nextDefn =
            { defn with
                Columns =
                    schema.Columns
                    |> List.mapi (fun i c -> if i = pos then { c with Name = newName } else c)
                PrimaryKeyColumns = defn.PrimaryKeyColumns |> List.map rename
                ForeignKeys = defn.ForeignKeys |> List.map renameLocal
            }

        let nextIndexes =
            Catalog.indexesOf defn.Name state.Catalog
            |> List.map (fun idx ->
                { idx with
                    Columns = idx.Columns |> List.map rename
                })

        nextDefn, nextIndexes

    /// 他テーブルのFK定義を書き換える（変更が無ければ除外）。
    let private referencingTablesOf
        (selfName: string)
        (rewrite: ForeignKeyDefinition -> ForeignKeyDefinition)
        (catalog: Catalog)
        =
        catalog.Tables
        |> List.filter (fun t -> not (SqlName.equal t.Name selfName))
        |> List.choose (fun t ->
            let fks = t.ForeignKeys |> List.map rewrite

            if fks = t.ForeignKeys then
                None
            else
                Some { t with ForeignKeys = fks })

    /// 列名の変更を、その列を参照する子テーブルの外部キーへ伝播させる。
    let private renameReferencingTables (tableName: string) (rename: string -> string) (catalog: Catalog) =
        referencingTablesOf
            tableName
            (fun fk ->
                if SqlName.equal fk.ParentTable tableName then
                    { fk with
                        ParentColumns = fk.ParentColumns |> List.map rename
                    }
                else
                    fk)
            catalog

    /// カタログ/transactionへ索引と参照テーブルを順に畳み込む。
    let private foldIndexesAndTablesOf
        (addIndex: IndexDefinition -> 'c -> 'c)
        (addTable: TableDefinition -> 'c -> 'c)
        (initial: 'c)
        (indexes: IndexDefinition list)
        (tables: TableDefinition list)
        =
        tables
        |> List.fold (fun acc t -> addTable t acc) (indexes |> List.fold (fun acc i -> addIndex i acc) initial)

    /// 列名変更後のカタログを組み直す。
    let private catalogAfterColumnRename
        (defn: TableDefinition)
        (oldName: string)
        (newName: string)
        (nextDefn: TableDefinition)
        (nextIndexes: IndexDefinition list)
        (referencing: TableDefinition list)
        (state: ExecState)
        =
        foldIndexesAndTablesOf
            Catalog.addIndex
            Catalog.addTable
            (Catalog.addTable nextDefn (Catalog.renameStatsColumn oldName newName defn.Name state.Catalog))
            nextIndexes
            referencing

    /// 列名変更のtransactionを組み立てる。
    let private renameColumnBuild
        (selfName: string)
        (nextDefn: TableDefinition)
        (nextIndexes: IndexDefinition list)
        (referencing: TableDefinition list)
        (txn: Transaction)
        =
        foldIndexesAndTablesOf
            CatalogStore.putIndexInTxn
            CatalogStore.putTableInTxn
            (txn
             |> CatalogStore.putTableInTxn nextDefn
             |> CatalogStore.removeStatsInTxn selfName)
            nextIndexes
            referencing
        |> ret

    /// 列名を変更する（行は書き換えない）。
    let alterRenameColumn
        (defn: TableDefinition)
        (schema: TableSchema)
        (oldName: string)
        (newName: string)
        (state: ExecState)
        =
        result {
            let! pos = TableSchema.requireIndexOf schema oldName

            do!
                DdlAlterShared.rejectIfWith
                    (fun () -> DbError.name (sprintf "列%sは既に存在します" newName))
                    (duplicateColumnNameOf schema pos newName)

            let nextDefn, nextIndexes = renamedColumnParts defn schema pos oldName newName state

            let referencing =
                renameReferencingTables defn.Name (renameColumn oldName newName) state.Catalog

            let nextCatalog =
                catalogAfterColumnRename defn oldName newName nextDefn nextIndexes referencing state

            let build = renameColumnBuild defn.Name nextDefn nextIndexes referencing
            return! DdlAlterShared.commitRewrite nextCatalog build state
        }

    /// テーブル名の変更に合わせて定義を書き換える（自己参照FKと物理名を含む）。
    let private renamedTableDefinition (oldName: string) (newName: string) (storage: string) (defn: TableDefinition) =
        { defn with
            Name = newName
            StorageName = Some storage
            ForeignKeys =
                defn.ForeignKeys
                |> List.map (fun fk ->
                    if SqlName.equal fk.ParentTable oldName then
                        { fk with ParentTable = newName }
                    else
                        fk)
        }

    /// 暗黙UNIQUE索引の連番（名前の末尾）を取り出す。
    let private implicitOrdinal (indexName: string) =
        let i = indexName.LastIndexOf '_'

        if i < 0 then
            None
        else
            match System.Int32.TryParse(indexName.Substring(i + 1)) with
            | true, n -> Some n
            | _ -> None

    /// テーブル名の変更に合わせて索引名を書き換える（暗黙UNIQUE索引は連番を振り直す）。
    let private renamedIndexes (oldName: string) (newName: string) (state: ExecState) =
        Catalog.indexesOf oldName state.Catalog
        |> List.map (fun idx ->
            let renamed =
                if Catalog.isReservedIndexName idx.IndexName then
                    match implicitOrdinal idx.IndexName with
                    | Some ordinal -> Catalog.implicitIndexName newName ordinal
                    | None -> idx.IndexName
                else
                    idx.IndexName

            { idx with
                IndexName = renamed
                TableName = newName
                StorageName = Some(Catalog.indexStorage idx)
            })

    /// 改名したテーブルを参照している他のテーブルのFK定義を書き換える。
    let private renamedReferencingTables (oldName: string) (newName: string) (state: ExecState) =
        referencingTablesOf
            oldName
            (fun fk ->
                if SqlName.equal fk.ParentTable oldName then
                    { fk with ParentTable = newName }
                else
                    fk)
            state.Catalog

    /// 改名に合わせてカタログを組み直す（定義・索引・参照FK・統計）。
    let private catalogAfterRename
        (oldName: string)
        (newName: string)
        (nextDefn: TableDefinition)
        (nextIndexes: IndexDefinition list)
        (referencing: TableDefinition list)
        (state: ExecState)
        =
        let stats =
            (Catalog.renameStatsTable oldName newName state.Catalog).Stats
            |> List.filter (fun s -> SqlName.equal s.Table newName)

        state.Catalog
        |> Catalog.removeTable oldName
        |> Catalog.addTable nextDefn
        |> fun c -> nextIndexes |> List.fold (fun c i -> Catalog.addIndex i c) c
        |> fun c -> referencing |> List.fold (fun c t -> Catalog.addTable t c) c
        |> fun c -> stats |> List.fold (fun c s -> Catalog.addStats s c) c

    /// テーブル名を変更する。
    /// 行と索引エントリは物理keyspaceごとそのまま使い、カタログの名前だけを変える。
    /// 暗黙UNIQUE索引は新しいテーブル名の連番へ改名する（旧名の再作成と衝突させない）。
    let alterRenameTable (defn: TableDefinition) (newName: string) (state: ExecState) =
        result {
            do! Keyspace.validateName "テーブル" newName

            do!
                match Catalog.findTable newName state.Catalog with
                | Some other when not (SqlName.equal other.Name defn.Name) ->
                    sprintf "テーブル%sは既に存在します" newName |> DbError.alreadyExists |> err
                | _ -> OkUnit

            let oldName = defn.Name

            let nextDefn =
                renamedTableDefinition oldName newName (Catalog.tableStorage defn) defn

            let nextIndexes = renamedIndexes oldName newName state
            let referencing = renamedReferencingTables oldName newName state
            return! ExecState.saved (catalogAfterRename oldName newName nextDefn nextIndexes referencing state) state
        }

    /// 索引改名の名前検査。
    let private validateIndexRename (defn: IndexDefinition) (newName: string) (state: ExecState) =
        result {
            do! Keyspace.validateName "索引" newName

            do!
                DdlAlterShared.rejectIfWith
                    (fun () -> sprintf "索引名%sは予約されています" newName |> DbError.name)
                    (Catalog.isReservedIndexName newName)

            do!
                match Catalog.findIndex newName state.Catalog with
                | Some other when not (SqlName.equal other.IndexName defn.IndexName) ->
                    sprintf "索引%sは既に存在します" newName |> DbError.alreadyExists |> err
                | _ -> OkUnit
        }

    /// 改名後の索引カタログ。
    let private indexAfterRename (defn: IndexDefinition) (newName: string) (state: ExecState) =
        let next =
            { defn with
                IndexName = newName
                StorageName = Some(Catalog.indexStorage defn)
            }

        state.Catalog
        |> Catalog.removeIndex defn.IndexName
        |> Catalog.addIndex next
        |> Catalog.renameStatsIndex defn.IndexName newName

    /// 索引名を変更する（索引エントリは物理keyspaceごとそのまま）。
    let alterRenameIndex (a: AlterIndex) (state: ExecState) =
        match Catalog.findIndex a.Name state.Catalog with
        | Some defn when Catalog.isReservedIndexName defn.IndexName ->
            sprintf "索引%sはUNIQUE制約用のため名前を変更できません" defn.IndexName
            |> DbError.constraintViolation
            |> err
        | Some defn ->
            result {
                do! validateIndexRename defn a.NewName state
                return! ExecState.saved (indexAfterRename defn a.NewName state) state
            }
        | None -> sprintf "索引%sが存在しません" a.Name |> DbError.notFound |> err
