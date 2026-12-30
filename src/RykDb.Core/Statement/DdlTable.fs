// ===========================================================================
// DdlTable — CREATE / DROP TABLE。
// 依存: Catalog / DataType / DbError / DdlDefault / DdlStorageName / DropCleanup / ExecState / Expr / ForeignKey / Keyspace / SqlName / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal DdlTable =
    /// 全列のDEFAULT・型引数・IDENTITYを検証する。
    let private validateColumnDefaults (schema: TableSchema) =
        schema.Columns
        |> List.map (fun col ->
            result {
                do! TableSchema.validateTypeArguments col

                match col.Constraint.Identity with
                | Some _ when col.DataType <> DataType.Integer ->
                    return! sprintf "IDENTITYはINTEGER列にだけ指定できます" |> DbError.constraintViolation |> err
                | Some _ when col.Constraint.Default.IsSome ->
                    return! sprintf "IDENTITYとDEFAULTは同時に指定できません" |> DbError.constraintViolation |> err
                | Some spec when spec.Increment = 0L ->
                    return! sprintf "IDENTITYの増分に0は指定できません" |> DbError.constraintViolation |> err
                | _ ->
                    do! DdlDefault.validateColumnDefault col
                    return ()
            })
        |> all
        |> Result.map ignore

    /// CHECK制約を検証してカタログ用の形へ集める。
    let private validateChecks (c: CreateTable) (schema: TableSchema) =
        let columnChecks =
            schema.Columns
            |> List.choose (fun col -> col.Constraint.Check |> Option.map (fun e -> None, e))

        let tableChecks =
            c.Constraints
            |> List.choose (function
                | TableConstraint.Check(name, expr) -> Some(name, expr)
                | _ -> None)

        columnChecks @ tableChecks
        |> List.map (fun (name, expr) ->
            let label = name |> Option.defaultWith (fun () -> Expr.toDisplayString expr)

            DdlDefault.validateCheck (sprintf "CHECK制約%s" label) expr schema
            |> Result.map (fun () -> name, expr))
        |> all

    /// CREATE TABLEの名前・既定値・型引数・CHECK・外部キーを検証する。
    let private validateCreateTable (c: CreateTable) (schema: TableSchema) (state: ExecState) =
        result {
            do! Keyspace.validateName "テーブル" c.Name
            do! validateColumnDefaults schema
            let! checks = validateChecks c schema
            let! foreignKeys = ForeignKeyDef.resolveCreatedTable state.Catalog schema c
            return checks, foreignKeys
        }

    /// CREATE TABLEのカタログ定義。
    let private createTableDefinition
        (c: CreateTable)
        (schema: TableSchema)
        (foreignKeys: ForeignKeyDefinition list)
        (state: ExecState)
        =
        { Catalog.toTableDefinitionWithForeignKeys schema foreignKeys with
            StorageName = Some(DdlStorageName.uniqueStorage (Keyspace.table c.Name) state.Catalog)
        }

    /// 列制約由来の暗黙UNIQUE列。
    let private columnUniqueColumns (schema: TableSchema) =
        schema.Columns
        |> List.filter (fun col -> col.Constraint.Unique)
        |> List.map (fun col -> [ col.Name ])

    /// テーブル制約由来の暗黙UNIQUE列。
    let private tableUniqueColumns (c: CreateTable) =
        c.Constraints
        |> List.choose (fun tc ->
            match tc with
            | TableConstraint.UniqueColumns cols -> Some cols
            | _ -> None)

    /// 暗黙UNIQUE制約の列（列制約 + テーブル制約）。
    let private implicitUniqueColumns (c: CreateTable) (schema: TableSchema) =
        columnUniqueColumns schema @ tableUniqueColumns c

    /// 暗黙UNIQUE索引1件の定義。
    let private implicitIndexDefinition (c: CreateTable) (state: ExecState) (i: int) (cols: string list) =
        let indexName = Catalog.implicitIndexName c.Name i

        {
            IndexName = indexName
            TableName = c.Name
            Columns = cols
            Unique = true
            StorageName = Some(DdlStorageName.uniqueStorage (Keyspace.index indexName) state.Catalog)
        }

    /// 暗黙UNIQUE索引の定義。
    let private implicitUniqueIndexes (c: CreateTable) (state: ExecState) (columns: string list list) =
        columns |> List.mapi (implicitIndexDefinition c state)

    /// テーブルと暗黙UNIQUE索引をカタログへ追加する。
    let private catalogAfterCreate
        (tableDefn: TableDefinition)
        (implicitIndexes: IndexDefinition list)
        (catalog: Catalog)
        =
        implicitIndexes
        |> List.fold (fun cat idx -> Catalog.addIndex idx cat) (Catalog.addTable tableDefn catalog)

    /// テーブルと暗黙UNIQUE索引のkeyspaceを列挙する。
    let private spacesOfCreatedTable (tableDefn: TableDefinition) (implicitIndexes: IndexDefinition list) =
        Catalog.tableStorage tableDefn
        :: (implicitIndexes |> List.map Catalog.indexStorage)

    /// 複数のkeyspaceをチャンク単位で空にする。
    let private clearSpaces (spaces: string list) (state: ExecState) =
        spaces |> foldOk (fun st sp -> ExecState.clearSpaceChunksResult sp st) state

    /// カタログを保存し、古いkeyspaceを空にしてから確定させる。
    let private saveCreatedTable (catalog: Catalog) (spaces: string list) (state: ExecState) =
        clearSpaces spaces state >>= ExecState.saved catalog

    /// CREATE TABLE本体（排他は呼び出し側で取る）。
    let private createTableCore (c: CreateTable) (state: ExecState) =
        let existing = Catalog.findTable c.Name state.Catalog

        match existing, c.IfNotExists with
        | Some _, true -> ret state
        | Some _, false -> sprintf "テーブル%sは既に存在します" c.Name |> DbError.alreadyExists |> err
        | None, _ ->
            result {
                let! schema = TableSchema.ofCreateTable c
                let! checks, foreignKeys = validateCreateTable c schema state

                let tableDefn =
                    { createTableDefinition c schema foreignKeys state with
                        Checks = checks
                    }

                let implicitIndexes =
                    implicitUniqueColumns c schema |> implicitUniqueIndexes c state

                let catalog2 = catalogAfterCreate tableDefn implicitIndexes state.Catalog
                let spaces = spacesOfCreatedTable tableDefn implicitIndexes
                return! saveCreatedTable catalog2 spaces state
            }

    /// CREATE TABLE。
    /// カタログ更新と後始末を排他で行う。
    /// 既存の `IF NOT EXISTS` は何もしないので、排他を取る前に返す。
    let createTable (c: CreateTable) (state: ExecState) =
        match Catalog.findTable c.Name state.Catalog with
        | Some _ when c.IfNotExists -> ret state
        | _ -> createTableCore c |> ExecState.exclusiveDdl state

    /// 子テーブルのFKから参照されていないことを検査する。
    let private checkNoReferencingTables (defn: TableDefinition) (state: ExecState) =
        match
            state.Catalog.Tables
            |> List.filter (fun t -> not (SqlName.equal t.Name defn.Name))
            |> List.tryFind (fun t -> t.ForeignKeys |> List.exists (fun fk -> SqlName.equal fk.ParentTable defn.Name))
        with
        | Some child ->
            sprintf "テーブル%sは%sの外部キーから参照されているため削除できません" defn.Name child.Name
            |> DbError.constraintViolation
            |> err
        | None -> OkUnit

    /// 削除対象のテーブルと索引のkeyspaceを列挙する。
    let private spacesOfDroppedTable (defn: TableDefinition) (state: ExecState) =
        Catalog.toTableSchema defn
        |> Result.map (fun schema ->
            let withIndexes =
                { schema with
                    Indexes = Catalog.indexSchemasOf schema.Name state.Catalog
                }

            Catalog.tableStorage defn
            :: (withIndexes.Indexes |> List.map (fun index -> index.Storage)))

    /// カタログ保存後の後始末（成功したらジャーナルを外す）。
    let private finishDrop (spaces: string list) (next: ExecState) (state: ExecState) =
        match clearSpaces spaces next with
        | Ok cleaned ->
            DropCleanup.remove state.Store.Root spaces |> ignore
            cleaned
        | Error _ -> next

    /// DROP TABLE。
    /// 手順:
    ///   1. 先にカタログから定義を外してテーブルを見えなくする
    ///   2. テーブルと全索引keyspaceの全エントリをチャンク単位でtombstone消去する
    /// 後始末が中断しても、次回のCREATE TABLEが同名keyspaceを空にしてから作る。
    let private dropTableCore (name: string) (ifExists: bool) (state: ExecState) =
        match Catalog.findTable name state.Catalog with
        | Some defn ->
            result {
                do! checkNoReferencingTables defn state
                let! spaces = spacesOfDroppedTable defn state
                let! () = DropCleanup.add state.Store.Root spaces
                let! next = ExecState.saved (Catalog.removeTable name state.Catalog) state
                return finishDrop spaces next state
            }
        | None ->
            if ifExists then
                ret state
            else
                sprintf "テーブル%sが存在しません" name |> DbError.notFound |> err

    /// DROP TABLE
    /// （後始末をジャーナルに書いてからカタログを削除する）。
    /// `IF EXISTS` で対象が無ければ排他を取る前に返す。
    let dropTable (name: string) (ifExists: bool) (state: ExecState) =
        match Catalog.findTable name state.Catalog with
        | None when ifExists -> ret state
        | _ -> dropTableCore name ifExists |> ExecState.exclusiveDdl state
