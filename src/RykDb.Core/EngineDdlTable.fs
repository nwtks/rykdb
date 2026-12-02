// ===========================================================================
// EngineDdlTable — CREATE / DROP TABLE。
// ===========================================================================

namespace RykDb.Core

module internal EngineDdlTable =
    /// 暗黙 UNIQUE 制約の列（列制約 + テーブル制約）。
    let private implicitUniqueColumns (c: CreateTable) (schema: TableSchema) =
        (schema.Columns
         |> List.filter (fun col -> col.Constraint.Unique)
         |> List.map (fun col -> [ col.Name ]))
        @ (c.Constraints
           |> List.choose (fun tc ->
               match tc with
               | TableConstraint.UniqueColumns cols -> Some cols
               | _ -> None))

    /// 暗黙 UNIQUE 索引の定義。
    let private implicitUniqueIndexes (c: CreateTable) (state: ExecState) (columns: string list list) =
        columns
        |> List.mapi (fun i cols ->
            let indexName = Catalog.implicitIndexName c.Name i

            {
                IndexName = indexName
                TableName = c.Name
                Columns = cols
                Unique = true
                StorageName = Some(EngineDdlShared.uniqueStorage (Keyspace.index indexName) state.Catalog)
            })

    /// CREATE TABLE のカタログ定義。
    let private createTableDefinition
        (c: CreateTable)
        (schema: TableSchema)
        (foreignKeys: ForeignKeyDefinition list)
        (state: ExecState)
        =
        { Catalog.toDefinitionWithForeignKeys schema foreignKeys with
            StorageName = Some(EngineDdlShared.uniqueStorage (Keyspace.table c.Name) state.Catalog)
        }

    /// CREATE TABLE 本体（排他は呼び出し側で取る）。
    let private createTableCore (c: CreateTable) (state: ExecState) =
        let existing = Catalog.findTable c.Name state.Catalog

        match existing, c.IfNotExists with
        | Some _, true -> ret state
        | Some _, false -> err (sprintf "テーブル %s は既に存在します" c.Name |> DbError.alreadyExists)
        | None, _ ->
            result {
                do! Keyspace.validateName "テーブル" c.Name
                let! schema = TableSchema.ofCreateTable c

                do!
                    schema.Columns
                    |> List.map EngineDdlShared.validateColumnDefault
                    |> all
                    |> Result.map ignore

                let! foreignKeys = ForeignKey.resolveCreatedTable state.Catalog schema c

                let tableDefn = createTableDefinition c schema foreignKeys state

                let implicitIndexes =
                    implicitUniqueColumns c schema |> implicitUniqueIndexes c state

                let catalog1 = Catalog.addTable tableDefn state.Catalog

                let catalog2 =
                    implicitIndexes |> List.fold (fun cat idx -> Catalog.addIndex idx cat) catalog1

                let spaces =
                    Catalog.tableStorage tableDefn
                    :: (implicitIndexes |> List.map Catalog.indexStorage)

                let! cleaned =
                    spaces |> foldOk (fun st sp -> ExecState.clearSpaceChunksResult sp st) state

                return! ExecState.saved catalog2 cleaned
            }

    /// CREATE TABLE。
    /// カタログ更新と後始末を排他で行う。
    /// 既存の `IF NOT EXISTS` は何もしないので、排他を取る前に返す。
    let createTable (c: CreateTable) (state: ExecState) =
        match Catalog.findTable c.Name state.Catalog with
        | Some _ when c.IfNotExists -> ret state
        | _ -> createTableCore c |> ExecState.exclusiveDdl state

    /// DROP TABLE。
    /// 手順:
    ///   1. 先にカタログから定義を外してテーブルを見えなくする
    ///   2. テーブルと全索引 keyspace の全エントリをチャンク単位で tombstone 消去する
    /// 後始末が中断しても、次回の CREATE TABLE が同名 keyspace を空にしてから作る。
    let private dropTableCore (name: string) (ifExists: bool) (state: ExecState) =
        match Catalog.findTable name state.Catalog with
        | None ->
            if ifExists then
                ret state
            else
                err (sprintf "テーブル %s が存在しません" name |> DbError.notFound)
        | Some defn ->
            result {
                let! () =
                    match
                        state.Catalog.Tables
                        |> List.filter (fun t -> not (Catalog.eqName t.Name defn.Name))
                        |> List.tryFind (fun t ->
                            t.ForeignKeys |> List.exists (fun fk -> Catalog.eqName fk.ParentTable defn.Name))
                    with
                    | Some child ->
                        sprintf "テーブル %s は %s の外部キーから参照されているため削除できません" defn.Name child.Name
                        |> DbError.constraintViolation
                        |> err
                    | None -> ret ()

                let! schema = Catalog.toSchema defn

                let withIndexes =
                    { schema with
                        Indexes = Catalog.indexSchemasOf schema.Name state.Catalog
                    }

                let spaces =
                    Catalog.tableStorage defn
                    :: (withIndexes.Indexes |> List.map (fun index -> index.Storage))

                let! () = DropCleanup.add state.Store.Root spaces
                let! next = ExecState.saved (Catalog.removeTable name state.Catalog) state

                match spaces |> foldOk (fun st sp -> ExecState.clearSpaceChunksResult sp st) next with
                | Ok cleaned ->
                    DropCleanup.remove state.Store.Root spaces |> ignore
                    return cleaned
                | Error _ -> return next
            }

    /// DROP TABLE
    /// （後始末をジャーナルに書いてからカタログを削除する）。
    /// `IF EXISTS` で対象が無ければ排他を取る前に返す。
    let dropTable (name: string) (ifExists: bool) (state: ExecState) =
        match Catalog.findTable name state.Catalog with
        | None when ifExists -> ret state
        | _ -> dropTableCore name ifExists |> ExecState.exclusiveDdl state
