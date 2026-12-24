// ===========================================================================
// Catalog — スキーマ（テーブル・索引・統計）のモデルと実行スキーマへの変換。
// 依存: CatalogTypes / DbError / Keyspace / SqlName / TableSchema
// ===========================================================================

namespace RykDb.Core

/// カタログ全体のスナップショット。
type internal Catalog =
    {
        Tables: TableDefinition list
        Indexes: IndexDefinition list
        Stats: TableStats list
    }

module internal Catalog =
    /// 空のカタログ。
    let Empty =
        {
            Tables = []
            Indexes = []
            Stats = []
        }

    /// 暗黙のUNIQUE索引名の接頭辞（永続化形式）。
    [<Literal>]
    let private ImplicitIndexPrefix = "__unique_"

    /// テーブルを探す。無ければNone。
    let findTable (name: string) (c: Catalog) =
        c.Tables |> List.tryFind (fun t -> SqlName.equal t.Name name)

    /// 索引を探す。無ければNone。
    let findIndex (name: string) (c: Catalog) =
        c.Indexes |> List.tryFind (fun i -> SqlName.equal i.IndexName name)

    /// あるテーブルが持つ索引を全部。
    let indexesOf (table: string) (c: Catalog) =
        c.Indexes |> List.filter (fun i -> SqlName.equal i.TableName table)

    /// テーブルの統計を探す。無ければNone。
    let findStats (table: string) (c: Catalog) =
        c.Stats |> List.tryFind (fun s -> SqlName.equal s.Table table)

    /// テーブルの物理keyspace名。
    let tableStorage (t: TableDefinition) =
        defaultArg t.StorageName (Keyspace.table t.Name)

    /// 索引の物理keyspace名。
    let indexStorage (i: IndexDefinition) =
        defaultArg i.StorageName (Keyspace.index i.IndexName)

    /// 同名（大文字小文字を無視）の要素を除いてから末尾へ足す、共通のupsert。
    /// addTable / addIndex / addStatsは名前の取り出し方だけが違う。
    let private upsert (nameOf: 'a -> string) (item: 'a) (items: 'a list) =
        items
        |> List.filter (fun x -> not (SqlName.equal (nameOf x) (nameOf item)))
        |> fun xs -> xs @ [ item ]

    /// テーブルの統計を追加（同名があれば置き換える）。
    let addStats (s: TableStats) (c: Catalog) =
        { c with
            Stats = upsert _.Table s c.Stats
        }

    /// テーブルの統計を削除する。
    let removeStats (table: string) (c: Catalog) =
        { c with
            Stats = c.Stats |> List.filter (fun s -> not (SqlName.equal s.Table table))
        }

    /// テーブル統計のキー（`Table`）を変更する（RENAME TABLE用）。
    /// 行の形は変わらないため、統計はそのまま使える。
    let renameStatsTable (oldName: string) (newName: string) (c: Catalog) =
        { c with
            Stats =
                c.Stats
                |> List.map (fun s ->
                    if SqlName.equal s.Table oldName then
                        { s with Table = newName }
                    else
                        s)
        }

    /// 索引統計の名前を変更する。
    let private renameIndexNames (oldName: string) (newName: string) (indexes: IndexStats list) =
        indexes
        |> List.map (fun i ->
            if SqlName.equal i.Name oldName then
                { i with Name = newName }
            else
                i)

    /// 索引統計の名前を変更する（ALTER INDEX RENAME用）。
    let renameStatsIndex (oldName: string) (newName: string) (c: Catalog) =
        { c with
            Stats =
                c.Stats
                |> List.map (fun s ->
                    { s with
                        Indexes = renameIndexNames oldName newName s.Indexes
                    })
        }

    /// 列統計の列名を変更する。
    let private renameColumnNames (oldName: string) (newName: string) (columns: ColumnStats list) =
        columns
        |> List.map (fun col ->
            if SqlName.equal col.Name oldName then
                { col with Name = newName }
            else
                col)

    /// 索引統計の列名を変更する。
    let private renameIndexColumnNames (oldName: string) (newName: string) (indexes: IndexStats list) =
        let rename name =
            if SqlName.equal name oldName then newName else name

        indexes
        |> List.map (fun idx ->
            { idx with
                Columns = idx.Columns |> List.map rename
            })

    /// テーブル統計の列名を変更する（RENAME COLUMN用）。
    /// 列名が変わるだけで行の形は変わらないため、統計はそのまま使える。
    let renameStatsColumn (oldName: string) (newName: string) (table: string) (c: Catalog) =
        { c with
            Stats =
                c.Stats
                |> List.map (fun s ->
                    if not (SqlName.equal s.Table table) then
                        s
                    else
                        { s with
                            Columns = renameColumnNames oldName newName s.Columns
                            Indexes = renameIndexColumnNames oldName newName s.Indexes
                        })
        }

    /// テーブルを追加（同名があれば置き換える）。
    let addTable (t: TableDefinition) (c: Catalog) =
        { c with
            Tables = upsert _.Name t c.Tables
        }

    /// テーブルを削除する（そのテーブルの索引と統計も消える）。
    let removeTable (name: string) (c: Catalog) =
        { c with
            Tables = c.Tables |> List.filter (fun t -> not (SqlName.equal t.Name name))
            Indexes = c.Indexes |> List.filter (fun i -> not (SqlName.equal i.TableName name))
            Stats = c.Stats |> List.filter (fun s -> not (SqlName.equal s.Table name))
        }

    /// 索引を追加（同名があれば置き換える）。
    let addIndex (i: IndexDefinition) (c: Catalog) =
        { c with
            Indexes = upsert _.IndexName i c.Indexes
        }

    /// 索引を削除する。
    let removeIndex (name: string) (c: Catalog) =
        { c with
            Indexes = c.Indexes |> List.filter (fun i -> not (SqlName.equal i.IndexName name))
        }

    /// 物理keyspace名の上書きを求める（既定の導出ならNone）。
    let private storageOverride (schema: TableSchema) =
        if schema.Storage = Keyspace.table schema.Name then
            None
        else
            Some schema.Storage

    /// TableSchemaを永続化形にする（外部キーなし）。
    let private toTableDefinition (schema: TableSchema) =
        {
            Name = schema.Name
            Columns = schema.Columns
            PrimaryKeyColumns = TableSchema.primaryKeyColumns schema |> List.ofArray
            ForeignKeys = []
            StorageName = storageOverride schema
            Checks = []
        }

    /// TableSchemaと外部キー定義から永続化形を作る。
    let toTableDefinitionWithForeignKeys (schema: TableSchema) (foreignKeys: ForeignKeyDefinition list) =
        { toTableDefinition schema with
            ForeignKeys = foreignKeys
        }

    /// 1つの子テーブル定義から、指定親を参照する外部キーを取り出す。
    let private foreignKeysReferencing (table: string) (t: TableDefinition) =
        t.ForeignKeys
        |> List.filter (fun fk -> SqlName.equal fk.ParentTable table)
        |> List.map (fun fk -> t, fk)

    /// このテーブルを参照している外部キー（親側）を、子テーブルの定義と対にして返す。
    let referencingForeignKeys (table: string) (catalog: Catalog) =
        catalog.Tables |> List.collect (foreignKeysReferencing table)

    /// 主キー列名を列位置へ変換する。
    [<TailCall>]
    let rec private primaryKeyIndices (t: TableDefinition) (acc: int list) =
        function
        | [] -> ret (List.rev acc)
        | name :: rest ->
            match t.Columns |> List.tryFindIndex (fun c -> SqlName.equal c.Name name) with
            | Some i -> primaryKeyIndices t (i :: acc) rest
            | None -> sprintf "テーブル%sに主キー列%sがありません" t.Name name |> DbError.name |> err

    /// 主キー位置からTableSchemaを組み立てる。
    let private tableSchemaOf (t: TableDefinition) (idx: int list) =
        {
            Name = t.Name
            Storage = tableStorage t
            Columns = t.Columns
            PrimaryKey = idx |> List.sort
            Indexes = []
        }

    /// 永続化形をTableSchemaに戻す。
    let toTableSchema (t: TableDefinition) =
        primaryKeyIndices t [] t.PrimaryKeyColumns |> Result.map (tableSchemaOf t)

    /// 永続化形をIndexSchemaに戻す。
    let toIndexSchema (i: IndexDefinition) =
        {
            Name = i.IndexName
            Storage = indexStorage i
            Columns = i.Columns
            Unique = i.Unique
        }

    /// UNIQUE制約が自動作成する索引の名前。
    let implicitIndexName (table: string) (ordinal: int) =
        sprintf "%s%s_%d" ImplicitIndexPrefix table ordinal

    /// ユーザーが作成・削除できない予約索引名か。
    /// 暗黙のUNIQUE索引をDROPして制約を消せないようにする。
    let isReservedIndexName (name: string) =
        name.StartsWith(ImplicitIndexPrefix, System.StringComparison.OrdinalIgnoreCase)

    /// カタログにある索引を実行用のIndexSchemaに変換する。
    let indexSchemasOf (table: string) (catalog: Catalog) =
        indexesOf table catalog |> List.map toIndexSchema
