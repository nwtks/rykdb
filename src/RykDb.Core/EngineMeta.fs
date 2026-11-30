// ===========================================================================
// EngineMeta — SHOW / DESCRIBE の読み取り専用メタデータ。
// ===========================================================================

namespace RykDb.Core

module internal EngineMeta =
    /// 列の SQL 型名。
    let private typeOf (col: ColumnDefinition) = DataType.toSqlName col.DataType

    /// 列レベルの REFERENCES を `表(列, ...)` または `表` にする。
    let private referencesColumnOf (r: ForeignKeyRef) =
        match r.ParentColumns with
        | Some cols -> sprintf "%s(%s)" r.ParentTable (System.String.Join(", ", cols))
        | None -> r.ParentTable

    /// テーブルレベルの外部キーの参照先を `表(列, ...)` にする。
    let private referencesOf (fk: ForeignKeyDefinition) =
        sprintf "%s(%s)" fk.ParentTable (System.String.Join(", ", fk.ParentColumns))

    /// 列定義 1行分の SQL を組み立てる。
    let private columnSql (defn: TableDefinition) (col: ColumnDefinition) =
        let isCompositePk = defn.PrimaryKeyColumns.Length > 1

        let parts =
            [
                col.Name
                typeOf col
                if col.Constraint.NotNull && not col.Constraint.PrimaryKey then
                    "NOT NULL"
                if col.Constraint.PrimaryKey && not isCompositePk then
                    "PRIMARY KEY"
                if col.Constraint.Unique then
                    "UNIQUE"
                match col.Constraint.Default with
                | Some d -> "DEFAULT " + Expr.toPersistentString d
                | None -> ()
                match col.Constraint.References with
                | Some r -> "REFERENCES " + referencesColumnOf r
                | None -> ()
            ]

        "  " + System.String.Join(" ", parts)

    /// テーブルレベルの制約（複合主キー・テーブル UNIQUE・外部キー）の SQL。
    let private tableConstraintSql (catalog: Catalog) (defn: TableDefinition) =
        let compositePk =
            if defn.PrimaryKeyColumns.Length > 1 then
                [
                    sprintf "  PRIMARY KEY (%s)" (System.String.Join(", ", defn.PrimaryKeyColumns))
                ]
            else
                []

        let tableUnique =
            Catalog.indexesOf defn.Name catalog
            |> List.filter (fun idx -> Catalog.isReservedIndexName idx.IndexName)
            |> List.filter (fun idx ->
                match idx.Columns with
                | [ single ] ->
                    defn.Columns
                    |> List.exists (fun col -> SqlName.equal col.Name single && col.Constraint.Unique)
                    |> not
                | _ -> true)
            |> List.map (fun idx -> sprintf "  UNIQUE (%s)" (System.String.Join(", ", idx.Columns)))

        let foreignKeys =
            defn.ForeignKeys
            |> List.map (fun fk ->
                sprintf "  FOREIGN KEY (%s) REFERENCES %s" (System.String.Join(", ", fk.Columns)) (referencesOf fk))

        compositePk @ tableUnique @ foreignKeys

    /// `SHOW CREATE TABLE` の 1行分（再実行できる DDL 文字列）。
    let createTableSql (catalog: Catalog) (defn: TableDefinition) =
        let lines =
            (defn.Columns |> List.map (columnSql defn)) @ tableConstraintSql catalog defn

        sprintf "CREATE TABLE %s (\n%s\n)" defn.Name (System.String.Join(",\n", lines))

    /// テーブル一覧。
    let showTables (catalog: Catalog) =
        let rows =
            catalog.Tables
            |> List.map _.Name
            |> List.sortWith (fun a b -> System.String.Compare(a, b, System.StringComparison.OrdinalIgnoreCase))
            |> List.map (fun name -> [| SqlValue.Text name |])

        StatementResult.OfRows(0, [| "table" |], rows |> Array.ofList)

    /// テーブルの索引一覧。
    let showIndexes (catalog: Catalog) (table: string) =
        match Catalog.findTable table catalog with
        | None -> err (sprintf "テーブル %s が存在しません" table |> DbError.notFound)
        | Some _ ->
            let rows =
                Catalog.indexesOf table catalog
                |> List.sortWith (fun a b ->
                    System.String.Compare(a.IndexName, b.IndexName, System.StringComparison.OrdinalIgnoreCase))
                |> List.map (fun idx ->
                    [|
                        SqlValue.Text idx.IndexName
                        SqlValue.ofBool idx.Unique
                        SqlValue.Text(System.String.Join(", ", idx.Columns))
                    |])

            StatementResult.OfRows(0, [| "index"; "unique"; "columns" |], rows |> Array.ofList)

    /// テーブルの列定義。
    let describe (catalog: Catalog) (table: string) =
        match Catalog.findTable table catalog with
        | None -> err (sprintf "テーブル %s が存在しません" table |> DbError.notFound)
        | Some defn ->
            let isPk (col: ColumnDefinition) =
                defn.PrimaryKeyColumns |> List.exists (fun name -> SqlName.equal name col.Name)

            let rows =
                defn.Columns
                |> List.map (fun col ->
                    [|
                        SqlValue.Text col.Name
                        SqlValue.Text(typeOf col)
                        SqlValue.ofBool (not col.Constraint.NotNull)
                        SqlValue.ofBool (isPk col)
                        SqlValue.ofBool col.Constraint.Unique
                        match col.Constraint.Default with
                        | Some d -> SqlValue.Text(Expr.toPersistentString d)
                        | None -> SqlValue.Null
                    |])

            StatementResult.OfRows(
                0,
                [| "column"; "type"; "nullable"; "primary_key"; "unique"; "default" |],
                rows |> Array.ofList
            )

    /// `SHOW CREATE TABLE` の DDL 文字列。
    let showCreateTable (catalog: Catalog) (table: string) =
        match Catalog.findTable table catalog with
        | None -> err (sprintf "テーブル %s が存在しません" table |> DbError.notFound)
        | Some defn ->
            let rows =
                [| [| SqlValue.Text defn.Name; SqlValue.Text(createTableSql catalog defn) |] |]

            StatementResult.OfRows(0, [| "table"; "create" |], rows)
