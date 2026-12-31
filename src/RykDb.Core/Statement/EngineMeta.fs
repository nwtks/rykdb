// ===========================================================================
// EngineMeta — SHOW / DESCRIBEの読み取り専用メタデータ。
// 依存: Catalog / DataType / DbError / Expr / SqlName / SqlValue / StatementResult
// ===========================================================================

namespace RykDb.Core

module internal EngineMeta =
    /// テーブル一覧。
    let showTables (catalog: Catalog) =
        catalog.Tables
        |> List.map _.Name
        |> List.sortWith (fun a b -> System.String.Compare(a, b, System.StringComparison.OrdinalIgnoreCase))
        |> List.map (fun name -> [| SqlValue.Text name |])
        |> Array.ofList
        |> StatementResult.ofRows 0 [| "table" |]

    /// テーブルの索引一覧。
    let showIndexes (table: string) (catalog: Catalog) =
        match Catalog.findTable table catalog with
        | Some _ ->
            Catalog.indexesOf table catalog
            |> List.sortWith (fun a b ->
                System.String.Compare(a.IndexName, b.IndexName, System.StringComparison.OrdinalIgnoreCase))
            |> List.map (fun idx ->
                [|
                    SqlValue.Text idx.IndexName
                    SqlValue.ofBool idx.Unique
                    SqlValue.Text(System.String.Join(", ", idx.Columns))
                |])
            |> Array.ofList
            |> StatementResult.ofRows 0 [| "index"; "unique"; "columns" |]
        | None -> sprintf "テーブル%sが存在しません" table |> DbError.notFound |> err

    /// `SHOW STATUS` の結果（name / value の2列）。
    let showStatus (rows: Row array) =
        StatementResult.ofRows 0 [| "name"; "value" |] rows

    /// 列のSQL型名。
    let private typeOf (col: ColumnDefinition) = DataType.toSqlName col.DataType

    let private isPk (defn: TableDefinition) (col: ColumnDefinition) =
        defn.PrimaryKeyColumns |> List.exists (SqlName.equal col.Name)

    /// テーブルの列定義。
    let describe (table: string) (catalog: Catalog) =
        match Catalog.findTable table catalog with
        | Some defn ->
            defn.Columns
            |> List.map (fun col ->
                [|
                    SqlValue.Text col.Name
                    SqlValue.Text(typeOf col)
                    SqlValue.ofBool (not col.Constraint.NotNull)
                    SqlValue.ofBool (isPk defn col)
                    SqlValue.ofBool col.Constraint.Unique
                    match col.Constraint.Default with
                    | Some d -> SqlValue.Text(Expr.toPersistentString d)
                    | None -> SqlValue.Null
                |])
            |> Array.ofList
            |> StatementResult.ofRows 0 [| "column"; "type"; "nullable"; "primary_key"; "unique"; "default" |]
        | None -> sprintf "テーブル%sが存在しません" table |> DbError.notFound |> err

    /// 列のSQL型名（DECIMAL(p, s)の型引数を含む）。
    let private typeSql (col: ColumnDefinition) =
        match col.TypeArguments with
        | [] -> typeOf col
        | args ->
            let values = args |> List.map (fun (_, n) -> string n)
            sprintf "%s(%s)" (typeOf col) (System.String.Join(", ", values))

    /// 参照アクションのSQL断片（既定のNO ACTIONは省略）。
    let private referentialActionSql (event: string) =
        function
        | ReferentialAction.NoAction -> ""
        | ReferentialAction.Restrict -> sprintf " ON %s RESTRICT" event
        | ReferentialAction.Cascade -> sprintf " ON %s CASCADE" event
        | ReferentialAction.SetNull -> sprintf " ON %s SET NULL" event

    /// ON DELETE / ON UPDATEの参照アクションをSQLにする。
    let private referenceActionsSql (onDelete: ReferentialAction) (onUpdate: ReferentialAction) =
        referentialActionSql "DELETE" onDelete + referentialActionSql "UPDATE" onUpdate

    /// 列レベルのREFERENCESを `表(列, ...)` または `表` にする。
    let private referencesColumnOf (r: ForeignKeyRef) =
        let target =
            match r.ParentColumns with
            | Some cols -> sprintf "%s(%s)" r.ParentTable (System.String.Join(", ", cols))
            | None -> r.ParentTable

        target + referenceActionsSql r.OnDelete r.OnUpdate

    /// 列定義1行分のSQLを組み立てる。
    let private columnSql (defn: TableDefinition) (col: ColumnDefinition) =
        let isCompositePk = defn.PrimaryKeyColumns.Length > 1

        let parts =
            [
                col.Name
                typeSql col
                if col.Constraint.NotNull && not col.Constraint.PrimaryKey then
                    "NOT NULL"
                if col.Constraint.PrimaryKey && not isCompositePk then
                    "PRIMARY KEY"
                match col.Constraint.Identity with
                | Some { Seed = 1L; Increment = 1L } -> "IDENTITY"
                | Some { Seed = seed; Increment = increment } -> sprintf "IDENTITY(%d, %d)" seed increment
                | None -> ()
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

    /// 列レベルのREFERENCESとして出力済みの外部キーか。
    let private isColumnReference (defn: TableDefinition) (fk: ForeignKeyDefinition) =
        match fk.Columns with
        | [ name ] ->
            defn.Columns
            |> List.exists (fun col ->
                SqlName.equal col.Name name
                && match col.Constraint.References with
                   | Some r -> SqlName.equal r.ParentTable fk.ParentTable
                   | None -> false)
        | _ -> false

    /// テーブルレベルの外部キーの参照先を `表(列, ...)` にする。
    let private referencesOf (fk: ForeignKeyDefinition) =
        sprintf "%s(%s)" fk.ParentTable (System.String.Join(", ", fk.ParentColumns))
        + referenceActionsSql fk.OnDelete fk.OnUpdate

    /// テーブルレベルの制約（複合主キー・テーブルUNIQUE・外部キー）のSQL。
    let private tableConstraintSql (defn: TableDefinition) (catalog: Catalog) =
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
            |> List.filter (fun fk -> not (isColumnReference defn fk))
            |> List.map (fun fk ->
                sprintf "  FOREIGN KEY (%s) REFERENCES %s" (System.String.Join(", ", fk.Columns)) (referencesOf fk))

        let checks =
            defn.Checks
            |> List.map (fun (name, expr) ->
                let body = sprintf "CHECK (%s)" (Expr.toPersistentString expr)

                match name with
                | Some n -> sprintf "  CONSTRAINT %s %s" n body
                | None -> "  " + body)

        compositePk @ tableUnique @ foreignKeys @ checks

    /// `SHOW CREATE TABLE` の1行分（再実行できるDDL文字列）。
    let private createTableSql (defn: TableDefinition) (catalog: Catalog) =
        let lines =
            (defn.Columns |> List.map (columnSql defn)) @ tableConstraintSql defn catalog

        sprintf "CREATE TABLE %s (\n%s\n)" defn.Name (System.String.Join(",\n", lines))

    /// `SHOW CREATE TABLE` のDDL文字列。
    let showCreateTable (table: string) (catalog: Catalog) =
        match Catalog.findTable table catalog with
        | Some defn ->
            [| [| SqlValue.Text defn.Name; SqlValue.Text(createTableSql defn catalog) |] |]
            |> StatementResult.ofRows 0 [| "table"; "create" |]
        | None -> sprintf "テーブル%sが存在しません" table |> DbError.notFound |> err
