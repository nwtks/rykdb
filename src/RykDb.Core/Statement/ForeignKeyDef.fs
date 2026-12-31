// ===========================================================================
// ForeignKeyDef — CREATE TABLEの外部キー定義の検証と保存形への解決。
// 依存: Catalog / DataType / DbError / ForeignKeyShared / SqlName / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal ForeignKeyDef =
    /// 外部キー列が空でないことを検証する。
    let private checkForeignKeyColumnsNotEmpty (columns: string list) =
        if List.isEmpty columns then
            DbError.constraintViolation "FOREIGN KEYの列が空です" |> err
        else
            OkUnit

    /// 外部キー列に重複がないことを検証する。
    let private checkForeignKeyColumnsUnique (columns: string list) =
        match SqlName.duplicate columns with
        | Some name -> sprintf "FOREIGN KEYの列%sが重複しています" name |> DbError.name |> err
        | None -> OkUnit

    /// 子の外部キー列の指定（空・重複）を検証する。
    let private checkForeignKeyColumns (columns: string list) =
        result {
            do! checkForeignKeyColumnsNotEmpty columns
            return! checkForeignKeyColumnsUnique columns
        }

    /// 列名1つを列定義へ解決する。
    let private columnOf (columns: ColumnDefinition list) (name: string) =
        match columns |> List.tryFind (fun col -> SqlName.equal col.Name name) with
        | Some col -> ret col
        | None -> sprintf "列%sが定義されていません" name |> DbError.name |> err

    /// 列名のリストを列定義へ解決する（上から順）。
    let private columnsOf (columns: ColumnDefinition list) (names: string list) =
        names |> List.map (columnOf columns) |> all

    /// 参照先テーブルのスキーマを解決する。
    /// 自テーブルならそのまま。
    let private resolveParentSchema (catalog: Catalog) (schema: TableSchema) (r: ForeignKeyRef) =
        if SqlName.equal r.ParentTable schema.Name then
            ret schema
        else
            match Catalog.findTable r.ParentTable catalog with
            | Some defn -> Catalog.toTableSchema defn
            | None -> sprintf "参照先テーブル%sが存在しません" r.ParentTable |> DbError.name |> err

    /// 参照先の列が主キーと同順でないときのエラー。
    let private parentKeyMismatchOf (parent: TableSchema) (names: string list) (parentKey: string list) =
        sprintf
            "参照先の列（%s）はテーブル%sの主キー（%s）と同順で指定してください"
            (System.String.Join(", ", names))
            parent.Name
            (System.String.Join(", ", parentKey))
        |> DbError.constraintViolation

    /// 参照先の列名を解決する。
    /// 省略時は親の主キー。指定時も主キーと同順を要求。
    let private resolveParentKey (parent: TableSchema) (r: ForeignKeyRef) =
        let parentKey = ForeignKeyShared.primaryKeyNames parent

        match r.ParentColumns with
        | Some names when ForeignKeyShared.sameNames names parentKey -> ret parentKey
        | Some names -> parentKeyMismatchOf parent names parentKey |> err
        | None -> ret parentKey

    /// 子の列数と参照先の主キー列数の一致を検証する。
    let private checkForeignKeyArity (columns: string list) (resolvedKey: string list) =
        if columns.Length = resolvedKey.Length then
            OkUnit
        else
            sprintf "FOREIGN KEYの列数(%d)と参照先の主キー列数(%d)が一致しません" columns.Length resolvedKey.Length
            |> DbError.constraintViolation
            |> err

    /// 子と親の列型1組を検証する。
    let private checkForeignKeyTypeOne (parentName: string) (childCol: ColumnDefinition) (parentCol: ColumnDefinition) =
        if childCol.DataType = parentCol.DataType then
            OkUnit
        else
            sprintf
                "外部キーの列%sの型%sが参照先%s.%sの型%sと一致しません"
                childCol.Name
                (DataType.toSqlName childCol.DataType)
                parentName
                parentCol.Name
                (DataType.toSqlName parentCol.DataType)
            |> DbError.typeError
            |> err

    /// 子と親の列型の一致を検証する。
    let private checkForeignKeyTypes
        (parentName: string)
        (childColumns: ColumnDefinition list)
        (parentColumns: ColumnDefinition list)
        =
        result {
            let! _ =
                List.zip childColumns parentColumns
                |> List.map (fun (childCol, parentCol) -> checkForeignKeyTypeOne parentName childCol parentCol)
                |> all

            return ()
        }

    /// 検証済みの値から保存形の外部キー定義を作る。
    let private foreignKeyDefinitionOf (columns: string list) (r: ForeignKeyRef) (resolvedKey: string list) =
        {
            Columns = columns
            ParentTable = r.ParentTable
            ParentColumns = resolvedKey
            OnDelete = r.OnDelete
            OnUpdate = r.OnUpdate
        }

    /// 1つの外部キー定義を検証して保存形へ解決する。
    let private resolveOne
        (catalog: Catalog)
        (schema: TableSchema)
        (c: CreateTable)
        (columns: string list, r: ForeignKeyRef)
        =
        result {
            do! checkForeignKeyColumns columns
            let! childColumns = columnsOf c.Columns columns
            let! parent = resolveParentSchema catalog schema r
            let! resolvedKey = resolveParentKey parent r
            do! checkForeignKeyArity columns resolvedKey
            let! parentColumns = columnsOf parent.Columns resolvedKey
            do! checkForeignKeyTypes parent.Name childColumns parentColumns
            return foreignKeyDefinitionOf columns r resolvedKey
        }

    /// 列についてのREFERENCESを集める。
    let private columnForeignKeysOf (c: CreateTable) =
        c.Columns
        |> List.choose (fun col -> col.Constraint.References |> Option.map (fun r -> [ col.Name ], r))

    /// テーブル制約のFOREIGN KEYを集める。
    let private tableForeignKeysOf (c: CreateTable) =
        c.Constraints
        |> List.choose (function
            | TableConstraint.ForeignKey(columns, r) -> Some(columns, r)
            | _ -> None)

    /// `CREATE TABLE` の外部キーを検証し、カタログへ保存する形にする。
    /// 参照先の列は省略時には親の主キーへ解決し、指定時も主キーと同順であることを要求する。
    let resolveCreatedTable (catalog: Catalog) (schema: TableSchema) (c: CreateTable) =
        columnForeignKeysOf c @ tableForeignKeysOf c
        |> List.map (resolveOne catalog schema c)
        |> all
