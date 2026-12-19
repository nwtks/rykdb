// ===========================================================================
// TableSchema — テーブル・列・索引・制約のスキーマ定義。
// 依存: DataType / DbError / Keyspace / SqlName / SqlValue
// ===========================================================================

namespace RykDb.Core

/// 索引の定義。
type internal IndexSchema =
    {
        Name: string
        /// 物理keyspace名（RENAME後も変わらない）。
        Storage: string
        /// 索引を張る列
        Columns: string list
        /// 値が一意か（非UNIQUEならfalse）
        Unique: bool
    }

/// テーブルのスキーマ。
type internal TableSchema =
    {
        Name: string
        /// 物理keyspace名（RENAME後も変わらない）。
        Storage: string
        /// 列の定義（順序は行の並びと一致する）
        Columns: ColumnDefinition list
        /// 主キーになる列のインデックス（Columns内の位置）
        PrimaryKey: int list
        /// この表の索引
        Indexes: IndexSchema list
    }

module internal TableSchema =
    /// 列名の重複を検証する（SQLの識別子は大文字小文字を区別しない）。
    let private validateColumnNames (columns: ColumnDefinition list) =
        match columns |> List.map _.Name |> SqlName.duplicate with
        | Some name -> err (DbError.name (sprintf "列%sが重複しています" name))
        | None -> ret ()

    /// PRIMARY KEYの定義を1つだけ取り出す。
    /// 列レベルとテーブルレベルの両方、複数のテーブル制約はエラーにする。
    let private primaryKeyNames (c: CreateTable) =
        let tableConstraints =
            c.Constraints
            |> List.choose (fun tc ->
                match tc with
                | TableConstraint.PrimaryKeyColumns cols -> Some cols
                | _ -> None)

        let columnNames =
            c.Columns |> List.filter _.Constraint.PrimaryKey |> List.map _.Name

        match tableConstraints, columnNames with
        | [], [] -> err (sprintf "テーブル%sに主キーがありません" c.Name |> DbError.constraintViolation)
        | [ cols ], [] when cols.IsEmpty -> err (sprintf "テーブル%sの主キー列が空です" c.Name |> DbError.constraintViolation)
        | [ cols ], [] -> ret cols
        | [], [ name ] -> ret [ name ]
        | [], _ -> err (sprintf "テーブル%sのPRIMARY KEYが複数の列に指定されています" c.Name |> DbError.constraintViolation)
        | _ :: _ :: _, _ -> err (sprintf "テーブル%sのPRIMARY KEYのテーブル制約が複数あります" c.Name |> DbError.constraintViolation)
        | [ _ ], _ :: _ ->
            err (
                sprintf "テーブル%sのPRIMARY KEYが列とテーブルの両方に指定されています" c.Name
                |> DbError.constraintViolation
            )

    /// PRIMARY KEYの列が実在し、重複していないことを検証する。
    let private validatePrimaryKeyColumns (columns: ColumnDefinition list) (names: string list) =
        match SqlName.duplicate names with
        | Some name -> err (DbError.name (sprintf "PRIMARY KEYの列%sが重複しています" name))
        | None ->
            names
            |> List.map (fun name ->
                match columns |> List.tryFindIndex (fun col -> SqlName.equal col.Name name) with
                | Some _ -> ret ()
                | None -> err (DbError.name (sprintf "主キー列%sが定義されていません" name)))
            |> all
            |> Result.map ignore

    /// テーブルレベルのUNIQUE制約の列が実在し、重複していないことを検証する。
    let private validateUniqueColumns (columns: ColumnDefinition list) (names: string list) =
        if List.isEmpty names then
            err (DbError.constraintViolation "UNIQUE制約の列が空です")
        else
            match SqlName.duplicate names with
            | Some name -> err (DbError.name (sprintf "UNIQUE制約の列%sが重複しています" name))
            | None ->
                names
                |> List.map (fun name ->
                    match columns |> List.tryFindIndex (fun col -> SqlName.equal col.Name name) with
                    | Some _ -> ret ()
                    | None -> err (DbError.name (sprintf "UNIQUE制約の列%sが定義されていません" name)))
                |> all
                |> Result.map ignore

    /// 主キー列にNOT NULLとPRIMARY KEYを立てる。
    /// テーブルレベルのPRIMARY KEYでも列定義を自己完結させる。
    let private markPrimaryKeyColumns (pkNames: string list) (columns: ColumnDefinition list) =
        columns
        |> List.map (fun col ->
            if pkNames |> List.exists (fun name -> SqlName.equal name col.Name) then
                { col with
                    Constraint =
                        { col.Constraint with
                            NotNull = true
                            PrimaryKey = true
                        }
                }
            else
                col)

    /// CreateTableのASTからスキーマを作る。
    let ofCreateTable (c: CreateTable) =
        result {
            do!
                if c.Columns.IsEmpty then
                    err (sprintf "テーブル%sに列がありません" c.Name |> DbError.constraintViolation)
                else
                    ret ()

            do! validateColumnNames c.Columns
            let! pkNames = primaryKeyNames c
            do! validatePrimaryKeyColumns c.Columns pkNames

            let! () =
                c.Constraints
                |> List.choose (fun tc ->
                    match tc with
                    | TableConstraint.UniqueColumns cols -> Some cols
                    | _ -> None)
                |> List.map (validateUniqueColumns c.Columns)
                |> all
                |> Result.map ignore

            let! pk =
                pkNames
                |> List.map (fun name ->
                    match c.Columns |> List.tryFindIndex (fun col -> SqlName.equal col.Name name) with
                    | Some i -> ret i
                    | None -> err (sprintf "主キー列%sが定義されていません" name |> DbError.name))
                |> all
                |> Result.map List.sort

            return
                {
                    Name = c.Name
                    Storage = Keyspace.table c.Name
                    Columns = markPrimaryKeyColumns pkNames c.Columns
                    PrimaryKey = pk
                    Indexes = []

                }
        }

    /// NOT NULL制約と型を検証する。
    let validateRow (schema: TableSchema) (row: Row) =
        if row.Length <> schema.Columns.Length then
            err (
                sprintf "テーブル%sは%d列ですが%d個の値が渡されました" schema.Name schema.Columns.Length row.Length
                |> DbError.constraintViolation
            )
        else
            schema.Columns
            |> List.mapi (fun i col -> i, col)
            |> foldOk
                (fun () (i, col) ->
                    let isPrimaryKey = schema.PrimaryKey |> List.contains i

                    if row.[i] = SqlValue.Null && (col.Constraint.NotNull || isPrimaryKey) then
                        err (
                            sprintf "NOT NULL制約に違反: %s.%s" schema.Name col.Name
                            |> DbError.constraintViolation
                        )
                    else
                        ret ())
                ()

    /// DECIMAL(p, s) の引数を検証する。
    /// p は 1..28（.NET decimal の精度）、s は 0..p。
    let validateTypeArguments (col: ColumnDefinition) =
        if col.DataType <> DataType.Decimal then
            if col.TypeArguments.IsEmpty then
                ret ()
            else
                sprintf "%s以外に型引数は指定できません" (DataType.toSqlName col.DataType)
                |> DbError.constraintViolation
                |> err
        else
            match col.TypeArguments with
            | [] -> ret ()
            | [ ("n", p); ("n", s) ] ->
                if p < 1 || p > 28 then
                    sprintf "列%sのDECIMALの精度は1から28で指定してください" col.Name
                    |> DbError.constraintViolation
                    |> err
                elif s < 0 || s > p then
                    sprintf "列%sのDECIMALの位取りは0から精度の範囲で指定してください" col.Name
                    |> DbError.constraintViolation
                    |> err
                else
                    ret ()
            | _ ->
                sprintf "列%sのDECIMALの型引数は(精度, 位取り)で指定してください" col.Name
                |> DbError.constraintViolation
                |> err

    /// 値が列の型引数（DECIMAL(p,s)）に収まるか検査する。
    /// 丸めは行わず、収まらない場合はConstraintViolation。
    let checkTypeArguments (col: ColumnDefinition) (value: SqlValue) =
        match col.DataType, col.TypeArguments, value with
        | DataType.Decimal, [ "n", p; "n", s ], SqlValue.Decimal d ->
            let bits = System.Decimal.GetBits d
            let scale = bits.[3] >>> 16 &&& 0x7F

            if scale > s then
                sprintf "列%sの値はDECIMAL(%d, %d)に収まりません" col.Name p s
                |> DbError.constraintViolation
                |> err
            else
                let scaled = System.Decimal.Round(System.Decimal.Abs d, s)
                let limit = pown 10M (p - s)

                if scaled >= limit then
                    sprintf "列%sの値はDECIMAL(%d, %d)に収まりません" col.Name p s
                    |> DbError.constraintViolation
                    |> err
                else
                    ret ()
        | _ -> ret ()

    /// 主キー部分だけ取り出す。
    let primaryKeyOf (schema: TableSchema) (row: Row) =
        schema.PrimaryKey |> List.map (fun i -> row.[i]) |> List.toArray

    /// 主キー列名。
    let primaryKeyColumns (schema: TableSchema) =
        schema.PrimaryKey |> List.map (fun i -> schema.Columns.[i].Name) |> List.toArray

    /// 列名 → 位置。
    /// SQLの識別子は大文字小文字を区別しないので、ここで正規化する。
    let indexOf (schema: TableSchema) (column: string) =
        schema.Columns |> List.tryFindIndex (fun c -> SqlName.equal c.Name column)

    /// 列名 → 位置（見つからなければエラー）。
    let requireIndexOf (schema: TableSchema) (column: string) =
        match indexOf schema column with
        | Some i -> ret i
        | None -> err (sprintf "テーブル%sに列%sがありません" schema.Name column |> DbError.name)
