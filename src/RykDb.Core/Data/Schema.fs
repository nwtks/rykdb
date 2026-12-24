// ===========================================================================
// Schema — 出力スキーマと射影。
// 依存: DbError / Expr / SqlName
// ===========================================================================

namespace RykDb.Core

/// 出力の1列。
type internal OutputColumn =
    {
        /// 表示名（別名があればそれ、無ければ列名）
        Name: string
        /// 修飾名（`t.id`）。修飾子付き参照の解決に使う。
        Qualifier: string option
        /// 型（式から導出できない場合はNone）
        DataType: DataType option
    }

    member this.Display =
        match this.Qualifier with
        | Some q -> sprintf "%s.%s" q this.Name
        | None -> this.Name

module internal OutputColumn =
    /// テーブルの1列から作る（修飾名はテーブル名か別名）。
    let ofTableColumn (table: string) (col: ColumnDefinition) =
        {
            Name = col.Name
            Qualifier = Some table
            DataType = Some col.DataType
        }

/// 演算子の出力スキーマ。
/// 列の解決と結果表示に使う。
type internal Schema =
    {
        Columns: OutputColumn array
        /// 参照可能なテーブル名（修飾子解決の候補）
        Tables: string list
    }

module internal Schema =
    /// 列のないスキーマ。
    let Empty = { Columns = [||]; Tables = [] }

    /// 横連結（JOIN用）。
    let concat (schema: Schema) (other: Schema) =
        if Array.isEmpty schema.Columns then
            if List.isEmpty schema.Tables then
                other
            else
                { other with
                    Tables = schema.Tables @ other.Tables
                }
        elif Array.isEmpty other.Columns then
            { schema with
                Tables = schema.Tables @ other.Tables
            }
        else
            {
                Columns = Array.append schema.Columns other.Columns
                Tables = schema.Tables @ other.Tables
            }

    /// スキーマ列を左から連結する（FROM / JOINの出力スキーマ組み立て）。
    let concatAll = List.fold concat Empty

    /// `*` / `t.*` が表す出力列を展開する。
    /// どちらもなければNone。
    /// <remarks>
    /// ヘッダ行（projectColumns）と射影の式（OpsProject.project）が同じ列を共有する。
    /// どちらかが先に変わると `SELECT *` の列数とヘッダがずれる（実際にずれた）。
    /// Exprは `[<NoComparison>]` なので「どちらのstarだったか」は別のフラグで返す
    /// （qualified = `t.*` ならtrue）。
    /// </remarks>
    let expandStar (e: Expr) (schema: Schema) =
        match e with
        | Expr.Star -> Some(false, schema.Columns |> Array.toList)
        | Expr.QualifiedStar q ->
            Some(
                true,
                schema.Columns
                |> Array.filter (fun (c: OutputColumn) -> SqlName.equal (defaultArg c.Qualifier "") q)
                |> Array.toList
            )
        | _ -> None

    /// 指定した修飾子（テーブル名・別名）の列が1つ以上あるか。
    /// 存在しない `t.*` を0列の成功にしないための検証に使う。
    let hasQualifier (qualifier: string) (schema: Schema) =
        schema.Columns
        |> Array.exists (fun c ->
            match c.Qualifier with
            | Some q -> SqlName.equal q qualifier
            | None -> false)

    /// 式を「列の直接参照」に読み替える。
    /// Columnはそのまま。修飾子なしの裸の名前（Name）も列として扱う
    /// （パーサがWHERE / ORDER BYの裸の名前をNameにするため）。
    /// 集約呼び出しや式は列ではないのでNone。
    let tryAsColumnRef =
        function
        | Expr.Column c -> Some c
        | Expr.Name n -> Some { Qualifier = None; Name = n }
        | _ -> None

    /// テーブルの全列を並べる。
    let ofTable (table: string) (alias: string option) (schema: TableSchema) =
        let name = defaultArg alias table

        let cols =
            schema.Columns
            |> List.map (fun c -> OutputColumn.ofTableColumn name c)
            |> List.toArray

        { Columns = cols; Tables = [ name ] }

    /// 出力列が列参照に一致するか。
    let private columnMatchesRef (r: ColumnRef) (c: OutputColumn) =
        match r.Qualifier with
        | Some q ->
            SqlName.equal c.Display r.Display
            || match c.Qualifier with
               | Some cq -> SqlName.equal cq q && SqlName.equal c.Name r.Name
               | None -> false
        | None -> SqlName.equal c.Name r.Name

    /// 一致する列位置を昇順に集める。
    [<TailCall>]
    let rec private resolveCollect (i: int) (acc: int list) (r: ColumnRef) (schema: Schema) =
        if i >= schema.Columns.Length then
            List.rev acc
        elif columnMatchesRef r schema.Columns.[i] then
            resolveCollect (i + 1) (i :: acc) r schema
        else
            resolveCollect (i + 1) acc r schema

    /// 列参照を解決する。見つからなければエラー、曖昧ならエラー。
    /// 大文字小文字を区別しない（`SqlName.equal` と同じ規則）。
    /// 行ごとに呼ばれるので、文字列の小文字化や一時配列を作らない。
    let resolve (r: ColumnRef) (schema: Schema) =
        match resolveCollect 0 [] r schema with
        | [ i ] -> ret i
        | [] ->
            sprintf
                "列 '%s' が存在しません（使える列: %s）"
                r.Display
                (if schema.Columns.Length = 0 then
                     "(なし)"
                 else
                     schema.Columns |> Array.map (fun c -> c.Display) |> String.concat ", ")
            |> DbError.name
            |> err
        | many ->
            sprintf "列 '%s' が曖昧です（該当: %s）" r.Display (many |> List.map string |> String.concat ", ")
            |> DbError.name
            |> err

/// SELECTの射影（出力式とヘッダ）を1回の展開でまとめたもの。
/// `OpsProject.project`（行の値）と `Plan` のヘッダが同じ展開用スキーマ（論理 = FROM順）を共有し、
/// 「ヘッダの列数と行の幅がずれる」不変条件違反を防ぐ。
/// 行の評価は実レイアウトで行うため、`OpsProject.project` は展開用と評価用のスキーマを別に受け取る。
type internal SelectProjection =
    {
        SelectItems: SelectItem list
        /// `*` / `t.*` を展開した後の出力式（出力列と同じ順・同じ数）。
        Expressions: Expr list
        /// 結果表示用のヘッダ（`SELECT id` → `id`）。
        DisplayHeader: OutputColumn array
        /// 参照用のヘッダ（`SELECT t.id` → `id`）。派生テーブル用。
        ReferenceHeader: OutputColumn array
    }

module internal SelectProjection =
    /// 射影項目を展開した列参照の式にする。
    let private expressionsOf (schema: Schema) (items: SelectItem list) =
        items
        |> List.collect (fun item ->
            match Schema.expandStar item.Expression schema with
            | Some(_, columns) ->
                columns
                |> List.map (fun c ->
                    Expr.Column
                        {
                            Qualifier = c.Qualifier
                            Name = c.Name
                        })
            | None -> [ item.Expression ])

    /// 式が直接参照する出力列を返す。
    let private referencedColumn (schema: Schema) (e: Expr) =
        Schema.tryAsColumnRef e
        |> Option.bind (fun c ->
            match Schema.resolve c schema with
            | Ok i -> Some schema.Columns.[i]
            | Error _ -> None)

    /// 射影後の列1つを作る（型は直接参照からだけ引き継ぐ）。
    let private projectedColumn (schema: Schema) (name: string) (e: Expr) =
        {
            Name = name
            Qualifier = None
            DataType = referencedColumn schema e |> Option.bind _.DataType
        }

    /// 別名の無い射影式から出力列1つを作る（参照用ヘッダでは直接参照の列名を残す）。
    let private projectedColumnOfExpr (useDisplayName: bool) (schema: Schema) (e: Expr) =
        let referenced = if useDisplayName then None else referencedColumn schema e

        match referenced with
        | Some c ->
            {
                Name = c.Name
                Qualifier = None
                DataType = c.DataType
            }
        | None -> projectedColumn schema (Expr.toDisplayString e) e

    /// 射影項目1つから出力列を展開する。
    let private projectedColumnsOfItem (useDisplayName: bool) (schema: Schema) (item: SelectItem) =
        match Schema.expandStar item.Expression schema with
        | Some(qualified, columns) ->
            columns
            |> List.map (fun c ->
                {
                    Name = if qualified then c.Display else c.Name
                    Qualifier = None
                    DataType = c.DataType
                })
        | None ->
            match item.Alias with
            | Some a -> [ projectedColumn schema a item.Expression ]
            | None -> [ projectedColumnOfExpr useDisplayName schema item.Expression ]

    /// 射影後の列（名前・修飾子・型）を作る。
    /// `SELECT *` は入力の列名をそのまま、`t.*` は修飾つきの表示名にする（元の挙動）。
    /// `SELECT id` は式を表示し、別名があればそれを使う。
    /// <remarks>
    /// 入力スキーマのヘッダをそのまま返すと `SELECT id` が `people.id` になるので、
    /// 射影後の名前を組み立て直す必要がある。
    /// 型は「直接の列参照」だけ引き継ぐ（式の型推論はしない）。
    /// 派生テーブル（FROMのサブクエリ）の列型がNoneだとハッシュ結合のキーにできないため、
    /// `SELECT id, v AS x FROM t` や `SELECT *` のような形では型を残す。
    /// </remarks>
    let private projectedColumns (useDisplayName: bool) (schema: Schema) =
        function
        | [] -> schema.Columns
        | items ->
            items
            |> List.collect (projectedColumnsOfItem useDisplayName schema)
            |> List.toArray

    /// 射影を組み立てる。
    /// 空の `items` は「入力スキーマをそのまま出力」を表す。
    let create (schema: Schema) (items: SelectItem list) =
        {
            SelectItems = items
            Expressions = expressionsOf schema items
            DisplayHeader = projectedColumns true schema items
            ReferenceHeader = projectedColumns false schema items
        }
