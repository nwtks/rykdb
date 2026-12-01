// ===========================================================================
// EngineDdlShared — DDL 共通の検証・容量判定・物理名割当。
// ===========================================================================

namespace RykDb.Core

module internal EngineDdlShared =
    /// 既定値の式に、カタログへ保存できない非有限の REAL が含まれるか。
    /// 既定式は表示文字列で保存するため、`Infinity` / `NaN` へ表示される値は
    /// 再オープン後に式として読み戻せない（`CAST('NaN' AS REAL)` のような式は保存できる）。
    let internal hasNonFiniteRealDefault (col: ColumnDefinition) =
        match col.Constraint.Default with
        | None -> false
        | Some d ->
            Expr.fold
                (fun found node ->
                    found
                    || match node with
                       | Expr.Literal(Literal.Real f) -> not (System.Double.IsFinite f)
                       | Expr.Value(SqlValue.Real f) -> not (System.Double.IsFinite f)
                       | _ -> false)
                false
                d

    /// カタログへ保存できない（または再パースで意味が変わる）ノードを含むか。
    let internal hasNonPersistableDefaultNode (d: Expr) =
        Expr.fold
            (fun found node ->
                found
                || match node with
                   | Expr.Subquery _
                   | Expr.Exists _
                   | Expr.InSubquery _
                   | Expr.CorrelatedSubquery _
                   | Expr.InSet(_, _, _)
                   | Expr.Value _ -> true
                   | _ -> false)
            false
            d

    /// 既定値が永続化できることを確かめる。
    let internal validateDefaultPersistable (col: ColumnDefinition) =
        match col.Constraint.Default with
        | None -> ret ()
        | Some d ->
            if hasNonFiniteRealDefault col then
                sprintf "列 %s の DEFAULT に非有限の REAL は指定できません" col.Name
                |> DbError.constraintViolation
                |> err
            elif hasNonPersistableDefaultNode d then
                sprintf "列 %s の DEFAULT にサブクエリや実行時の値は指定できません" col.Name
                |> DbError.constraintViolation
                |> err
            else
                let text = Expr.toPersistentString d

                match Parser.parseExpression text with
                | Error e ->
                    sprintf "列 %s の DEFAULT を保存できません: %s" col.Name e.Message
                    |> DbError.constraintViolation
                    |> err
                | Ok reparsed ->
                    if Expr.toPersistentString reparsed = text then
                        ret ()
                    else
                        sprintf "列 %s の DEFAULT を保存できません（式が往復しません）" col.Name
                        |> DbError.constraintViolation
                        |> err

    /// 既定値を評価し、列型へ変換でき、NOT NULL を満たすことを確かめる。
    /// 評価結果は保存せず、実際の値は INSERT / ALTER の行埋めで再評価する。
    let internal validateDefaultValue (col: ColumnDefinition) =
        match col.Constraint.Default with
        | None -> ret ()
        | Some d ->
            result {
                let! value = Eval.eval Schema.Empty [||] d
                let! coerced = SqlValue.coerce col.DataType value

                do!
                    if col.Constraint.NotNull && SqlValue.isNull coerced then
                        err (DbError.constraintViolation (sprintf "NOT NULL 列 %s の DEFAULT が NULL です" col.Name))
                    else
                        ret ()

                return ()
            }

    /// 既定値の保存形と評価結果を検証する。
    let internal validateColumnDefault (col: ColumnDefinition) =
        validateDefaultPersistable col >>= fun () -> validateDefaultValue col

    /// ALTER の行書き換えが 1 transaction の上限を超える見込みか。
    /// 統計（ANALYZE）があるときだけ判定する。
    let internal alterEstimateExceedsLimit =
        function
        | Some s when s.RowCount > 0L && s.RowBytes > 0.0 ->
            float s.RowCount * s.RowBytes >= float Transaction.DefaultLimitBytes
        | _ -> false

    /// 物理 keyspace 名が既に使われているか（RENAME で論理名から切り離されたものも含む）。
    let internal storageInUse (catalog: Catalog) (space: string) =
        catalog.Tables |> List.exists (fun t -> Catalog.tableStorage t = space)
        || catalog.Indexes |> List.exists (fun i -> Catalog.indexStorage i = space)

    /// 使われていない物理 keyspace 名を割り当てる。
    /// RENAME で旧名を空けたあと、同じ論理名を作り直すと派生名が衝突するため、`#2` 以降を付ける。
    let internal uniqueStorage (baseName: string) (catalog: Catalog) =
        if not (storageInUse catalog baseName) then
            baseName
        else
            Seq.initInfinite (fun i -> sprintf "%s#%d" baseName (i + 2))
            |> Seq.find (fun space -> not (storageInUse catalog space))

    /// ALTER の上限超過メッセージ。
    let internal alterCapacityError (tableName: string) =
        sprintf
            "ALTER TABLE は全行を 1 つの transaction で書き換えます。テーブル %s は上限（%d MiB）を超える見込みです（ANALYZE の統計による見積り）"
            tableName
            (Transaction.DefaultLimitBytes / (1024L * 1024L))
        |> DbError.capacity
