// ===========================================================================
// DdlDefault — 既定値の保存形と評価結果の検証。
// 依存: DbError / Eval / EvalPrepare / Expr / Parser / Schema / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal DdlDefault =
    /// 既定値の式に、カタログへ保存できない非有限のREALが含まれるか。
    /// 既定式は表示文字列で保存するため、`Infinity` / `NaN` へ表示される値は
    /// 再オープン後に式として読み戻せない（`CAST('NaN' AS REAL)` のような式は保存できる）。
    let private hasNonFiniteRealDefault (col: ColumnDefinition) =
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
    let private hasNonPersistableDefaultNode (d: Expr) =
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
    let private validateDefaultPersistable (col: ColumnDefinition) =
        match col.Constraint.Default with
        | None -> ret ()
        | Some d ->
            if hasNonFiniteRealDefault col then
                sprintf "列%sのDEFAULTに非有限のREALは指定できません" col.Name
                |> DbError.constraintViolation
                |> err
            elif hasNonPersistableDefaultNode d then
                sprintf "列%sのDEFAULTにサブクエリや実行時の値は指定できません" col.Name
                |> DbError.constraintViolation
                |> err
            else
                let text = Expr.toPersistentString d

                match Parser.parseExpression text with
                | Error e ->
                    sprintf "列%sのDEFAULTを保存できません: %s" col.Name e.Message
                    |> DbError.constraintViolation
                    |> err
                | Ok reparsed ->
                    if Expr.toPersistentString reparsed = text then
                        ret ()
                    else
                        sprintf "列%sのDEFAULTを保存できません（式が往復しません）" col.Name
                        |> DbError.constraintViolation
                        |> err

    /// 既定値を評価し、列型へ変換でき、NOT NULLを満たすことを確かめる。
    /// 評価結果は保存せず、実際の値はINSERT / ALTERの行埋めで再評価する。
    let validateDefaultValue (col: ColumnDefinition) =
        match col.Constraint.Default with
        | None -> ret ()
        | Some d ->
            result {
                let! value = Eval.eval Schema.Empty [||] d
                let! coerced = SqlValue.coerce col.DataType value

                do!
                    if col.Constraint.NotNull && SqlValue.isNull coerced then
                        err (DbError.constraintViolation (sprintf "NOT NULL列%sのDEFAULTがNULLです" col.Name))
                    else
                        ret ()

                return ()
            }

    /// 既定値の保存形と評価結果を検証する。
    let validateColumnDefault (col: ColumnDefinition) =
        validateDefaultPersistable col >>= fun () -> validateDefaultValue col

    /// CHECK式が保存可能で、列参照が解決できることを検証する。
    let validateCheck (label: string) (expr: Expr) (schema: TableSchema) =
        result {
            if hasNonPersistableDefaultNode expr then
                return! sprintf "%sにサブクエリや実行時の値は指定できません" label |> DbError.constraintViolation |> err
            else
                let text = Expr.toPersistentString expr

                match Parser.parseExpression text with
                | Error e -> return! sprintf "%sを保存できません: %s" label e.Message |> DbError.constraintViolation |> err
                | Ok reparsed ->
                    if Expr.toPersistentString reparsed <> text then
                        return! sprintf "%sを保存できません（式が往復しません）" label |> DbError.constraintViolation |> err
                    else
                        EvalPrepare.prepare (Schema.ofTable schema.Name None schema) [ reparsed ]
                        |> ignore

                        return ()
        }
