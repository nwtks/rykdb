// ===========================================================================
// Binder — 列参照の修飾解決（一意なテーブル名を補う）。
// 依存: EvalPrepare / Expr
// ===========================================================================

namespace RykDb.Core

module internal Binder =
    /// 修飾子なしの列名が一意に決まる修飾子を返す。
    let private uniqueQualifierOf (schema: Schema) (name: string) =
        let lower = name.ToLowerInvariant()

        let hits =
            schema.Columns
            |> Array.toList
            |> List.filter (fun oc -> oc.Name.ToLowerInvariant() = lower)
            |> List.choose _.Qualifier

        match hits with
        | [ q ] -> Some q
        | _ -> None

    /// 葉の列参照へ一意な修飾子を付ける。
    let private qualifyRewriteLeaf (schema: Schema) =
        function
        | Expr.Column c as e ->
            match c.Qualifier with
            | Some _ -> e
            | None ->
                match uniqueQualifierOf schema c.Name with
                | Some q -> Expr.Column { Qualifier = Some q; Name = c.Name }
                | None -> e
        | Expr.Name name as e ->
            match uniqueQualifierOf schema name with
            | Some q -> Expr.Column { Qualifier = Some q; Name = name }
            | None -> e
        | e -> e

    /// 修飾子無しの列名を「修飾名」にする。
    let qualify (schema: Schema) (e: Expr) =
        Expr.rewrite (qualifyRewriteLeaf schema) e
        >>= fun qualified ->
            EvalPrepare.checkComparableTypes schema qualified
            |> Result.map (fun () -> qualified)

    /// 複数の式をまとめて修飾名へ。
    let qualifyMany (schema: Schema) (exprs: Expr list) =
        exprs |> List.map (qualify schema) |> all
