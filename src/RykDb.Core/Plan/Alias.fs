// ===========================================================================
// Alias — SELECT項目の別名の解決。
// 依存: Expr / Schema
// ===========================================================================

namespace RykDb.Core

/// SELECT項目の別名。
/// 別名をORDER BY / GROUP BY / HAVINGで参照できるようにするために使う。
module internal Alias =
    /// 式中の裸の名前を小文字で列挙する。
    let private aliasNamesOf =
        Expr.fold
            (fun acc node ->
                match node with
                | Expr.Name n -> n.ToLowerInvariant() :: acc
                | _ -> acc)
            []

    /// 別名の依存辺をたどり、開始別名へ循環するか調べる。
    [<TailCall>]
    let rec private aliasSearchCycle (edges: Map<'a, 'a list>) (start: 'a) (visited: Set<'a>) =
        function
        | [] -> false
        | n :: rest ->
            if n = start then
                true
            elif Set.contains n visited then
                aliasSearchCycle edges start visited rest
            else
                let next =
                    match Map.tryFind n edges with
                    | Some l -> l
                    | None -> []

                aliasSearchCycle edges start (Set.add n visited) (next @ rest)

    /// 別名が自分自身へ循環するか。
    let private aliasReachesSelf (edges: Map<'a, 'a list>) (start: 'a) =
        match Map.tryFind start edges with
        | Some l -> l
        | None -> []
        |> aliasSearchCycle edges start Set.empty

    /// 別名（小文字）→ 式 の表。別名が重複したときは後の項目を優先する。
    let ofItems =
        List.fold
            (fun acc item ->
                match item.Alias with
                | Some a -> Map.add (a.ToLowerInvariant()) item.Expression acc
                | None -> acc)
            Map.empty

    /// 自分自身に循環参照する別名を除く。
    /// （差し替えで無限ループにしないため）
    let dropCyclic (aliases: Map<string, Expr>) =
        let edges =
            aliases
            |> Map.map (fun _ v -> aliasNamesOf v |> List.filter (fun n -> Map.containsKey n aliases))

        aliases |> Map.filter (fun k _ -> not (aliasReachesSelf edges k))

    /// 別名を式へ差し替える葉の書き換え。
    let private substituteRewriteLeaf (schema: Schema) (aliases: Map<string, Expr>) =
        function
        | Expr.Name name as e ->
            match Map.tryFind (name.ToLowerInvariant()) aliases with
            | Some replacement ->
                match Schema.resolve { Qualifier = None; Name = name } schema with
                | Ok _ -> e
                | Error _ -> replacement
            | None -> e
        | e -> e

    /// 別名を式に差し替える。
    /// 入力のスキーマに同名の列があれば列を優先する（曖昧を避ける）。
    /// 差し替えた式の中の名前も差し替え対象になる（別名の連鎖を解決する）。
    /// （`Expr.rewrite` はplugChildrenの失敗を返すのでResultになる）
    let substitute (schema: Schema) (aliases: Map<string, Expr>) (e: Expr) =
        Expr.rewrite (substituteRewriteLeaf schema (dropCyclic aliases)) e

    /// 集計を含む別名は差し替えない表（GROUP BY用）。
    /// 集計をグループキーにすると意味が壊れるため。
    let withoutAggregates = Map.filter (fun (_: string) e -> not (Expr.isAggregate e))
