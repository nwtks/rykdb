// ===========================================================================
// PlanExecOrder — 走査順の利用可否と集約メタデータの解析。
// 依存: Catalog / ExecContext / Logical / OutputSchema / ScanPlanner / Schema / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal PlanExecOrder =
    /// 集約ノードのGROUP BY式を拾う。
    let groupByOf (tree: Logical) =
        match OutputSchema.stripWrappers tree with
        | Logical.Aggregate(groupBy, _, _) -> groupBy
        | _ -> []

    /// テーブル名からスキーマを引く（見つからなければNone）。
    let private tableOfContext (ctx: ExecContext) (name: string) =
        match ExecContext.schemaOf name ctx with
        | Ok schema ->
            Some
                { schema with
                    Indexes = Catalog.indexSchemasOf schema.Name ctx.Catalog
                }
        | Error _ -> None

    /// 列参照をスキーマの列名へ解決する（式ならNone）。
    let private columnNameOf (schema: Schema) (e: Expr) =
        Schema.tryAsColumnRef e
        |> Option.bind (fun c ->
            match Schema.resolve c schema with
            | Ok i -> Some schema.Columns.[i].Name
            | Error _ -> None)

    /// 名前の集合が走査順の先頭と一致するか（大小文字無視）。
    let private leadingSetMatches (names: string list) (order: string list) =
        let distinctNames = names |> List.distinctBy (fun n -> n.ToLowerInvariant())

        if List.isEmpty distinctNames || List.length order < List.length distinctNames then
            false
        else
            let lead =
                order
                |> List.truncate distinctNames.Length
                |> List.map (fun n -> n.ToLowerInvariant())
                |> List.sort

            let wanted = distinctNames |> List.map (fun n -> n.ToLowerInvariant()) |> List.sort
            lead = wanted

    /// GROUP BY列が走査順の先頭で揃うか。
    let groupOrderCovers
        (ctx: ExecContext)
        (inSchema: Schema)
        (memo: OutputSchemaMemo)
        (child: Logical)
        (groupBy: Expr list)
        =
        if List.isEmpty groupBy then
            false
        else
            match ScanPlanner.scanOrder (tableOfContext ctx) child with
            | Some order ->
                let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child
                let names = groupBy |> List.map (columnNameOf childSchema)

                if names |> List.exists Option.isNone then
                    false
                else
                    leadingSetMatches (names |> List.choose id) order
            | None -> false

    /// DISTINCTの射影列が走査順の先頭で揃うか。
    let distinctOrderCovers (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) =
        function
        | Logical.Project(items, inner) ->
            let innerSchema = OutputSchema.outputOfMemo ctx inSchema memo inner
            let names = items |> List.map (fun item -> columnNameOf innerSchema item.Expression)

            if names |> List.exists Option.isNone then
                false
            else
                match ScanPlanner.scanOrder (tableOfContext ctx) inner with
                | Some order -> leadingSetMatches (names |> List.choose id) order
                | None -> false
        | _ -> false

    /// 子（ラッパ越し）が集約ならGROUP BYと集約の一覧を返す。
    /// 集約後のORDER BYを、グループ値・集約値のスロット参照へ置き換えるために使う。
    let aggregateOf (tree: Logical) =
        match OutputSchema.stripWrappers tree with
        | Logical.Aggregate(groupBy, aggs, _) -> Some(groupBy, aggs)
        | _ -> None
