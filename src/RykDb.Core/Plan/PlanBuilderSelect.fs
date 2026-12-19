// ===========================================================================
// PlanBuilderSelect — 集約・並び・投影・LIMITの組み立て。
// 依存: Binder / JoinBuild / Logical / PlanBuilderAggregate / PlanBuilderEndpoint / PlanBuilderOrder
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilderSelect =
    /// SELECT項の式を修飾する。
    let private qualifyItems (schema: Schema) =
        List.map (fun item ->
            Binder.qualify schema item.Expression
            |> Result.map (fun e -> { item with Expression = e }))
        >> all

    /// LIMIT / OFFSETの値を評価する。
    let private countOf (label: string) (defaultValue: int) =
        function
        | None -> ret defaultValue
        | Some e -> JoinBuild.evalCount label e

    /// LIMIT / OFFSETを張る。
    let private applyLimit (stmt: SelectStatement) (tree: Logical) =
        match stmt.Limit, stmt.Offset with
        | None, None -> ret tree
        | _ ->
            result {
                let! limit = countOf "LIMIT" -1 stmt.Limit
                let! offset = countOf "OFFSET" 0 stmt.Offset
                return Logical.Limit(offset, limit, tree)
            }

    /// DISTINCTを適用する。
    let private dedupeOf (stmt: SelectStatement) (tree: Logical) =
        if stmt.Distinct then Logical.Distinct tree else tree

    /// 投影とDISTINCTを適用する。
    let private projectedTreeOf (schema: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! items = qualifyItems schema stmt.Items
            return dedupeOf stmt (Logical.Project(items, tree))
        }

    /// 残り述語・集約・並び・投影・DISTINCT・LIMITを適用する。
    let finalTreeOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (allSchema: Schema)
        (remaining: Expr list)
        (joined: Logical)
        =
        result {
            let! filtered = JoinBuild.withPredicates remaining joined
            let! withAgg = PlanBuilderAggregate.applyAggregate allSchema stmt filtered
            let withAgg = PlanBuilderEndpoint.endpointUnionTreeOf ctx stmt allSchema withAgg
            let withAgg = PlanBuilderEndpoint.minEndpointTreeOf ctx stmt allSchema withAgg
            let withAgg = PlanBuilderEndpoint.maxEndpointTreeOf ctx stmt allSchema withAgg

            let withAgg, distinctOrder =
                PlanBuilderOrder.distinctOrderedTreeOf ctx stmt allSchema withAgg

            let withAgg, groupOrder =
                PlanBuilderOrder.groupOrderedTreeOf ctx stmt allSchema withAgg

            let streamOrder = groupOrder |> Option.orElse distinctOrder
            let! withSorted = PlanBuilderOrder.applySort ctx stmt allSchema streamOrder withAgg
            let! projected = projectedTreeOf allSchema stmt withSorted
            return! applyLimit stmt projected
        }

    /// 集合演算全体に掛かるORDER BY / LIMIT / OFFSETを論理木へ適用する。
    /// ORDER BYは先頭のSELECTの出力列（列名・別名・序数）で解決する。
    /// 枝単位のORDER BY / LIMITは持てない（構文上も全体に掛かる）。
    let applySetOperationTail (output: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! sorted = PlanBuilderOrder.sortedTreeOf output stmt tree
            return! applyLimit stmt sorted
        }
