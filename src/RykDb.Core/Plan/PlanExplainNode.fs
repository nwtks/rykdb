// ===========================================================================
// PlanExplainNode — EXPLAINのノード表記の振り分けと結合順注記（公開入口）。
// 依存: Expr / JoinOrder / Logical / OutputSchema / PlanExplainNodeJoin / PlanExplainNodeText / PlanExplainNodeTypes
// ===========================================================================

namespace RykDb.Core

module internal PlanExplainNode =
    /// 1ノードをEXPLAINの行と子項目へ変換する。
    let explainDescribe (memo: OutputSchemaMemo) (item: ExplainItem) =
        match item.Tree with
        | Logical.Scan(name, method) -> PlanExplainNodeText.scanTextOf item name method, []
        | Logical.Values values -> PlanExplainNodeText.valuesTextOf values, []
        | Logical.Filter(predicate, child) ->
            PlanExplainNodeText.filterTextOf predicate, [ PlanExplainNodeTypes.explainChildOf child item.Schema item ]
        | Logical.Project(items, child) ->
            PlanExplainNodeText.projectTextOf items, [ PlanExplainNodeTypes.explainChildOf child item.Schema item ]
        | Logical.Join(kind, name, on, left, right) ->
            PlanExplainNodeJoin.explainJoinNode memo item kind name on left right
        | Logical.SemiJoin(on, left, right)
        | Logical.AntiJoin(on, left, right) -> PlanExplainNodeJoin.explainSemiAntiNode memo item on left right
        | Logical.MarkJoin(name, whereOn, keyOn, nullKey, left, right) ->
            PlanExplainNodeJoin.explainMarkNode memo item name whereOn keyOn nullKey left right
        | Logical.Aggregate(groupBy, aggs, child) ->
            PlanExplainNodeText.aggregateTextOf groupBy aggs,
            [ PlanExplainNodeTypes.explainChildOf child item.Schema item ]
        | Logical.Having(predicate, _, _, child) ->
            sprintf "Having(%s)" (Expr.toDisplayString predicate),
            [ PlanExplainNodeTypes.explainChildOf child item.Schema item ]
        | Logical.Distinct child -> "Distinct", [ PlanExplainNodeTypes.explainChildOf child item.Schema item ]
        | Logical.Sort(keys, child) ->
            PlanExplainNodeText.sortTextOf keys, [ PlanExplainNodeTypes.explainChildOf child item.Schema item ]
        | Logical.Limit(offset, limit, child) ->
            PlanExplainNodeText.limitText offset limit, [ PlanExplainNodeTypes.explainChildOf child item.Schema item ]
        | Logical.Derived plan ->
            "Derived",
            [
                PlanExplainNodeTypes.explainChildItem (item.Indent + 1) plan.Tree plan.Input plan.Context
            ]
        | Logical.SetOp(kind, plans) ->
            PlanExplainNodeText.explainSetOperationText kind, PlanExplainNodeText.setOpChildrenOf item plans
