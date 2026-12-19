// ===========================================================================
// PlanExplainNode.fsのテスト（論理ノードのEXPLAIN文字列）
// ===========================================================================

module RykDb.PlanExplainNodeTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``PlanExplain.explain: 結合アルゴリズムも表示する`` () =
    withStore "pl-explain-join" (fun store ->
        let ctx = ctxOf store

        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                [
                    {
                        Kind = JoinKind.Inner
                        Table = TableSource.Named { Name = "orders"; Alias = None }
                        On = Expr.Binary(BinaryOp.Eq, pCol "id", oCol "person_id")
                    }
                ]
                None

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        Assert.Equal<string list>(
            [
                "Project(*)"
                "  Join(INNER, HashJoin, right=orders, on=(people.id = orders.person_id))"
                "    Scan(people, SeqScan)"
                "    Scan(orders, SeqScan)"
            ],
            PlanExplain.explain tree Schema.Empty ctx
        ))
