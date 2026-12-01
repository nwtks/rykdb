// ===========================================================================
// OptimizerExplain.fs のテスト（論理代数の実行と EXPLAIN）
// ===========================================================================

module RykDb.OptimizerExplainTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``OptimizerExplain.explain: 論理木を 1行 1ノードで表示する`` () =
    withStore "pl-explain" (fun store ->
        let ctx = ctxOf store

        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                []
                (Some(Expr.Binary(BinaryOp.Gt, pCol "age", Expr.Literal(Literal.Int 30L))))

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        Assert.Equal<string list>(
            [ "Project(*)"; "  Filter((people.age > 30))"; "    Scan(people, SeqScan)" ],
            OptimizerExplain.explain ctx tree Schema.Empty
        ))

[<Fact>]
let ``OptimizerExplain.explain: 結合アルゴリズムも表示する`` () =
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
            OptimizerExplain.explain ctx tree Schema.Empty
        ))
