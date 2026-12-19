// ===========================================================================
// PlanExplain.fsのテスト（論理木のEXPLAIN行組み立て）
// ===========================================================================

module RykDb.PlanExplainTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``PlanExplain.explain: 論理木を1行1ノードで表示する`` () =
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
            PlanExplain.explain tree Schema.Empty ctx
        ))
