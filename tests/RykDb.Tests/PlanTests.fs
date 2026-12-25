// ===========================================================================
// Plan.fsのテスト（SELECTの計画・実行の入口）
// ===========================================================================

module RykDb.PlanTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``Plan.runSelect: FROMなしのSELECTは1行の定数を返す`` () =
    withStore "pl10" (fun store ->
        let ctx = ctxOf store

        let stmt =
            selectOf
                [
                    {
                        Expression = Expr.Literal(Literal.Int 1L)
                        Alias = None
                    }
                ]
                None
                []
                None

        let columns, op = ok (Plan.runSelect stmt ctx)
        let rows = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
        // FROMなしの入力は1行0列で、射影が定数を1列にする
        Assert.Equal<string array>([| "1" |], columns)
        Assert.Equal<int>(1, rows.Length)
        Assert.Equal<int>(1, rows.[0].Length)
        Assert.Equal<int64>(1L, asInt rows.[0].[0]))
