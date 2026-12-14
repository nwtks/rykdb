// ===========================================================================
// CostSelectivity.fsのテスト（結合・述語・WHEREの選択性）
// ===========================================================================

module RykDb.CostSelectivityTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private valueStats =
    tableStats "t" 500L [ colStats "id" 500L 0L None None; colStats "v" 5L 0L None None ] []

[<Fact>]
let ``CostSelectivity.joinSelectivity: 片側だけ統計がある等値でも既定の0.1で穴埋めする`` () =
    let statsOf name =
        if name = "t" then Some valueStats else None

    // t.v（統計あり） = 派生列（統計なし）。未修飾の列は直積にしない。
    let on =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some "t"; Name = "v" },
            Expr.Column { Qualifier = Some "d"; Name = "k" }
        )

    let selectivity = CostSelectivity.joinSelectivity statsOf on
    Assert.True(selectivity.IsSome, "片側だけ統計がある等値の選択性が None になっています")

    match selectivity with
    | Some value -> Assert.Equal(1.0 / 5.0 * 0.1, value, 9)
    | None -> ()
