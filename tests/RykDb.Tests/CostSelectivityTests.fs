// ===========================================================================
// CostSelectivity.fsのテスト（WHEREの選択性）
// ===========================================================================

module RykDb.CostSelectivityTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``CostSelectivity.filterSelectivity: 同じ列の等値と範囲が矛盾すれば0`` () =
    let stats = tableStats "t" 600L [ colStats "x" 50L 0L (Some 0.0) (Some 49.0) ] []
    let statsOf name = if name = "t" then Some stats else None
    let x = Expr.Column { Qualifier = Some "t"; Name = "x" }

    let cmp op value =
        Expr.Binary(op, x, Expr.Literal(Literal.Int value))

    // x = 0 AND x > 0 は成立しない。
    Assert.Equal(
        0.0,
        CostSelectivity.filterSelectivity statsOf (Expr.Binary(BinaryOp.And, cmp BinaryOp.Eq 0L, cmp BinaryOp.Gt 0L)),
        9
    )
    // x = 5 AND x >= 0 は等値だけ（範囲は含意）。
    Assert.Equal(
        1.0 / 50.0,
        CostSelectivity.filterSelectivity statsOf (Expr.Binary(BinaryOp.And, cmp BinaryOp.Eq 5L, cmp BinaryOp.Ge 0L)),
        9
    )
    // x = 5 AND x >= 10 も成立しない。
    Assert.Equal(
        0.0,
        CostSelectivity.filterSelectivity statsOf (Expr.Binary(BinaryOp.And, cmp BinaryOp.Eq 5L, cmp BinaryOp.Ge 10L)),
        9
    )

[<Fact>]
let ``CostSelectivity.filterSelectivity: LIKEの前方一致はテキスト標本で見積る`` () =
    let stats =
        { tableStats "t" 300L [ colStats "k" 3L 0L None None ] [] with
            TextSamples = [ ("k", [ "k050"; "k060"; "k070" ]) ]
        }

    let statsOf name = if name = "t" then Some stats else None
    let k = Expr.Column { Qualifier = Some "t"; Name = "k" }

    let selectivityOf pattern =
        CostSelectivity.filterSelectivity statsOf (Expr.Like(k, Expr.Literal(Literal.String pattern), false, None))

    // 標本3件のうち1件が 'k05' で始まる。
    Assert.Equal(1.0 / 3.0, selectivityOf "k05%", 9)
    // 標本に無いパターンでも0にせず、1標本分の下限を残す。
    Assert.Equal(1.0 / 4.0, selectivityOf "x%", 9)
    // ワイルドカードが無ければ等値（NDV 3）。
    Assert.Equal(1.0 / 3.0, selectivityOf "k050", 9)

[<Fact>]
let ``CostSelectivity.filterSelectivity: リテラルが左辺の比較も左右反転して見積る`` () =
    let stats = tableStats "t" 100L [ colStats "x" 100L 0L (Some 0.0) (Some 100.0) ] []

    let statsOf name = if name = "t" then Some stats else None
    let x = Expr.Column { Qualifier = Some "t"; Name = "x" }
    let lit i = Expr.Literal(Literal.Int i)

    // 50 > x / 50 >= x は x < 50 / x <= 50、50 < x / 50 <= x は x > 50 / x >= 50。
    for op in [ BinaryOp.Gt; BinaryOp.Ge; BinaryOp.Lt; BinaryOp.Le ] do
        let s = CostSelectivity.filterSelectivity statsOf (Expr.Binary(op, lit 50L, x))

        Assert.Equal(0.5, s, 9)

    // 統計が無い列は範囲の既定値（1/3）。
    let noStats =
        CostSelectivity.filterSelectivity (fun _ -> None) (Expr.Binary(BinaryOp.Gt, lit 50L, x))

    Assert.Equal(1.0 / 3.0, noStats, 9)

[<Fact>]
let ``CostSelectivity.filterSelectivity: 別テーブルの列同士の等値はNDVの大きい方で割る`` () =
    let statsA = tableStats "a" 100L [ colStats "x" 10L 0L None None ] []
    let statsB = tableStats "b" 100L [ colStats "y" 20L 0L None None ] []

    let statsOf name =
        match name with
        | "a" -> Some statsA
        | "b" -> Some statsB
        | _ -> None

    let ax = Expr.Column { Qualifier = Some "a"; Name = "x" }
    let by = Expr.Column { Qualifier = Some "b"; Name = "y" }
    let s = CostSelectivity.filterSelectivity statsOf (Expr.Binary(BinaryOp.Eq, ax, by))
    Assert.Equal(1.0 / 20.0, s, 9)
