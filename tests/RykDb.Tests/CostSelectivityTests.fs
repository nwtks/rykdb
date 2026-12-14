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

[<Fact>]
let ``CostSelectivity.histogramCdf: 標本の端の外側はMin/Maxを錣に補間する`` () =
    // ヒストグラムの境界は標本の分位点で、真のMin/Maxより内側にある。
    let stats =
        tableStats
            "t"
            1000L
            [
                colStatsHist "v" 1000L 0L (Some 0.0) (Some 4000.0) [ 1000.0; 2000.0; 3000.0 ]
            ]
            []

    let column = List.exactlyOne stats.Columns

    // 最初のバケット [Min, values.[1]] = [0, 2000] に 1/2 を割り当てる。
    Assert.Equal(0.125, CostSelectivity.histogramCdf stats column 500.0 |> Option.defaultValue -1.0, 9)
    // 最後のバケット [values.[1], Max] = [2000, 4000]。
    Assert.Equal(0.875, CostSelectivity.histogramCdf stats column 3500.0 |> Option.defaultValue -1.0, 9)
    // Min以下は0、Max以上は1。
    Assert.Equal(0.0, CostSelectivity.histogramCdf stats column 0.0 |> Option.defaultValue -1.0, 9)
    Assert.Equal(1.0, CostSelectivity.histogramCdf stats column 4000.0 |> Option.defaultValue -1.0, 9)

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
