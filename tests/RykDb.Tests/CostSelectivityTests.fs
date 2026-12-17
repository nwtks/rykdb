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

[<Fact>]
let ``CostSelectivity.constantTruthSelectivity: リテラルとValueの真偽`` () =
    let check expected e =
        match CostSelectivity.constantTruthSelectivity e with
        | Some v -> Assert.Equal(expected, v)
        | None -> Assert.Fail(sprintf "定数と判定されませんでした: %A" e)

    check 1.0 (Expr.Literal(Literal.Bool true))
    check 1.0 (Expr.Literal(Literal.Int 5L))
    check 0.0 (Expr.Literal(Literal.Bool false))
    check 0.0 (Expr.Literal(Literal.Null))
    check 0.0 (Expr.Literal(Literal.Int 0L))
    check 1.0 (Expr.Value(SqlValue.Bool true))
    check 1.0 (Expr.Value(SqlValue.Int 3L))
    check 0.0 (Expr.Value(SqlValue.Bool false))
    check 0.0 (Expr.Value SqlValue.Null)
    check 0.0 (Expr.Value(SqlValue.Int 0L))

    Assert.True((CostSelectivity.constantTruthSelectivity (Expr.Literal(Literal.String "x"))).IsNone)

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
let ``CostSelectivity.histogramCdf: 空・単一・端の境界の分岐`` () =
    let column hist minV maxV =
        colStatsHist "v" 1000L 0L minV maxV hist

    let statsOf hist minV maxV sampleRows =
        let stats = tableStats "t" 1000L [ column hist minV maxV ] []
        { stats with SampleRows = sampleRows }

    let cdf stats v =
        CostSelectivity.histogramCdf stats (List.exactlyOne stats.Columns) v

    // ヒストグラムが無ければNone。
    Assert.True((cdf (statsOf [] (Some 0.0) (Some 30.0) 0L) 10.0).IsNone)

    // 単一境界は標本の裾を残す（1000行中100標本 → tail = 1/101）。
    let single = statsOf [ 10.0 ] (Some 0.0) (Some 30.0) 100L
    Assert.Equal(1.0 / 101.0, cdf single 5.0 |> Option.defaultValue -1.0, 9)
    Assert.Equal(100.0 / 101.0, cdf single 20.0 |> Option.defaultValue -1.0, 9)

    // 2境界（last = 1）はMin/Maxがあれば線形補間する。
    let two = statsOf [ 10.0; 20.0 ] (Some 0.0) (Some 30.0) 0L
    Assert.Equal(0.5, cdf two 15.0 |> Option.defaultValue -1.0, 9)
    // Min/Maxが無ければ境界で0/1に切り替わる。
    let twoNoAnchors = statsOf [ 10.0; 20.0 ] None None 0L
    Assert.Equal(0.0, cdf twoNoAnchors 15.0 |> Option.defaultValue -1.0, 9)
    Assert.Equal(1.0, cdf twoNoAnchors 25.0 |> Option.defaultValue -1.0, 9)

    // 3境界: 最初のバケットでMinが無い場合は先頭境界以下でtail、範囲内は補間。
    let threeMinNone = statsOf [ 10.0; 20.0; 30.0 ] None (Some 40.0) 0L
    Assert.Equal(0.0, cdf threeMinNone 5.0 |> Option.defaultValue -1.0, 9)
    Assert.Equal(0.25, cdf threeMinNone 15.0 |> Option.defaultValue -1.0, 9)

    // 3境界: 最後のバケットでMaxが無い場合は末尾境界以上で1、範囲内は補間。
    let threeMaxNone = statsOf [ 10.0; 20.0; 30.0 ] (Some 0.0) None 0L
    Assert.Equal(1.0, cdf threeMaxNone 35.0 |> Option.defaultValue -1.0, 9)
    Assert.Equal(0.75, cdf threeMaxNone 25.0 |> Option.defaultValue -1.0, 9)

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
