// ===========================================================================
// CostPredicate.fsのテスト（述語選択性）
// ===========================================================================

module RykDb.CostPredicateTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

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
    Assert.Equal(0.125, CostPredicate.histogramCdf stats column 500.0 |> Option.defaultValue -1.0, 9)
    // 最後のバケット [values.[1], Max] = [2000, 4000]。
    Assert.Equal(0.875, CostPredicate.histogramCdf stats column 3500.0 |> Option.defaultValue -1.0, 9)
    // Min以下は0、Max以上は1。
    Assert.Equal(0.0, CostPredicate.histogramCdf stats column 0.0 |> Option.defaultValue -1.0, 9)
    Assert.Equal(1.0, CostPredicate.histogramCdf stats column 4000.0 |> Option.defaultValue -1.0, 9)

[<Fact>]
let ``CostSelectivity.constantTruthSelectivity: リテラルとValueの真偽`` () =
    let check expected e =
        match CostPredicate.constantTruthSelectivity e with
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

    Assert.True((CostPredicate.constantTruthSelectivity (Expr.Literal(Literal.String "x"))).IsNone)

[<Fact>]
let ``CostSelectivity.histogramCdf: 空・単一・端の境界の分岐`` () =
    let column hist minV maxV =
        colStatsHist "v" 1000L 0L minV maxV hist

    let statsOf hist minV maxV sampleRows =
        let stats = tableStats "t" 1000L [ column hist minV maxV ] []
        { stats with SampleRows = sampleRows }

    let cdf stats v =
        CostPredicate.histogramCdf stats (List.exactlyOne stats.Columns) v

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
