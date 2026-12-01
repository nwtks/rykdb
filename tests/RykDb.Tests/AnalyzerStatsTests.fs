// ===========================================================================
// AnalyzerStats.fs のテスト（選択性・行数見積り）
// ===========================================================================

module RykDb.AnalyzerStatsTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private estimateRows = AnalyzerStats.estimateRowsWith (fun _ -> None)

let private peopleStats =
    tableStats "people" 500L [ colStats "id" 500L 0L None None; colStats "age" 10L 0L None None ] []

let private ordersStats =
    tableStats "orders" 2000L [ colStats "oid" 2000L 0L None None; colStats "person_id" 100L 0L None None ] []

let private emptyStats = tableStats "empty" 0L [ colStats "id" 0L 0L None None ] []

let private valueStats =
    tableStats "t" 500L [ colStats "id" 500L 0L None None; colStats "v" 5L 0L None None ] []

let private indexedValueStats =
    tableStats
        "t"
        500L
        [ colStats "id" 500L 0L None None; colStats "v" 5L 0L None None ]
        [ idxStats "ix_v" [ "v" ] [ 5L ] ]

[<Fact>]
let ``AnalyzerStats.estimateRowsWith: 統計があると基数と結合選択性を使う`` () =
    let statsOf name =
        match name with
        | "people" -> Some peopleStats
        | "orders" -> Some ordersStats
        | _ -> None

    let on = Expr.Binary(BinaryOp.Eq, pCol "id", oCol "person_id")

    let join =
        Logical.Join(
            JoinKind.Inner,
            "orders",
            on,
            Logical.Scan("people", ScanMethod.SeqScan),
            Logical.Scan("orders", ScanMethod.SeqScan)
        )

    // 500 * 2000 / max(500, 100) = 2000
    Assert.Equal(500.0, AnalyzerStats.estimateRowsWith statsOf (Logical.Scan("people", ScanMethod.SeqScan)))
    Assert.Equal(2000.0, AnalyzerStats.estimateRowsWith statsOf (Logical.Scan("orders", ScanMethod.SeqScan)))
    Assert.Equal(2000.0, AnalyzerStats.estimateRowsWith statsOf join)
    // 統計が無いときは従来どおり左右の小さい方
    Assert.Equal(1000.0, estimateRows join)

[<Fact>]
let ``AnalyzerStats.estimateRowsWith: 一部の等値に統計が無くても既定の選択性で穴埋めする`` () =
    let statsOf name =
        match name with
        | "people" -> Some peopleStats
        | "orders" -> Some ordersStats
        | _ -> None

    // people.age = orders.v は NDV が無いので 0.1 で穴埋めする。
    let on =
        Expr.Binary(
            BinaryOp.And,
            Expr.Binary(BinaryOp.Eq, pCol "id", oCol "person_id"),
            Expr.Binary(BinaryOp.Eq, pCol "age", oCol "amount")
        )

    let join =
        Logical.Join(
            JoinKind.Inner,
            "orders",
            on,
            Logical.Scan("people", ScanMethod.SeqScan),
            Logical.Scan("orders", ScanMethod.SeqScan)
        )

    // 500 * 2000 * (1/500) * 0.1 = 200
    Assert.Equal(200.0, AnalyzerStats.estimateRowsWith statsOf join)

[<Fact>]
let ``AnalyzerStats.estimateRowsWith: 0 行のテーブルに Filter を付けても 0 行`` () =
    let statsOf name =
        if name = "empty" then Some emptyStats else None

    let filtered =
        Logical.Filter(Expr.Literal(Literal.Int 1L), Logical.Scan("empty", ScanMethod.SeqScan))

    Assert.Equal(0.0, AnalyzerStats.estimateRowsWith statsOf filtered)

[<Fact>]
let ``AnalyzerStats.estimateRowsWith: Filter は列の NDV と範囲で選択性を見積もる`` () =
    let statsOf name =
        if name = "t" then Some valueStats else None

    let scan = Logical.Scan("t", ScanMethod.SeqScan)

    let equality =
        Logical.Filter(
            Expr.Binary(BinaryOp.Eq, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 1L)),
            scan
        )

    // 500 / NDV 5 = 100
    Assert.Equal(100.0, AnalyzerStats.estimateRowsWith statsOf equality)

    let range =
        Logical.Filter(
            Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 1L)),
            scan
        )

    // 範囲は 1/3
    Assert.Equal(500.0 / 3.0, AnalyzerStats.estimateRowsWith statsOf range)

[<Fact>]
let ``AnalyzerStats.estimateRowsWith: IndexLookup は索引前置の NDV を使う`` () =
    let statsOf name =
        if name = "t" then Some indexedValueStats else None

    let scan = Logical.Scan("t", ScanMethod.IndexLookup("ix_v", [| SqlValue.Int 1L |]))
    // 500 / NDV 5 = 100（統計が無ければ 500/10 = 50）
    Assert.Equal(100.0, AnalyzerStats.estimateRowsWith statsOf scan)

[<Fact>]
let ``AnalyzerStats.estimateRowsWith: NULL 率と数値範囲を使う`` () =
    let statsOf name =
        if name = "t" then
            Some(
                tableStats
                    "t"
                    100L
                    [
                        colStats "id" 100L 0L (Some 1.0) (Some 100.0)
                        colStats "v" 10L 20L (Some 0.0) (Some 100.0)
                    ]
                    []
            )
        else
            None

    let scan = Logical.Scan("t", ScanMethod.SeqScan)

    let equality =
        Logical.Filter(
            Expr.Binary(BinaryOp.Eq, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 1L)),
            scan
        )

    // (1 - 20/100) / NDV 10 = 0.08 -> 8 行
    Assert.Equal(8.0, AnalyzerStats.estimateRowsWith statsOf equality)

    let isNull =
        Logical.Filter(Expr.IsNull(Expr.Column { Qualifier = Some "t"; Name = "v" }, false), scan)

    Assert.Equal(20.0, AnalyzerStats.estimateRowsWith statsOf isNull)

    let range =
        Logical.Filter(
            Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 50L)),
            scan
        )

    // (100 - 50) / (100 - 0) = 0.5 -> 50 行
    Assert.Equal(50.0, AnalyzerStats.estimateRowsWith statsOf range)

    let between =
        Logical.Filter(
            Expr.Between(
                Expr.Column { Qualifier = Some "t"; Name = "v" },
                Expr.Literal(Literal.Int 0L),
                Expr.Literal(Literal.Int 25L),
                false
            ),
            scan
        )

    Assert.Equal(25.0, AnalyzerStats.estimateRowsWith statsOf between)

[<Fact>]
let ``AnalyzerStats.estimateRowsWith: 複合等値は索引 prefix NDV を使う`` () =
    let statsOf name =
        match name with
        | "people" -> Some peopleStats
        | "orders" ->
            Some(
                tableStats
                    "orders"
                    2000L
                    [
                        colStats "oid" 2000L 0L None None
                        colStats "person_id" 100L 0L None None
                        colStats "amount" 10L 0L None None
                    ]
                    [ idxStats "ix_person_amount" [ "person_id"; "amount" ] [ 100L; 20L ] ]
            )
        | _ -> None

    let on =
        Expr.Binary(
            BinaryOp.And,
            Expr.Binary(BinaryOp.Eq, pCol "id", oCol "person_id"),
            Expr.Binary(BinaryOp.Eq, pCol "age", oCol "amount")
        )

    let join =
        Logical.Join(
            JoinKind.Inner,
            "orders",
            on,
            Logical.Scan("people", ScanMethod.SeqScan),
            Logical.Scan("orders", ScanMethod.SeqScan)
        )

    // 500 * 2000 / prefix NDV 20 = 50000（列 NDV の積なら 200）
    Assert.Equal(50000.0, AnalyzerStats.estimateRowsWith statsOf join)

[<Fact>]
let ``AnalyzerStats.estimateRowsWith: ヒストグラムで範囲選択性を見る`` () =
    let histogram = List.replicate 90 0.0 @ List.replicate 10 100.0

    let statsOf name =
        if name = "t" then
            Some(tableStats "t" 100L [ colStatsHist "v" 2L 0L (Some 0.0) (Some 100.0) histogram ] [])
        else
            None

    let scan = Logical.Scan("t", ScanMethod.SeqScan)

    let range =
        Logical.Filter(
            Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 50L)),
            scan
        )

    // 100 行のうち 10 行が 100。min/max の線形補間なら 50 行になる。
    Assert.Equal(10.0, AnalyzerStats.estimateRowsWith statsOf range, 9)

[<Fact>]
let ``AnalyzerStats.estimateRowsWith: 複合索引は prefix NDV を使う`` () =
    let statsOf name =
        if name = "t" then
            Some(
                tableStats
                    "t"
                    100L
                    [ colStats "a" 10L 0L None None; colStats "b" 5L 0L None None ]
                    [ idxStats "ix_ab" [ "a"; "b" ] [ 10L; 20L ] ]
            )
        else
            None

    let scan =
        Logical.Scan("t", ScanMethod.IndexLookup("ix_ab", [| SqlValue.Int 1L; SqlValue.Int 2L |]))

    // prefix NDV 20 -> 5 行（列 NDV の積 10*5 なら 2 行）
    Assert.Equal(5.0, AnalyzerStats.estimateRowsWith statsOf scan)

[<Fact>]
let ``AnalyzerStats.spilledBuildRows: 収まらなければはみ出した割合だけ退避する`` () =
    // 無制限・収まる・はみ出す の 3通り。
    Assert.Equal(0.0, AnalyzerStats.spilledBuildRows 100.0 10.0 -1.0, 3)
    Assert.Equal(0.0, AnalyzerStats.spilledBuildRows 10.0 10.0 1000.0, 3)
    Assert.Equal(50.0, AnalyzerStats.spilledBuildRows 100.0 10.0 500.0, 3)
