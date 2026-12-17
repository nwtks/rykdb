// ===========================================================================
// CostRows.fsのテスト（走査・論理木の行数見積り）
// ===========================================================================

module RykDb.CostRowsTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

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
let ``CostRows.estimateRowsWith: 統計があると基数と結合選択性を使う`` () =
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
    Assert.Equal(500.0, CostRows.estimateRowsWith statsOf (Logical.Scan("people", ScanMethod.SeqScan)))
    Assert.Equal(2000.0, CostRows.estimateRowsWith statsOf (Logical.Scan("orders", ScanMethod.SeqScan)))
    Assert.Equal(2000.0, CostRows.estimateRowsWith statsOf join)
    // 統計が無いときは従来どおり左右の小さい方
    Assert.Equal(1000.0, CostRows.estimateRowsWith (fun _ -> None) join)

[<Fact>]
let ``CostRows.estimateRowsWith: 一部の等値に統計が無くても既定の選択性で穴埋めする`` () =
    let statsOf name =
        match name with
        | "people" -> Some peopleStats
        | "orders" -> Some ordersStats
        | _ -> None

    // people.age = orders.amountはorders.amountのNDVが無いので、
    // 既知側 people.age の NDV 10 と既定0.1を掛けて 1/10 * 0.1 とする。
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

    // 500 * 2000 * (1/500) * (1/10 * 0.1) = 20
    Assert.Equal(20.0, CostRows.estimateRowsWith statsOf join, 9)

[<Fact>]
let ``CostRows.estimateRowsWith: 0行のテーブルにFilterを付けても0行`` () =
    let statsOf name =
        if name = "empty" then Some emptyStats else None

    let filtered =
        Logical.Filter(Expr.Literal(Literal.Int 1L), Logical.Scan("empty", ScanMethod.SeqScan))

    Assert.Equal(0.0, CostRows.estimateRowsWith statsOf filtered)

[<Fact>]
let ``CostRows.estimateRowsWith: IndexLookupは索引前置のNDVを使う`` () =
    let statsOf name =
        if name = "t" then Some indexedValueStats else None

    let scan = Logical.Scan("t", ScanMethod.IndexLookup("ix_v", [| SqlValue.Int 1L |]))
    // 500 / NDV 5 = 100（統計が無ければ500/10 = 50）
    Assert.Equal(100.0, CostRows.estimateRowsWith statsOf scan)

[<Fact>]
let ``CostRows.estimateRowsWith: 複合等値は索引prefix NDVを使う`` () =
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

    // 500 * 2000 / prefix NDV 20 = 50000（列NDVの積なら200）
    Assert.Equal(50000.0, CostRows.estimateRowsWith statsOf join)

[<Fact>]
let ``CostRows.estimateRowsWith: 主キーprefix NDVがあれば列NDVの積より優先する`` () =
    let stats =
        { tableStats "t" 1000L [ colStats "a" 10L 0L None None; colStats "b" 100L 0L None None ] [] with
            PrimaryKeyPrefixNDV = [ 10L; 200L ]
        }

    let statsOf name = if name = "t" then Some stats else None

    let scan =
        Logical.Scan("t", ScanMethod.PkPrefixScan([ "a"; "b" ], [| SqlValue.Int 1L; SqlValue.Int 2L |]))

    // prefix (a,b) のNDV 200 -> 5行（列NDVの積10*100なら1行）。
    Assert.Equal(5.0, CostRows.estimateRowsWith statsOf scan, 9)

[<Fact>]
let ``CostRows.estimateRowsWith: 複合索引はprefix NDVを使う`` () =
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

    // prefix NDV 20 -> 5行（列NDVの積10*5なら2行）
    Assert.Equal(5.0, CostRows.estimateRowsWith statsOf scan)

[<Fact>]
let ``CostRows.estimateRowsWith: PkPrefixScanは主キー前置列のNDVで見積る`` () =
    let statsOf name =
        if name = "cp" then
            Some(
                tableStats
                    "cp"
                    1000L
                    [
                        colStats "a" 10L 0L None None
                        colStats "b" 100L 0L None None
                        colStats "c" 1000L 0L None None
                    ]
                    []
            )
        else
            None

    let one =
        Logical.Scan("cp", ScanMethod.PkPrefixScan([ "a" ], [| SqlValue.Int 1L |]))

    let two =
        Logical.Scan("cp", ScanMethod.PkPrefixScan([ "a"; "b" ], [| SqlValue.Int 1L; SqlValue.Int 2L |]))

    // 1000 / 10 = 100、1000 / (10*100) = 1
    Assert.Equal(100.0, CostRows.estimateRowsWith statsOf one)
    Assert.Equal(1.0, CostRows.estimateRowsWith statsOf two)

[<Fact>]
let ``CostRows.estimateRowsWith: 等値キーの無い結合は直積で見積る`` () =
    let left = Logical.Scan("people", ScanMethod.SeqScan)
    let right = Logical.Scan("orders", ScanMethod.SeqScan)

    let join =
        Logical.Join(JoinKind.Inner, "orders", Expr.Binary(BinaryOp.Lt, pCol "id", oCol "oid"), left, right)

    let statsOf name =
        match name with
        | "people" -> Some peopleStats
        | "orders" -> Some ordersStats
        | _ -> None

    // 500 * 2000。以前はmin(500, 2000)=500だった。
    Assert.Equal(1_000_000.0, CostRows.estimateRowsWith statsOf join)

[<Fact>]
let ``CostRows.estimateRowsWith: LEFT JOINは左行以上になる`` () =
    let statsOf name =
        match name with
        | "people" -> Some peopleStats
        | "empty" -> Some emptyStats
        | _ -> None

    let join =
        Logical.Join(
            JoinKind.Left,
            "empty",
            Expr.Binary(
                BinaryOp.Eq,
                pCol "id",
                Expr.Column
                    {
                        Qualifier = Some "empty"
                        Name = "id"
                    }
            ),
            Logical.Scan("people", ScanMethod.SeqScan),
            Logical.Scan("empty", ScanMethod.SeqScan)
        )
    // 右が0行でもLEFTは左500行を保持する。
    Assert.Equal(500.0, CostRows.estimateRowsWith statsOf join)

[<Fact>]
let ``CostRows.estimateRowsWith: 選択性不明のセミ/アンチは既定の一致率を使う`` () =
    let scan name = Logical.Scan(name, ScanMethod.SeqScan)
    let semi = Logical.SemiJoin(Expr.Literal(Literal.Bool true), scan "t", scan "t")
    let anti = Logical.AntiJoin(Expr.Literal(Literal.Bool true), scan "t", scan "t")

    let statsOf name =
        if name = "t" then
            Some(tableStats "t" 1000L [ colStats "id" 1000L 0L None None ] [])
        else
            None

    Assert.Equal(100.0, CostRows.estimateRowsWith statsOf semi)
    Assert.Equal(900.0, CostRows.estimateRowsWith statsOf anti)

[<Fact>]
let ``CostRows.estimateRowsWith: GROUP BYとDISTINCTはNDVで上限化する`` () =
    let statsOf name =
        if name = "t" then Some valueStats else None

    let scan = Logical.Scan("t", ScanMethod.SeqScan)
    let v = Expr.Column { Qualifier = Some "t"; Name = "v" }
    let grouped = Logical.Aggregate([ v ], [], scan)
    Assert.Equal(5.0, CostRows.estimateRowsWith statsOf grouped)

    let projected = Logical.Project([ { Expression = v; Alias = None } ], scan)
    let distinct = Logical.Distinct projected
    Assert.Equal(5.0, CostRows.estimateRowsWith statsOf distinct)

[<Fact>]
let ``CostRows.estimateRowsWith: 複合主キー前置範囲は両端包含で見積る`` () =
    let stats = tableStats "cp" 1000L [ colStats "a" 11L 0L (Some 0.0) (Some 10.0) ] []

    let statsOf name =
        if name = "cp" then Some stats else None

    let range =
        Logical.Scan("cp", ScanMethod.PkPrefixRangeScan([ "a" ], [| SqlValue.Int 1L |], Some [| SqlValue.Int 2L |]))

    // 前置なし1000行 × (幅 1/10 + 両端包含の1値分 1/11)
    Assert.Equal(1000.0 * (1.0 / 10.0 + 1.0 / 11.0), CostRows.estimateRowsWith statsOf range, 6)

    let keys = [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]
    let inLookup = Logical.Scan("cp", ScanMethod.PkPrefixInLookup([ "a" ], keys))
    // キー2件 × 1000/11
    Assert.Equal(2.0 * 1000.0 / 11.0, CostRows.estimateRowsWith statsOf inLookup, 6)

[<Fact>]
let ``CostRows.estimateRowsWith: 非等値セミとアンチは行ペアの一致確率で見積る`` () =
    let leftStats =
        tableStats "l" 1000L [ colStats "a" 100L 0L (Some 0.0) (Some 100.0) ] []

    let rightStats = tableStats "r" 4L [ colStats "b" 4L 0L (Some 0.0) (Some 100.0) ] []

    let statsOf name =
        match name with
        | "l" -> Some leftStats
        | "r" -> Some rightStats
        | _ -> None

    let on =
        Expr.Binary(
            BinaryOp.Gt,
            Expr.Column { Qualifier = Some "r"; Name = "b" },
            Expr.Column { Qualifier = Some "l"; Name = "a" }
        )

    let left = Logical.Scan("l", ScanMethod.SeqScan)
    let right = Logical.Scan("r", ScanMethod.SeqScan)

    // 一様分布でP(b > a) = 0.5、内側4行なので 1 - 0.5^4 = 0.9375。
    Assert.Equal(937.5, CostRows.estimateRowsWith statsOf (Logical.SemiJoin(on, left, right)), 9)
    Assert.Equal(62.5, CostRows.estimateRowsWith statsOf (Logical.AntiJoin(on, left, right)), 9)

[<Fact>]
let ``CostRows.estimateRowsWith: Filterは列のNDVと範囲で選択性を見積もる`` () =
    let statsOf name =
        if name = "t" then Some valueStats else None

    let scan = Logical.Scan("t", ScanMethod.SeqScan)

    let equality =
        Logical.Filter(
            Expr.Binary(BinaryOp.Eq, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 1L)),
            scan
        )

    // 500 / NDV 5 = 100
    Assert.Equal(100.0, CostRows.estimateRowsWith statsOf equality)

    let range =
        Logical.Filter(
            Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 1L)),
            scan
        )

    // 範囲は1/3
    Assert.Equal(500.0 / 3.0, CostRows.estimateRowsWith statsOf range)

[<Fact>]
let ``CostRows.estimateRowsWith: NULL率と数値範囲を使う`` () =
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

    // (1 - 20/100) / NDV 10 = 0.08 -> 8行
    Assert.Equal(8.0, CostRows.estimateRowsWith statsOf equality)

    let isNull =
        Logical.Filter(Expr.IsNull(Expr.Column { Qualifier = Some "t"; Name = "v" }, false), scan)

    Assert.Equal(20.0, CostRows.estimateRowsWith statsOf isNull)

    let range =
        Logical.Filter(
            Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 50L)),
            scan
        )

    // (100 - 50) / (100 - 0) = 0.5 -> 50行
    Assert.Equal(50.0, CostRows.estimateRowsWith statsOf range)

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

    Assert.Equal(25.0, CostRows.estimateRowsWith statsOf between)

[<Fact>]
let ``CostRows.estimateRowsWith: ヒストグラムで範囲選択性を見る`` () =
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

    // 100行のうち10行が100。min/maxの線形補間なら50行になる。
    // 等頻度ヒストグラムの境界間（0と100）を線形補間すると約9.6行。
    Assert.Equal(9.595959595959595, CostRows.estimateRowsWith statsOf range, 9)

    // 同じバケットに入る狭い範囲でも0行にしない。
    let narrow =
        Logical.Filter(
            Expr.Between(
                Expr.Column { Qualifier = Some "t"; Name = "v" },
                Expr.Literal(Literal.Int 40L),
                Expr.Literal(Literal.Int 60L),
                false
            ),
            scan
        )

    // 40..60 は境界 0 と 100 の間の 20%。0.202行 → 下限1行。
    Assert.Equal(1.0, CostRows.estimateRowsWith statsOf narrow, 9)

[<Fact>]
let ``CostRows.estimateRowsWith: 範囲走査は範囲述語を二重適用しない`` () =
    let statsOf name =
        if name = "t" then
            Some(tableStats "t" 1000L [ colStats "v" 100L 0L (Some 0.0) (Some 100.0) ] [])
        else
            None

    let range =
        Logical.Filter(
            Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 50L)),
            Logical.Scan("t", ScanMethod.RangeScan("t", [||], None))
        )

    // RangeScan は1000行、Filter(v > 50)で半分の500行。
    // 以前は走査側で1/3を掛けたうえにFilterでも掛けて約167行だった。
    Assert.Equal(500.0, CostRows.estimateRowsWith statsOf range, 9)

[<Fact>]
let ``CostRows.estimateRowsWith: 標本統計の最小/最大の外側は未観測の裾として見積る`` () =
    let stats =
        { tableStats "t" 10_000L [ colStatsHist "v" 100L 0L (Some 0.0) (Some 100.0) [ 0.0; 100.0 ] ] [] with
            SampleRows = 100L
        }

    let statsOf name = if name = "t" then Some stats else None

    let outside =
        Logical.Filter(
            Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 101L)),
            Logical.Scan("t", ScanMethod.SeqScan)
        )

    // 標本100行の外側は 1/(100+1) = 約1%。全件解析なら0になる。
    Assert.Equal(10_000.0 / 101.0, CostRows.estimateRowsWith statsOf outside, 9)

[<Fact>]
let ``CostRows.estimateRowsWith: 範囲外の非定数述語は0行ではなく下限1行`` () =
    let statsOf name =
        if name = "t" then
            Some(tableStats "t" 100L [ colStats "v" 10L 0L (Some 0.0) (Some 100.0) ] [])
        else
            None

    let scan = Logical.Scan("t", ScanMethod.SeqScan)

    let outside =
        Logical.Filter(
            Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "t"; Name = "v" }, Expr.Literal(Literal.Int 1000L)),
            scan
        )

    // 統計上は0行だが、標本の最大値を超えた範囲を0行にして結合全体へ伝播させない。
    Assert.Equal(1.0, CostRows.estimateRowsWith statsOf outside, 9)

    // 定数のFALSEは本当に0行。
    let constantFalse = Logical.Filter(Expr.Literal(Literal.Bool false), scan)
    Assert.Equal(0.0, CostRows.estimateRowsWith statsOf constantFalse, 9)

[<Fact>]
let ``CostRows.estimateRowsWith: 定数・OR・NOT・INを評価する`` () =
    let statsOf name =
        if name = "t" then Some valueStats else None

    let scan = Logical.Scan("t", ScanMethod.SeqScan)

    let v name =
        Expr.Column { Qualifier = Some "t"; Name = name }

    let filter e = Logical.Filter(e, scan)
    Assert.Equal(500.0, CostRows.estimateRowsWith statsOf (filter (Expr.Literal(Literal.Bool true))))
    Assert.Equal(0.0, CostRows.estimateRowsWith statsOf (filter (Expr.Literal(Literal.Bool false))))

    let orPredicate =
        Expr.Binary(
            BinaryOp.Or,
            Expr.Binary(BinaryOp.Eq, v "v", Expr.Literal(Literal.Int 1L)),
            Expr.Binary(BinaryOp.Eq, v "v", Expr.Literal(Literal.Int 2L))
        )
    // 1/5 + 1/5 - 1/25 = 0.36 -> 180行
    Assert.Equal(180.0, CostRows.estimateRowsWith statsOf (filter orPredicate), 9)

    let notPredicate =
        Expr.Unary(UnaryOp.Not, Expr.Binary(BinaryOp.Eq, v "v", Expr.Literal(Literal.Int 1L)))
    // 1 - 1/5 = 0.8 -> 400行
    Assert.Equal(400.0, CostRows.estimateRowsWith statsOf (filter notPredicate), 9)

    let inPredicate =
        Expr.InList(v "v", [ Expr.Literal(Literal.Int 1L); Expr.Literal(Literal.Int 2L) ], false)
    // 2 * 1/5 = 0.4 -> 200行
    Assert.Equal(200.0, CostRows.estimateRowsWith statsOf (filter inPredicate), 9)

[<Fact>]
let ``CostRows.estimateRowsWith: INサブクエリは値集合の個数とNULL有無で見積る`` () =
    let stats = tableStats "t" 10000L [ colStats "v" 100L 0L None None ] []
    let statsOf name = if name = "t" then Some stats else None
    let scan = Logical.Scan("t", ScanMethod.SeqScan)

    let membership count hasNull =
        {
            Id = "set"
            Count = count
            HasNull = hasNull
            Contains = fun _ -> DbOk TruthValue.True
            Release = ignore
        }

    let filter (set: Membership) (neg: bool) =
        Logical.Filter(Expr.InSet(Expr.Column { Qualifier = Some "t"; Name = "v" }, set, neg), scan)

    // 集合が列NDVを覆えば全行。NOT INは残り。
    Assert.Equal(10000.0, CostRows.estimateRowsWith statsOf (filter (membership 100 false) false))
    Assert.Equal(6000.0, CostRows.estimateRowsWith statsOf (filter (membership 40 false) true), 9)

    // 空・内側NULLのNOT INはTRUEにならない（非定数述語の下限で1行）。
    Assert.Equal(1.0, CostRows.estimateRowsWith statsOf (filter (membership 100 false) true), 9)
    Assert.Equal(1.0, CostRows.estimateRowsWith statsOf (filter (membership 40 true) true), 9)

[<Fact>]
let ``CostRows.estimateRowsWith: 同じ列のAND範囲は下限と上限の交差で見積る`` () =
    let stats =
        tableStats "t" 1000L [ colStats "v" 1000L 0L (Some 0.0) (Some 1000.0) ] []

    let statsOf name = if name = "t" then Some stats else None
    let scan = Logical.Scan("t", ScanMethod.SeqScan)
    let v = Expr.Column { Qualifier = Some "t"; Name = "v" }

    let cmp op value =
        Expr.Binary(op, v, Expr.Literal(Literal.Int value))

    let filter predicate = Logical.Filter(predicate, scan)

    // [250, 750) = 500行（独立な積なら 0.75 * 0.75 = 562.5）。
    Assert.Equal(
        500.0,
        CostRows.estimateRowsWith
            statsOf
            (filter (Expr.Binary(BinaryOp.And, cmp BinaryOp.Ge 250L, cmp BinaryOp.Lt 750L))),
        9
    )

    // 冗長な下限は狭い方だけ（800行。積なら720）。
    Assert.Equal(
        800.0,
        CostRows.estimateRowsWith
            statsOf
            (filter (Expr.Binary(BinaryOp.And, cmp BinaryOp.Ge 100L, cmp BinaryOp.Ge 200L))),
        9
    )

    // 下限が上限を超える範囲は0（非定数述語の下限で1行）。
    Assert.Equal(
        1.0,
        CostRows.estimateRowsWith
            statsOf
            (filter (Expr.Binary(BinaryOp.And, cmp BinaryOp.Gt 700L, cmp BinaryOp.Lt 300L))),
        9
    )

[<Fact>]
let ``CostRows.estimateRowsWith: COALESCEで包んだEXISTSのIN集合も見積る`` () =
    let stats = tableStats "t" 10000L [ colStats "v" 100L 0L None None ] []
    let statsOf name = if name = "t" then Some stats else None
    let scan = Logical.Scan("t", ScanMethod.SeqScan)

    let membership =
        {
            Id = "set"
            Count = 100
            HasNull = false
            Contains = fun _ -> DbOk TruthValue.True
            Release = ignore
        }

    let inSet =
        Expr.InSet(Expr.Column { Qualifier = Some "t"; Name = "v" }, membership, false)

    let predicate =
        Expr.FuncCall("COALESCE", [ inSet; Expr.Literal(Literal.Bool false) ])

    // 集合がNDVを覆うので全行（COALESCEを既定の0.1にしない）。
    Assert.Equal(10000.0, CostRows.estimateRowsWith statsOf (Logical.Filter(predicate, scan)), 9)

    // NOT EXISTSはTRUEにならない（非定数述語の下限で1行）。
    Assert.Equal(1.0, CostRows.estimateRowsWith statsOf (Logical.Filter(Expr.Unary(UnaryOp.Not, predicate), scan)), 9)

[<Fact>]
let ``CostRows.estimateRowsWith: ワイルドカードの無いLIKEは等値で見積る`` () =
    let stats = tableStats "t" 1000L [ colStats "k" 1000L 0L None None ] []
    let statsOf name = if name = "t" then Some stats else None
    let scan = Logical.Scan("t", ScanMethod.SeqScan)

    let predicate =
        Expr.Like(Expr.Column { Qualifier = Some "t"; Name = "k" }, Expr.Literal(Literal.String "abc"), false, None)

    // NDV 1000の等値なので1行（LIKEの既定0.2なら200行）。
    Assert.Equal(1.0, CostRows.estimateRowsWith statsOf (Logical.Filter(predicate, scan)), 9)

[<Fact>]
let ``CostRows.estimateRowsWith: 算術式のNDVでGROUP BYとDISTINCTを上限化する`` () =
    let stats =
        tableStats "t" 10000L [ colStats "v" 10000L 0L (Some 0.0) (Some 10000.0) ] []

    let statsOf name = if name = "t" then Some stats else None
    let scan = Logical.Scan("t", ScanMethod.SeqScan)
    let v = Expr.Column { Qualifier = Some "t"; Name = "v" }

    let modulo = Expr.Binary(BinaryOp.Mod, v, Expr.Literal(Literal.Int 10L))
    Assert.Equal(10.0, CostRows.estimateRowsWith statsOf (Logical.Aggregate([ modulo ], [], scan)))

    let projected = Logical.Project([ { Expression = modulo; Alias = None } ], scan)
    Assert.Equal(10.0, CostRows.estimateRowsWith statsOf (Logical.Distinct projected))

    // 0..10000 を 10000 で割ると2通り。
    let divided = Expr.Binary(BinaryOp.Div, v, Expr.Literal(Literal.Int 10000L))
    Assert.Equal(2.0, CostRows.estimateRowsWith statsOf (Logical.Aggregate([ divided ], [], scan)))

[<Fact>]
let ``CostRows.estimateRowsWith: 0行の子のGROUP BY / DISTINCTと空の集合演算は0行`` () =
    let statsOf name =
        if name = "empty" then Some emptyStats else None

    let scan = Logical.Scan("empty", ScanMethod.SeqScan)

    let e =
        Expr.Column
            {
                Qualifier = Some "empty"
                Name = "id"
            }

    let agg =
        Logical.Aggregate([ e ], [ (AggFunc.Count, false, false, Expr.Star) ], scan)

    Assert.Equal(0.0, CostRows.estimateRowsWith statsOf agg)
    Assert.Equal(0.0, CostRows.estimateRowsWith statsOf (Logical.Distinct scan))
    // 枝が0本の集合演算は0行。
    Assert.Equal(0.0, CostRows.estimateRowsWith statsOf (Logical.SetOp(SetOperationKind.UnionAll, [])))

    // 統計が無いGROUP BYは子の行数をそのまま使う。
    let unknownScan = Logical.Scan("unknown", ScanMethod.SeqScan)

    let unknownAgg =
        Logical.Aggregate(
            [
                Expr.Column
                    {
                        Qualifier = Some "unknown"
                        Name = "id"
                    }
            ],
            [ (AggFunc.Count, false, false, Expr.Star) ],
            unknownScan
        )

    Assert.Equal(1000.0, CostRows.estimateRowsWith (fun _ -> None) unknownAgg)
