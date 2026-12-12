// ===========================================================================
// ScanPlanner.fsのテスト（テーブルの束縛と走査方法の選択）
// ===========================================================================

module RykDb.ScanPlannerTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``ScanPlanner.chooseScanMethod: 等価条件があれば主キー検索にする`` () =
    withStore "an1" (fun store ->
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })
        let pred = Expr.Binary(BinaryOp.Eq, pCol "id", Expr.Literal(Literal.Int 1L))
        let m = ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ pred ])

        match m with
        | ScanMethod.PkLookup values ->
            Assert.Equal<int>(1, values.Length)
            Assert.Equal<int64>(1L, asInt values.[0])
        | _ -> failActual "主キー検索になっていません" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethod: 索引があれば索引検索にする`` () =
    withStore "an3" (fun store ->
        let ix = indexDefinition "people" peopleSchema.Indexes.[0]
        let catalog = Catalog.addIndex ix Catalog.Empty
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })
        let pred = Expr.Binary(BinaryOp.Eq, pCol "age", Expr.Literal(Literal.Int 30L))
        let m = ok (ScanPlanner.chooseScanMethod (fun _ -> None) b catalog [ pred ])

        match m with
        | ScanMethod.IndexLookup(name, values) ->
            Assert.Equal<string>("ix_people_age", name)
            Assert.Equal<int64>(30L, asInt values.[0])
        | _ -> failActual "索引検索になっていません" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethod: ANDの奥と左右対称の等価条件を探せる`` () =
    withStore "an5" (fun store ->
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })
        // 最初のconjunctは等価ではない → 2番目が採用される
        let first = Expr.Binary(BinaryOp.Gt, pCol "age", Expr.Literal(Literal.Int 30L))
        let second = Expr.Binary(BinaryOp.Eq, pCol "id", Expr.Literal(Literal.Int 7L))

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ first; second ]) with
        | ScanMethod.PkLookup values -> Assert.Equal<int64>(7L, asInt values.[0])
        | m -> failActual "PkLookup ではない" m

        // 値 = 列 の順（左右対称）でも探せる
        let reversed = Expr.Binary(BinaryOp.Eq, Expr.Literal(Literal.Int 8L), pCol "id")

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ reversed ]) with
        | ScanMethod.PkLookup values -> Assert.Equal<int64>(8L, asInt values.[0])
        | m -> failActual "PkLookup ではない" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethod: 1つのconjunct内のANDも掘れる`` () =
    withStore "an7" (fun store ->
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })

        // 左の枝で見つかる（searchのSome r経路）
        let leftHit =
            Expr.Binary(
                BinaryOp.And,
                Expr.Binary(BinaryOp.Eq, pCol "id", Expr.Literal(Literal.Int 9L)),
                Expr.Binary(BinaryOp.Gt, pCol "age", Expr.Literal(Literal.Int 30L))
            )

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ leftHit ]) with
        | ScanMethod.PkLookup values -> Assert.Equal<int64>(9L, asInt values.[0])
        | m -> failActual "PkLookup ではない" m

        // 左の枝では見つからず右で見つかる（searchのNone → 右の経路）
        let rightHit =
            Expr.Binary(
                BinaryOp.And,
                Expr.Binary(BinaryOp.Gt, pCol "age", Expr.Literal(Literal.Int 30L)),
                Expr.Binary(BinaryOp.Eq, pCol "id", Expr.Literal(Literal.Int 10L))
            )

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ rightHit ]) with
        | ScanMethod.PkLookup values -> Assert.Equal<int64>(10L, asInt values.[0])
        | m -> failActual "PkLookup ではない" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethod: 負のリテラルは等値条件に使える`` () =
    withStore "an6" (fun store ->
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })

        // 整数の単項マイナス → 主キー検索
        let negInt =
            Expr.Binary(BinaryOp.Eq, pCol "id", Expr.Unary(UnaryOp.Neg, Expr.Literal(Literal.Int 5L)))

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ negInt ]) with
        | ScanMethod.PkLookup values -> Assert.Equal<int64>(-5L, asInt values.[0])
        | m -> failActual "PkLookup ではない" m

        // 実数の単項マイナスも定数として解釈される（索引が無いので結果は全走査）
        let negReal =
            Expr.Binary(BinaryOp.Eq, pCol "age", Expr.Unary(UnaryOp.Neg, Expr.Literal(Literal.Real 1.5)))

        Assert.Equal<ScanMethod>(
            ScanMethod.SeqScan,
            ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ negReal ])
        )

        // 数値でない単項マイナスは定数とみなさない
        let negText =
            Expr.Binary(BinaryOp.Eq, pCol "id", Expr.Unary(UnaryOp.Neg, Expr.Literal(Literal.String "x")))

        Assert.Equal<ScanMethod>(
            ScanMethod.SeqScan,
            ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ negText ])
        ))

[<Fact>]
let ``ScanPlanner.chooseScanMethod: 複合主キーは全列一致のときだけPkLookup`` () =
    withStore "an-comp" (fun store ->
        let schema =
            {
                Name = "pairs"
                Storage = Keyspace.table "pairs"
                Columns =
                    [
                        pkCol "a" DataType.Integer
                        pkCol "b" DataType.Integer
                        col "v" DataType.Text
                    ]
                PrimaryKey = [ 0; 1 ]
                Indexes = []
            }

        let ctx = ExecContext.create store None |> ExecContext.withSchema "pairs" schema
        let b = ok (ScanPlanner.bindTable ctx { Name = "pairs"; Alias = None })

        let eq name value =
            Expr.Binary(
                BinaryOp.Eq,
                Expr.Column
                    {
                        Qualifier = Some "pairs"
                        Name = name
                    },
                Expr.Literal value
            )

        // 列の順序が逆でも主キー順に組み立てる
        let preds = [ eq "b" (Literal.Int 2L); eq "a" (Literal.Int 1L) ]

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty preds) with
        | ScanMethod.PkLookup values ->
            Assert.Equal<int>(2, values.Length)
            Assert.Equal<int64>(1L, asInt values.[0])
            Assert.Equal<int64>(2L, asInt values.[1])
        | m -> failActual "PkLookup ではない" m

        // 先頭1列だけの一致は主キー前置走査
        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ eq "a" (Literal.Int 1L) ]) with
        | ScanMethod.PkPrefixScan(columns, values) ->
            Assert.Equal<string list>([ "a" ], columns)
            Assert.Equal<int>(1, values.Length)
            Assert.Equal<int64>(1L, asInt values.[0])
        | m -> failActual "PkPrefixScan ではない" m

        // キー列の型と違うリテラルは全走査（比較時に型エラーにする）
        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ eq "a" (Literal.String "1") ]) with
        | ScanMethod.SeqScan -> ()
        | m -> failActual "SeqScan ではない" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethod: 複合索引は前置等値 + 範囲でIndexRangeScan`` () =
    withStore "an-comp-range" (fun store ->
        let schema =
            {
                Name = "pairs"
                Storage = Keyspace.table "pairs"
                Columns = [ col "a" DataType.Integer; col "b" DataType.Integer; col "v" DataType.Text ]
                PrimaryKey = []
                Indexes =
                    [
                        {
                            Name = "ix_pair"
                            Storage = Keyspace.index "ix_pair"
                            Columns = [ "a"; "b" ]
                            Unique = false
                        }
                    ]
            }

        let ctx = ExecContext.create store None |> ExecContext.withSchema "pairs" schema
        let b = ok (ScanPlanner.bindTable ctx { Name = "pairs"; Alias = None })
        let ix = indexDefinition "pairs" schema.Indexes.[0]
        let catalog = Catalog.addIndex ix Catalog.Empty

        let colRef name =
            Expr.Column
                {
                    Qualifier = Some "pairs"
                    Name = name
                }

        let preds =
            [
                Expr.Binary(BinaryOp.Eq, colRef "a", Expr.Literal(Literal.Int 1L))
                Expr.Binary(BinaryOp.Gt, colRef "b", Expr.Literal(Literal.Int 2L))
            ]

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b catalog preds) with
        | ScanMethod.IndexRangeScan(name, lower, upper) ->
            Assert.Equal<string>("ix_pair", name)
            Assert.Equal<int>(2, lower.Length)
            Assert.Equal<int64>(1L, asInt lower.[0])
            Assert.Equal<int64>(2L, asInt lower.[1])
            Assert.True upper.IsNone
        | m -> failActual "IndexRangeScan ではない" m

        // 前置aの等値が無ければ全走査
        let onlyRange = Expr.Binary(BinaryOp.Gt, colRef "b", Expr.Literal(Literal.Int 2L))

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b catalog [ onlyRange ]) with
        | ScanMethod.SeqScan -> ()
        | m -> failActual "SeqScan ではない" m

        // 全列等値 → IndexLookup（複合索引でも使う）
        let bothEq =
            [
                Expr.Binary(BinaryOp.Eq, colRef "a", Expr.Literal(Literal.Int 1L))
                Expr.Binary(BinaryOp.Eq, colRef "b", Expr.Literal(Literal.Int 2L))
            ]

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b catalog bothEq) with
        | ScanMethod.IndexLookup(name, values) ->
            Assert.Equal<string>("ix_pair", name)
            Assert.Equal<int>(2, values.Length)
            Assert.Equal<int64>(1L, asInt values.[0])
            Assert.Equal<int64>(2L, asInt values.[1])
        | m -> failActual "IndexLookup ではない" m

        // 前置1列だけの等値 → IndexLookup（全列でなくても先頭から連続していれば使う）
        let onlyPrefix = Expr.Binary(BinaryOp.Eq, colRef "a", Expr.Literal(Literal.Int 1L))

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b catalog [ onlyPrefix ]) with
        | ScanMethod.IndexLookup(name, values) ->
            Assert.Equal<string>("ix_pair", name)
            Assert.Equal<int>(1, values.Length)
            Assert.Equal<int64>(1L, asInt values.[0])
        | m -> failActual "IndexLookup ではない" m

        // 先頭でない列だけの等値は索引の前置にならない → SeqScan
        let onlySecond = Expr.Binary(BinaryOp.Eq, colRef "b", Expr.Literal(Literal.Int 2L))

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b catalog [ onlySecond ]) with
        | ScanMethod.SeqScan -> ()
        | m -> failActual "SeqScan ではない" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethod: LIKE 'prefix%' は索引の範囲走査にする`` () =
    withStore "an-like" (fun store ->
        let schema =
            {
                Name = "items"
                Storage = Keyspace.table "items"
                Columns = [ col "id" DataType.Integer; col "s" DataType.Text ]
                PrimaryKey = [ 0 ]
                Indexes =
                    [
                        {
                            Name = "ix_s"
                            Storage = Keyspace.index "ix_s"
                            Columns = [ "s" ]
                            Unique = false
                        }
                    ]
            }

        let ctx = ExecContext.create store None |> ExecContext.withSchema "items" schema
        let b = ok (ScanPlanner.bindTable ctx { Name = "items"; Alias = None })
        let ix = indexDefinition "items" schema.Indexes.[0]
        let catalog = Catalog.addIndex ix Catalog.Empty

        let pred =
            Expr.Like(
                Expr.Column { Qualifier = Some "items"; Name = "s" },
                Expr.Literal(Literal.String "ab%"),
                false,
                None
            )

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b catalog [ pred ]) with
        | ScanMethod.IndexRangeScan(name, lower, upper) ->
            Assert.Equal<string>("ix_s", name)
            Assert.Equal<int>(1, lower.Length)
            Assert.Equal<string>("ab", asText lower.[0])
            Assert.True upper.IsSome
            Assert.Equal<string>("ac", asText (expectSome "upper" upper).[0])
        | m -> failActual "IndexRangeScan ではない" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethod: 等価条件があっても索引が無ければ全走査`` () =
    withStore "an2" (fun store ->
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })

        // nameには索引が無い
        let pred =
            Expr.Binary(BinaryOp.Eq, pCol "name", Expr.Literal(Literal.String "alice"))

        let m = ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ pred ])
        Assert.Equal<ScanMethod>(ScanMethod.SeqScan, m))

[<Fact>]
let ``ScanPlanner.chooseScanMethod: 等価条件が無ければ全走査`` () =
    withStore "an4" (fun store ->
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })
        let pred = Expr.Binary(BinaryOp.Gt, pCol "age", Expr.Literal(Literal.Int 30L))
        let m = ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ pred ])
        Assert.Equal<ScanMethod>(ScanMethod.SeqScan, m))

[<Fact>]
let ``ScanPlanner.chooseScanMethodWith: 統計があると選択性の高い索引を選ぶ`` () =
    withStore "an-stats-index" (fun store ->
        let schema =
            {
                Name = "multi"
                Storage = Keyspace.table "multi"
                Columns =
                    [
                        pkCol "id" DataType.Integer
                        col "a" DataType.Integer
                        col "b" DataType.Integer
                    ]
                PrimaryKey = [ 0 ]
                Indexes =
                    [
                        {
                            Name = "ix_multi_a"
                            Storage = Keyspace.index "ix_multi_a"
                            Columns = [ "a" ]
                            Unique = false
                        }
                        {
                            Name = "ix_multi_b"
                            Storage = Keyspace.index "ix_multi_b"
                            Columns = [ "b" ]
                            Unique = false
                        }
                    ]
            }

        let ctx = ExecContext.create store None |> ExecContext.withSchema "multi" schema
        let b = ok (ScanPlanner.bindTable ctx { Name = "multi"; Alias = None })

        let catalog =
            schema.Indexes
            |> List.fold (fun c ix -> Catalog.addIndex (indexDefinition "multi" ix) c) Catalog.Empty

        let colRef name =
            Expr.Column
                {
                    Qualifier = Some "multi"
                    Name = name
                }

        let eq name value =
            Expr.Binary(BinaryOp.Eq, colRef name, Expr.Literal(Literal.Int value))

        let stats =
            tableStats
                "multi"
                1000L
                [
                    colStats "id" 1000L 0L None None
                    colStats "a" 2L 0L None None
                    colStats "b" 100L 0L None None
                ]
                [ idxStats "ix_multi_a" [ "a" ] [ 2L ]; idxStats "ix_multi_b" [ "b" ] [ 100L ] ]

        let statsOf name =
            if SqlName.equal name "multi" then Some stats else None

        match ok (ScanPlanner.chooseScanMethod statsOf b catalog [ eq "a" 0L; eq "b" 500L ]) with
        | ScanMethod.IndexLookup(name, values) ->
            Assert.Equal<string>("ix_multi_b", name)
            Assert.Equal<int64>(500L, asInt values.[0])
        | m -> failActual "選択性の高い索引になっていません" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethodWith: 索引で十分に絞れない等値は全走査`` () =
    withStore "an-stats-wide" (fun store ->
        let schema =
            {
                Name = "multi"
                Storage = Keyspace.table "multi"
                Columns = [ pkCol "id" DataType.Integer; col "a" DataType.Integer ]
                PrimaryKey = [ 0 ]
                Indexes =
                    [
                        {
                            Name = "ix_multi_a"
                            Storage = Keyspace.index "ix_multi_a"
                            Columns = [ "a" ]
                            Unique = false
                        }
                    ]
            }

        let ctx = ExecContext.create store None |> ExecContext.withSchema "multi" schema
        let b = ok (ScanPlanner.bindTable ctx { Name = "multi"; Alias = None })

        let catalog =
            Catalog.addIndex (indexDefinition "multi" schema.Indexes.[0]) Catalog.Empty

        let pred =
            Expr.Binary(
                BinaryOp.Eq,
                Expr.Column { Qualifier = Some "multi"; Name = "a" },
                Expr.Literal(Literal.Int 0L)
            )

        let stats =
            tableStats
                "multi"
                1000L
                [ colStats "id" 1000L 0L None None; colStats "a" 2L 0L None None ]
                [ idxStats "ix_multi_a" [ "a" ] [ 2L ] ]

        let statsOf name =
            if SqlName.equal name "multi" then Some stats else None

        Assert.Equal<ScanMethod>(ScanMethod.SeqScan, ok (ScanPlanner.chooseScanMethod statsOf b catalog [ pred ])))

[<Fact>]
let ``ScanPlanner.chooseScanMethodWith: 統計があると上限だけの主キー範囲をRangeScanにする`` () =
    withStore "an-stats-upper" (fun store ->
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })
        let pred = Expr.Binary(BinaryOp.Lt, pCol "id", Expr.Literal(Literal.Int 10L))

        let stats =
            tableStats "people" 500L [ colStats "id" 500L 0L (Some 0.0) (Some 499.0) ] []

        let statsOf name =
            if SqlName.equal name "people" then Some stats else None

        match ok (ScanPlanner.chooseScanMethod statsOf b Catalog.Empty [ pred ]) with
        | ScanMethod.RangeScan("people", lower, upper) ->
            Assert.Equal<int>(0, lower.Length)
            Assert.Equal<int64>(10L, asInt (expectSome "upper" upper).[0])
        | m -> failActual "RangeScan ではない" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethodWith: 定数式をPkLookupの値へ畳み込む`` () =
    withStore "an-stats-const" (fun store ->
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })
        let one = Expr.Literal(Literal.Int 1L)
        let pred = Expr.Binary(BinaryOp.Eq, pCol "id", Expr.Binary(BinaryOp.Add, one, one))

        let stats =
            tableStats "people" 500L [ colStats "id" 500L 0L (Some 0.0) (Some 499.0) ] []

        let statsOf name =
            if SqlName.equal name "people" then Some stats else None

        match ok (ScanPlanner.chooseScanMethod statsOf b Catalog.Empty [ pred ]) with
        | ScanMethod.PkLookup values -> Assert.Equal<int64>(2L, asInt values.[0])
        | m -> failActual "PkLookup ではない" m)

[<Fact>]
let ``ScanPlanner.chooseScanMethod: 20000段のANDをchooseScanMethodしてもスタックを食わない`` () =
    withStore "an8" (fun store ->
        let b = ok (ScanPlanner.bindTable (ctxOf store) { Name = "people"; Alias = None })
        // 左結合のANDの最深部に等値条件を置く。探索が非末尾だと、
        // この条件にたどり着くまでにスタックが積もる。
        let hit = Expr.Binary(BinaryOp.Eq, pCol "id", Expr.Literal(Literal.Int 42L))
        let miss = Expr.Binary(BinaryOp.Gt, pCol "age", Expr.Literal(Literal.Int 30L))

        let deep =
            List.init 20_000 (fun _ -> miss)
            |> List.fold (fun acc p -> Expr.Binary(BinaryOp.And, acc, p)) hit

        match ok (ScanPlanner.chooseScanMethod (fun _ -> None) b Catalog.Empty [ deep ]) with
        | ScanMethod.PkLookup values -> Assert.Equal<int64>(42L, asInt values.[0])
        | m -> failActual "PkLookup ではない" m)
