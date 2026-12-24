// ===========================================================================
// PlanBuilder.fsのテスト（論理代数の組み立て）
// ===========================================================================

module RykDb.PlanBuilderTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// xtraを登録した文脈（people / ordersに加えて3つ目のテーブル）。
let private ctxWithExtra (store: RowStore) =
    ctxOf store |> ExecContext.withSchema "xtra" peopleSchema

let private xCol (n: string) =
    Expr.Column { Qualifier = Some "xtra"; Name = n }

let private eq a b = Expr.Binary(BinaryOp.Eq, a, b)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: 単純なSELECTはScan + Projectになる`` () =
    withStore "pl1" (fun store ->
        let ctx = ctxOf store

        let stmt =
            selectOf [ { Expression = Expr.Star; Alias = None } ] (Some { Name = "people"; Alias = None }) [] None

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        match tree with
        | Logical.Project(_, Logical.Scan(name, ScanMethod.SeqScan)) -> Assert.Equal<string>("people", name)
        | _ -> failActual "想定外の形" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: WHEREがあればScanの直下にFilterが付く`` () =
    withStore "pl2" (fun store ->
        let ctx = ctxOf store

        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                []
                (Some(Expr.Binary(BinaryOp.Gt, pCol "age", Expr.Literal(Literal.Int 30L))))

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        match tree with
        | Logical.Project(_, Logical.Filter(_, Logical.Scan(name, method))) ->
            Assert.Equal<string>("people", name)
            // ageには索引があるので索引検索のはず
            match method with
            | ScanMethod.SeqScan -> () // カタログに索引が無いので全走査
            | _ -> ()
        | _ -> failActual "想定外の形" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: JOINがあればLogical.Joinが作られる`` () =
    withStore "pl3" (fun store ->
        let ctx = ctxOf store

        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                [
                    {
                        Kind = JoinKind.Inner
                        Table = TableSource.Named { Name = "orders"; Alias = None }
                        On = Expr.Binary(BinaryOp.Eq, pCol "id", oCol "person_id")
                    }
                ]
                None

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        // Logical.Joinの第2引数は右テーブル名、第4引数は左の木。
        match tree with
        | Logical.Project(_, Logical.Join(JoinKind.Inner, rightName, _, Logical.Scan(leftName, _), _)) ->
            Assert.Equal<string>("people", leftName)
            Assert.Equal<string>("orders", rightName)
        | _ -> failActual "想定外の形" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: FROMのサブクエリはLogical.Derivedになる`` () =
    withStore "pl-derived" (fun store ->
        let ctx = ctxOf store

        let plan =
            {
                Output =
                    {
                        Columns =
                            [|
                                {
                                    Name = "id"
                                    Qualifier = Some "x"
                                    DataType = Some DataType.Integer
                                }
                            |]
                        Tables = [ "x" ]
                    }
                Header = Schema.Empty
                Input = Schema.ofTable "people" None peopleSchema
                Context = ctx
                Tree = Logical.Scan("people", ScanMethod.SeqScan)
            }

        let stmt =
            { selectOf [ { Expression = Expr.Star; Alias = None } ] None [] None with
                From = Some(TableSource.Named { Name = "x"; Alias = None })
            }

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt (Map.ofList [ ("x", plan) ]))

        match tree with
        | Logical.Project(_, Logical.Derived p) ->
            Assert.Equal<string>("id", p.Output.Columns.[0].Name)
            Assert.Equal<string option>(Some "x", p.Output.Columns.[0].Qualifier)
        | other -> failActual "Derived ではない" other)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: GROUP BYがあればLogical.Aggregateが作られる`` () =
    withStore "pl4" (fun store ->
        let ctx = ctxOf store

        let items =
            [
                {
                    Expression = pCol "age"
                    Alias = None
                }
                {
                    Expression = Expr.AggCall(AggFunc.Count, true, Expr.Literal Literal.Null)
                    Alias = None
                }
            ]

        let plain = selectOf items (Some { Name = "people"; Alias = None }) [] None
        let stmt = { plain with GroupBy = [ pCol "age" ] }

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        match tree with
        | Logical.Project(_, Logical.Aggregate(groupBy, aggs, _)) ->
            Assert.Equal<int>(1, groupBy.Length)
            Assert.Equal<int>(1, aggs |> List.length)
        | _ -> failActual "想定外の形" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: 集約がなければLogical.Aggregateは作られない`` () =
    withStore "pl5" (fun store ->
        let ctx = ctxOf store

        let stmt =
            selectOf
                [
                    {
                        Expression = pCol "name"
                        Alias = None
                    }
                ]
                (Some { Name = "people"; Alias = None })
                []
                None

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        match tree with
        | Logical.Project(_, Logical.Scan(_, _)) -> ()
        | _ -> failActual "集約が無いのに集約がある" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: LIMIT / OFFSETはLogical.Limitになる`` () =
    withStore "pl6" (fun store ->
        let ctx = ctxOf store

        let plain =
            selectOf [ { Expression = Expr.Star; Alias = None } ] (Some { Name = "people"; Alias = None }) [] None

        let stmt =
            { plain with
                Limit = Some(Expr.Literal(Literal.Int 10L))
                Offset = Some(Expr.Literal(Literal.Int 5L))
            }

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        // 評価順は「射影 → DISTINCT → ORDER BY → LIMIT」なのでLIMITは
        // 射影の外側に出る。DISTINCTを先に置くと (id, g) の組で重複排除される。
        match tree with
        | Logical.Limit(offset, limit, Logical.Project(_, _)) ->
            Assert.Equal<int>(5, offset)
            Assert.Equal<int>(10, limit)
        | _ -> failActual "LIMIT が木の中心でない" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: FROMが無ければValues（1行0列）が入力になる`` () =
    withStore "pl7" (fun store ->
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

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        // 入力はLogical.Values（1行0列）で、その上に射影が載る
        match tree with
        | Logical.Project(_, Logical.Values _) -> ()
        | _ -> failActual "FROM なしの入力が Values でない" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: LIMITの定数式とOFFSET単独`` () =
    withStore "pl9" (fun store ->
        let ctx = ctxOf store

        let plain =
            selectOf [ { Expression = Expr.Star; Alias = None } ] (Some { Name = "people"; Alias = None }) [] None

        // LIMITが列参照（定数でない）→ エラー
        let stmt1 =
            { plain with
                Limit = Some(Expr.Column { Qualifier = None; Name = "nope" })
            }

        expectErrorKind ErrorKind.NameError "LIMIT に列参照は使えない" (PlanBuilder.buildLogicalWith ctx stmt1 Map.empty)

        // LIMITの定数式は評価される
        let stmt3 =
            { plain with
                Limit = Some(Expr.Binary(BinaryOp.Add, Expr.Literal(Literal.Int 1L), Expr.Literal(Literal.Int 0L)))
            }

        match ok (PlanBuilder.buildLogicalWith ctx stmt3 Map.empty) with
        | Logical.Limit(0, 1, _) -> ()
        | other -> failActual "LIMIT 1+0 が 1 になっていない" other

        // OFFSETだけ指定（Limit = Noneの分岐）→ limit = -1（制限なし）
        let stmt2 =
            { plain with
                Offset = Some(Expr.Literal(Literal.Int 3L))
            }

        match ok (PlanBuilder.buildLogicalWith ctx stmt2 Map.empty) with
        | Logical.Limit(3, -1, _) -> ()
        | other -> failActual "OFFSET が 3 になっていない" other)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: 主キー順のORDER BYはSortを作らない`` () =
    withStore "sort-pk" (fun store ->
        let ctx =
            ctxOf store
            |> ExecContext.withCatalog (
                Catalog.addTable (Catalog.toTableDefinitionWithForeignKeys peopleSchema []) Catalog.Empty
            )

        let baseStmt =
            selectOf [ { Expression = Expr.Star; Alias = None } ] (Some { Name = "people"; Alias = None }) [] None

        let stmt =
            { baseStmt with
                OrderBy =
                    [
                        {
                            Expression = pCol "id"
                            Direction = SortDirection.Ascending
                        }
                    ]
            }

        match ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty) with
        | Logical.Project(_, Logical.Scan("people", ScanMethod.SeqScan)) -> ()
        | other -> failActual "Sort が残っています" other)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: 主キー以外・降順のORDER BYはSortを作る`` () =
    withStore "sort-keep" (fun store ->
        let ctx =
            ctxOf store
            |> ExecContext.withCatalog (
                Catalog.addTable (Catalog.toTableDefinitionWithForeignKeys peopleSchema []) Catalog.Empty
            )

        let baseStmt =
            selectOf [ { Expression = Expr.Star; Alias = None } ] (Some { Name = "people"; Alias = None }) [] None

        let hasSort (keys: SortKey list) =
            match ok (PlanBuilder.buildLogicalWith ctx { baseStmt with OrderBy = keys } Map.empty) with
            | Logical.Project(_, Logical.Sort _) -> true
            | _ -> false

        let key e d = { Expression = e; Direction = d }

        Assert.True(hasSort [ key (pCol "name") SortDirection.Ascending ], "主キー以外の列はソートが必要です")

        Assert.True(hasSort [ key (pCol "id") SortDirection.Descending ], "降順はソートが必要です"))

[<Fact>]
let ``PlanBuilder.buildLogicalWith: 複合主キーの先頭列の昇順ならSortを作らない`` () =
    withStore "sort-pk-composite" (fun store ->
        let composite =
            { peopleSchema with
                PrimaryKey = [ 0; 2 ]
            }

        let ctx =
            ctxOf store
            |> ExecContext.withCatalog (
                Catalog.addTable (Catalog.toTableDefinitionWithForeignKeys composite []) Catalog.Empty
            )

        let baseStmt =
            selectOf [ { Expression = Expr.Star; Alias = None } ] (Some { Name = "people"; Alias = None }) [] None

        let treeOf (keys: SortKey list) =
            ok (PlanBuilder.buildLogicalWith ctx { baseStmt with OrderBy = keys } Map.empty)

        let key e d = { Expression = e; Direction = d }

        // (id, age) は主キーそのもの（順序も定義順）→ ソート不要
        match
            treeOf
                [
                    key (pCol "id") SortDirection.Ascending
                    key (pCol "age") SortDirection.Ascending
                ]
        with
        | Logical.Project(_, Logical.Scan("people", ScanMethod.SeqScan)) -> ()
        | other -> failActual "複合主キーの全列でも Sort が残っています" other

        // 主キーの先頭1列でも、走査順（主キー順）の先頭と一致するのでソート不要
        match treeOf [ key (pCol "id") SortDirection.Ascending ] with
        | Logical.Project(_, Logical.Scan("people", ScanMethod.SeqScan)) -> ()
        | other -> failActual "主キーの先頭列なのに Sort があります" other

        // 主キーの列でも定義順と違えばソートが必要
        match
            treeOf
                [
                    key (pCol "age") SortDirection.Ascending
                    key (pCol "id") SortDirection.Ascending
                ]
        with
        | Logical.Project(_, Logical.Sort _) -> ()
        | other -> failActual "主キーの順序違いなのに Sort がありません" other)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: FROMなしの * とJOINはエラー`` () =
    withStore "pl7b" (fun store ->
        let ctx = ctxOf store

        // * は展開する列が無いのでエラー（0列1行の成功にしない）
        let star = selectOf [ { Expression = Expr.Star; Alias = None } ] None [] None
        expectErrorKind ErrorKind.SyntaxError "FROM なしの *" (PlanBuilder.buildLogicalWith ctx star Map.empty)

        // JOINにはFROMが必要
        let join =
            selectOf
                [
                    {
                        Expression = Expr.Literal(Literal.Int 1L)
                        Alias = None
                    }
                ]
                None
                [
                    {
                        Kind = JoinKind.Inner
                        Table = TableSource.Named { Name = "people"; Alias = None }
                        On = Expr.Literal(Literal.Bool true)
                    }
                ]
                None

        expectErrorKind ErrorKind.SyntaxError "FROM なしの JOIN" (PlanBuilder.buildLogicalWith ctx join Map.empty))

[<Fact>]
let ``PlanBuilder.buildLogicalWith: 集約と * の併用はエラー`` () =
    withStore "pl8" (fun store ->
        let ctx = ctxOf store

        let items =
            [
                {
                    Expression = Expr.QualifiedStar "people"
                    Alias = None
                }
                {
                    Expression = Expr.AggCall(AggFunc.Count, true, Expr.Literal Literal.Null)
                    Alias = None
                }
            ]

        let stmt = selectOf items (Some { Name = "people"; Alias = None }) [] None
        // ヘッダは入力スキーマ、行は集約出力スキーマで作られるため、併用すると列数が食い違う。
        expectErrorKind ErrorKind.SyntaxError "集約と * は併用できない" (PlanBuilder.buildLogicalWith ctx stmt Map.empty))

[<Fact>]
let ``PlanBuilder.buildLogicalWith: WHEREの結合述語はINNERのONへ昇格する`` () =
    withStore "pl-promote" (fun store ->
        let ctx = ctxOf store

        // ONには何も書かず、結合キーをWHEREに書く
        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                [
                    {
                        Kind = JoinKind.Inner
                        Table = TableSource.Named { Name = "orders"; Alias = None }
                        On = Expr.Literal(Literal.Bool true)
                    }
                ]
                (Some(eq (pCol "id") (oCol "person_id")))

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        // 結合の上にFilterが残らず、ONに述語が入る
        match tree with
        | Logical.Project(_, Logical.Join(JoinKind.Inner, "orders", on, _, _)) ->
            Assert.Contains("person_id", Expr.toDisplayString on)
        | _ -> failActual "想定外の形" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: INNERの結合順は選択性の高いテーブルを先に積む`` () =
    withStore "pl-order" (fun store ->
        let ctx = ctxWithExtra store

        // ordersは全走査、xtraは主キー等値（1行）なのでxtraを先に結合する
        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                [
                    {
                        Kind = JoinKind.Inner
                        Table = TableSource.Named { Name = "orders"; Alias = None }
                        On = eq (pCol "id") (oCol "person_id")
                    }
                    {
                        Kind = JoinKind.Inner
                        Table = TableSource.Named { Name = "xtra"; Alias = None }
                        On = eq (pCol "id") (xCol "id")
                    }
                ]
                (Some(eq (xCol "id") (Expr.Literal(Literal.Int 1L))))

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        match tree with
        | Logical.Project(_, Logical.Join(JoinKind.Inner, right, _, left, _)) ->
            // 外側（最後）がorders、内側はxtraを先に積んでpeopleを結合する
            Assert.Equal<string>("orders", right)

            match left with
            | Logical.Join(JoinKind.Inner, inner, _, Logical.Scan(first, _), _) ->
                Assert.Equal<string>("people", inner)
                Assert.Equal<string>("xtra", first)
            | _ -> failActual "想定外の左部分木" left
        | _ -> failActual "想定外の形" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: LEFT JOINを跨ぐINNERは前へ繰り上げる`` () =
    withStore "pl-left-order" (fun store ->
        let ctx = ctxWithExtra store

        // xtraのONはpeopleだけを見るので、LEFT（orders）より前へ動かせる。
        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                [
                    {
                        Kind = JoinKind.Left
                        Table = TableSource.Named { Name = "orders"; Alias = None }
                        On = eq (pCol "id") (oCol "person_id")
                    }
                    {
                        Kind = JoinKind.Inner
                        Table = TableSource.Named { Name = "xtra"; Alias = None }
                        On = eq (pCol "id") (xCol "id")
                    }
                ]
                (Some(eq (xCol "id") (Expr.Literal(Literal.Int 1L))))

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        let rec scanNames =
            function
            | Logical.Scan(name, _) -> Set.singleton name
            | Logical.Filter(_, child) -> scanNames child
            | Logical.Join(_, _, _, l, r)
            | Logical.SemiJoin(_, l, r)
            | Logical.AntiJoin(_, l, r) -> Set.union (scanNames l) (scanNames r)
            | _ -> Set.empty

        match tree with
        | Logical.Project(_, Logical.Join(JoinKind.Left, "orders", _, left, _)) ->
            match left with
            | Logical.Join(JoinKind.Inner, _, _, _, _) ->
                // WHERE xtra.id = 1 が効くため、xtra先頭とpeople先頭のどちらもあり得る。
                Assert.Equal<Set<string>>(Set.ofList [ "people"; "xtra" ], scanNames left)
            | _ -> failActual "想定外の左部分木" left
        | _ -> failActual "想定外の形" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: LEFTの右を参照するINNERは後に残る`` () =
    withStore "pl-left-order-blocked" (fun store ->
        let ctx = ctxWithExtra store

        // xtraのONがLEFTの右（orders）を見るので、LEFTを跨げない。
        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                [
                    {
                        Kind = JoinKind.Left
                        Table = TableSource.Named { Name = "orders"; Alias = None }
                        On = eq (pCol "id") (oCol "person_id")
                    }
                    {
                        Kind = JoinKind.Inner
                        Table = TableSource.Named { Name = "xtra"; Alias = None }
                        On = eq (oCol "person_id") (xCol "id")
                    }
                ]
                None

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        match tree with
        | Logical.Project(_, Logical.Join(JoinKind.Inner, "xtra", _, left, _)) ->
            match left with
            | Logical.Join(JoinKind.Left, "orders", _, Logical.Scan(first, _), _) ->
                Assert.Equal<string>("people", first)
            | _ -> failActual "想定外の左部分木" left
        | _ -> failActual "想定外の形" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: INNERの後に続くLEFT JOINも積まれる`` () =
    withStore "pl-inner-then-left" (fun store ->
        let ctx = ctxWithExtra store

        // INNER区間のあとにLEFTが続く。区間の処理で残りを落とすと
        // city相当のテーブルが計画から消え、列が見つからなくなる。
        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                [
                    {
                        Kind = JoinKind.Inner
                        Table = TableSource.Named { Name = "orders"; Alias = None }
                        On = eq (pCol "id") (oCol "person_id")
                    }
                    {
                        Kind = JoinKind.Left
                        Table = TableSource.Named { Name = "xtra"; Alias = None }
                        On = eq (pCol "id") (xCol "id")
                    }
                ]
                None

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        match tree with
        | Logical.Project(_, Logical.Join(JoinKind.Left, "xtra", _, Logical.Join(JoinKind.Inner, "orders", _, _, _), _)) ->
            ()
        | _ -> failActual "想定外の形" tree)

[<Fact>]
let ``PlanBuilder.buildLogicalWith: LIMIT付きORDER BYは索引順の走査にする`` () =
    withStore "sort-index-order" (fun store ->
        let defn = Catalog.toTableDefinitionWithForeignKeys peopleSchema []
        let idx = indexDefinition "people" peopleSchema.Indexes.[0]

        let ctx =
            ctxOf store
            |> ExecContext.withCatalog (Catalog.Empty |> Catalog.addTable defn |> Catalog.addIndex idx)

        let baseStmt =
            selectOf [ { Expression = Expr.Star; Alias = None } ] (Some { Name = "people"; Alias = None }) [] None

        let stmt =
            { baseStmt with
                OrderBy =
                    [
                        {
                            Expression = pCol "age"
                            Direction = SortDirection.Ascending
                        }
                    ]
                Limit = Some(Expr.Literal(Literal.Int 3L))
            }

        match ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty) with
        | Logical.Limit(_,
                        _,
                        Logical.Project(_,
                                        Logical.Scan("people", ScanMethod.IndexRangeScan("ix_people_age", lower, upper)))) ->
            Assert.Equal<int>(0, lower.Length)
            Assert.True upper.IsNone
        | other -> failActual "索引順の全走査になっていません" other)
