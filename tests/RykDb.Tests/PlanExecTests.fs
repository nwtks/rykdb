// ===========================================================================
// PlanExec.fsのテスト（実行・列マスク・結合プラン）
// ===========================================================================

module RykDb.PlanExecTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``OptimizerExec.exec: 右が結合の部分木（bushy）でも実行できる`` () =
    withSession "bushy" (fun db ->
        let db = exec db "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE c (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "INSERT INTO a VALUES (1,10),(2,20)"
        let db = exec db "INSERT INTO b VALUES (1,10),(2,20)"
        let db = exec db "INSERT INTO c VALUES (1,10),(2,20),(3,30)"

        let stmt =
            match parseOneOk "SELECT a.id FROM a JOIN b ON a.k = b.k JOIN c ON b.k = c.k" with
            | Statement.Select s -> s
            | other -> failwithf "SELECT ではありません: %A" other

        let plan = ok (db.PrepareSelect stmt)
        let scan name = Logical.Scan(name, ScanMethod.SeqScan)

        let col q n =
            Expr.Column { Qualifier = Some q; Name = n }

        let eq x y = Expr.Binary(BinaryOp.Eq, x, y)

        // a ⋈ (b ⋈ c) のbushy木（右が結合の部分木）。
        let innerTree =
            Logical.Join(JoinKind.Inner, "c", eq (col "b" "k") (col "c" "k"), scan "b", scan "c")

        let bushy =
            Logical.Join(JoinKind.Inner, "", eq (col "a" "k") (col "b" "k"), scan "a", innerTree)

        let tree =
            Logical.Project(
                [
                    {
                        Expression = col "a" "id"
                        Alias = None
                    }
                ],
                bushy
            )

        let rows =
            try
                let op = ok (PlanExec.exec plan.Context tree plan.Input)

                ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
                |> Array.map (fun row -> asInt row.[0])
            finally
                plan.Context.Scope.DisposeAll()

        // 左深のSQL実行と同じ結果になる。
        Assert.Equal<int64 list>([ 1L; 2L ], rows |> Array.sort |> Array.toList))

[<Fact>]
let ``OptimizerExec.exec: RangeScanは主キー範囲の走査として実行できる`` () =
    withStore "ex-range" (fun store ->
        let ctx = ctxOf store
        let schema = Schema.ofTable "people" None peopleSchema

        // 主キー範囲 [1, 9] の走査は空のストアでは0行になる。
        let tree =
            Logical.Scan(
                "people",
                ScanMethod.RangeScan("ix_people_age", [| SqlValue.Int 1L |], Some [| SqlValue.Int 9L |])
            )

        let rows =
            ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (ok (PlanExec.exec ctx tree schema)))

        Assert.Empty rows)

[<Fact>]
let ``OptimizerExec.exec: Join右側のスキーマが引けなくても空スキーマで続行する`` () =
    withStore "ex-defschema" (fun store ->
        let ctx = ctxOf store
        let schema = Schema.ofTable "people" None peopleSchema

        // 登録に無いJoin名（defaultSchemaのError経路）
        let tree =
            Logical.Join(
                JoinKind.Inner,
                "missing",
                Expr.Literal(Literal.Bool true),
                Logical.Scan("people", ScanMethod.SeqScan),
                Logical.Scan("people", ScanMethod.SeqScan)
            )

        let rows =
            ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (ok (PlanExec.exec ctx tree schema)))

        Assert.Empty rows)

[<Fact>]
let ``OptimizerExec.exec: Filterの下のラッパーを透過する`` () =
    withStore "ex-wrappers" (fun store ->
        let ctx = ctxOf store
        let schema = Schema.ofTable "people" None peopleSchema
        let p = Expr.Literal(Literal.Bool true)
        let scan = Logical.Scan("people", ScanMethod.SeqScan)

        // outputOfがstripWrappersで中身まで降りること（Limit / Distinct / Sort / Having / Project）
        let wrappers =
            [
                Logical.Limit(0, 0, scan)
                Logical.Distinct scan
                Logical.Sort(
                    [
                        {
                            Expression = pCol "id"
                            Direction = SortDirection.Ascending
                        }
                    ],
                    scan
                )
                Logical.Having(p, [], [], scan)
                Logical.Project([ { Expression = Expr.Star; Alias = None } ], scan)
            ]

        for w in wrappers do
            let rows =
                ok (
                    Op.toArrayLimited
                        System.Int64.MaxValue
                        System.Int64.MaxValue
                        (ok (PlanExec.exec ctx (Logical.Filter(p, w)) schema))
                )

            Assert.Empty rows)

[<Fact>]
let ``OptimizerExec.exec: 列マスクを1回だけ求め、execは再利用する`` () =
    withSession "prepare-mask" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)"
        let db2 = exec db1 "CREATE INDEX ix_a ON t (a)"
        let db3 = exec db2 "INSERT INTO t VALUES (1, 10, 'x'), (2, 20, 'y')"

        let stmt = parseSelectOk "SELECT b FROM t WHERE a > 0"

        match db3.PrepareSelect stmt with
        | Error e -> Assert.Fail $"計画できません: {DbError.toDisplayString e}"
        | Ok plan ->
            // 計画時に列マスクが埋まっている。
            Assert.False plan.Context.ScanNeeds.IsEmpty

            // 同じ文脈で2回実行しても結果が同じ（マスクを使い回しても壊れない）。
            let textOf (rows: Row array) =
                rows
                |> Array.map (fun r -> r |> Array.map SqlLiteral.toSqlLiteral |> String.concat ",")
                |> String.concat "|"

            let first =
                ok (
                    Op.toArrayLimited
                        System.Int64.MaxValue
                        System.Int64.MaxValue
                        (ok (PlanExec.exec plan.Context plan.Tree plan.Input))
                )

            let second =
                ok (
                    Op.toArrayLimited
                        System.Int64.MaxValue
                        System.Int64.MaxValue
                        (ok (PlanExec.exec plan.Context plan.Tree plan.Input))
                )

            Assert.Equal<string>(textOf first, textOf second)
            Assert.Equal<int>(2, first.Length)
            plan.Context.Scope.DisposeAll())

[<Fact>]
let ``OptimizerExec.exec: 結合プランも計画時に決めて再利用する`` () =
    withSession "prepare-join" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db3 = exec db2 "INSERT INTO a VALUES (1, 1), (2, 2)"
        let db4 = exec db3 "INSERT INTO b VALUES (1, 1), (2, 2)"

        let stmt =
            parseSelectOk "SELECT a.id, b.id FROM a JOIN b ON a.k = b.k ORDER BY a.id"

        match db4.PrepareSelect stmt with
        | Error e -> Assert.Fail $"計画できません: {DbError.toDisplayString e}"
        | Ok plan ->
            Assert.False(plan.Context.ScanNeeds.IsEmpty)
            Assert.False(plan.Context.JoinPlans.IsEmpty)

            let textOf (rows: Row array) =
                rows
                |> Array.map (fun r -> r |> Array.map SqlLiteral.toSqlLiteral |> String.concat ",")
                |> String.concat "|"

            let first =
                ok (
                    Op.toArrayLimited
                        System.Int64.MaxValue
                        System.Int64.MaxValue
                        (ok (PlanExec.exec plan.Context plan.Tree plan.Input))
                )

            let second =
                ok (
                    Op.toArrayLimited
                        System.Int64.MaxValue
                        System.Int64.MaxValue
                        (ok (PlanExec.exec plan.Context plan.Tree plan.Input))
                )

            Assert.Equal<string>(textOf first, textOf second)
            Assert.Equal<int>(2, first.Length)
            plan.Context.Scope.DisposeAll())

[<Fact>]
let ``OptimizerExec.exec: Joinの左右でエラーになった木はErrorを返す`` () =
    withStore "ex-joinerr" (fun store ->
        let ctx = ctxOf store
        let schema = Schema.ofTable "people" None peopleSchema
        let on = Expr.Literal(Literal.Bool true)

        // 左部分木の実行が失敗する（descendのError経路）
        let badLeft =
            Logical.Join(
                JoinKind.Inner,
                "people",
                on,
                Logical.Scan("missing", ScanMethod.SeqScan),
                Logical.Scan("people", ScanMethod.SeqScan)
            )

        expectError "左部分木の失敗が伝播していません" (PlanExec.exec ctx badLeft schema)

        // 右部分木の実行が失敗する（unwindのError経路）
        let badRight =
            Logical.Join(
                JoinKind.Inner,
                "people",
                on,
                Logical.Scan("people", ScanMethod.SeqScan),
                Logical.Scan("missing", ScanMethod.SeqScan)
            )

        expectError "右部分木の失敗が伝播していません" (PlanExec.exec ctx badRight schema)

        // 右部分木のmaterializeが失敗する（join実行時のError経路）。
        // 行があるValuesにできない式を評価させる（行が無いと評価されない）。
        let badCol = Expr.Column { Qualifier = None; Name = "nope" }
        let failingRight = Logical.Filter(badCol, Logical.Values [| SqlValue.Int 1L |])

        let badJoin =
            Logical.Join(JoinKind.Inner, "people", on, Logical.Scan("people", ScanMethod.SeqScan), failingRight)

        expectError "右の評価失敗が join で伝播していません" (PlanExec.exec ctx badJoin schema))

[<Fact>]
let ``末尾再帰: 50000段の論理木でも列マスクを求められる`` () =
    withStore "ex-deep-needs" (fun store ->
        let ctx = ctxOf store
        let p = Expr.Literal(Literal.Bool true)

        let tree =
            List.fold (fun child _ -> Logical.Filter(p, child)) (Logical.Values [| SqlValue.Int 1L |]) [ 1..50000 ]

        // scanNeedsMasksが明示スタックで深い木をたどること。
        // 行の取り出しはOpの深さに比例するため行わず、演算子の組み立てまでを確かめる。
        ok (PlanExec.exec ctx tree Schema.Empty) |> ignore)
