// ===========================================================================
// AggregateState.fsのテスト（集約アキュムレータ・DISTINCT退避・確定）
// ===========================================================================

module RykDb.AggregateStateTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsFixtures

[<Fact>]
let ``集約: DISTINCT集約の等値もSQL等値（INTEGERとDECIMAL）で判定する`` () =
    let op: Op = Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Decimal 1.0M |] |]
    let aggs = [ (AggFunc.Count, false, true, col "a") ]

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOps.aggregate schema2 [] aggs op))
        )

    Assert.Equal<int64>(1L, asInt rows.[0].[0])

[<Fact>]
let ``集約: COUNT / SUM / AVG / MIN / MAX`` () =
    let op =
        opOfRows
            [
                row [ SqlValue.Int 1L ]
                row [ SqlValue.Int 2L ]
                row [ SqlValue.Int 3L ]
                row [ SqlValue.Null ]
            ]

    let aggs =
        [
            AggFunc.Count, true, false, Expr.Literal Literal.Null
            AggFunc.Count, false, false, col "a"
            AggFunc.Sum, false, false, col "a"
            AggFunc.Avg, false, false, col "a"
            AggFunc.Min, false, false, col "a"
            AggFunc.Max, false, false, col "a"
        ]

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOps.aggregate schema2 [] aggs op))
        )

    Assert.Equal<int>(1, rows.Length)

    let r = rows.[0]
    // COUNT(*) はNULLを含むので4
    Assert.Equal<int64>(4L, asInt r.[0])
    // COUNT(列) はNULLを数えないので3
    Assert.Equal<int64>(3L, asInt r.[1])
    // SUMはNULLを無視して6
    Assert.Equal(6M, asDec r.[2])
    // AVG = 6 / 3 = 2
    Assert.Equal(2.0, asReal r.[3], 6)
    Assert.Equal<int64>(1L, asInt r.[4])
    Assert.Equal<int64>(3L, asInt r.[5])

[<Fact>]
let ``集約: SUM / AVGのREALと非数値`` () =
    // REALはREALのまま累積される
    let reals = opOfRows [ row [ SqlValue.Real 1.5 ]; row [ SqlValue.Real 2.5 ] ]

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOps.aggregate
                        schema2
                        []
                        [ AggFunc.Sum, false, false, col "a"; AggFunc.Avg, false, false, col "a" ]
                        reals
                ))
        )

    Assert.Equal(4.0, asReal rows.[0].[0], 6)
    Assert.Equal(2.0, asReal rows.[0].[1], 6)

    // 数値でない値はErrorになる（F15: 集約エラーは伝播する）
    let texts = opOfRows [ row [ SqlValue.Text "x" ] ]

    let r2 =
        UnlimitedOps.aggregate schema2 [] [ (AggFunc.Sum, false, false, col "a") ] texts

    expectError "SUM(文字列) は Error になる" r2

    // AVGで全行NULLは0除算せずNULL
    let nulls = opOfRows [ row [ SqlValue.Null ] ]

    let rows3 =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOps.aggregate schema2 [] [ (AggFunc.Avg, false, false, col "a") ] nulls))
        )

    Assert.True(SqlValue.isNull rows3.[0].[0])

[<Fact>]
let ``集約: DISTINCTの値が上限を超えても全集約関数が同じ結果`` () =
    withDir "aggregate-distinct-spill" (fun dir ->
        // 1グループに500行、値は0..49を繰り返す（ユニーク50個）。
        // グループ分割では割れないので、Seenの退避経路が必須。
        let op () =
            opOfRows [ for i in 0..499 -> row [ SqlValue.Int(int64 (i % 50)) ] ]

        let aggs =
            [
                AggFunc.Count, false, true, col "a"
                AggFunc.Sum, false, true, col "a"
                AggFunc.Avg, false, true, col "a"
                AggFunc.Min, false, true, col "a"
                AggFunc.Max, false, true, col "a"
            ]

        let baseline =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (UnlimitedOps.aggregate schema2 [] aggs (op ())))
            )

        let spilled =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (OpsAggregate.aggregate (tightBudget dir 1L) schema2 [] aggs (op ())))
            )

        Assert.Equal<int>(1, baseline.Length)
        Assert.Equal<string>(rowsText baseline, rowsText spilled)
        Assert.Equal<int64>(50L, asInt baseline.[0].[0])
        Assert.Equal<decimal>(1225M, asDec baseline.[0].[1])
        assertNoLeftoversDetailed dir)

[<Fact>]
let ``集約: 最後のスピル以降に溜まったDISTINCT値も結果に含める`` () =
    // 作業メモリ2048Bでは65個目でスピルし、残り35個は `Seen` に溜まったまま終わる。
    // finalizeが `Seen` をrunに含めないとCOUNTが65になり、Min/Maxも過小・過大のまま
    // 返っていた（実測65/100）。
    withDir "aggregate-distinct-spill-tail" (fun dir ->
        let op () =
            opOfRows [ for i in 0..99 -> row [ SqlValue.Int(int64 i) ] ]

        let aggs =
            [
                AggFunc.Count, false, true, col "a"
                AggFunc.Sum, false, true, col "a"
                AggFunc.Min, false, true, col "a"
                AggFunc.Max, false, true, col "a"
            ]

        let spilled =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (OpsAggregate.aggregate (tightBudget dir 2048L) schema2 [] aggs (op ())))
            )

        Assert.Equal<int64>(100L, asInt spilled.[0].[0])
        Assert.Equal<decimal>(4950M, asDec spilled.[0].[1])
        Assert.Equal<int64>(0L, asInt spilled.[0].[2])
        Assert.Equal<int64>(99L, asInt spilled.[0].[3])
        assertNoLeftoversDetailed dir)

[<Fact>]
let ``集約: DISTINCTの退避はNULLとREALも正しく扱う`` () =
    withDir "aggregate-distinct-spill-null" (fun dir ->
        let op () =
            opOfRows
                [
                    for i in 0..199 ->
                        row
                            [
                                if i % 7 = 0 then
                                    SqlValue.Null
                                else
                                    SqlValue.vReal (float (i % 11))
                            ]
                ]

        let aggs =
            [ AggFunc.Count, false, true, col "a"; AggFunc.Sum, false, true, col "a" ]

        let baseline =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (UnlimitedOps.aggregate schema2 [] aggs (op ())))
            )

        let spilled =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (OpsAggregate.aggregate (tightBudget dir 1L) schema2 [] aggs (op ())))
            )

        Assert.Equal<string>(rowsText baseline, rowsText spilled)
        assertNoLeftoversDetailed dir)

[<Fact>]
let ``集約: DISTINCTの退避ファイルは集約完了時点で消える`` () =
    withDir "aggregate-distinct-spill-cleanup" (fun dir ->
        let scope = ScanScope()

        let budget =
            { tightBudget dir 1L with
                Scope = Some scope
            }

        let op () =
            opOfRows [ for i in 0..199 -> row [ SqlValue.Int(int64 (i % 50)) ] ]

        let aggs = [ (AggFunc.Count, false, true, col "a") ]
        let result = ok (OpsAggregate.aggregate budget schema2 [] aggs (op ()))

        // aggregateは入力を読み切るので、退避した値の畳み込みもこの時点で終わっている。
        assertNoLeftoversDetailed dir

        // 出力を1行も読まずに打ち切っても（LIMIT 0相当）、残骸は出ない。
        let rows = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue result)
        Assert.Equal<int64>(50L, asInt rows.[0].[0])
        scope.DisposeAll()
        assertNoLeftoversDetailed dir)
