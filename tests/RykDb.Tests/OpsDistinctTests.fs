// ===========================================================================
// OpsDistinct.fsのテスト（DISTINCT）
// ===========================================================================

module RykDb.OpsDistinctTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsFixtures

[<Fact>]
let ``distinct: キー順入力のストリーミング重複除去は隣接する重複を落とす`` () =
    // 入力が全列昇順であるときの経路（順序を仮定してよいのは呼び出し側の責務）。
    let op: Op =
        Op.ofArray
            [|
                [| SqlValue.Int 1L |]
                [| SqlValue.Int 1L |]
                [| SqlValue.Int 2L |]
                [| SqlValue.Int 2L |]
                [| SqlValue.Int 3L |]
            |]

    let rows =
        ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (UnlimitedOps.distinctOrdered op))

    Assert.Equal<int>(3, rows.Length)
    Assert.Equal<int64>(1L, asInt rows.[0].[0])
    Assert.Equal<int64>(2L, asInt rows.[1].[0])
    Assert.Equal<int64>(3L, asInt rows.[2].[0])

[<Fact>]
let ``distinct: 最初に現れた順序を保つ`` () =
    let op: Op =
        Op.ofArray
            [|
                [| SqlValue.Int 2L |]
                [| SqlValue.Int 1L |]
                [| SqlValue.Int 2L |]
                [| SqlValue.Int 1L |]
            |]

    let rows =
        ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (UnlimitedOps.distinct op))

    Assert.Equal<int>(2, rows.Length)
    Assert.Equal<int64>(2L, asInt rows.[0].[0])
    Assert.Equal<int64>(1L, asInt rows.[1].[0])

[<Fact>]
let ``distinct: SQL等値で同じ値（INTEGER / DECIMAL / REAL）は1行にまとめる`` () =
    // `1 = 1.0` は真なのでDISTINCTも同じ値として扱う（先頭の行を残す）。
    let op: Op =
        Op.ofArray
            [|
                [| SqlValue.Int 1L |]
                [| SqlValue.Decimal 1.0M |]
                [| SqlValue.Decimal 1.00M |]
                [| SqlValue.Real 1.0 |]
                [| SqlValue.Int 2L |]
            |]

    let rows =
        ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (UnlimitedOps.distinct op))

    Assert.Equal<int>(2, rows.Length)
    Assert.Equal(SqlValue.Int 1L, rows.[0].[0])
    Assert.Equal(SqlValue.Int 2L, rows.[1].[0])

[<Fact>]
let ``distinct: 上限を超えて退避しても結果と順序が変わらない`` () =
    withDir "distinct-spill" (fun dir ->
        // 37種類の行が繰り返し現れる（300行）。
        let op () =
            opOfRows
                [
                    for i in 0..299 -> row [ SqlValue.Int(int64 (i % 37)); SqlValue.Int(int64 (i % 37)) ]
                ]

        let baseline =
            ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (UnlimitedOps.distinct (op ())))

        // 1行目から退避する極小バジェット。
        let spilled =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (OpsDistinct.distinct (tightBudget dir 1L) (op ()))
            )

        // メモリと退避が混ざる中間のバジェット。
        let mixed =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (OpsDistinct.distinct (tightBudget dir 2000L) (op ()))
            )

        Assert.Equal<int>(37, baseline.Length)
        Assert.Equal<string>(rowsText baseline, rowsText spilled)
        Assert.Equal<string>(rowsText baseline, rowsText mixed)
        // 最初に現れた順序（0, 1, 2, ...）が保たれている。
        Assert.Equal<int64>(0L, asInt baseline.[0].[0])
        Assert.Equal<int64>(36L, asInt baseline.[36].[0])

        // 一時ファイルは残らない。
        assertNoLeftoversDetailed dir)
