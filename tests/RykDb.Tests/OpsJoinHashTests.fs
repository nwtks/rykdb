// ===========================================================================
// OpsJoinHash.fsのテスト（メモリ上のハッシュ結合）
// ===========================================================================

module RykDb.OpsJoinHashTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsJoinFixtures

[<Fact>]
let ``結合: ハッシュINNER JOIN`` () =
    let left =
        Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |]; [| SqlValue.Int 3L |] |]

    let right = Op.ofArray [| [| SqlValue.Int 2L |]; [| SqlValue.Int 3L |] |]

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.innerJoinHash leftSchema left [| 0 |] rightSchema right [| 0 |] None))
        )

    Assert.Equal<int>(2, rows.Length)
    Assert.Equal<int64>(2L, asInt rows.[0].[0])
    Assert.Equal<int64>(3L, asInt rows.[1].[0])

[<Fact>]
let ``結合: ハッシュLEFT JOINは一致が無ければNULL`` () =
    let left = Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]
    let right = Op.ofArray [| [| SqlValue.Int 2L |] |]

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.leftJoinHash leftSchema left [| 0 |] rightSchema right [| 0 |] None))
        )

    Assert.Equal<int>(2, rows.Length)
    Assert.True(SqlValue.isNull rows.[0].[1])
    Assert.Equal<int64>(2L, asInt rows.[1].[1])

[<Fact>]
let ``結合: ハッシュ結合はNULLキーを一致させない`` () =
    let left = Op.ofArray [| [| SqlValue.Null |]; [| SqlValue.Int 2L |] |]
    let right = Op.ofArray [| [| SqlValue.Null |]; [| SqlValue.Int 2L |] |]

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.innerJoinHash leftSchema left [| 0 |] rightSchema right [| 0 |] None))
        )

    Assert.Equal<int>(1, rows.Length)
    Assert.Equal<int64>(2L, asInt rows.[0].[0])

[<Fact>]
let ``結合: ハッシュ結合はNaNと -0.0をSQLの比較どおりに一致させる`` () =
    // ハッシュのキーは順序保持符号化のバイト列。
    // `SqlValue` の構造的等価（NaN <> NaN）ではなく `compareValuesV`（NaN = NaN）に合わせる。
    let nan = System.Double.NaN
    let left = Op.ofArray [| [| SqlValue.Real nan |]; [| SqlValue.Real -0.0 |] |]
    let right = Op.ofArray [| [| SqlValue.Real nan |]; [| SqlValue.Real 0.0 |] |]

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.innerJoinHash leftSchema left [| 0 |] rightSchema right [| 0 |] None))
        )

    Assert.Equal<int>(2, rows.Length)

[<Fact>]
let ``結合: ハッシュ結合は残りのON句を評価する`` () =
    let leftSchema2 =
        outSchema
            [
                outCol "a" (Some "l") (Some DataType.Integer)
                outCol "b" (Some "l") (Some DataType.Integer)
            ]

    let rightSchema2 =
        outSchema
            [
                outCol "a" (Some "r") (Some DataType.Integer)
                outCol "b" (Some "r") (Some DataType.Integer)
            ]

    let left = Op.ofArray [| [| SqlValue.Int 1L; SqlValue.Int 10L |] |]

    let right =
        Op.ofArray
            [|
                [| SqlValue.Int 1L; SqlValue.Int 10L |]
                [| SqlValue.Int 1L; SqlValue.Int 20L |]
            |]

    let residual =
        Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "r"; Name = "b" }, Expr.Literal(Literal.Int 15L))

    // キーaだけでは2行候補。b > 15で1行に絞る。
    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.innerJoinHash leftSchema2 left [| 0 |] rightSchema2 right [| 0 |] (Some residual)))
        )

    Assert.Equal<int>(1, rows.Length)
    Assert.Equal<int64>(20L, asInt rows.[0].[3])

[<Fact>]
let ``結合: 左buildのハッシュINNER JOINは右buildと同じ行を返す`` () =
    let baseline =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoinHash
                        leftSchema
                        (dupLeft ())
                        [| 0 |]
                        rightSchema
                        (dupRight ())
                        [| 0 |]
                        None
                ))
        )

    let buildLeft =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoinHashBuildLeft
                        leftSchema
                        (dupLeft ())
                        [| 0 |]
                        rightSchema
                        (dupRight ())
                        [| 0 |]
                        None
                ))
        )

    Assert.Equal<string>(rowsText baseline, rowsText buildLeft)

    // NULLキーはどちらのbuild側でも一致しない。
    let leftWithNull = Op.ofArray [| [| SqlValue.Null |]; [| SqlValue.Int 2L |] |]
    let rightWithNull = Op.ofArray [| [| SqlValue.Null |]; [| SqlValue.Int 2L |] |]

    let nullRows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoinHashBuildLeft
                        leftSchema
                        leftWithNull
                        [| 0 |]
                        rightSchema
                        rightWithNull
                        [| 0 |]
                        None
                ))
        )

    Assert.Equal<int>(1, nullRows.Length)
    Assert.Equal<int64>(2L, asInt nullRows.[0].[0])

[<Fact>]
let ``結合: ハッシュ表のバケットは右入力の順序を保つ`` () =
    // 1段構築でもバケット内の順序が変わらないことを固定する。
    let rightSchema2 =
        outSchema
            [
                outCol "a" (Some "r") (Some DataType.Integer)
                outCol "b" (Some "r") (Some DataType.Integer)
            ]

    let left = Op.ofArray [| [| SqlValue.Int 1L |] |]

    let right =
        Op.ofArray
            [|
                [| SqlValue.Int 1L; SqlValue.Int 10L |]
                [| SqlValue.Int 1L; SqlValue.Int 20L |]
                [| SqlValue.Int 1L; SqlValue.Int 30L |]
            |]

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.innerJoinHash leftSchema left [| 0 |] rightSchema2 right [| 0 |] None))
        )

    Assert.Equal<int>(3, rows.Length)
    Assert.Equal<int64>(10L, asInt rows.[0].[2])
    Assert.Equal<int64>(20L, asInt rows.[1].[2])
    Assert.Equal<int64>(30L, asInt rows.[2].[2])
