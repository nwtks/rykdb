// ===========================================================================
// OpsJoinMark.fsのテスト（マーク結合の3値マーカー）
// ===========================================================================

module RykDb.OpsJoinMarkTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsJoinFixtures

[<Fact>]
let ``結合: INのキーで引くマーク結合は3値のマーカーを返す`` () =
    let markerOf (v: SqlValue) =
        match v with
        | SqlValue.Bool true -> "TRUE"
        | SqlValue.Bool false -> "FALSE"
        | SqlValue.Null -> "NULL"
        | other -> failwithf "BOOLEAN ではありません: %A" other

    // 相関（r.v > l.v）は非等値。INのキーはl.a = r.a。
    let whereOn = Expr.Binary(BinaryOp.Gt, diffColumn "r" "v", diffColumn "l" "v")
    let keyOn = Expr.Binary(BinaryOp.Eq, diffColumn "l" "a", diffColumn "r" "a")

    let nullKey =
        Expr.Binary(BinaryOp.Or, Expr.IsNull(diffColumn "r" "a", false), Expr.IsNull(diffColumn "l" "a", false))

    let left =
        Op.ofArray
            [|
                [| SqlValue.Int 1L; SqlValue.Int 0L; SqlValue.Int 0L |]
                [| SqlValue.Int 2L; SqlValue.Int 0L; SqlValue.Int 20L |]
                [| SqlValue.Int 2L; SqlValue.Int 0L; SqlValue.Int 5L |]
                [| SqlValue.Null; SqlValue.Int 0L; SqlValue.Int 0L |]
            |]

    let right =
        Op.ofArray
            [|
                [| SqlValue.Int 1L; SqlValue.Int 0L; SqlValue.Int 10L |]
                [| SqlValue.Int 2L; SqlValue.Int 0L; SqlValue.Int 0L |]
                [| SqlValue.Int 5L; SqlValue.Int 0L; SqlValue.Int 0L |]
                [| SqlValue.Null; SqlValue.Int 0L; SqlValue.Int 0L |]
                [| SqlValue.Null; SqlValue.Int 0L; SqlValue.Int 10L |]
            |]

    let expected = [| "TRUE"; "FALSE"; "NULL"; "NULL" |]

    let markers (budget: MemoryBudget) =
        let rows =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinMarkKeyed.markJoinKeyed
                            {
                                Budget = budget
                                LeftSchema = diffLeftSchema
                                Left = left
                                LeftKeys = [| 0 |]
                                RightSchema = diffRightSchema
                                Right = right
                                RightKeys = [| 0 |]
                                WhereOn = whereOn
                                KeyOn = keyOn
                                NullKey = nullKey
                            }
                    ))
            )

        Assert.Equal<int>(4, rows.Length)
        rows |> Array.map (fun row -> markerOf row.[3])

    // 右がメモリに載る場合。
    Assert.Equal<string array>(expected, markers MemoryBudget.Unlimited)

    // 右が退避した場合はブロック単位の入れ子ループで同じ結果になる。
    withDir "mark-join-keyed-spill" (fun dir ->
        Assert.Equal<string array>(expected, markers (tightBudget dir 1L))
        assertNoLeftovers dir)

[<Fact>]
let ``結合: キー無しマーク結合は右が退避しても同じマーカーを返す`` () =
    let markerOf (v: SqlValue) =
        match v with
        | SqlValue.Bool b -> if b then "TRUE" else "FALSE"
        | SqlValue.Null -> "NULL"
        | other -> failwithf "BOOLEAN ではありません: %A" other

    // キー等値を持たないEXISTS相当（非等値相関のみ）。
    let whereOn = Expr.Binary(BinaryOp.Gt, lcol, rcol)

    let leftRows =
        [| [| SqlValue.Int 1L |]; [| SqlValue.Int 3L |]; [| SqlValue.Int 5L |] |]

    let rightRows = [| [| SqlValue.Int 2L |]; [| SqlValue.Int 4L |] |]

    let markers (budget: MemoryBudget) =
        let rows =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinMarkNested.markJoin
                            {
                                Budget = budget
                                LeftSchema = leftSchema
                                Left = Op.ofArray leftRows
                                RightSchema = rightSchema
                                Right = Op.ofArray rightRows
                                WhereOn = whereOn
                                KeyOn = None
                                NullKey = None
                            }
                    ))
            )

        rows |> Array.map (fun row -> markerOf row.[1])

    // 1>2=false, 3>2/4=true, 5>2/4=true
    let expected = [| "FALSE"; "TRUE"; "TRUE" |]
    Assert.Equal<string array>(expected, markers MemoryBudget.Unlimited)

    // 右が退避した場合はブロック単位の入れ子ループで同じ結果になる。
    withDir "mark-join-nested-spill" (fun dir ->
        Assert.Equal<string array>(expected, markers (tightBudget dir 1L))
        assertNoLeftovers dir)
