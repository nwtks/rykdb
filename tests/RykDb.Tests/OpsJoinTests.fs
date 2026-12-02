// ===========================================================================
// OpsJoin.fs のテスト（入れ子ループ・インデックス・アルゴリズム間の同一性）
// ===========================================================================

module RykDb.OpsJoinTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsJoinFixtures

[<Fact>]
let ``結合: 4つのアルゴリズムは INNER で同じ行を返す`` () =
    let leftRows = diffRows 20261121 80
    let rightRows = diffRows 20261122 60
    let keys = [| 0; 1 |]
    let on = Expr.Binary(BinaryOp.And, diffKeyEq, diffResidual)

    let baseline =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.innerJoin
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        diffRightSchema
                        (Op.ofArray rightRows)
                        on
                )
            )
        )

    let hashed =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.innerJoinHash
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        keys
                        diffRightSchema
                        (Op.ofArray rightRows)
                        keys
                        (Some diffResidual)
                )
            )
        )

    let sortedRows (rows: SqlValue array array) = rows |> Array.sortWith compareDiffKeys

    let merged =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.innerJoinMerge
                        diffLeftSchema
                        (Op.ofArray (sortedRows leftRows))
                        keys
                        diffRightSchema
                        (Op.ofArray (sortedRows rightRows))
                        keys
                        (Some diffResidual)
                )
            )
        )

    let indexed =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.innerJoinIndexed
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        keys
                        diffRightSchema
                        (Some diffResidual)
                        (diffLookup rightRows keys)
                )
            )
        )

    assertSameRows "HashJoin" baseline hashed
    assertSameRows "MergeJoin" baseline merged
    assertSameRows "IndexNestedLoop" baseline indexed

[<Fact>]
let ``結合: 4つのアルゴリズムは LEFT で同じ行を返す`` () =
    let leftRows = diffRows 20261123 70
    let rightRows = diffRows 20261124 50
    let keys = [| 0; 1 |]

    let baseline =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.leftJoin
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        diffRightSchema
                        (Op.ofArray rightRows)
                        diffKeyEq
                )
            )
        )

    let hashed =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.leftJoinHash
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        keys
                        diffRightSchema
                        (Op.ofArray rightRows)
                        keys
                        None
                )
            )
        )

    let sortedRows (rows: SqlValue array array) = rows |> Array.sortWith compareDiffKeys

    let merged =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.leftJoinMerge
                        diffLeftSchema
                        (Op.ofArray (sortedRows leftRows))
                        keys
                        diffRightSchema
                        (Op.ofArray (sortedRows rightRows))
                        keys
                        None
                )
            )
        )

    let indexed =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.leftJoinIndexed
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        keys
                        diffRightSchema
                        None
                        (diffLookup rightRows keys)
                )
            )
        )

    assertSameRows "HashJoin" baseline hashed
    assertSameRows "MergeJoin" baseline merged
    assertSameRows "IndexNestedLoop" baseline indexed

[<Fact>]
let ``結合: 4つのアルゴリズムは NaN と -0.0 を同じ扱いにする`` () =
    let nan = System.Double.NaN

    let leftRows =
        [| [| SqlValue.Real nan |]; [| SqlValue.Real -0.0 |]; [| SqlValue.Real 0.0 |] |]

    let rightRows = [| [| SqlValue.Real nan |]; [| SqlValue.Real 0.0 |] |]
    let keys = [| 0 |]

    let baseline =
        ok (
            Op.toArray (
                ok (UnlimitedOpsJoin.innerJoin leftSchema (Op.ofArray leftRows) rightSchema (Op.ofArray rightRows) onEq)
            )
        )

    let hashed =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.innerJoinHash
                        leftSchema
                        (Op.ofArray leftRows)
                        keys
                        rightSchema
                        (Op.ofArray rightRows)
                        keys
                        None
                )
            )
        )

    let compareReal (a: SqlValue array) (b: SqlValue array) =
        match SqlValue.compareValuesV a.[0] b.[0] with
        | DbOk c -> c
        | DbErr _ -> 0

    let merged =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.innerJoinMerge
                        leftSchema
                        (Op.ofArray (Array.sortWith compareReal leftRows))
                        keys
                        rightSchema
                        (Op.ofArray (Array.sortWith compareReal rightRows))
                        keys
                        None
                )
            )
        )

    let indexed =
        ok (
            Op.toArray (
                ok (
                    UnlimitedOpsJoin.innerJoinIndexed
                        leftSchema
                        (Op.ofArray leftRows)
                        keys
                        rightSchema
                        None
                        (diffLookup rightRows keys)
                )
            )
        )

    Assert.Equal<int>(3, baseline.Length)
    assertSameRows "HashJoin" baseline hashed
    assertSameRows "MergeJoin" baseline merged
    assertSameRows "IndexNestedLoop" baseline indexed

[<Fact>]
let ``結合: IN のキーで引くマーク結合は 3 値のマーカーを返す`` () =
    let markerOf (v: SqlValue) =
        match v with
        | SqlValue.Bool true -> "TRUE"
        | SqlValue.Bool false -> "FALSE"
        | SqlValue.Null -> "NULL"
        | other -> failwithf "BOOLEAN ではありません: %A" other

    // 相関（r.v > l.v）は非等値。IN のキーは l.a = r.a。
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
                Op.toArray (
                    ok (
                        OpsJoinMark.markJoinKeyed
                            budget
                            diffLeftSchema
                            left
                            [| 0 |]
                            diffRightSchema
                            right
                            [| 0 |]
                            whereOn
                            keyOn
                            nullKey
                    )
                )
            )

        Assert.Equal<int>(4, rows.Length)
        rows |> Array.map (fun row -> markerOf row.[3])

    // 右がメモリに載る場合。
    Assert.Equal<string array>(expected, markers MemoryBudget.Unlimited)

    // 右が退避した場合はブロック単位の入れ子ループで同じ結果になる。
    withDir "mark-join-keyed-spill" (fun dir ->
        Assert.Equal<string array>(expected, markers (tightBudget dir 1L))
        assertNoLeftovers dir)
