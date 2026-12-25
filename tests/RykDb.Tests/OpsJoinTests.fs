// ===========================================================================
// 結合アルゴリズム間の同一性のテスト（OpsJoinNested / OpsJoinHash / OpsJoinMerge）
// ===========================================================================

module RykDb.OpsJoinTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsJoinFixtures

[<Fact>]
let ``結合: 4つのアルゴリズムはINNERで同じ行を返す`` () =
    let leftRows = diffRows 20261121 80
    let rightRows = diffRows 20261122 60
    let keys = [| 0; 1 |]
    let on = Expr.Binary(BinaryOp.And, diffKeyEq, diffResidual)

    let baseline =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoin
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        diffRightSchema
                        (Op.ofArray rightRows)
                        on
                ))
        )

    let hashed =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoinHash
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        keys
                        diffRightSchema
                        (Op.ofArray rightRows)
                        keys
                        (Some diffResidual)
                ))
        )

    let sortedRows (rows: Row array) = rows |> Array.sortWith compareDiffKeys

    let merged =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoinMerge
                        diffLeftSchema
                        (Op.ofArray (sortedRows leftRows))
                        keys
                        diffRightSchema
                        (Op.ofArray (sortedRows rightRows))
                        keys
                        (Some diffResidual)
                ))
        )

    let indexed =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoinIndexed
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        keys
                        diffRightSchema
                        (Some diffResidual)
                        (diffLookup rightRows keys)
                ))
        )

    assertSameRows "HashJoin" baseline hashed
    assertSameRows "MergeJoin" baseline merged
    assertSameRows "IndexNestedLoop" baseline indexed

[<Fact>]
let ``結合: 4つのアルゴリズムはLEFTで同じ行を返す`` () =
    let leftRows = diffRows 20261123 70
    let rightRows = diffRows 20261124 50
    let keys = [| 0; 1 |]

    let baseline =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.leftJoin
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        diffRightSchema
                        (Op.ofArray rightRows)
                        diffKeyEq
                ))
        )

    let hashed =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.leftJoinHash
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        keys
                        diffRightSchema
                        (Op.ofArray rightRows)
                        keys
                        None
                ))
        )

    let sortedRows (rows: Row array) = rows |> Array.sortWith compareDiffKeys

    let merged =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.leftJoinMerge
                        diffLeftSchema
                        (Op.ofArray (sortedRows leftRows))
                        keys
                        diffRightSchema
                        (Op.ofArray (sortedRows rightRows))
                        keys
                        None
                ))
        )

    let indexed =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.leftJoinIndexed
                        diffLeftSchema
                        (Op.ofArray leftRows)
                        keys
                        diffRightSchema
                        None
                        (diffLookup rightRows keys)
                ))
        )

    assertSameRows "HashJoin" baseline hashed
    assertSameRows "MergeJoin" baseline merged
    assertSameRows "IndexNestedLoop" baseline indexed

[<Fact>]
let ``結合: 4つのアルゴリズムはNaNと -0.0を同じ扱いにする`` () =
    let nan = System.Double.NaN

    let leftRows =
        [| [| SqlValue.Real nan |]; [| SqlValue.Real -0.0 |]; [| SqlValue.Real 0.0 |] |]

    let rightRows = [| [| SqlValue.Real nan |]; [| SqlValue.Real 0.0 |] |]
    let keys = [| 0 |]

    let baseline =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoin leftSchema (Op.ofArray leftRows) rightSchema (Op.ofArray rightRows) onEq
                ))
        )

    let hashed =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoinHash
                        leftSchema
                        (Op.ofArray leftRows)
                        keys
                        rightSchema
                        (Op.ofArray rightRows)
                        keys
                        None
                ))
        )

    let compareReal (a: Row) (b: Row) =
        match SqlValueCompare.compareValuesV a.[0] b.[0] with
        | DbOk c -> c
        | DbErr _ -> 0

    let merged =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoinMerge
                        leftSchema
                        (Op.ofArray (Array.sortWith compareReal leftRows))
                        keys
                        rightSchema
                        (Op.ofArray (Array.sortWith compareReal rightRows))
                        keys
                        None
                ))
        )

    let indexed =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    UnlimitedOpsJoin.innerJoinIndexed
                        leftSchema
                        (Op.ofArray leftRows)
                        keys
                        rightSchema
                        None
                        (diffLookup rightRows keys)
                ))
        )

    Assert.Equal<int>(3, baseline.Length)
    assertSameRows "HashJoin" baseline hashed
    assertSameRows "MergeJoin" baseline merged
    assertSameRows "IndexNestedLoop" baseline indexed
