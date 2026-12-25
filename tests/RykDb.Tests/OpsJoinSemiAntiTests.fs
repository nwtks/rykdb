// ===========================================================================
// OpsJoinSemiAnti.fsのテスト（セミ / アンチ結合）
// ===========================================================================

module RykDb.OpsJoinSemiAntiTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsJoinFixtures

let private semiArgs budget isAnti leftSchema left rightSchema right on =
    {
        Budget = budget
        IsAnti = isAnti
        LeftSchema = leftSchema
        Left = left
        RightSchema = rightSchema
        Right = right
        On = on
    }

[<Fact>]
let ``結合: セミ結合は一致する左行だけを、アンチ結合は一致しない左行だけを返す`` () =
    let left =
        Op.ofArray
            [|
                [| SqlValue.Int 1L |]
                [| SqlValue.Int 2L |]
                [| SqlValue.Int 3L |]
                [| SqlValue.Null |]
            |]

    let right = Op.ofArray [| [| SqlValue.Int 2L |]; [| SqlValue.Null |] |]
    let on = Expr.Binary(BinaryOp.Eq, lcol, rcol)

    let semi =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    OpsJoinSemiAnti.semiJoin (
                        semiArgs MemoryBudget.Unlimited false leftSchema left rightSchema right on
                    )
                ))
        )

    let anti =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    OpsJoinSemiAnti.semiJoin (semiArgs MemoryBudget.Unlimited true leftSchema left rightSchema right on)
                ))
        )

    assertSameRows "SemiJoin" [| [| SqlValue.Int 2L |] |] semi

    assertSameRows "AntiJoin" [| [| SqlValue.Int 1L |]; [| SqlValue.Int 3L |]; [| SqlValue.Null |] |] anti

[<Fact>]
let ``結合: セミ / アンチ結合のハッシュ版は入れ子ループ版と同じ行を返す`` () =
    let leftRows = diffRows 20261125 80
    let rightRows = diffRows 20261126 60
    let keys = [| 0; 1 |]
    let on = Expr.Binary(BinaryOp.And, diffKeyEq, diffResidual)

    let baseline isAnti =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    OpsJoinSemiAnti.semiJoin (
                        semiArgs
                            MemoryBudget.Unlimited
                            isAnti
                            diffLeftSchema
                            (Op.ofArray leftRows)
                            diffRightSchema
                            (Op.ofArray rightRows)
                            on
                    )
                ))
        )

    let hashed budget isAnti =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    OpsJoinSemiAnti.semiJoinHash
                        {
                            Budget = budget
                            IsAnti = isAnti
                            LeftSchema = diffLeftSchema
                            Left = Op.ofArray leftRows
                            LeftKeys = keys
                            RightSchema = diffRightSchema
                            Right = Op.ofArray rightRows
                            RightKeys = keys
                            On = on
                            Residual = Some diffResidual
                        }
                ))
        )

    for isAnti in [ false; true ] do
        let expected = baseline isAnti
        assertSameRows "HashJoin" expected (hashed MemoryBudget.Unlimited isAnti)

        withDir "semi-hash-spill" (fun dir ->
            assertSameRows "HashJoin(spill)" expected (hashed (tightBudget dir 1L) isAnti)
            assertNoLeftovers dir)

[<Fact>]
let ``結合: セミ / アンチ結合のインデックス版は入れ子ループ版と同じ行を返す`` () =
    let leftRows = diffRows 20261127 80
    let rightRows = diffRows 20261128 60
    let keys = [| 0; 1 |]
    let on = Expr.Binary(BinaryOp.And, diffKeyEq, diffResidual)

    let baseline isAnti =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    OpsJoinSemiAnti.semiJoin (
                        semiArgs
                            MemoryBudget.Unlimited
                            isAnti
                            diffLeftSchema
                            (Op.ofArray leftRows)
                            diffRightSchema
                            (Op.ofArray rightRows)
                            on
                    )
                ))
        )

    let indexed isAnti =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    OpsJoinSemiAnti.semiJoinIndexed
                        {
                            IsAnti = isAnti
                            LeftSchema = diffLeftSchema
                            Left = Op.ofArray leftRows
                            LeftKeys = keys
                            RightSchema = diffRightSchema
                            Residual = Some diffResidual
                            LookupRows = diffLookup rightRows keys
                        }
                ))
        )

    for isAnti in [ false; true ] do
        assertSameRows "IndexNestedLoop" (baseline isAnti) (indexed isAnti)

[<Fact>]
let ``結合: キー無しセミ / アンチ結合は右が退避しても同じ行を返す`` () =
    let leftRows = diffRows 20261129 80
    let rightRows = diffRows 20261130 60
    let on = Expr.Binary(BinaryOp.And, diffKeyEq, diffResidual)

    let baseline isAnti =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    OpsJoinSemiAnti.semiJoin (
                        semiArgs
                            MemoryBudget.Unlimited
                            isAnti
                            diffLeftSchema
                            (Op.ofArray leftRows)
                            diffRightSchema
                            (Op.ofArray rightRows)
                            on
                    )
                ))
        )

    for isAnti in [ false; true ] do
        let expected = baseline isAnti

        withDir "semi-nested-spill" (fun dir ->
            let spilled =
                ok (
                    Op.toArrayLimited
                        System.Int64.MaxValue
                        System.Int64.MaxValue
                        (ok (
                            OpsJoinSemiAnti.semiJoin (
                                semiArgs
                                    (tightBudget dir 1L)
                                    isAnti
                                    diffLeftSchema
                                    (Op.ofArray leftRows)
                                    diffRightSchema
                                    (Op.ofArray rightRows)
                                    on
                            )
                        ))
                )

            assertSameRows "SemiJoin(spill)" expected spilled
            assertNoLeftovers dir)
