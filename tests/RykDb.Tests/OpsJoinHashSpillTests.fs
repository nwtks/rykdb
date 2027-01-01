// ===========================================================================
// OpsJoinHashSpill.fsのテスト（ハッシュ結合の退避・再分割・マージフォールバック）
// ===========================================================================

module RykDb.OpsJoinHashSpillTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsJoinFixtures

[<Fact>]
let ``結合: 左buildのハッシュINNER JOINは左の退避時も結果が同じ`` () =
    withDir "join-hash-build-left-spill" (fun dir ->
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

        let spilled =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinHash.innerJoinHashBuildLeft
                            {
                                Budget = tightBudget dir 1L
                                LeftSchema = leftSchema
                                Left = dupLeft ()
                                LeftKeys = [| 0 |]
                                LeftExprs = [||]
                                RightSchema = rightSchema
                                Right = dupRight ()
                                RightKeys = [| 0 |]
                                RightExprs = [||]
                                FloatKeys = [| false |]
                                Residual = None
                            }
                    ))
            )

        Assert.Equal<string>(rowsText baseline, rowsText spilled)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: ハッシュ結合は右が上限を超えるとマージ結合へ切り替わり結果が同じ`` () =
    withDir "join-hash-spill" (fun dir ->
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

        let spilled =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinHash.innerJoinHash
                            {
                                Budget = tightBudget dir 1L
                                LeftSchema = leftSchema
                                Left = dupLeft ()
                                LeftKeys = [| 0 |]
                                LeftExprs = [||]
                                RightSchema = rightSchema
                                Right = dupRight ()
                                RightKeys = [| 0 |]
                                RightExprs = [||]
                                FloatKeys = [| false |]
                                Residual = None
                            }
                    ))
            )

        Assert.Equal<string>(rowsText baseline, rowsText spilled)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: 深度上限のフォールバックでも未整列のキーを取りこぼさない`` () =
    // パーティションはキーのハッシュで分けるのでキー順ではない。
    // 深さ上限でマージ結合へ落ちるときに整列していないと一致を取りこぼすため、
    // 「深さ上限までずっと同じパーティションに残る2キー」を総当たりで用意する。
    withDir "join-depth-fallback" (fun dir ->
        let scope = ScanScope()

        let budget =
            { tightBudget dir 1L with
                Scope = Some scope
            }

        // 実装と同じ符号化（順序保持）でパーティション番号を求める。
        let keyBytes (i: int) =
            KeyBuilder.ofValues [| SqlValue.Int(int64 i) |] |> ok

        let count = 400
        let bytes = Array.init count keyBytes

        // 深さ0..3の再分割で使うsaltは1..4。
        let partitions =
            bytes
            |> Array.map (fun b -> [| for s in 1..4 -> SpillPartition.partitionOfKey (uint64 s) b |])

        let mutates a b =
            Array.forall2 (=) partitions.[a] partitions.[b]

        let a, b =
            Seq.init count id
            |> Seq.collect (fun x -> Seq.init (count - 1 - x) (fun k -> x, x + 1 + k))
            |> Seq.find (fun (x, y) -> mutates x y)

        let left = Op.ofArray [| [| SqlValue.Int(int64 a) |]; [| SqlValue.Int(int64 b) |] |]

        // 右はキーの降順（未整列）。
        let right =
            Op.ofArray
                [|
                    [| SqlValue.Int(int64 b) |]
                    [| SqlValue.Int(int64 b) |]
                    [| SqlValue.Int(int64 a) |]
                    [| SqlValue.Int(int64 a) |]
                |]

        let inner =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinHash.innerJoinHash
                            {
                                Budget = budget
                                LeftSchema = leftSchema
                                Left = left
                                LeftKeys = [| 0 |]
                                LeftExprs = [||]
                                RightSchema = rightSchema
                                Right = right
                                RightKeys = [| 0 |]
                                RightExprs = [||]
                                FloatKeys = [| false |]
                                Residual = None
                            }
                    ))
            )

        Assert.Equal<int>(4, inner.Length)
        Assert.Equal<int>(0, scope.ActiveCount)

        // LEFTも同じ経路。一致する2行 + NULL拡張1行。
        let left2 =
            Op.ofArray [| [| SqlValue.Int(int64 a) |]; [| SqlValue.Int(int64 b) |] |]

        let right2 =
            Op.ofArray [| [| SqlValue.Int(int64 b) |]; [| SqlValue.Int(int64 b) |] |]

        let leftRows =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinHash.leftJoinHash
                            {
                                Budget = budget
                                LeftSchema = leftSchema
                                Left = left2
                                LeftKeys = [| 0 |]
                                LeftExprs = [||]
                                RightSchema = rightSchema
                                Right = right2
                                RightKeys = [| 0 |]
                                RightExprs = [||]
                                FloatKeys = [| false |]
                                Residual = None
                            }
                    ))
            )

        Assert.Equal<int>(3, leftRows.Length)
        Assert.True((leftRows |> Array.filter (fun r -> SqlValue.isNull r.[1])).Length = 1)
        Assert.Equal<int>(0, scope.ActiveCount)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: ハッシュのLEFT JOINも退避すると結果が同じ`` () =
    withDir "join-hash-left-spill" (fun dir ->
        let baseline =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        UnlimitedOpsJoin.leftJoinHash
                            leftSchema
                            (dupLeft ())
                            [| 0 |]
                            rightSchema
                            (dupRight ())
                            [| 0 |]
                            None
                    ))
            )

        let spilled =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinHash.leftJoinHash
                            {
                                Budget = tightBudget dir 1L
                                LeftSchema = leftSchema
                                Left = dupLeft ()
                                LeftKeys = [| 0 |]
                                LeftExprs = [||]
                                RightSchema = rightSchema
                                Right = dupRight ()
                                RightKeys = [| 0 |]
                                RightExprs = [||]
                                FloatKeys = [| false |]
                                Residual = None
                            }
                    ))
            )

        Assert.Equal<string>(rowsText baseline, rowsText spilled)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: 左が小さく右が退避しても左はrunに書かない`` () =
    // 左が作業メモリに収まるなら、16本のパーティションrunを作らずメモリで分割する。
    withDir "join-hash-left-memory" (fun dir ->
        let left =
            Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 1L |]; [| SqlValue.Int 9L |] |]

        let rightRows = [| for _ in 1..200 -> [| SqlValue.Int 1L |] |]

        let budget =
            { MemoryBudget.Unlimited with
                Work = 1024L
                Sort = 1024L
                Directory = Some dir
            }

        let rows =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinHash.leftJoinHash
                            {
                                Budget = budget
                                LeftSchema = leftSchema
                                Left = left
                                LeftKeys = [| 0 |]
                                LeftExprs = [||]
                                RightSchema = rightSchema
                                Right = Op.ofArray rightRows
                                RightKeys = [| 0 |]
                                RightExprs = [||]
                                FloatKeys = [| false |]
                                Residual = None
                            }
                    ))
            )

        // キー1の左2行 × 右200行 + 一致しない左行1行。
        Assert.Equal<int>(401, rows.Length)

        let padded =
            rows |> Array.filter (fun r -> asInt r.[0] = 9L && SqlValue.isNull r.[1])

        Assert.Equal<int>(1, padded.Length)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: 再分割は右パーティションが16行を超えるときだけ行う`` () =
    // 16分割で子がほぼ1行になる行数では、子runの生成・削除のほうが
    // マージ結合へのフォールバックより高くつく。
    Assert.False(OpsJoinHashSpill.worthSplitting 1)
    Assert.False(OpsJoinHashSpill.worthSplitting SpillPartition.Partitions)
    Assert.True(OpsJoinHashSpill.worthSplitting (SpillPartition.Partitions + 1))

[<Fact>]
let ``結合: ハッシュ結合のパーティションは早期終了でも残らない`` () =
    withDir "join-hash-partition-scope" (fun dir ->
        let scope = ScanScope()

        let budget =
            { tightBudget dir 1L with
                Scope = Some scope
            }

        let op =
            ok (
                OpsJoinHash.innerJoinHash
                    {
                        Budget = budget
                        LeftSchema = leftSchema
                        Left = dupLeft ()
                        LeftKeys = [| 0 |]
                        LeftExprs = [||]
                        RightSchema = rightSchema
                        Right = dupRight ()
                        RightKeys = [| 0 |]
                        RightExprs = [||]
                        FloatKeys = [| false |]
                        Residual = None
                    }
            )

        match Op.next op with
        | OpStep.OpRow _ -> ()
        | other -> failActual "最初の行を取り出せません" other

        // Engineの早期終了（LIMIT / エラー）相当。
        scope.DisposeAll()
        assertNoLeftovers dir)
