// ===========================================================================
// SpillGroup.fsのテスト: 退避行の外部グルーピング
// ===========================================================================

module RykDb.SpillGroupTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private keyOfInt (row: Row) = ret [| byte (asInt row.[0]) |]

let private drain (op: Op) =
    ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)

let private sumsOf (rows: Row array) =
    rows |> Array.map (fun r -> asInt r.[0]) |> Array.sort

[<Fact>]
let ``SpillGroup.groupPartitions: 複数キーを畳み、emitのNoneを落とす`` () =
    withDir "spill-group-basic" (fun dir ->
        let rows =
            [|
                [| SqlValue.Int 1L; SqlValue.Int 10L |]
                [| SqlValue.Int 2L; SqlValue.Int 20L |]
                [| SqlValue.Int 1L; SqlValue.Int 30L |]
                [| SqlValue.Int 3L; SqlValue.Int 50L |]
            |]

        let path = ok (SpillRun.writeChunk (Some dir) "group" 0 rows)

        let emitted =
            SpillGroup.groupPartitions
                MemoryBudget.Unlimited
                "group"
                keyOfInt
                (fun () -> 0L)
                (fun acc row -> ret (acc + asInt row.[1]))
                (fun _ -> 8L)
                (fun acc -> ret (if acc = 50L then None else Some [| SqlValue.Int acc |]))
                []
                [ path ]
            |> ok
            |> drain

        Assert.Equal<int64 array>([| 20L; 40L |], sumsOf emitted)
        assertNoLeftovers dir)

[<Fact>]
let ``SpillGroup.groupPartitions: seedsを該当パーティションへ引き継ぐ`` () =
    withDir "spill-group-seeds" (fun dir ->
        let key = [| 7uy |]
        let p = SpillPartition.partitionOfKey 0UL key

        let paths =
            [
                for i in 0 .. SpillPartition.Partitions - 1 ->
                    let rows =
                        if i = p then
                            [| [| SqlValue.Int 7L; SqlValue.Int 5L |] |]
                        else
                            [||]

                    ok (SpillRun.writeChunk (Some dir) "seeds" i rows)
            ]

        let emitted =
            SpillGroup.groupPartitions
                MemoryBudget.Unlimited
                "seeds"
                keyOfInt
                (fun () -> 0L)
                (fun acc row -> ret (acc + asInt row.[1]))
                (fun _ -> 8L)
                (fun acc -> ret (Some [| SqlValue.Int acc |]))
                [ (key, 100L) ]
                paths
            |> ok
            |> drain

        Assert.Equal<int64 array>([| 105L |], sumsOf emitted)
        assertNoLeftovers dir)

[<Fact>]
let ``SpillGroup.groupPartitions: 上限超過で再分割しても全キーが1回ずつ出力される`` () =
    withDir "spill-group-repartition" (fun dir ->
        let rows = [| for i in 1L .. 5L -> [| SqlValue.Int i; SqlValue.Int i |] |]
        let path = ok (SpillRun.writeChunk (Some dir) "repart" 0 rows)

        let emitted =
            SpillGroup.groupPartitions
                (tightBudget dir 1L)
                "repart"
                keyOfInt
                (fun () -> 0L)
                (fun acc row -> ret (acc + asInt row.[1]))
                (fun _ -> 100L)
                (fun acc -> ret (Some [| SqlValue.Int acc |]))
                []
                [ path ]
            |> ok
            |> drain

        Assert.Equal<int64 array>([| 1L; 2L; 3L; 4L; 5L |], sumsOf emitted)
        assertNoLeftovers dir)

[<Fact>]
let ``SpillGroup.groupPartitions: 書き込みのないパーティションのpathは空として扱う`` () =
    withDir "spill-group-missing" (fun dir ->
        let key = [| 7uy |]

        // パーティションのrunは作らず、seedsだけがメモリ上にある状態。
        let paths =
            [
                for i in 0 .. SpillPartition.Partitions - 1 -> SpillRun.runPath (Some dir) "missing" i
            ]

        let emitted =
            SpillGroup.groupPartitions
                MemoryBudget.Unlimited
                "missing"
                keyOfInt
                (fun () -> 0L)
                (fun acc row -> ret (acc + asInt row.[1]))
                (fun _ -> 8L)
                (fun acc -> ret (Some [| SqlValue.Int acc |]))
                [ (key, 100L) ]
                paths
            |> ok
            |> drain

        Assert.Equal<int64 array>([| 100L |], sumsOf emitted)
        assertNoLeftovers dir)

[<Fact>]
let ``SpillGroup.groupPartitions: keyOfのエラーで残りのrunを消す`` () =
    withDir "spill-group-error" (fun dir ->
        let path0 =
            ok (SpillRun.writeChunk (Some dir) "err" 0 [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |])

        let path1 = ok (SpillRun.writeChunk (Some dir) "err" 1 [| [| SqlValue.Int 3L |] |])

        let keyOf (row: Row) =
            if asInt row.[0] = 2L then
                err (DbError.internalError "key failed")
            else
                ret [| byte (asInt row.[0]) |]

        let op =
            SpillGroup.groupPartitions
                MemoryBudget.Unlimited
                "err"
                keyOf
                (fun () -> 0L)
                (fun acc row -> ret (acc + asInt row.[0]))
                (fun _ -> 8L)
                (fun acc -> ret (Some [| SqlValue.Int acc |]))
                []
                [ path0; path1 ]
            |> ok

        match Op.next op with
        | OpStep.OpError e -> Assert.Equal(ErrorKind.InternalError, e.Kind)
        | other -> Assert.Fail(sprintf "keyOfのエラーが返りませんでした: %A" other)

        assertNoLeftovers dir)
