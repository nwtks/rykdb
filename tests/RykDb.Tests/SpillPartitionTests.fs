// ===========================================================================
// SpillPartition.fs（退避runのパーティション振り分け・再分割）
// ===========================================================================

module RykDb.SpillPartitionTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``SpillPartition.partitionOfKey: 同じキーは同じパーティション、saltを変えると分け方が変わる`` () =
    let key = [| 1uy; 2uy; 3uy |]
    Assert.Equal<int>(SpillPartition.partitionOfKey 0UL key, SpillPartition.partitionOfKey 0UL [| 1uy; 2uy; 3uy |])

    let indices =
        [ for salt in 0UL .. 7UL -> SpillPartition.partitionOfKey salt key ]
        |> List.distinct

    // 8種類のsaltで全部同じパーティションに落ちるのは極端に低確率。
    Assert.True(indices.Length > 1, "salt を変えてもパーティションが変わっていません")

[<Fact>]
let ``SpillPartition.repartitionRun: keyOfのエラーで入力runと書きかけのパーティションを残さない`` () =
    withDir "spill-repartition-error" (fun dir ->
        let rows = [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]

        let cmp (a: Row) (b: Row) = compare (asInt a.[0]) (asInt b.[0])
        let path = ok (SpillRun.writeRun (Some dir) "repartition" 0 cmp None rows)

        let keyOf (row: Row) =
            if asInt row.[0] = 2L then
                err (DbError.io (System.IO.IOException "key failed"))
            else
                Ok [| 0uy |]

        expectErrorKind
            ErrorKind.IoError
            "keyOfのエラーがIoErrorになりません"
            (SpillPartition.repartitionRun (Some dir) "repartition-out" 0 SpillPartition.Partitions 0UL keyOf path)

        // 入力runも途中まで書いたパーティションも残らない。
        Assert.Empty(System.IO.Directory.GetFiles dir))
