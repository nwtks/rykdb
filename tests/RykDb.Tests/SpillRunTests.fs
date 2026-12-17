// ===========================================================================
// SpillRun.fs（退避runの読み書き・パーティション）
// ===========================================================================

module RykDb.SpillRunTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 最終フラッシュで失敗するストリーム（ディスクフル等の再現）。
type private FailingFlushStream() =
    inherit System.IO.MemoryStream()

    override _.Flush() =
        raise (System.IO.IOException "flush failed")

[<Fact>]
let ``SpillRun.closeSinkResult: 最終フラッシュの失敗をIoErrorで返す`` () =
    let sink = new Sink(new FailingFlushStream())

    match SpillRun.closeSinkResult sink with
    | Ok() -> Assert.Fail "最終フラッシュの失敗を握り潰しています"
    | Error e -> Assert.Equal(ErrorKind.IoError, e.Kind)

[<Fact>]
let ``SpillRun.readRow: 残量を超える行長は確保せずCorruptionError`` () =
    withDir "spill-row-length" (fun dir ->
        // 長さ1,000,000のvarintの直後でファイルが終わっているrun。
        let openBogus (name: string) =
            let path = SpillRun.runPath (Some dir) name 0
            System.IO.File.WriteAllBytes(path, [| 0xC0uy; 0x84uy; 0x3Duy |])
            new Source(System.IO.File.OpenRead path :> System.IO.Stream)

        // JITを温めてから確保量を測る。
        use warmup = openBogus "bogus-warmup"
        expectErrorKind ErrorKind.CorruptionError "残量超過の行長" (SpillRun.readRow warmup)

        use source = openBogus "bogus"
        let before = System.GC.GetAllocatedBytesForCurrentThread()
        let read = SpillRun.readRow source
        let allocated = System.GC.GetAllocatedBytesForCurrentThread() - before
        expectErrorKind ErrorKind.CorruptionError "残量超過の行長" read
        Assert.True(allocated < 100_000L, sprintf "行長の確保が大きすぎます: %d バイト" allocated))

[<Fact>]
let ``SpillRun.openRun: 破損したrunはCorruptionError`` () =
    withDir "spill-corrupt" (fun dir ->
        // 0xFFが続くvarintは63シフトを超えるのでCorruptionErrorになる。
        let path = SpillRun.runPath (Some dir) "corrupt" 0
        System.IO.File.WriteAllBytes(path, Array.create 16 0xFFuy)

        expectErrorKind ErrorKind.CorruptionError "壊れた run が CorruptionError になりません" (SpillRun.openRun path)

        // 破損を検出した時点でファイルは消える（開き直しても残骸が無い）。
        Assert.Empty(System.IO.Directory.GetFiles dir))

[<Fact>]
let ``SpillRun.partitionOfKey: 同じキーは同じパーティション、saltを変えると分け方が変わる`` () =
    let key = [| 1uy; 2uy; 3uy |]
    Assert.Equal<int>(SpillRun.partitionOfKey 0UL key, SpillRun.partitionOfKey 0UL [| 1uy; 2uy; 3uy |])

    let indices =
        [ for salt in 0UL .. 7UL -> SpillRun.partitionOfKey salt key ] |> List.distinct

    // 8種類のsaltで全部同じパーティションに落ちるのは極端に低確率。
    Assert.True(indices.Length > 1, "salt を変えてもパーティションが変わっていません")

[<Fact>]
let ``SpillRun.repartitionRun: keyOfのエラーで入力runと書きかけのパーティションを残さない`` () =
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
            (SpillRun.repartitionRun (Some dir) "repartition-out" 0 SpillRun.Partitions 0UL keyOf path)

        // 入力runも途中まで書いたパーティションも残らない。
        Assert.Empty(System.IO.Directory.GetFiles dir))
