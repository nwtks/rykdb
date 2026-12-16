// ===========================================================================
// Wal.fs（書き込みログ）
// ===========================================================================

module RykDb.WalTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private create (dir: string) (fileNumber: FileNumber) =
    Wal.createWithBackend dir fileNumber (BclStorageSync.Instance :> IStorageSync)

/// ディレクトリを用意してWALを1つ作る（ディスク経路のテスト用）。
let private freshWal (dir: string) =
    ensureDirectory dir
    ok (create dir 1L)

let private sync (dir: string) (state: WalState) =
    Wal.syncWithBackend dir state (BclStorageSync.Instance :> IStorageSync)

[<Fact>]
let ``Wal.append: 書きかけの末尾を切り捨ててから追記する`` () =
    withDir "wal-retry-tail" (fun dir ->
        let w0 = freshWal dir
        let txn1 = 1UL<txnId>
        let e1 = Entry.put (intKey 1) 1UL (intRow 1)

        let w1 =
            ok (Wal.append dir [ WalRecord.Begin txn1; WalRecord.Batch(txn1, [| e1 |]); WalRecord.Commit txn1 ] w0)

        // 失敗したappendが残した「書きかけのバイト」を模す（state.Sizeより後ろのゴミ）。
        let path = Wal.path dir 1L
        let garbage = Array.create 17 0xFFuy

        do
            use fs =
                new System.IO.FileStream(path, System.IO.FileMode.Append, System.IO.FileAccess.Write)

            fs.Write(garbage, 0, garbage.Length)
            fs.Flush true

        // 同じstateから再appendすると、末尾を切り捨ててから追記する（再試行が安全）。
        let txn2 = 2UL<txnId>
        let e2 = Entry.put (intKey 2) 2UL (intRow 2)

        let w2 =
            ok (Wal.append dir [ WalRecord.Begin txn2; WalRecord.Batch(txn2, [| e2 |]); WalRecord.Commit txn2 ] w1)

        Assert.Equal<int64>(w2.Size, System.IO.FileInfo(path).Length)

        let replayed, maxTxnId, _ =
            ok (Wal.foldCommitted dir 1L (fun acc entry -> entry :: acc) [])

        Assert.Equal<uint64 list>([ 1UL; 2UL ], replayed |> List.rev |> List.map _.SeqNo)
        Assert.Equal(2UL<txnId>, maxTxnId))

[<Fact>]
let ``Wal.append: 不完全なヘッダーを切り詰めた後に新しいヘッダーから書ける`` () =
    withDir "wal-header-retry" (fun dir ->
        let state = freshWal dir
        let path = Wal.path dir 1L
        // ファイルヘッダーの先頭8バイトだけを残す（書きかけのヘッダー）。
        let bytes = System.IO.File.ReadAllBytes path
        System.IO.File.WriteAllBytes(path, bytes.[0..7])

        let replayed, _, goodSize =
            ok (Wal.foldCommitted dir 1L (fun acc entry -> entry :: acc) [])

        Assert.Empty replayed
        Assert.Equal(0L, goodSize)

        let truncated = ok (Wal.truncateTo dir goodSize { state with Size = goodSize })
        let txn = 1UL<txnId>

        let appended =
            ok (
                Wal.append
                    dir
                    [
                        WalRecord.Begin txn
                        WalRecord.Batch(txn, [| Entry.put (intKey 1) 1UL (intRow 1) |])
                        WalRecord.Commit txn
                    ]
                    truncated
            )

        Assert.True(appended.Size > int64 goodSize)

        let replayed, maxTxnId, _ =
            ok (Wal.foldCommitted dir 1L (fun acc entry -> entry :: acc) [])

        Assert.Equal<uint64 list>([ 1UL ], replayed |> List.rev |> List.map _.SeqNo)
        Assert.Equal(txn, maxTxnId))

[<Fact>]
let ``Wal.foldCommitted: コミット済みだけを順に再生する`` () =
    withDir "wal-fold" (fun dir ->
        let w0 = freshWal dir

        let e1 = Entry.put (intKey 1) 1UL (intRow 1)
        let e2 = Entry.put (intKey 2) 2UL (intRow 2)
        let e3 = Entry.put (intKey 3) 3UL (intRow 3)

        let records =
            [
                WalRecord.Begin 1UL<txnId>
                WalRecord.Batch(1UL<txnId>, [| e1 |])
                WalRecord.Commit 1UL<txnId>
                WalRecord.Begin 2UL<txnId>
                WalRecord.Batch(2UL<txnId>, [| e2 |])
                WalRecord.Abort 2UL<txnId>
                WalRecord.Begin 3UL<txnId>
                WalRecord.Batch(3UL<txnId>, [| e3 |])
                WalRecord.Commit 3UL<txnId>
            ]

        let _ = ok (Wal.append dir records w0)

        let replayed, maxTxnId, _ =
            ok (Wal.foldCommitted dir 1L (fun acc entry -> entry :: acc) [])

        Assert.Equal<uint64 list>([ 1UL; 3UL ], List.rev replayed |> List.map _.SeqNo)
        // Abortされたtxn 2も含め、WALに現れた最大txnIdを返す
        Assert.Equal(3UL<txnId>, maxTxnId))

[<Fact>]
let ``Wal.foldCommitted: 任意の位置で切ってもcommit済みprefixだけ再生する`` () =
    withDir "wal-truncate" (fun dir ->
        let w0 = freshWal dir
        let random = System.Random 20261116

        let records =
            [
                for i in 1..20 do
                    // 生の連番 → 単位付きtransaction番号（言語境界の変換）。
                    let txn = LanguagePrimitives.UInt64WithMeasure<txnId>(uint64 i)
                    let committed = random.Next 2 = 0
                    yield WalRecord.Begin txn

                    for j in 1 .. random.Next(0, 3) do
                        let key = intKey (i * 10 + j)
                        let entry = Entry.put key (uint64 i * 10UL + uint64 j) (intRow (i * 10 + j))
                        yield WalRecord.Batch(txn, [| entry |])

                    yield
                        if committed then
                            WalRecord.Commit txn
                        else
                            WalRecord.Abort txn
            ]

        let _ = ok (Wal.append dir records w0)
        let path = Wal.path dir 1L
        let bytes = System.IO.File.ReadAllBytes path

        let replay () =
            let entries, _, _ = ok (Wal.foldCommitted dir 1L (fun acc entry -> entry :: acc) [])
            List.rev entries

        let expected = replay ()

        for length in 0 .. bytes.Length do
            let truncated = if length = 0 then [||] else bytes.[0 .. length - 1]

            System.IO.File.WriteAllBytes(path, truncated)
            let actual = replay ()

            Assert.True(
                actual.Length <= expected.Length && List.take actual.Length expected = actual,
                sprintf "切断位置 %d で commit 済み prefix 以外が再生された" length
            ))

[<Fact>]
let ``Wal.walFiles: 存在しないディレクトリのwalFilesは空`` () =
    let missing =
        System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            sprintf "rykdb-wal-missing-%d-%s" System.DateTime.UtcNow.Ticks (System.Guid.NewGuid().ToString "N")
        )

    Assert.Empty(ok (Wal.walFiles missing))

[<Fact>]
let ``Wal: deferred appendの位置をfsyncでき、削除済みファイルは同期済み扱い`` () =
    withDir "wal-deferred-sync" (fun dir ->
        let state = ok (create dir 1L)
        let state = ok (Wal.appendDeferred dir [ WalRecord.Commit 1UL<txnId> ] state)
        Assert.True(state.Size > 0)
        ok (sync dir state)
        Assert.True(System.IO.File.Exists(Wal.path dir 1L))
        ok (sync dir { state with FileNumber = 999L }))
