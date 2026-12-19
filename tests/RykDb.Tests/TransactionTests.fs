// ===========================================================================
// Transaction.fsのテスト（バッファ・予約・savepoint）
// ===========================================================================

module RykDb.TransactionTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private rowKey (i: int) =
    KeyBuilder.ofValues [ SqlValue.Int(int64 i) ] |> ok

let private snapshot (mgr: TransactionManager) : Snapshot =
    { Snapshot.SeqNo = mgr.LastCommitSeqNo }

/// エラー内容を見るテスト用（成功したらテストを落とす）。
let private errorOf (r: Result<'a, DbError>) =
    match r with
    | Error e -> e
    | Ok _ -> failwithf "エラーになるはずが成功した"

[<Fact>]
let ``Transaction.create: 空のtransaction`` () =
    let snap = { Snapshot.SeqNo = 0UL }
    let txn = Transaction.create 1UL<txnId> snap
    Assert.Equal<TxnId>(1UL<txnId>, txn.TxnId)
    Assert.Equal(0UL, txn.Snapshot.SeqNo)
    Assert.True(Map.isEmpty txn.Buffers)

[<Fact>]
let ``Transaction.put / remove: Buffersに反映される`` () =
    let snap = { Snapshot.SeqNo = 0UL }
    let txn0 = Transaction.create 1UL<txnId> snap
    let txn1 = Transaction.put "t:people" (rowKey 1) [| SqlValue.Int 1L |] txn0
    Assert.True(Map.containsKey "t:people" txn1.Buffers)

    let txn2 = Transaction.remove "t:people" (rowKey 1) txn1
    // removeはslotをNoneにする（tombstone）
    let batch = txn2.Buffers.["t:people"]
    Assert.True(batch |> Map.exists (fun _ v -> v.IsNone))

[<Fact>]
let ``Transaction.put: 同じtransaction内の二重書き込みは1件になる`` () =
    let mgr = TransactionManager.create ()
    let _, txn = ok (TransactionManager.beginTxnChecked mgr)
    let txn = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] txn
    let txn = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 99L |] txn
    let batches, _ = Transaction.toEntries 1UL txn
    let total = batches |> List.sumBy (fun (_, es) -> Array.length es)
    Assert.Equal(1, total)

[<Fact>]
let ``Transaction: putしたキー・行配列を後から書き換えてもバッファは保たれる`` () =
    let key = rowKey 1
    let row = [| SqlValue.Int 1L |]

    let txn =
        Transaction.put "t:x" key row (Transaction.create 1UL<txnId> (snapshot (TransactionManager.create ())))

    // putの後に呼び出し側が配列を書き換える（所有権を越えた変更）。
    key.[0] <- 0xFFuy
    row.[0] <- SqlValue.Int 999L

    match Transaction.tryFind "t:x" (rowKey 1) txn with
    | Some(Some v) -> Assert.Equal<int64>(1L, asInt v.[0])
    | Some None -> Assert.Fail "put した行が tombstone になった"
    | None -> Assert.Fail "put したキーが見つからない（バッファが壊れた）"

[<Fact>]
let ``Transaction: ApproxBytesは値の上書きで減る`` () =
    let snap = { Snapshot.SeqNo = 0UL }
    let txn0 = Transaction.create 1UL<txnId> snap

    let txn1 =
        Transaction.put "t:x" [| 1uy |] [| SqlValue.Text(System.String('x', 1000)) |] txn0

    let txn2 = Transaction.put "t:x" [| 1uy |] [| SqlValue.Text "x" |] txn1
    Assert.True(txn2.ApproxBytes < txn1.ApproxBytes)

[<Fact>]
let ``Transaction.conflictKey: keyspaceとkeyを連結`` () =
    let k = Transaction.conflictKey "t:people" (rowKey 1)
    Assert.True(k.StartsWith "t:people:")

[<Fact>]
let ``Transaction.slotsOf: キーはBytes.compareの昇順で返る`` () =
    let txn0 = Transaction.create 1UL<txnId> { Snapshot.SeqNo = 0UL }
    // Mapの構造比較はbyte[] を長さ優先で並べるため、辞書順では後ろに来る
    // 短いキーが先に来る。ストア走査と同じ順序で返さないと索引マージが壊れる。
    let keys = [ [| 2uy |]; [| 1uy; 0uy |]; [| 1uy |]; [| 1uy; 255uy |] ]
    let txn = keys |> List.fold (fun t k -> Transaction.put "t:x" k [||] t) txn0
    let actual = Transaction.slotsOf "t:x" txn |> List.map fst
    let expected = keys |> List.sortWith Bytes.compare
    Assert.Equal<int>(expected.Length, actual.Length)
    Assert.True(List.forall2 (fun a b -> Bytes.compare a b = 0) expected actual)

[<Fact>]
let ``Transaction.reserveUnique: 同じ索引値の予約は1件にまとまる`` () =
    let txn0 = Transaction.create 1UL<txnId> { Snapshot.SeqNo = 0UL }
    let key = KeyBuilder.ofValues [| SqlValue.Text "x@example.com" |] |> ok
    let txn1 = Transaction.reserveUnique "idx_email" key txn0
    let txn2 = Transaction.reserveUnique "idx_email" key txn1
    Assert.Equal(1, txn2.Reservations.Count)
    Assert.Equal(txn1.ApproxBytes, txn2.ApproxBytes)

[<Fact>]
let ``Transaction.reserveUnique: 同じ値の再予約は参照カウントだけ増える`` () =
    let txn0 = Transaction.create 1UL<txnId> { Snapshot.SeqNo = 0UL }
    let key = KeyBuilder.ofValues [| SqlValue.Text "x@example.com" |] |> ok
    let txn1 = Transaction.reserveUnique "idx_email" key txn0
    let txn2 = Transaction.reserveUnique "idx_email" key txn1
    Assert.Equal(1, txn2.Reservations.Count)
    Assert.Equal(txn1.ApproxBytes, txn2.ApproxBytes)

    let txn3 = Transaction.releaseUnique "idx_email" key txn2
    Assert.Equal(1, txn3.Reservations.Count)
    Assert.Equal(txn1.ApproxBytes, txn3.ApproxBytes)

    let txn4 = Transaction.releaseUnique "idx_email" key txn3
    Assert.Equal(0, txn4.Reservations.Count)
    Assert.Equal(txn0.ApproxBytes, txn4.ApproxBytes)

[<Fact>]
let ``Transaction.releaseUnique: 存在しない予約は無視する`` () =
    let txn = Transaction.create 1UL<txnId> { Snapshot.SeqNo = 0UL }
    let key = KeyBuilder.ofValues [| SqlValue.Text "missing" |] |> ok
    let released = Transaction.releaseUnique "idx_email" key txn
    Assert.Equal(0, released.Reservations.Count)
    Assert.Equal(txn.ApproxBytes, released.ApproxBytes)

[<Fact>]
let ``Transaction.writeKeys: 書き込みキーを返す`` () =
    let snap = { Snapshot.SeqNo = 0UL }
    let txn0 = Transaction.create 1UL<txnId> snap
    let txn1 = Transaction.put "t:people" (rowKey 1) [| SqlValue.Int 1L |] txn0
    let keys = Transaction.writeKeys txn1
    Assert.Equal(1, keys.Count)

[<Fact>]
let ``Transaction: read-onlyなtransactionはkeysが空`` () =
    let mgr = TransactionManager.create ()
    let _, txn = ok (TransactionManager.beginTxnChecked mgr)
    Assert.Empty(Transaction.writeKeys txn)

[<Fact>]
let ``Transaction.putAdvisory: 競合キーにもLastCommittedにも入らない`` () =
    let mgr0 = TransactionManager.create ()
    // readerが居る間はLastCommittedが掃除されないので、履歴に残るかを見られる。
    let mgr1, reader = ok (TransactionManager.beginTxnChecked mgr0)
    let mgr2, txnA = ok (TransactionManager.beginTxnChecked mgr1)
    let mgr3, txnB = ok (TransactionManager.beginTxnChecked mgr2)
    let key = [| 1uy |]
    let txnA = Transaction.putAdvisory "c:stats:t" key [| SqlValue.Int 1L |] txnA
    let txnB = Transaction.putAdvisory "c:stats:t" key [| SqlValue.Int 2L |] txnB
    // 助言の書き込みは競合キーに含まれない（物理エントリはcommitで書く）。
    Assert.Empty(Transaction.writeKeys txnA)

    let batches, _ = Transaction.toEntries 1UL txnA
    Assert.Equal(1, batches |> List.sumBy (fun (_, entries) -> entries.Length))

    // 同じ統計キーを書いても2つのtransactionは両方commitでき、
    // 統計キーはLastCommittedに残らない。
    let mgr4, _, _ = ok (TransactionManager.commit txnA mgr3)
    Assert.Equal(0, mgr4.LastCommitted.Count)

    let mgr5, _, _ = ok (TransactionManager.commit txnB mgr4)
    Assert.Equal(0, mgr5.LastCommitted.Count)

    let mgr6 = TransactionManager.abort reader mgr5
    Assert.Equal(0, mgr6.LastCommitted.Count)

[<Fact>]
let ``Transaction: SAVEPOINTはROLLBACK TOでバッファと予約を戻す`` () =
    let txn = Transaction.create 1UL<txnId> { SeqNo = 0UL }
    let txn = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] txn
    let txn = Transaction.savepoint "s1" txn
    let txn = Transaction.put "t:x" [| 2uy |] [| SqlValue.Int 2L |] txn
    let txn = Transaction.reserveUnique "ix" [| 9uy |] txn

    let txn = Transaction.rollbackTo "s1" txn |> ok
    Assert.True(Transaction.tryFind "t:x" [| 2uy |] txn |> Option.isNone)
    Assert.True(Transaction.tryFind "t:x" [| 1uy |] txn |> Option.isSome)
    Assert.True txn.Reservations.IsEmpty
    Assert.Equal(1, txn.Savepoints.Length)

    let txn = Transaction.releaseSavepoint "s1" txn |> ok
    Assert.True txn.Savepoints.IsEmpty

    let e = errorOf (Transaction.rollbackTo "missing" txn)
    Assert.Equal<ErrorKind>(ErrorKind.NameError, e.Kind)
