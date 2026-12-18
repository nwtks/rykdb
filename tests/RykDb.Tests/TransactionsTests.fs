// ===========================================================================
// Transactions.fsのテスト: MVCCの可視性・採番・abort・競合検出
// ===========================================================================

module RykDb.TransactionsTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private rowKey (i: int) =
    KeyBuilder.ofValues [ SqlValue.Int(int64 i) ] |> ok

let private isVisible (snap: Snapshot) (seqNo: SeqNo) = seqNo <= snap.SeqNo

let private currentSeqNo (mgr: TransactionManager) = mgr.LastCommitSeqNo

let private snapshot (mgr: TransactionManager) : Snapshot =
    { Snapshot.SeqNo = mgr.LastCommitSeqNo }

let private activeCount (mgr: TransactionManager) = mgr.Active.Count

/// テスト側で多重集合の期待値を作る（実装のprivate関数は使わない）。
let private addSnapshotCountForTest (snapshot: SeqNo) (counts: Map<SeqNo, int>) =
    counts
    |> Map.change snapshot (function
        | Some n -> Some(n + 1)
        | None -> Some 1)

let private validate (m: TransactionManager) =
    let fail msg =
        err (DbError.internalError ("TransactionManager: " + msg))

    result {
        do!
            if m.NextSeqNo > m.LastCommitSeqNo then
                ret ()
            else
                fail "NextSeqNo が LastCommitSeqNo 以下"

        do!
            if m.NextTxnId > 0UL<txnId> then
                ret ()
            else
                fail "NextTxnId が 0"

        do!
            if m.Active |> Map.forall (fun id txn -> txn.TxnId = id && id < m.NextTxnId) then
                ret ()
            else
                fail "Active の TxnId が不整合"

        do!
            if m.Active |> Map.forall (fun _ txn -> txn.Snapshot.SeqNo <= m.LastCommitSeqNo) then
                ret ()
            else
                fail "Active の snapshot が LastCommitSeqNo より未来"

        do!
            if
                m.LastCommitted
                |> Map.forall (fun _ seq -> seq > 0UL && seq <= m.LastCommitSeqNo)
            then
                ret ()
            else
                fail "LastCommitted の SeqNo が範囲外"

        do!
            if m.LastCommitted |> Map.forall (fun _ seq -> seq < m.NextSeqNo) then
                ret ()
            else
                fail "NextSeqNo が LastCommitted 以下"

        do!
            if m.ConflictFloor <= m.LastCommitSeqNo then
                ret ()
            else
                fail "ConflictFloor が LastCommitSeqNo より未来"

        do!
            if
                m.ConflictFloor = 0UL
                || m.LastCommitted |> Map.forall (fun _ seq -> seq >= m.ConflictFloor)
            then
                ret ()
            else
                fail "ConflictFloor より古い履歴が残っている"

        do!
            if
                m.LastWriteByKeyspace
                |> Map.forall (fun _ seq -> seq > 0UL && seq <= m.LastCommitSeqNo)
            then
                ret ()
            else
                fail "LastWriteByKeyspace の SeqNo が範囲外"

        do!
            if
                m.ConflictFloor = 0UL
                || m.LastWriteByKeyspace |> Map.forall (fun _ seq -> seq >= m.ConflictFloor)
            then
                ret ()
            else
                fail "ConflictFloor より古い keyspace 履歴が残っている"

        do!
            if
                m.LastCommitSeqNo = System.UInt64.MaxValue
                || m.HistoryGcThreshold <= m.LastCommitSeqNo + 1UL
            then
                ret ()
            else
                fail "HistoryGcThreshold が LastCommitSeqNo + 1 より未来"

        do!
            let expected =
                m.Active
                |> Map.fold (fun acc _ txn -> addSnapshotCountForTest txn.Snapshot.SeqNo acc) Map.empty

            if expected = m.ActiveSnapshotCounts then
                ret ()
            else
                fail "ActiveSnapshotCounts が Active と一致しない"

        return ()
    }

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
let ``TransactionManager.activeSnapshot: 最古のactive snapshotを返す`` () =
    let mgr = TransactionManager.create ()
    // activeが無ければ「次のSeqNo」
    Assert.Equal<uint64>(1UL, TransactionManager.activeSnapshot mgr)

    let mgr1, t1 = ok (TransactionManager.beginTxnChecked mgr)
    Assert.Equal<uint64>(0UL, TransactionManager.activeSnapshot mgr1)

    let t1 = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] t1
    let mgr2, _, _ = TransactionManager.commit t1 mgr1 |> ok
    Assert.Equal<uint64>(2UL, TransactionManager.activeSnapshot mgr2)

    // t2 (snapshot 1) が残っている間は、t3がcommitしても境界は1のまま
    let mgr3, t2 = ok (TransactionManager.beginTxnChecked mgr2)
    let mgr4, t3 = ok (TransactionManager.beginTxnChecked mgr3)
    let t3 = Transaction.put "t:y" [| 2uy |] [| SqlValue.Int 2L |] t3
    let mgr5, _, _ = TransactionManager.commit t3 mgr4 |> ok
    Assert.Equal<uint64>(1UL, TransactionManager.activeSnapshot mgr5)

    let mgr6 = TransactionManager.abort t2 mgr5
    Assert.Equal<uint64>(3UL, TransactionManager.activeSnapshot mgr6)

    // SeqNoが上限なら +1しない
    let saturated =
        { TransactionManager.create () with
            LastCommitSeqNo = System.UInt64.MaxValue
        }

    Assert.Equal<uint64>(System.UInt64.MaxValue, TransactionManager.activeSnapshot saturated)

[<Fact>]
let ``TransactionManager.status: 長いtransactionがある間はLastCommittedのキー数が見える`` () =
    let mgr = TransactionManager.create ()
    let mgr, reader = ok (TransactionManager.beginTxnChecked mgr)
    let mgr, writer = ok (TransactionManager.beginTxnChecked mgr)
    let writer = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] writer
    let mgr, commitSeq, _ = ok (TransactionManager.commit writer mgr)
    let observed = TransactionManager.status mgr
    Assert.Equal(1, observed.ActiveCount)
    Assert.Equal(1, observed.LastCommittedKeys)
    Assert.Equal(1, mgr.RangeHistory.Count)
    Assert.Equal<uint64>(reader.Snapshot.SeqNo, observed.OldestActiveSnapshot)
    Assert.Equal<uint64>(commitSeq, observed.LastCommitSeqNo)
    Assert.Equal<uint64>(mgr.NextSeqNo, observed.NextSeqNo)

    // readerを捨てて次のcommitをすると、LastCommittedが掃除される
    let mgr = TransactionManager.abort reader mgr
    let mgr, t = ok (TransactionManager.beginTxnChecked mgr)
    let mgr, _, _ = ok (TransactionManager.commit t mgr)
    Assert.Equal(0, (TransactionManager.status mgr).LastCommittedKeys)
    Assert.Equal(0, mgr.RangeHistory.Count)

[<Fact>]
let ``TransactionManager.commit: 範囲競合検査は対象keyspaceのキーだけを走査する`` () =
    let mgr = TransactionManager.create ()
    // 履歴を残すためのreader（snapshot 0）。
    let mgr, holder = ok (TransactionManager.beginTxnChecked mgr)
    let mgr, writer = ok (TransactionManager.beginTxnChecked mgr)

    let writer =
        [ 1..100 ]
        |> List.fold (fun acc i -> Transaction.put "t:a" [| byte i |] [| SqlValue.Int(int64 i) |] acc) writer

    let writer = Transaction.put "t:b" [| 1uy |] [| SqlValue.Int 1L |] writer
    let mgr, _, _ = ok (TransactionManager.commit writer mgr)

    // writerのcommitより後のsnapshotなので競合しない。
    let mgr, reader =
        TransactionManager.beginTxnCheckedWithIsolation IsolationLevel.Serializable mgr
        |> ok

    Transaction.recordReadRange
        {
            Keyspace = "t:b"
            Lower = KeyBound.Unbounded
            Upper = KeyBound.Unbounded
        }
        reader

    // 競合検査を走らせるための書き込み（別keyspace）。
    let reader = Transaction.put "t:z" [| 1uy |] [| SqlValue.Int 1L |] reader
    let mgr, _, _ = ok (TransactionManager.commit reader mgr)
    // 全履歴は102キー（writerの101 + readerの書き込み1）だが、
    // 範囲を持つ"t:b"の1キーだけを走査する。
    Assert.Equal(102, (TransactionManager.status mgr).LastCommittedKeys)
    Assert.Equal(1, (TransactionManager.status mgr).RangeConflictScannedKeys)
    TransactionManager.abort holder mgr |> ignore

[<Fact>]
let ``TransactionManager.commit: 範囲境界内のキーだけを走査する`` () =
    let mgr = TransactionManager.create ()
    let mgr, holder = ok (TransactionManager.beginTxnChecked mgr)
    let mgr, writer = ok (TransactionManager.beginTxnChecked mgr)

    let writer =
        [ 1..100 ]
        |> List.fold (fun acc i -> Transaction.put "t:x" [| byte i |] [| SqlValue.Int(int64 i) |] acc) writer

    let mgr, _, _ = ok (TransactionManager.commit writer mgr)

    let mgr, reader =
        TransactionManager.beginTxnCheckedWithIsolation IsolationLevel.Serializable mgr
        |> ok

    Transaction.recordReadRange
        {
            Keyspace = "t:x"
            Lower = KeyBound.Inclusive [| 10uy |]
            Upper = KeyBound.Exclusive [| 20uy |]
        }
        reader

    let reader = Transaction.put "t:z" [| 1uy |] [| SqlValue.Int 1L |] reader
    let mgr, _, _ = ok (TransactionManager.commit reader mgr)
    // 100キー中、範囲[10, 20)の10キーだけを走査する。
    Assert.Equal(10, (TransactionManager.status mgr).RangeConflictScannedKeys)
    TransactionManager.abort holder mgr |> ignore

[<Fact>]
let ``TransactionManager.commit: バッファ上限を超えるとcommitできない`` () =
    let mgr =
        { TransactionManager.create () with
            MaxTransactionBytes = 1L
        }

    let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)
    let txn = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] txn
    expectErrorKind ErrorKind.CapacityError "上限を超えた transaction を commit できてしまう" (TransactionManager.commit txn mgr)

[<Fact>]
let ``TransactionManager.commit: SeqNoの上限に達するとCapacityError`` () =
    // バッチの採番がUInt64を巻き戻さないこと。
    let mgr =
        { TransactionManager.create () with
            NextSeqNo = System.UInt64.MaxValue - 1UL
            LastCommitSeqNo = System.UInt64.MaxValue - 2UL
        }

    let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)

    let txn =
        txn
        |> Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |]
        |> Transaction.put "t:x" [| 2uy |] [| SqlValue.Int 2L |]
        |> Transaction.put "t:x" [| 3uy |] [| SqlValue.Int 3L |]

    expectErrorKind ErrorKind.CapacityError "SeqNo の上限を超えて commit できてしまう" (TransactionManager.commit txn mgr)

    // 収まるバッチは最後のSeqNoまで使い、次のcommitが上限で止まる。
    let mgr =
        { TransactionManager.create () with
            NextSeqNo = System.UInt64.MaxValue - 2UL
            LastCommitSeqNo = System.UInt64.MaxValue - 3UL
        }

    let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)

    let txn =
        txn
        |> Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |]
        |> Transaction.put "t:x" [| 2uy |] [| SqlValue.Int 2L |]

    let mgr, commitSeq, _ = ok (TransactionManager.commit txn mgr)
    Assert.Equal<uint64>(System.UInt64.MaxValue - 1UL, commitSeq)
    Assert.Equal<uint64>(System.UInt64.MaxValue, mgr.NextSeqNo)

    let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)
    let txn = Transaction.put "t:x" [| 3uy |] [| SqlValue.Int 3L |] txn
    expectErrorKind ErrorKind.CapacityError "NextSeqNo が上限のときに commit できてしまう" (TransactionManager.commit txn mgr)

[<Fact>]
let ``TransactionManager.commit: 解放したUNIQUE予約は競合しない`` () =
    let mgr0 = TransactionManager.create ()
    let mgr1, txnA = ok (TransactionManager.beginTxnChecked mgr0)
    let mgr2, txnB = ok (TransactionManager.beginTxnChecked mgr1)
    let keyX = KeyBuilder.ofValues [| SqlValue.Text "x" |] |> ok
    let keyY = KeyBuilder.ofValues [| SqlValue.Text "y" |] |> ok

    let txnA =
        txnA
        |> Transaction.reserveUnique "idx" keyX
        |> Transaction.releaseUnique "idx" keyX
        |> Transaction.reserveUnique "idx" keyY

    let txnB = Transaction.reserveUnique "idx" keyX txnB
    let mgr3, _, _ = ok (TransactionManager.commit txnB mgr2)
    let mgr4, _, _ = ok (TransactionManager.commit txnA mgr3)
    Assert.Equal(0, mgr4.LastCommitted.Count)

[<Fact>]
let ``TransactionManager.commit: UNIQUEの論理予約が競合する`` () =
    let mgr0 = TransactionManager.create ()
    let mgr1, txnA = ok (TransactionManager.beginTxnChecked mgr0)
    let mgr2, txnB = ok (TransactionManager.beginTxnChecked mgr1)
    let key = KeyBuilder.ofValues [| SqlValue.Text "x@example.com" |] |> ok
    let txnA = Transaction.reserveUnique "idx_email" key txnA
    let txnB = Transaction.reserveUnique "idx_email" key txnB
    let mgr3, _, _ = ok (TransactionManager.commit txnA mgr2)
    let e = errorOf (TransactionManager.commit txnB mgr3)
    Assert.Equal(ErrorKind.ConflictError, e.Kind)
    // UNIQUEの予約は索引名で表示する（keyspaceではなくUNIQUE <索引名>）
    Assert.Contains("UNIQUE idx_email", e.Message)

[<Fact>]
let ``TransactionManager.commit: 予約のみでもSeqNoを1つ消費する`` () =
    // 物理エントリが無くてもcommitの時刻は進む。
    // 進めないと同じsnapshotの同時予約を検出できない（allocateCommitSeqのmax）。
    let mgr0 = TransactionManager.create ()
    let mgr1, txn = ok (TransactionManager.beginTxnChecked mgr0)
    let key = KeyBuilder.ofValues [| SqlValue.Text "reserved@example.com" |] |> ok
    let txn = Transaction.reserveUnique "idx_email" key txn

    let mgr2, commitSeq, batches = ok (TransactionManager.commit txn mgr1)

    Assert.Empty batches
    Assert.Equal<uint64>(1UL, commitSeq)
    Assert.Equal<uint64>(1UL, mgr2.LastCommitSeqNo)
    Assert.Equal<uint64>(2UL, mgr2.NextSeqNo)

[<Fact>]
let ``TransactionManager.commit: commit済みSeqNoを表す`` () =
    let mgr = TransactionManager.create ()
    Assert.Equal<uint64>(0UL, currentSeqNo mgr)

    let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)
    let txn = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] txn
    let mgr, seq1, _ = TransactionManager.commit txn mgr |> ok
    let snap = snapshot mgr
    Assert.Equal<uint64>(seq1, snap.SeqNo)
    Assert.True(isVisible snap seq1)
    Assert.False(isVisible snap (seq1 + 1UL))

[<Fact>]
let ``TransactionManager.commit: 同じキーを2つのtransactionが書くと後者がConflictError`` () =
    let mgr = TransactionManager.create ()
    let mgr, t1 = ok (TransactionManager.beginTxnChecked mgr)
    let t1 = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] t1
    let mgr, _, _ = TransactionManager.commit t1 mgr |> ok
    // t2はsnapshotを撮ってからt3に同じキーを書かれた
    let mgr, t2 = ok (TransactionManager.beginTxnChecked mgr)
    let t2 = Transaction.put "t:y" [| 1uy |] [| SqlValue.Int 2L |] t2
    let mgr, t3 = ok (TransactionManager.beginTxnChecked mgr)
    let t3 = Transaction.put "t:y" [| 1uy |] [| SqlValue.Int 3L |] t3
    let mgr, _, _ = TransactionManager.commit t3 mgr |> ok
    expectErrorKind ErrorKind.ConflictError "write-write 競合を検出できなかった" (TransactionManager.commit t2 mgr)

[<Fact>]
let ``TransactionManager.commit: 競合メッセージはkeyspaceの内訳を示す`` () =
    let mgr0 = TransactionManager.create ()
    let mgr1, txnA = ok (TransactionManager.beginTxnChecked mgr0)
    let mgr2, txnB = ok (TransactionManager.beginTxnChecked mgr1)
    let txnA = Transaction.put "t:people" [| 1uy |] [| SqlValue.Int 1L |] txnA
    let txnB = Transaction.put "t:people" [| 1uy |] [| SqlValue.Int 2L |] txnB
    let mgr3, _, _ = ok (TransactionManager.commit txnA mgr2)
    let e = errorOf (TransactionManager.commit txnB mgr3)
    Assert.Equal(ErrorKind.ConflictError, e.Kind)
    Assert.Contains("t:people", e.Message)

[<Fact>]
let ``TransactionManager.commit: 別keyspaceの同じキーは衝突しない`` () =
    // 論理keyspaceが違えば物理キーも接頭辞で分かれるので衝突しない
    let mgr = TransactionManager.create ()
    let mgr, t1 = ok (TransactionManager.beginTxnChecked mgr)
    let t1 = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] t1
    let mgr, seq1, _ = TransactionManager.commit t1 mgr |> ok
    let mgr, t2 = ok (TransactionManager.beginTxnChecked mgr)
    let t2 = Transaction.put "i:x" [| 1uy |] [| SqlValue.Int 2L |] t2
    let _, seq2, _ = TransactionManager.commit t2 mgr |> ok
    Assert.True(seq2 > seq1)

[<Fact>]
let ``TransactionManager.commit: 履歴の上限を超えると古いsnapshotの書き込みを拒否する`` () =
    // `LastCommitted` を有界にするため、上限を超えたら履歴を捨てて `ConflictFloor` を進める。
    // floorより古いsnapshotのtransactionは、破棄した履歴と競合し得るのでcommitできない。
    let mgr =
        { TransactionManager.create () with
            MaxLastCommittedKeys = 3
        }

    let mgr, old = ok (TransactionManager.beginTxnChecked mgr)

    let commitKey i (mgr: TransactionManager) =
        let mgr, t = ok (TransactionManager.beginTxnChecked mgr)
        let t = Transaction.put "t:x" [| byte i |] [| SqlValue.Int(int64 i) |] t
        let mgr, _, _ = ok (TransactionManager.commit t mgr)
        mgr

    let mgr = [ 1..4 ] |> List.fold (fun m i -> commitKey i m) mgr
    Assert.True(mgr.ConflictFloor > 0UL)
    Assert.True(mgr.LastCommitted.Count <= 3)
    validate mgr |> ok

    let old = Transaction.put "t:x" [| 9uy |] [| SqlValue.Int 9L |] old

    match TransactionManager.commit old mgr with
    | Ok _ -> Assert.Fail "古い snapshot の commit が通った"
    | Error e -> Assert.Equal<ErrorKind>(ErrorKind.ConflictError, e.Kind)

    // floorを超えた新しいtransactionは通常どおりcommitできる。
    let mgr, t = ok (TransactionManager.beginTxnChecked mgr)
    let t = Transaction.put "t:x" [| 10uy |] [| SqlValue.Int 10L |] t
    TransactionManager.commit t mgr |> ok |> ignore

[<Fact>]
let ``TransactionManager.commit: activeが無ければcommit直後にLastCommittedを捨てる`` () =
    let mgr = TransactionManager.create ()
    let mgr, t1 = ok (TransactionManager.beginTxnChecked mgr)
    let t1 = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] t1
    let mgr, seq1, _ = TransactionManager.commit t1 mgr |> ok
    // 衝突し得るactiveなtransactionが居ないので、commit直後に捨てられる
    Assert.Equal<int>(0, mgr.LastCommitted.Count)
    Assert.Equal<uint64>(seq1, mgr.LastCommitSeqNo)

    // 次のcommitでも空のまま
    let mgr, t2 = ok (TransactionManager.beginTxnChecked mgr)
    let mgr, _, _ = TransactionManager.commit t2 mgr |> ok
    Assert.Equal<int>(0, mgr.LastCommitted.Count)

    // commit済みキーへの後続の書き込みは競合しない（snapshotがcommit後）
    let mgr, t3 = ok (TransactionManager.beginTxnChecked mgr)
    let t3 = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 2L |] t3
    let mgr, seq3, _ = TransactionManager.commit t3 mgr |> ok
    Assert.True(seq3 > seq1)
    Assert.Equal<int>(0, mgr.LastCommitted.Count)

[<Fact>]
let ``TransactionManager.commit: 古いsnapshotのtransactionが居る間は掃除しない`` () =
    let mgr = TransactionManager.create ()
    let mgr, old = ok (TransactionManager.beginTxnChecked mgr)
    let mgr, t = ok (TransactionManager.beginTxnChecked mgr)
    let w = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] t
    let mgr, _, _ = ok (TransactionManager.commit w mgr)
    // old (snapshot 0) が生きている間は、衝突検出のために版を残す
    Assert.True(mgr.LastCommitted.ContainsKey(Transaction.conflictKey "t:x" [| 1uy |]))

    let mgr = TransactionManager.abort old mgr
    let mgr, t2 = ok (TransactionManager.beginTxnChecked mgr)
    let mgr, _, _ = TransactionManager.commit t2 mgr |> ok
    Assert.Equal<int>(0, mgr.LastCommitted.Count)

[<Fact>]
let ``TransactionManager.commit: abort済みtransactionのcommitはエラー`` () =
    let mgr = TransactionManager.create ()
    let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)
    let mgr = TransactionManager.abort txn mgr
    // Activeから消えているので内部エラーになる
    expectErrorKind ErrorKind.InternalError "abort 済みの commit" (TransactionManager.commit txn mgr)

[<Fact>]
let ``TransactionManager.abortId: snapshotの多重集合からも外れる`` () =
    let mgr = TransactionManager.create ()
    let mgr, a = ok (TransactionManager.beginTxnChecked mgr)
    let mgr, b = ok (TransactionManager.beginTxnChecked mgr)
    Assert.Equal<uint64>(a.Snapshot.SeqNo, (TransactionManager.status mgr).OldestActiveSnapshot)
    validate mgr |> ok

    // 同じsnapshotのtransactionが残っている間は境界が変わらない。
    let mgr = TransactionManager.abortId a.TxnId mgr
    Assert.Equal<uint64>(b.Snapshot.SeqNo, (TransactionManager.status mgr).OldestActiveSnapshot)
    validate mgr |> ok

    let mgr = TransactionManager.abort b mgr
    Assert.Equal<uint64>(mgr.LastCommitSeqNo + 1UL, (TransactionManager.status mgr).OldestActiveSnapshot)
    validate mgr |> ok

[<Fact>]
let ``TransactionManager.abort: 最後のactiveをabortすると境界が進む`` () =
    let mgr = TransactionManager.create ()
    let mgr, a = ok (TransactionManager.beginTxnChecked mgr)
    let mgr, b = ok (TransactionManager.beginTxnChecked mgr)
    let w = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] a
    let mgr, _, _ = ok (TransactionManager.commit w mgr)
    // bは同じsnapshotのままなので境界は変わらない。
    Assert.Equal<uint64>(b.Snapshot.SeqNo, (TransactionManager.status mgr).OldestActiveSnapshot)
    validate mgr |> ok

    let mgr = TransactionManager.abort b mgr
    Assert.Equal<uint64>(mgr.LastCommitSeqNo + 1UL, (TransactionManager.status mgr).OldestActiveSnapshot)
    validate mgr |> ok

[<Fact>]
let ``TransactionManager.abortId: 存在しないTxnIdは無視し、activeだけを外す`` () =
    let mgr = TransactionManager.create ()
    let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)
    // 未登録のTxnId（放棄されたtransactionの二重通知など）は何もしない
    let untouched = TransactionManager.abortId (txn.TxnId + 100UL<txnId>) mgr
    Assert.Equal(1, untouched.Active.Count)
    Assert.Equal(0, (TransactionManager.abortId txn.TxnId untouched).Active.Count)

[<Fact>]
let ``TransactionManager.abort: abortは何も残さない`` () =
    let mgr = TransactionManager.create ()
    let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)
    let txn = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] txn
    Assert.Equal(1, activeCount mgr)

    let mgr = TransactionManager.abort txn mgr
    Assert.Equal(0, activeCount mgr)
    Assert.Equal<uint64>(0UL, currentSeqNo mgr)

[<Fact>]
let ``TransactionManager: 初期状態は妥当`` () =
    ok (validate (TransactionManager.create ())) |> ignore

[<Fact>]
let ``TransactionManager: NextSeqNoの逆転を検出`` () =
    let mgr =
        { TransactionManager.create () with
            NextSeqNo = 1UL
            LastCommitSeqNo = 1UL
        }

    expectErrorKind ErrorKind.InternalError "NextSeqNo の逆転を検出するはず" (validate mgr)

[<Fact>]
let ``TransactionManager: Activeのsnapshotが未来なら検出`` () =
    let mgr, txn =
        ok (TransactionManager.beginTxnChecked (TransactionManager.create ()))

    let broken =
        { mgr with
            Active =
                Map.add
                    txn.TxnId
                    { txn with
                        Snapshot =
                            {
                                Snapshot.SeqNo = mgr.LastCommitSeqNo + 1UL
                            }
                    }
                    mgr.Active
        }

    expectErrorKind ErrorKind.InternalError "Active の snapshot が未来を検出するはず" (validate broken)

[<Fact>]
let ``TransactionManager: LastCommittedの範囲外を検出`` () =
    let mgr =
        { TransactionManager.create () with
            LastCommitted = Map.ofList [ ("k", 1UL) ]
        }

    expectErrorKind ErrorKind.InternalError "LastCommitted の範囲外を検出するはず" (validate mgr)

[<Fact>]
let ``TransactionManager: begin/put/commit/abortを繰り返しても不変条件を保つ`` () =
    let random = System.Random 20261111
    let mutable mgr = TransactionManager.create ()
    let mutable active: Transaction list = []

    for _ in 1..200 do
        match random.Next 3 with
        | 0 ->
            let next, txn = ok (TransactionManager.beginTxnChecked mgr)
            mgr <- next
            active <- txn :: active
        | 1 ->
            match active with
            | txn :: rest ->
                let txn =
                    Transaction.put "t:x" [| byte (random.Next 4) |] [| SqlValue.Int(int64 (random.Next 100)) |] txn

                active <- txn :: rest
            | [] -> ()
        | _ ->
            match active with
            | txn :: rest ->
                match TransactionManager.commit txn mgr with
                | Ok(next, _, _) -> mgr <- next
                | Error _ -> mgr <- TransactionManager.abort txn mgr

                active <- rest
            | [] -> ()

        ok (validate mgr) |> ignore

[<Fact>]
let ``TransactionManager.beginTxnChecked: TxnIdが上限ならCapacityError`` () =
    let exhausted =
        { TransactionManager.create () with
            NextTxnId = System.UInt64.MaxValue * 1UL<txnId>
        }

    expectErrorKind
        ErrorKind.CapacityError
        "書き込みtransactionの飽和を検出しませんでした"
        (TransactionManager.beginTxnChecked exhausted)

    expectErrorKind
        ErrorKind.CapacityError
        "読み取り専用transactionの飽和を検出しませんでした"
        (TransactionManager.beginReadOnlyChecked exhausted)

    // 上限の1つ手前までは開始できる。
    let remaining =
        { TransactionManager.create () with
            NextTxnId = (System.UInt64.MaxValue - 1UL) * 1UL<txnId>
        }

    let mgr, txn = ok (TransactionManager.beginTxnChecked remaining)
    Assert.Equal<TxnId>((System.UInt64.MaxValue - 1UL) * 1UL<txnId>, txn.TxnId)
    Assert.Equal<TxnId>(System.UInt64.MaxValue * 1UL<txnId>, mgr.NextTxnId)

[<Fact>]
let ``TransactionManager.commit: 外部キーで読んだ親キーの並行更新は競合する`` () =
    // 子INSERTは親行の存在を読む。その後に別のtransactionが親行を書き換えると、
    // 子のcommitは参照整合性の競合として拒否される。
    let mgr1, reader =
        TransactionManager.beginTxnChecked (TransactionManager.create ()) |> ok

    let reader = Transaction.addReadDependency "t:parent" [| 1uy |] reader

    let mgr2, writer = TransactionManager.beginTxnChecked mgr1 |> ok
    let writer = Transaction.put "t:parent" [| 1uy |] [| SqlValue.Int 2L |] writer
    let mgr3, _, _ = TransactionManager.commit writer mgr2 |> ok

    let reader = Transaction.put "t:child" [| 1uy |] [| SqlValue.Int 1L |] reader
    let e = errorOf (TransactionManager.commit reader mgr3)
    Assert.Equal<ErrorKind>(ErrorKind.ConflictError, e.Kind)
    Assert.Contains("外部キー", e.Message)

[<Fact>]
let ``TransactionManager.commit: 親DELETEが走査した子keyspaceへの並行書き込みは競合する`` () =
    // 親DELETEは子テーブル全体（または索引prefix）を走査する。
    // その走査中に別のtransactionが子行を書くと、親のcommitは競合として拒否される。
    let mgr1, reader =
        TransactionManager.beginTxnChecked (TransactionManager.create ()) |> ok

    let reader = Transaction.addReadScope "t:child" reader

    let mgr2, writer = TransactionManager.beginTxnChecked mgr1 |> ok
    let writer = Transaction.put "t:child" [| 1uy |] [| SqlValue.Int 1L |] writer
    let mgr3, _, _ = TransactionManager.commit writer mgr2 |> ok

    let reader = Transaction.put "t:parent" [| 1uy |] [| SqlValue.Int 2L |] reader
    let e = errorOf (TransactionManager.commit reader mgr3)
    Assert.Equal<ErrorKind>(ErrorKind.ConflictError, e.Kind)
    Assert.Contains("外部キー", e.Message)

[<Fact>]
let ``TransactionManager.commit: 無関係な親キーへの書き込みは外部キー競合にならない`` () =
    let mgr1, reader =
        TransactionManager.beginTxnChecked (TransactionManager.create ()) |> ok

    let reader = Transaction.addReadDependency "t:parent" [| 1uy |] reader

    let mgr2, writer = TransactionManager.beginTxnChecked mgr1 |> ok
    let writer = Transaction.put "t:parent" [| 2uy |] [| SqlValue.Int 2L |] writer
    let mgr3, _, _ = TransactionManager.commit writer mgr2 |> ok

    let reader = Transaction.put "t:child" [| 1uy |] [| SqlValue.Int 1L |] reader
    TransactionManager.commit reader mgr3 |> ok |> ignore

[<Fact>]
let ``TransactionManager.commit: 古いsnapshotが残っている間は履歴を保ち、解放後に捨てる`` () =
    // 最古のsnapshotが変わらない間は LastCommitted の全件filterを省略する。
    // 履歴の内容が欠けないことと、activeが消えた次のcommitで捨てられることを検査する。
    let mgr1, reader =
        TransactionManager.beginTxnChecked (TransactionManager.create ()) |> ok

    let commitKey i (mgr: TransactionManager) =
        let mgr, t = TransactionManager.beginTxnChecked mgr |> ok
        let t = Transaction.put "t:x" [| byte i |] [| SqlValue.Int(int64 i) |] t
        let mgr, _, _ = TransactionManager.commit t mgr |> ok
        mgr

    let mgr = [ 1..20 ] |> List.fold (fun m i -> commitKey i m) mgr1
    Assert.Equal(20, mgr.LastCommitted.Count)
    Assert.Equal(0UL, mgr.HistoryGcThreshold)
    Assert.True(mgr.LastWriteByKeyspace |> Map.containsKey "t:x")
    validate mgr |> ok

    let mgr = TransactionManager.abort reader mgr
    Assert.True(mgr.Active.IsEmpty)

    let mgr = commitKey 21 mgr
    Assert.Empty(mgr.LastCommitted)
    Assert.Empty(mgr.LastWriteByKeyspace)
    Assert.True(mgr.HistoryGcThreshold > 21UL)
    validate mgr |> ok

[<Fact>]
let ``TransactionManager.commit: SERIALIZABLEは点読みへの並行書き込みを競合にする`` () =
    let mgr1, reader =
        TransactionManager.beginTxnCheckedWithIsolation IsolationLevel.Serializable (TransactionManager.create ())
        |> ok

    Transaction.recordReadKey "t:x" [| 1uy |] reader

    let mgr2, writer = TransactionManager.beginTxnChecked mgr1 |> ok
    let writer = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 2L |] writer
    let mgr3, _, _ = TransactionManager.commit writer mgr2 |> ok

    let reader = Transaction.put "t:y" [| 1uy |] [| SqlValue.Int 1L |] reader
    let e = errorOf (TransactionManager.commit reader mgr3)
    Assert.Equal<ErrorKind>(ErrorKind.ConflictError, e.Kind)
    Assert.Contains("直列化", e.Message)

[<Fact>]
let ``TransactionManager.commit: Snapshotは点読みへの並行書き込みを競合にしない`` () =
    let mgr1, reader =
        TransactionManager.beginTxnChecked (TransactionManager.create ()) |> ok

    Transaction.recordReadKey "t:x" [| 1uy |] reader

    let mgr2, writer = TransactionManager.beginTxnChecked mgr1 |> ok
    let writer = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 2L |] writer
    let mgr3, _, _ = TransactionManager.commit writer mgr2 |> ok

    let reader = Transaction.put "t:y" [| 1uy |] [| SqlValue.Int 1L |] reader
    TransactionManager.commit reader mgr3 |> ok |> ignore

[<Fact>]
let ``TransactionManager.commit: SERIALIZABLEはkeyspaceスコープへの並行書き込みを競合にする`` () =
    let mgr1, reader =
        TransactionManager.beginTxnCheckedWithIsolation IsolationLevel.Serializable (TransactionManager.create ())
        |> ok

    Transaction.recordReadScope "t:x" reader

    let mgr2, writer = TransactionManager.beginTxnChecked mgr1 |> ok
    let writer = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 2L |] writer
    let mgr3, _, _ = TransactionManager.commit writer mgr2 |> ok

    let reader = Transaction.put "t:y" [| 1uy |] [| SqlValue.Int 1L |] reader
    let e = errorOf (TransactionManager.commit reader mgr3)
    Assert.Equal<ErrorKind>(ErrorKind.ConflictError, e.Kind)
    Assert.Contains("直列化", e.Message)

[<Fact>]
let ``TransactionManager.commit: SERIALIZABLEは範囲内の並行書き込みだけを競合にする`` () =
    let mgr1, reader =
        TransactionManager.beginTxnCheckedWithIsolation IsolationLevel.Serializable (TransactionManager.create ())
        |> ok

    Transaction.recordReadRange
        {
            Keyspace = "t:x"
            Lower = KeyBound.Inclusive [| 10uy |]
            Upper = KeyBound.Exclusive [| 20uy |]
        }
        reader

    // 範囲外（上限の排他境界）への書き込みは競合しない。
    let mgr2, writer = TransactionManager.beginTxnChecked mgr1 |> ok
    let writer = Transaction.put "t:x" [| 20uy |] [| SqlValue.Int 2L |] writer
    let mgr3, _, _ = TransactionManager.commit writer mgr2 |> ok
    let reader = Transaction.put "t:y" [| 1uy |] [| SqlValue.Int 1L |] reader
    let mgr4, _, _ = TransactionManager.commit reader mgr3 |> ok

    // 範囲内への書き込みは直列化の競合になる。
    let mgr5, reader2 =
        TransactionManager.beginTxnCheckedWithIsolation IsolationLevel.Serializable mgr4
        |> ok

    Transaction.recordReadRange
        {
            Keyspace = "t:x"
            Lower = KeyBound.Inclusive [| 10uy |]
            Upper = KeyBound.Exclusive [| 20uy |]
        }
        reader2

    let mgr6, writer2 = TransactionManager.beginTxnChecked mgr5 |> ok
    let writer2 = Transaction.put "t:x" [| 15uy |] [| SqlValue.Int 2L |] writer2
    let mgr7, _, _ = TransactionManager.commit writer2 mgr6 |> ok
    let reader2 = Transaction.put "t:z" [| 1uy |] [| SqlValue.Int 1L |] reader2
    let e = errorOf (TransactionManager.commit reader2 mgr7)
    Assert.Equal<ErrorKind>(ErrorKind.ConflictError, e.Kind)
    Assert.Contains("直列化", e.Message)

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
