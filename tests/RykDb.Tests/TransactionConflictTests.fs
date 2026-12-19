// ===========================================================================
// TransactionConflict.fsのテスト（commit時競合検出・メッセージ・範囲検査）
// ===========================================================================

module RykDb.TransactionConflictTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// エラー内容を見るテスト用（成功したらテストを落とす）。
let private errorOf (r: Result<'a, DbError>) =
    match r with
    | Error e -> e
    | Ok _ -> failwithf "エラーになるはずが成功した"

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
let ``TransactionManager.commit: 外部キーで読んだ親キーの並行更新は競合する`` () =
    // 子INSERTは親行の存在を読む。その後に別のtransactionが親行を書き換えると、
    // 子のcommitは参照整合性の競合として拒否される。
    let mgr1, reader =
        TransactionManager.beginTxnChecked (TransactionManager.create ()) |> ok

    let reader = Transaction.addReadDependency "t:parent" [| 1uy |] reader

    let mgr2, writer = TransactionManager.beginTxnChecked mgr1 |> ok
    let writer = Transaction.put "t:parent" [| 1uy |] [| SqlValue.Int 2L |] writer
    let mgr3, _, _ = ok (TransactionManager.commit writer mgr2)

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
    let mgr3, _, _ = ok (TransactionManager.commit writer mgr2)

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
    let mgr3, _, _ = ok (TransactionManager.commit writer mgr2)

    let reader = Transaction.put "t:child" [| 1uy |] [| SqlValue.Int 1L |] reader
    TransactionManager.commit reader mgr3 |> ok |> ignore

[<Fact>]
let ``TransactionManager.commit: SERIALIZABLEは点読みへの並行書き込みを競合にする`` () =
    let mgr1, reader =
        TransactionManager.beginTxnCheckedWithIsolation IsolationLevel.Serializable (TransactionManager.create ())
        |> ok

    Transaction.recordReadKey "t:x" [| 1uy |] reader

    let mgr2, writer = TransactionManager.beginTxnChecked mgr1 |> ok
    let writer = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 2L |] writer
    let mgr3, _, _ = ok (TransactionManager.commit writer mgr2)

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
    let mgr3, _, _ = ok (TransactionManager.commit writer mgr2)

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
    let mgr3, _, _ = ok (TransactionManager.commit writer mgr2)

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
    let mgr3, _, _ = ok (TransactionManager.commit writer mgr2)
    let reader = Transaction.put "t:y" [| 1uy |] [| SqlValue.Int 1L |] reader
    let mgr4, _, _ = ok (TransactionManager.commit reader mgr3)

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
    let mgr7, _, _ = ok (TransactionManager.commit writer2 mgr6)
    let reader2 = Transaction.put "t:z" [| 1uy |] [| SqlValue.Int 1L |] reader2
    let e = errorOf (TransactionManager.commit reader2 mgr7)
    Assert.Equal<ErrorKind>(ErrorKind.ConflictError, e.Kind)
    Assert.Contains("直列化", e.Message)
