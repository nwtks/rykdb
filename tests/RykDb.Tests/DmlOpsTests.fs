// ===========================================================================
// DmlOps.fsのテスト（INSERT / UPDATE / DELETE）
// ===========================================================================

module RykDb.DmlOpsTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers


let private ctxOf (store: RowStore) (txn: Transaction) =
    ExecContext.create store None |> ExecContext.withTransaction txn

/// commitしてstoreへ流し込む。引き継いだTransactionManagerを返す。
let private commitInto (store: RowStore) (mgr: TransactionManager) (txn: Transaction) =
    let mgr2, _, batches = ok (TransactionManager.commit txn mgr)
    ok (RowStore.writeBatchesWithSnapshotWith false 0UL batches store) |> ignore
    mgr2

/// alice(20) / bob(30) の2行を入れてcommitする（UPDATE / DELETEの土台）。
let private seedPeople (store: RowStore) (mgr: TransactionManager) =
    let mgr, txn = TransactionManager.beginTxn mgr

    let txn, _ =
        ok (
            DmlOpsInsert.insert
                plainPeopleSchema
                None
                [
                    [
                        Expr.Literal(Literal.Int 1L)
                        Expr.Literal(Literal.String "alice")
                        Expr.Literal(Literal.Int 20L)
                    ]
                    [
                        Expr.Literal(Literal.Int 2L)
                        Expr.Literal(Literal.String "bob")
                        Expr.Literal(Literal.Int 30L)
                    ]
                ]
                (ctxOf store txn)
        )

    commitInto store mgr txn

let private col (name: string) =
    Expr.Column { Qualifier = None; Name = name }

let private update (ctx: ExecContext) (schema: TableSchema) (assignments: (string * Expr) list) (where: Expr option) =
    DmlOpsUpdate.updateWith schema assignments where where None ctx (fun mask ->
        RowDml.scanByPrimaryKeyWithTxnMask ctx.Store schema 0 mask ctx.Visible (Some ctx.Scope) ctx.Txn)

let private delete (ctx: ExecContext) (schema: TableSchema) (where: Expr option) =
    DmlOpsDelete.deleteWith schema where where None ctx (fun mask ->
        RowDml.scanByPrimaryKeyWithTxnMask ctx.Store schema 0 mask ctx.Visible (Some ctx.Scope) ctx.Txn)

let private scanByPrimaryKey (store: RowStore) (schema: TableSchema) (limit: int) (visible: uint64 option) =
    RowDml.scanByPrimaryKeyMasked store schema limit (Array.create schema.Columns.Length true) visible

[<Fact>]
let ``DmlOps.insert: INSERTは行を追加する`` () =
    withStore "ins" (fun store ->
        let mgr = TransactionManager.create ()
        let mgr, txn = TransactionManager.beginTxn mgr

        let txn, n =
            ok (
                DmlOpsInsert.insert
                    plainPeopleSchema
                    (Some [ "id"; "name" ])
                    [ [ Expr.Literal(Literal.Int 1L); Expr.Literal(Literal.String "alice") ] ]
                    (ctxOf store txn)
            )

        Assert.Equal<int>(1, n)

        commitInto store mgr txn |> ignore

        let rows = ok (scanByPrimaryKey store plainPeopleSchema 0 None) |> Op.toArray |> ok
        Assert.Equal<int>(1, rows.Length)
        Assert.Equal("alice", asText rows.[0].[1]))

[<Fact>]
let ``DmlOps.insert: 同じINSERT文で主キーが重複したらエラー`` () =
    withStore "ins-pk-dup" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr

        let duplicate =
            [
                [
                    Expr.Literal(Literal.Int 1L)
                    Expr.Literal(Literal.String "alice")
                    Expr.Literal(Literal.Int 20L)
                ]
                [
                    Expr.Literal(Literal.Int 1L)
                    Expr.Literal(Literal.String "bob")
                    Expr.Literal(Literal.Int 30L)
                ]
            ]

        expectErrorKind
            ErrorKind.ConstraintViolation
            "同じ文の主キー重複が OK になっています"
            (DmlOpsInsert.insert plainPeopleSchema None duplicate (ctxOf store txn))

        let rows = ok (scanByPrimaryKey store plainPeopleSchema 0 None) |> Op.toArray |> ok
        Assert.Empty rows)

[<Fact>]
let ``DmlOps.insertSelect: 選択結果の主キーが重複したらエラー`` () =
    withStore "ins-select-pk-dup" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr

        let source =
            Op.ofArray
                [|
                    [| SqlValue.Int 1L; SqlValue.Text "alice"; SqlValue.Int 20L |]
                    [| SqlValue.Int 1L; SqlValue.Text "bob"; SqlValue.Int 30L |]
                |]

        expectErrorKind
            ErrorKind.ConstraintViolation
            "INSERT ... SELECT の主キー重複が OK になっています"
            (DmlOpsInsert.insertSelect plainPeopleSchema None 3 source (ctxOf store txn))

        let rows = ok (scanByPrimaryKey store plainPeopleSchema 0 None) |> Op.toArray |> ok
        Assert.Empty rows)

[<Fact>]
let ``DmlOps.insert: INSERTは列順を明示できる`` () =
    withStore "inscols" (fun store ->
        let mgr = TransactionManager.create ()
        let mgr, txn = TransactionManager.beginTxn mgr

        // name, idの順で渡す
        let txn, _ =
            ok (
                DmlOpsInsert.insert
                    plainPeopleSchema
                    (Some [ "name"; "id" ])
                    [ [ Expr.Literal(Literal.String "carol"); Expr.Literal(Literal.Int 7L) ] ]
                    (ctxOf store txn)
            )

        commitInto store mgr txn |> ignore

        let rows = ok (scanByPrimaryKey store plainPeopleSchema 0 None) |> Op.toArray |> ok
        Assert.Equal<int64>(7L, asInt rows.[0].[0])
        Assert.Equal("carol", asText rows.[0].[1])
        // 指定されなかった列はNULL
        Assert.True(SqlValue.isNull rows.[0].[2]))

[<Fact>]
let ``DmlOps.insert: INSERTはDEFAULTで不足列を埋める`` () =
    let ageCol = TestHelpers.col "age" DataType.Integer

    let age =
        { ageCol with
            Constraint =
                { ColumnConstraint.Empty with
                    Default = Some(Expr.Literal(Literal.Int 42L))
                }
        }

    let schema =
        { plainPeopleSchema with
            Columns =
                [
                    TestHelpers.col "id" DataType.Integer
                    TestHelpers.col "name" DataType.Text
                    age
                ]
        }

    withStore "ins-default" (fun store ->
        let mgr = TransactionManager.create ()
        let mgr, txn = TransactionManager.beginTxn mgr

        let txn, n =
            ok (DmlOpsInsert.insert schema (Some [ "id" ]) [ [ Expr.Literal(Literal.Int 1L) ] ] (ctxOf store txn))

        Assert.Equal<int>(1, n)

        commitInto store mgr txn |> ignore
        let rows = ok (scanByPrimaryKey store schema 0 None) |> Op.toArray |> ok
        Assert.Equal<int64>(42L, asInt rows.[0].[2]))

[<Fact>]
let ``DmlOps.insert: INSERTは評価できないDEFAULTをエラーにする`` () =
    let ageCol = TestHelpers.col "age" DataType.Integer

    let age =
        { ageCol with
            Constraint =
                { ColumnConstraint.Empty with
                    Default = Some(col "nope")
                }
        }

    let schema =
        { plainPeopleSchema with
            Columns =
                [
                    TestHelpers.col "id" DataType.Integer
                    TestHelpers.col "name" DataType.Text
                    age
                ]
        }

    withStore "ins-default-bad" (fun store ->
        let _, txn = TransactionManager.beginTxn (TransactionManager.create ())

        // 値を渡していない列のDEFAULTは評価される。評価エラーはNULLで握り潰さない。
        expectError
            "評価できない DEFAULT はエラー"
            (DmlOpsInsert.insert schema (Some [ "id" ]) [ [ Expr.Literal(Literal.Int 1L) ] ] (ctxOf store txn))

        let rows = ok (scanByPrimaryKey store schema 0 None) |> Op.toArray |> ok
        Assert.Empty rows)

[<Fact>]
let ``DmlOps.insert: INSERTの列数不一致はエラー`` () =
    withStore "insbad" (fun store ->
        let _ = ctxOf store
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr
        let bad = [ [ Expr.Literal(Literal.Int 1L); Expr.Literal(Literal.String "x") ] ]
        expectError "列数不一致が OK になっています" (DmlOpsInsert.insert plainPeopleSchema (Some [ "id" ]) bad (ctxOf store txn)))

[<Fact>]
let ``DmlOps.insert: INSERTの値の評価失敗はエラー`` () =
    withStore "ins-eval" (fun store ->
        let _ = ctxOf store
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr

        // 定数式として評価できない列参照
        let bad = [ [ col "nope" ] ]
        expectError "評価できない式が OK になっています" (DmlOpsInsert.insert plainPeopleSchema (Some [ "id" ]) bad (ctxOf store txn)))

[<Fact>]
let ``DmlOps.insert: INSERTの型強制失敗はエラー`` () =
    withStore "ins-coerce" (fun store ->
        let _ = ctxOf store
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr

        // INTEGER列へ数値でない文字列は強制できない
        let bad = [ [ Expr.Literal(Literal.String "abc") ] ]

        expectError
            "型強制できない値が OK になっています"
            (DmlOpsInsert.insert plainPeopleSchema (Some [ "id" ]) bad (ctxOf store txn)))

[<Fact>]
let ``DmlOps.update: UPDATEはWHEREに合う行だけを変える`` () =
    withStore "upd" (fun store ->

        // まず2行入れる
        let mgr0 = seedPeople store (TransactionManager.create ())
        // ageが25以上の行のageを1増やす。mgr0を引き継ぐ
        //（新しいTransactionManagerはSeqNoが1から始まり、更新が消える）。
        let mgr1, txn1 = TransactionManager.beginTxn mgr0
        let ctx = ctxOf store txn1

        let txn1, n =
            ok (
                update
                    ctx
                    plainPeopleSchema
                    [ ("age", Expr.Binary(BinaryOp.Add, col "age", Expr.Literal(Literal.Int 1L))) ]
                    (Some(Expr.Binary(BinaryOp.Ge, col "age", Expr.Literal(Literal.Int 25L))))
            )

        Assert.Equal<int>(1, n)

        commitInto store mgr1 txn1 |> ignore

        let rows = ok (scanByPrimaryKey store plainPeopleSchema 0 None) |> Op.toArray |> ok
        // 1行目はage 20（WHEREに合わないので変更なし）
        Assert.Equal<int64>(20L, asInt rows.[0].[2])
        // 2行目は30 -> 31
        Assert.Equal<int64>(31L, asInt rows.[1].[2]))

[<Fact>]
let ``DmlOps.update: UNIQUE検査は文開始時のスロットを1回だけ変換する`` () =
    // 行ごとに `Transaction.slotsOf`（Map.toList + Bytes.compareの再ソート）を
    // 呼ぶ実装へ戻すと、索引列を更新する行数ぶんだけtxnスロットのソートが走る。
    let schema =
        { plainPeopleSchema with
            Indexes =
                [
                    {
                        Name = "ux_people_name"
                        Storage = Keyspace.index "ux_people_name"
                        Columns = [ "name" ]
                        Unique = true
                    }
                ]
        }

    withStore "upd-unique-slots" (fun store ->
        let mgr = TransactionManager.create ()
        let mgr, txn = TransactionManager.beginTxn mgr

        let rows =
            [ 1..40 ]
            |> List.map (fun i ->
                [
                    Expr.Literal(Literal.Int(int64 i))
                    Expr.Literal(Literal.String(sprintf "name%03d" i))
                    Expr.Literal(Literal.Int(int64 i))
                ])

        let txn, _ = ok (DmlOpsInsert.insert schema None rows (ctxOf store txn))
        let mgr = commitInto store mgr txn
        // transactionに大量の索引スロットを持たせる。
        let _, txn2 = TransactionManager.beginTxn mgr

        let txn2 =
            [ 1..2000 ]
            |> List.fold
                (fun t i ->
                    let key = ok (KeyBuilder.ofValues [ SqlValue.Text(sprintf "filler%04d" i) ])
                    Transaction.put (Keyspace.index "ux_people_name") key [||] t)
                txn2

        let before = System.GC.GetAllocatedBytesForCurrentThread()

        let _, n =
            ok (
                update
                    (ctxOf store txn2)
                    schema
                    [
                        ("name", Expr.Binary(BinaryOp.Concat, col "name", Expr.Literal(Literal.String "x")))
                    ]
                    None
            )

        let allocated = System.GC.GetAllocatedBytesForCurrentThread() - before
        Assert.Equal<int>(40, n)
        Assert.True(allocated < 6_000_000L, sprintf "UNIQUE 検査の確保量が多すぎます（%d バイト）。行ごとに txn スロットを再ソートしていませんか" allocated))

[<Fact>]
let ``DmlOps.update: UPDATE対象がtransaction上限を超えるとCapacityError`` () =
    withStore "upd-limit" (fun store ->
        let mgr = seedPeople store (TransactionManager.create ())

        let txn =
            { Transaction.create 1UL<txnId> { SeqNo = mgr.LastCommitSeqNo } with
                LimitBytes = 1L
            }

        expectErrorKind
            ErrorKind.CapacityError
            "UPDATE 上限を超えた対象行を検出できなかった"
            (update (ctxOf store txn) plainPeopleSchema [ ("age", Expr.Literal(Literal.Int 1L)) ] None))

[<Fact>]
let ``DmlOps.delete: DELETEはWHEREに合う行を消す`` () =
    withStore "del" (fun store ->

        // seedのTransactionManagerを引き継ぐ
        //（新しいTransactionManagerはSeqNoが1から始まり、tombstoneが消える）。
        let mgr0 = seedPeople store (TransactionManager.create ())
        let mgr1, txn1 = TransactionManager.beginTxn mgr0
        let ctx = ctxOf store txn1

        let txn2, n =
            ok (delete ctx plainPeopleSchema (Some(Expr.Binary(BinaryOp.Eq, col "id", Expr.Literal(Literal.Int 1L)))))

        Assert.Equal<int>(1, n)

        commitInto store mgr1 txn2 |> ignore

        let rows = ok (scanByPrimaryKey store plainPeopleSchema 0 None) |> Op.toArray |> ok
        Assert.Equal<int>(1, rows.Length)
        Assert.Equal("bob", asText rows.[0].[1]))

[<Fact>]
let ``DmlOps.delete: DELETE対象がtransaction上限を超えるとCapacityError`` () =
    withStore "del-limit" (fun store ->
        let mgr = seedPeople store (TransactionManager.create ())

        let txn =
            { Transaction.create 1UL<txnId> { SeqNo = mgr.LastCommitSeqNo } with
                LimitBytes = 1L
            }

        // 候補の収集段階で上限を検査する（tombstoneを積むまで待たない）。
        match delete (ctxOf store txn) plainPeopleSchema None with
        | Error e ->
            Assert.Equal(ErrorKind.CapacityError, e.Kind)
            Assert.Contains("DELETEの対象行", e.Message)
        | Ok _ -> Assert.Fail "DELETEの上限超過が OK になっています")
