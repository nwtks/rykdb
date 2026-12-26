// ===========================================================================
// DmlOpsInsert.fs（INSERT文の行書き込み）
// ===========================================================================

module RykDb.DmlOpsInsertTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 実行文脈（可視性は最新のcommit）。
let private ctxOf (store: RowStore) (txn: Transaction) =
    ExecContext.create store None |> ExecContext.withTransaction txn

/// commitしてstoreへ流し込む。引き継いだTransactionManagerを返す。
let private commitInto (store: RowStore) (mgr: TransactionManager) (txn: Transaction) =
    let mgr2, _, batches = ok (TransactionManager.commit txn mgr)

    ok (RowStoreWrite.writeBatchesWithCommitSeqWith 0UL false 0UL batches store)
    |> ignore

    mgr2

let private col (name: string) =
    Expr.Column { Qualifier = None; Name = name }

let private scanByPrimaryKey (store: RowStore) (schema: TableSchema) (limit: int) (visible: uint64 option) =
    RowPrimary.scanByPrimaryKeyMasked store schema limit (Array.create schema.Columns.Length true) visible

/// 指定のSeqNoでtransactionのバッファをDBに流し込む。
let private commitAt (store: RowStore) (nextSeq: uint64) (txn: Transaction) =
    let batches = Transaction.toEntries nextSeq txn |> fst

    RowStoreWrite.writeBatchesWithCommitSeqWith 0UL false 0UL batches store
    |> ok
    |> ignore

/// 索引付きの users スキーマ（索引エントリの検証用）。
let private usersSchema =
    TableSchema.ofCreateTable
        {
            Name = "users"
            IfNotExists = false
            Columns =
                [
                    {
                        Name = "id"
                        DataType = DataType.Integer
                        TypeArguments = []
                        Constraint =
                            { ColumnConstraint.Empty with
                                PrimaryKey = true
                            }
                    }
                    {
                        Name = "email"
                        DataType = DataType.Text
                        TypeArguments = []
                        Constraint = ColumnConstraint.Empty
                    }
                    {
                        Name = "age"
                        DataType = DataType.Integer
                        TypeArguments = []
                        Constraint = ColumnConstraint.Empty
                    }
                ]
            Constraints = []
        }
    |> ok

let private withIndex (schema: TableSchema) (index: IndexSchema) =
    let indexes =
        schema.Indexes
        |> List.filter (fun i -> i.Name <> index.Name)
        |> fun l -> l @ [ index ]

    { schema with Indexes = indexes }

let private usersWithEmailIndex =
    withIndex
        usersSchema
        {
            Name = "users_email"
            Storage = Keyspace.index "users_email"
            Columns = [ "email" ]
            Unique = true
        }

let private rowOf (id: int) (email: string) (age: int) =
    [| SqlValue.Int(int64 id); SqlValue.Text email; SqlValue.Int(int64 age) |]

/// 1行をtransactionに積む（まだDBには入らない）。
let private insertRow (store: RowStore) (schema: TableSchema) (txn: Transaction) (row: Row) =
    InsertConflict.insertWithConflict schema None None [ rowExprs row ] (ctxOf store txn)
    |> Result.map fst

[<Fact>]
let ``DmlOpsInsert.insert: INSERTは行を追加する`` () =
    withStore "ins" (fun store ->
        let mgr = TransactionManager.create ()
        let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)

        let txn, n =
            ok (
                InsertConflict.insertWithConflict
                    plainPeopleSchema
                    (Some [ "id"; "name" ])
                    None
                    [ [ Expr.Literal(Literal.Int 1L); Expr.Literal(Literal.String "alice") ] ]
                    (ctxOf store txn)
            )

        Assert.Equal<int>(1, n)

        commitInto store mgr txn |> ignore

        let rows =
            ok (scanByPrimaryKey store plainPeopleSchema 0 None)
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Equal<int>(1, rows.Length)
        Assert.Equal("alice", asText rows.[0].[1]))

[<Fact>]
let ``DmlOpsInsert.insert: INSERTは列順を明示できる`` () =
    withStore "inscols" (fun store ->
        let mgr = TransactionManager.create ()
        let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)

        // name, idの順で渡す
        let txn, _ =
            ok (
                InsertConflict.insertWithConflict
                    plainPeopleSchema
                    (Some [ "name"; "id" ])
                    None
                    [ [ Expr.Literal(Literal.String "carol"); Expr.Literal(Literal.Int 7L) ] ]
                    (ctxOf store txn)
            )

        commitInto store mgr txn |> ignore

        let rows =
            ok (scanByPrimaryKey store plainPeopleSchema 0 None)
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Equal<int64>(7L, asInt rows.[0].[0])
        Assert.Equal("carol", asText rows.[0].[1])
        // 指定されなかった列はNULL
        Assert.True(SqlValue.isNull rows.[0].[2]))

[<Fact>]
let ``DmlOpsInsert.insert: INSERTはDEFAULTで不足列を埋める`` () =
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
        let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)

        let txn, n =
            ok (
                InsertConflict.insertWithConflict
                    schema
                    (Some [ "id" ])
                    None
                    [ [ Expr.Literal(Literal.Int 1L) ] ]
                    (ctxOf store txn)
            )

        Assert.Equal<int>(1, n)

        commitInto store mgr txn |> ignore

        let rows =
            ok (scanByPrimaryKey store schema 0 None)
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Equal<int64>(42L, asInt rows.[0].[2]))

[<Fact>]
let ``DmlOpsInsert.insert: 索引エントリの値は空になる`` () =
    withStore "dml-index-empty" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let txn = insertRow store usersWithEmailIndex txn (rowOf 1 "a@example.com" 10) |> ok

        let slots = Transaction.slotsOf (Keyspace.index "users_email") txn
        Assert.NotEmpty slots

        for _, value in slots do
            match value with
            | Some values -> Assert.Empty values
            | None -> failwith "索引エントリが tombstone になっています"

        commitAt store 1UL txn

        let entries =
            RowStoreScan.scan (Keyspace.index "users_email") [||] 0 store
            |> ok
            |> SstScan.toArray
            |> ok

        for entry in entries do
            match SstEntry.value entry with
            | ValueSome values -> Assert.Empty values
            | ValueNone -> failwith "永続化された索引エントリが tombstone です")

[<Fact>]
let ``DmlOpsInsert.insert: NOT NULL制約違反は弾かれる`` () =
    let notNull =
        { ColumnConstraint.Empty with
            NotNull = true
        }

    let emailCol = usersWithEmailIndex.Columns.[1]

    let schema =
        { usersWithEmailIndex with
            Columns =
                [
                    usersWithEmailIndex.Columns.[0]
                    { emailCol with Constraint = notNull }
                    usersWithEmailIndex.Columns.[2]
                ]
        }

    withStore "dml-not-null" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        // emailがNULL
        let bad = [| SqlValue.Int 1L; SqlValue.Null; SqlValue.Int 20L |]

        expectErrorKind ErrorKind.ConstraintViolation "NOT NULL 制約違反を検出できなかった" (insertRow store schema txn bad))

[<Fact>]
let ``DmlOpsInsert.insert: 同じINSERT文で主キーが重複したらエラー`` () =
    withStore "ins-pk-dup" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)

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
            (InsertConflict.insertWithConflict plainPeopleSchema None None duplicate (ctxOf store txn))

        let rows =
            ok (scanByPrimaryKey store plainPeopleSchema 0 None)
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Empty rows)

[<Fact>]
let ``DmlOpsInsert.insert: INSERTは評価できないDEFAULTをエラーにする`` () =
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
        let _, txn = ok (TransactionManager.beginTxnChecked (TransactionManager.create ()))

        // 値を渡していない列のDEFAULTは評価される。評価エラーはNULLで握り潰さない。
        expectError
            "評価できない DEFAULT はエラー"
            (InsertConflict.insertWithConflict
                schema
                (Some [ "id" ])
                None
                [ [ Expr.Literal(Literal.Int 1L) ] ]
                (ctxOf store txn))

        let rows =
            ok (scanByPrimaryKey store schema 0 None)
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Empty rows)

[<Fact>]
let ``DmlOpsInsert.insert: INSERTの列数不一致はエラー`` () =
    withStore "insbad" (fun store ->
        let _ = ctxOf store
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let bad = [ [ Expr.Literal(Literal.Int 1L); Expr.Literal(Literal.String "x") ] ]

        expectError
            "列数不一致が OK になっています"
            (InsertConflict.insertWithConflict plainPeopleSchema (Some [ "id" ]) None bad (ctxOf store txn)))

[<Fact>]
let ``DmlOpsInsert.insert: 列数が違う行は弾かれる`` () =
    withStore "dml-insert-width" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)

        expectErrorKind
            ErrorKind.SyntaxError
            "列数不一致を検出できなかった"
            (insertRow store usersWithEmailIndex txn [| SqlValue.Int 1L |]))

[<Fact>]
let ``DmlOpsInsert.insert: INSERTの値の評価失敗はエラー`` () =
    withStore "ins-eval" (fun store ->
        let _ = ctxOf store
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)

        // 定数式として評価できない列参照
        let bad = [ [ col "nope" ] ]

        expectError
            "評価できない式が OK になっています"
            (InsertConflict.insertWithConflict plainPeopleSchema (Some [ "id" ]) None bad (ctxOf store txn)))

[<Fact>]
let ``DmlOpsInsert.insert: INSERTの型強制失敗はエラー`` () =
    withStore "ins-coerce" (fun store ->
        let _ = ctxOf store
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)

        // INTEGER列へ数値でない文字列は強制できない
        let bad = [ [ Expr.Literal(Literal.String "abc") ] ]

        expectError
            "型強制できない値が OK になっています"
            (InsertConflict.insertWithConflict plainPeopleSchema (Some [ "id" ]) None bad (ctxOf store txn)))

[<Fact>]
let ``DmlOpsInsert.insert: transaction上限を超えるとCapacityError`` () =
    withStore "dml-insert-limit" (fun store ->
        let txn =
            { Transaction.create 1UL<txnId> { SeqNo = 0UL } with
                LimitBytes = 1L
            }

        expectErrorKind
            ErrorKind.CapacityError
            "transaction 上限を超えた INSERT を検出できなかった"
            (insertRow store usersSchema txn (rowOf 1 "a@x.com" 1)))

[<Fact>]
let ``DmlOpsInsert.insertSelect: 選択結果の主キーが重複したらエラー`` () =
    withStore "ins-select-pk-dup" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)

        let source =
            Op.ofArray
                [|
                    [| SqlValue.Int 1L; SqlValue.Text "alice"; SqlValue.Int 20L |]
                    [| SqlValue.Int 1L; SqlValue.Text "bob"; SqlValue.Int 30L |]
                |]

        expectErrorKind
            ErrorKind.ConstraintViolation
            "INSERT ... SELECT の主キー重複が OK になっています"
            (InsertConflict.insertSelectWithConflict plainPeopleSchema None None 3 source (ctxOf store txn))

        let rows =
            ok (scanByPrimaryKey store plainPeopleSchema 0 None)
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Empty rows)
