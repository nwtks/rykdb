module RykDb.RowDmlTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// テスト用のテーブルスキーマ（idが主キー、emailにUNIQUE索引）。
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

/// 実行文脈（可視性は最新のcommit）。
let private ctxOf (store: RowStore) (txn: Transaction) =
    ExecContext.create store None |> ExecContext.withTransaction txn

/// 主キー走査（DMLの候補行を開く）。
let private scanPrimary (ctx: ExecContext) (schema: TableSchema) (mask: bool array) =
    RowDml.scanByPrimaryKeyWithTxnMask ctx.Store schema 0 mask ctx.Visible (Some ctx.Scope) ctx.Txn

/// 行の主キーが一致するWHERE式（複合主キーはANDで連結）。
let private pkWhere (schema: TableSchema) (row: Row) =
    schema.PrimaryKey
    |> List.map (fun i ->
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column
                {
                    Qualifier = None
                    Name = schema.Columns.[i].Name
                },
            valueExpr row.[i]
        ))
    |> List.reduce (fun a b -> Expr.Binary(BinaryOp.And, a, b))

/// 1行をtransactionに積む（まだDBには入らない）。
let private insertRow (store: RowStore) (schema: TableSchema) (txn: Transaction) (row: Row) =
    DmlOpsInsert.insert schema None [ rowExprs row ] (ctxOf store txn)
    |> Result.map fst

/// 旧行と新行の差をUPDATE文として適用する。
let private updateRow (store: RowStore) (schema: TableSchema) (txn: Transaction) (oldRow: Row) (newRow: Row) =
    let assignments =
        schema.Columns
        |> List.indexed
        |> List.filter (fun (i, _) -> not (List.contains i schema.PrimaryKey) && oldRow.[i] <> newRow.[i])
        |> List.map (fun (i, c) -> c.Name, valueExpr newRow.[i])

    let where = Some(pkWhere schema oldRow)
    let ctx = ctxOf store txn

    DmlOpsUpdate.updateWith schema assignments where where None ctx (scanPrimary ctx schema)
    |> Result.map fst

/// 旧行の主キーをWHEREにして削除する。
let private deleteRow (store: RowStore) (schema: TableSchema) (txn: Transaction) (oldRow: Row) =
    let where = Some(pkWhere schema oldRow)
    let ctx = ctxOf store txn

    DmlOpsDelete.deleteWith schema where where None ctx (scanPrimary ctx schema)
    |> Result.map fst

/// transactionのバッファをDBに流し込む。
let private commitInto (store: RowStore) (nextSeq: uint64) (txn: Transaction) =
    let batches = Transaction.toEntries nextSeq txn |> fst
    RowStore.writeBatchesWithSnapshotWith false 0UL batches store |> ok |> ignore

/// 読み取り用の空transaction。
let private emptyTxn = Transaction.create 0UL<txnId> { SeqNo = 0UL }

let private allTrue (schema: TableSchema) = Array.create schema.Columns.Length true

let private emailIndex =
    usersWithEmailIndex.Indexes |> List.find (fun i -> i.Name = "users_email")

let private usersWithAgeIndex =
    withIndex
        usersSchema
        {
            Name = "users_age"
            Storage = Keyspace.index "users_age"
            Columns = [ "age" ]
            Unique = false
        }

let private ageIndex =
    usersWithAgeIndex.Indexes |> List.find (fun i -> i.Name = "users_age")

[<Fact>]
let ``RowDml.scanByPrimaryKeyRange: 上限を超える行と範囲外の書き込みは結果に混ざらない`` () =
    withStore "dml-range-txn" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = TransactionManager.beginTxn mgr

        let txn0 =
            [ 1; 2; 3; 4; 5 ]
            |> List.fold
                (fun t i ->
                    insertRow store usersWithEmailIndex t (rowOf i (sprintf "u%d@example.com" i) i)
                    |> ok)
                txn0

        commitInto store 1UL txn0

        // 範囲の外（5の削除、0 / 6の追加）も同じtransactionに積む。
        let _, txn1 = TransactionManager.beginTxn mgr

        let txn1 =
            deleteRow store usersWithEmailIndex txn1 (rowOf 5 "u5@example.com" 5) |> ok

        let txn1 =
            insertRow store usersWithEmailIndex txn1 (rowOf 0 "u0@example.com" 0) |> ok

        let txn1 =
            insertRow store usersWithEmailIndex txn1 (rowOf 6 "u6@example.com" 6) |> ok

        let rows =
            RowDml.scanByPrimaryKeyRangeWithTxnMask
                store
                usersWithEmailIndex
                [| SqlValue.Int 2L |]
                (Some [| SqlValue.Int 4L |])
                0
                (allTrue usersWithEmailIndex)
                None
                None
                txn1
            |> ok
            |> Op.toArray
            |> ok

        let ids = rows |> Array.toList |> List.map (fun r -> asInt r.[0])
        Assert.Equal<int64 list>([ 2L; 3L; 4L ], ids))

[<Fact>]
let ``DmlOpsInsert.insert: 索引エントリの値は空になる`` () =
    withStore "dml-index-empty" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr
        let txn = insertRow store usersWithEmailIndex txn (rowOf 1 "a@example.com" 10) |> ok

        let slots = Transaction.slotsOf (Keyspace.index "users_email") txn
        Assert.NotEmpty slots

        for _, value in slots do
            match value with
            | Some values -> Assert.Empty values
            | None -> failwith "索引エントリが tombstone になっています"

        commitInto store 1UL txn

        let entries =
            RowStore.scan (Keyspace.index "users_email") [||] 0 store
            |> ok
            |> SstScan.toArray
            |> ok

        for entry in entries do
            match SstEntry.value entry with
            | Some values -> Assert.Empty values
            | None -> failwith "永続化された索引エントリが tombstone です")

[<Fact>]
let ``RowDml.scanByIndexPrefix: 索引キーから索引列と主キーを復元する`` () =
    withStore "dml-index-row" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr

        let txn =
            [ 1, "a@example.com", 10; 2, "b@example.com", 20 ]
            |> List.fold
                (fun t (id, email, age) -> insertRow store usersWithEmailIndex t (rowOf id email age) |> ok)
                txn

        commitInto store 1UL txn

        let rows =
            RowDml.scanByIndexPrefixWithTxnMask
                store
                usersWithEmailIndex
                emailIndex
                [| SqlValue.Text "b@example.com" |]
                0
                (allTrue usersWithEmailIndex)
                None
                None
                emptyTxn
            |> ok
            |> Op.toArray
            |> ok

        Assert.Equal(1, rows.Length)
        Assert.Equal<int64>(2L, asInt rows.[0].[0])
        Assert.Equal<string>("b@example.com", asText rows.[0].[1])
        Assert.Equal<SqlValue>(SqlValue.Unloaded, rows.[0].[2]))

[<Fact>]
let ``RowDml.scanByIndexPrefix: マスクした列はUnloadedになる`` () =
    withStore "dml-index-mask" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr
        let txn = insertRow store usersWithEmailIndex txn (rowOf 1 "a@example.com" 10) |> ok
        commitInto store 1UL txn

        let rows =
            RowDml.scanByIndexPrefixWithTxnMask
                store
                usersWithEmailIndex
                emailIndex
                [| SqlValue.Text "a@example.com" |]
                0
                [| false; true; false |]
                None
                None
                emptyTxn
            |> ok
            |> Op.toArray
            |> ok

        Assert.Equal(1, rows.Length)
        Assert.Equal<SqlValue>(SqlValue.Unloaded, rows.[0].[0])
        Assert.Equal<string>("a@example.com", asText rows.[0].[1])
        Assert.Equal<SqlValue>(SqlValue.Unloaded, rows.[0].[2]))

[<Fact>]
let ``RowDml.scanByIndexPrefix: transactionの索引書き込みもキーでoverlayする`` () =
    withStore "dml-index-txn" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr
        let txn = insertRow store usersWithEmailIndex txn (rowOf 1 "a@example.com" 10) |> ok

        let rows =
            RowDml.scanByIndexPrefixWithTxnMask
                store
                usersWithEmailIndex
                emailIndex
                [| SqlValue.Text "a@example.com" |]
                0
                (allTrue usersWithEmailIndex)
                None
                None
                txn
            |> ok
            |> Op.toArray
            |> ok

        Assert.Equal(1, rows.Length)
        Assert.Equal<int64>(1L, asInt rows.[0].[0]))

[<Fact>]
let ``RowDml.scanByIndexPrefix: storeのキーより前の書き込みを先に返す`` () =
    withStore "dml-index-prefix-replay" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = TransactionManager.beginTxn mgr

        let txn0 =
            insertRow store usersWithAgeIndex txn0 (rowOf 2 "u2@example.com" 15) |> ok

        commitInto store 1UL txn0

        // 同じ索引値で主キーが小さい行をtransactionに積む
        // （storeの索引キーより前になるので、storeを先読みして戻す必要がある）。
        let _, txn1 = TransactionManager.beginTxn mgr

        let txn1 =
            insertRow store usersWithAgeIndex txn1 (rowOf 1 "u1@example.com" 15) |> ok

        let rows =
            RowDml.scanByIndexPrefixWithTxnMask
                store
                usersWithAgeIndex
                ageIndex
                [| SqlValue.Int 15L |]
                0
                (allTrue usersWithAgeIndex)
                None
                None
                txn1
            |> ok
            |> Op.toArray
            |> ok

        let ids = rows |> Array.toList |> List.map (fun r -> asInt r.[0])
        Assert.Equal<int64 list>([ 1L; 2L ], ids))

[<Fact>]
let ``RowDml.scanByIndexRange: transactionの索引書き込みをstoreのキー間に挿入する`` () =
    withStore "dml-index-range-insert" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = TransactionManager.beginTxn mgr

        let txn0 =
            [ 1, 10; 2, 20; 3, 30 ]
            |> List.fold
                (fun t (id, age) ->
                    insertRow store usersWithAgeIndex t (rowOf id (sprintf "u%d@example.com" id) age)
                    |> ok)
                txn0

        commitInto store 1UL txn0

        let _, txn1 = TransactionManager.beginTxn mgr

        let txn1 =
            insertRow store usersWithAgeIndex txn1 (rowOf 4 "u4@example.com" 15) |> ok

        let rows =
            RowDml.scanByIndexRangeWithTxnMask
                store
                usersWithAgeIndex
                ageIndex
                [| SqlValue.Int 10L |]
                (Some [| SqlValue.Int 30L |])
                0
                (allTrue usersWithAgeIndex)
                None
                None
                txn1
            |> ok
            |> Op.toArray
            |> ok

        let ages = rows |> Array.toList |> List.map (fun r -> asInt r.[2])
        let ids = rows |> Array.toList |> List.map (fun r -> asInt r.[0])
        Assert.Equal<int64 list>([ 10L; 15L; 20L; 30L ], ages)
        Assert.Equal<int64 list>([ 1L; 4L; 2L; 3L ], ids))

[<Fact>]
let ``RowDml.scanByIndexRange: 削除した行の索引エントリを残さずにoverlayする`` () =
    withStore "dml-index-range-delete" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = TransactionManager.beginTxn mgr

        let txn0 =
            [ 1, 10; 2, 20; 3, 30 ]
            |> List.fold
                (fun t (id, age) ->
                    insertRow store usersWithAgeIndex t (rowOf id (sprintf "u%d@example.com" id) age)
                    |> ok)
                txn0

        commitInto store 1UL txn0

        let _, txn1 = TransactionManager.beginTxn mgr

        let txn1 =
            deleteRow store usersWithAgeIndex txn1 (rowOf 2 "u2@example.com" 20) |> ok

        commitInto store 7UL txn1

        let _, txn2 = TransactionManager.beginTxn mgr

        let txn2 =
            insertRow store usersWithAgeIndex txn2 (rowOf 4 "u4@example.com" 25) |> ok

        let rows =
            RowDml.scanByIndexRangeWithTxnMask
                store
                usersWithAgeIndex
                ageIndex
                [| SqlValue.Int 10L |]
                (Some [| SqlValue.Int 30L |])
                0
                (allTrue usersWithAgeIndex)
                None
                None
                txn2
            |> ok
            |> Op.toArray
            |> ok

        let ages = rows |> Array.toList |> List.map (fun r -> asInt r.[2])
        let ids = rows |> Array.toList |> List.map (fun r -> asInt r.[0])
        Assert.Equal<int64 list>([ 10L; 25L; 30L ], ages)
        Assert.Equal<int64 list>([ 1L; 4L; 3L ], ids))

[<Fact>]
let ``DmlOpsUpdate.updateWith: 索引列が変わらない更新では索引エントリを書かない`` () =
    withStore "dml-index-skip" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr
        let row = rowOf 1 "a@example.com" 10
        commitInto store 1UL (insertRow store usersWithEmailIndex txn row |> ok)

        let _, updateTxn = TransactionManager.beginTxn mgr

        // email（索引列）はそのまま、ageだけ変える。
        let sameKey =
            updateRow store usersWithEmailIndex updateTxn row (rowOf 1 "a@example.com" 11)
            |> ok

        Assert.Empty(Transaction.slotsOf (Keyspace.index "users_email") sameKey)

        // email（索引列）を変えれば索引エントリが書かれる。
        let newKey =
            updateRow store usersWithEmailIndex updateTxn row (rowOf 1 "b@example.com" 10)
            |> ok

        Assert.Equal(2, (Transaction.slotsOf (Keyspace.index "users_email") newKey).Length))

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
        let _, txn = TransactionManager.beginTxn mgr
        // emailがNULL
        let bad = [| SqlValue.Int 1L; SqlValue.Null; SqlValue.Int 20L |]

        expectErrorKind ErrorKind.ConstraintViolation "NOT NULL 制約違反を検出できなかった" (insertRow store schema txn bad))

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
let ``DmlOpsInsert.insert: 列数が違う行は弾かれる`` () =
    withStore "dml-insert-width" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = TransactionManager.beginTxn mgr

        expectErrorKind
            ErrorKind.SyntaxError
            "列数不一致を検出できなかった"
            (insertRow store usersWithEmailIndex txn [| SqlValue.Int 1L |]))

[<Fact>]
let ``RowDml.scanByIndexPrefix: 索引キーの復号に失敗しても走査を閉じる`` () =
    // scopeを持たない走査（ScanScope任せにできない）で復号エラーになっても、
    // 開いたSSTableのFileStreamを残さない。
    withDir "dml-index-decode-close" (fun dir ->
        let engine = ok (StorageEngine.openDatabaseWith None dir)

        let index =
            usersWithEmailIndex.Indexes |> List.find (fun i -> i.Name = "users_email")

        // i:users_emailに「email='a', id=9」の有効な索引キーを1件持つSSTable。
        let validKey =
            ok (KeyBuilder.ofIndexAndPrimary [ SqlValue.Text "a" ] [ SqlValue.Int 9L ])

        let physicalKey = Keyspace.prefixedKey (Keyspace.index "users_email") validKey

        // 同じ索引値の2件目。マージは先頭を1件先読みするので、
        // 1件だけだと最初のnextでファイルが閉じてしまい漏れを検出できない。
        let secondKey =
            ok (KeyBuilder.ofIndexAndPrimary [ SqlValue.Text "a" ] [ SqlValue.Int 10L ])

        let secondPhysical = Keyspace.prefixedKey (Keyspace.index "users_email") secondKey

        let entries =
            [|
                SstEntry.make physicalKey 1UL (Some [||])
                SstEntry.make secondPhysical 2UL (Some [||])
            |]

        let f = ok (FileMetaData.writeSstable dir 10L 0 0.01 2 entries)

        let engine =
            { engine with
                Version = Version.Empty |> Version.addFile f
            }

        let store = openStoreWith dir (DiskStorageEngine engine :> IStorageEngine)

        // prefixだけの不正なスロット（行の復号でCorruptionError）を先頭に置く。
        let _, txn = TransactionManager.beginTxn (TransactionManager.create ())
        let prefix = ok (KeyBuilder.ofValues [ SqlValue.Text "a" ])

        let slots =
            Transaction.put (Keyspace.index "users_email") prefix [||] txn
            |> Transaction.slotsOf (Keyspace.index "users_email")

        let scan =
            ok (
                RowDml.scanByIndexPrefixWithSlots
                    store
                    usersWithEmailIndex
                    index
                    [| SqlValue.Text "a" |]
                    0
                    [| true; true; true |]
                    None
                    None
                    slots
            )

        match Op.next scan with
        | OpStep.OpError _ -> ()
        | _ -> Assert.Fail "索引キーの復号エラーになりませんでした"

        use _ =
            new System.IO.FileStream(
                FileMetaData.path dir 10L,
                System.IO.FileMode.Open,
                System.IO.FileAccess.Read,
                System.IO.FileShare.None
            )

        ())
