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
let private scanPrimary (ctx: ExecContext) (schema: TableSchema) (mask: Mask) =
    RowPrimary.scanByPrimaryKeyWithTxnMask ctx.Store schema 0 mask ctx.Visible (Some ctx.Scope) ctx.Txn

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
    InsertConflict.insertWithConflict schema None None [ rowExprs row ] (ctxOf store txn)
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

    DmlUpdate.updateWith schema assignments where where None (scanPrimary ctx schema) ctx
    |> Result.map fst

/// 旧行の主キーをWHEREにして削除する。
let private deleteRow (store: RowStore) (schema: TableSchema) (txn: Transaction) (oldRow: Row) =
    let where = Some(pkWhere schema oldRow)
    let ctx = ctxOf store txn

    DmlDelete.deleteWith schema where where None (scanPrimary ctx schema) ctx
    |> Result.map fst

/// transactionのバッファをDBに流し込む。
let private commitInto (store: RowStore) (nextSeq: uint64) (txn: Transaction) =
    let batches = Transaction.toEntries nextSeq txn |> fst

    RowStoreWrite.writeBatchesWithCommitSeqWith 0UL false 0UL batches store
    |> ok
    |> ignore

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
        let _, txn0 = ok (TransactionManager.beginTxnChecked mgr)

        let txn0 =
            [ 1; 2; 3; 4; 5 ]
            |> List.fold
                (fun t i ->
                    insertRow store usersWithEmailIndex t (rowOf i (sprintf "u%d@example.com" i) i)
                    |> ok)
                txn0

        commitInto store 1UL txn0

        // 範囲の外（5の削除、0 / 6の追加）も同じtransactionに積む。
        let _, txn1 = ok (TransactionManager.beginTxnChecked mgr)

        let txn1 =
            deleteRow store usersWithEmailIndex txn1 (rowOf 5 "u5@example.com" 5) |> ok

        let txn1 =
            insertRow store usersWithEmailIndex txn1 (rowOf 0 "u0@example.com" 0) |> ok

        let txn1 =
            insertRow store usersWithEmailIndex txn1 (rowOf 6 "u6@example.com" 6) |> ok

        let rows =
            RowPrimary.scanByPrimaryKeyRangeWithTxnMask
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
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        let ids = rows |> Array.toList |> List.map (fun r -> asInt r.[0])
        Assert.Equal<int64 list>([ 2L; 3L; 4L ], ids))

[<Fact>]
let ``RowDml.scanByPrimaryKey: transactionの更新・削除・挿入をキー昇順でマージする`` () =
    withStore "dml-primary-merge" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = ok (TransactionManager.beginTxnChecked mgr)

        let txn0 =
            [ 2; 4; 6 ]
            |> List.fold
                (fun t i ->
                    insertRow store usersWithEmailIndex t (rowOf i (sprintf "u%d@example.com" i) i)
                    |> ok)
                txn0

        commitInto store 1UL txn0

        let _, txn1 = ok (TransactionManager.beginTxnChecked mgr)

        let txn1 =
            updateRow store usersWithEmailIndex txn1 (rowOf 4 "u4@example.com" 4) (rowOf 4 "u4@example.com" 44)
            |> ok

        let txn1 = Transaction.remove usersWithEmailIndex.Storage (intKey 2) txn1
        let txn1 = Transaction.remove usersWithEmailIndex.Storage (intKey 8) txn1

        let txn1 =
            [ 1; 3; 5; 7 ]
            |> List.fold
                (fun t i ->
                    insertRow store usersWithEmailIndex t (rowOf i (sprintf "u%d@example.com" i) i)
                    |> ok)
                txn1

        let scan limit =
            RowPrimary.scanByPrimaryKeyWithTxnMask
                store
                usersWithEmailIndex
                limit
                (allTrue usersWithEmailIndex)
                None
                None
                txn1
            |> ok
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok
            |> Array.toList
            |> List.map (fun r -> asInt r.[0], asInt r.[2])

        Assert.Equal<(int64 * int64) list>([ (1L, 1L); (3L, 3L); (4L, 44L); (5L, 5L); (6L, 6L); (7L, 7L) ], scan 0)

        Assert.Equal<(int64 * int64) list>([ (1L, 1L); (3L, 3L); (4L, 44L); (5L, 5L) ], scan 4))

[<Fact>]
let ``RowDml.scanByIndexPrefix: 索引キーから索引列と主キーを復元する`` () =
    withStore "dml-index-row" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)

        let txn =
            [ 1, "a@example.com", 10; 2, "b@example.com", 20 ]
            |> List.fold
                (fun t (id, email, age) -> insertRow store usersWithEmailIndex t (rowOf id email age) |> ok)
                txn

        commitInto store 1UL txn

        let rows =
            RowIndex.scanByIndexPrefixWithTxnMask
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
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Equal(1, rows.Length)
        Assert.Equal<int64>(2L, asInt rows.[0].[0])
        Assert.Equal<string>("b@example.com", asText rows.[0].[1])
        Assert.Equal<SqlValue>(SqlValue.Unloaded, rows.[0].[2]))

[<Fact>]
let ``RowDml.scanByIndexPrefix: マスクした列はUnloadedになる`` () =
    withStore "dml-index-mask" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let txn = insertRow store usersWithEmailIndex txn (rowOf 1 "a@example.com" 10) |> ok
        commitInto store 1UL txn

        let rows =
            RowIndex.scanByIndexPrefixWithTxnMask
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
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Equal(1, rows.Length)
        Assert.Equal<SqlValue>(SqlValue.Unloaded, rows.[0].[0])
        Assert.Equal<string>("a@example.com", asText rows.[0].[1])
        Assert.Equal<SqlValue>(SqlValue.Unloaded, rows.[0].[2]))

[<Fact>]
let ``RowDml.scanByIndexPrefix: transactionの索引書き込みもキーでoverlayする`` () =
    withStore "dml-index-txn" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let txn = insertRow store usersWithEmailIndex txn (rowOf 1 "a@example.com" 10) |> ok

        let rows =
            RowIndex.scanByIndexPrefixWithTxnMask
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
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Equal(1, rows.Length)
        Assert.Equal<int64>(1L, asInt rows.[0].[0]))

[<Fact>]
let ``RowDml.scanByIndexPrefix: storeのキーより前の書き込みを先に返す`` () =
    withStore "dml-index-prefix-replay" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = ok (TransactionManager.beginTxnChecked mgr)

        let txn0 =
            insertRow store usersWithAgeIndex txn0 (rowOf 2 "u2@example.com" 15) |> ok

        commitInto store 1UL txn0

        // 同じ索引値で主キーが小さい行をtransactionに積む
        // （storeの索引キーより前になるので、storeを先読みして戻す必要がある）。
        let _, txn1 = ok (TransactionManager.beginTxnChecked mgr)

        let txn1 =
            insertRow store usersWithAgeIndex txn1 (rowOf 1 "u1@example.com" 15) |> ok

        let rows =
            RowIndex.scanByIndexPrefixWithTxnMask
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
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        let ids = rows |> Array.toList |> List.map (fun r -> asInt r.[0])
        Assert.Equal<int64 list>([ 1L; 2L ], ids))

[<Fact>]
let ``RowDml.scanByIndexPrefix: 索引キーの復号に失敗しても走査を閉じる`` () =
    // scopeを持たない走査（ScanScope任せにできない）で復号エラーになっても、
    // 開いたSSTableのFileStreamを残さない。
    withDir "dml-index-decode-close" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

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
                SstEntry.make physicalKey 1UL (ValueSome [||])
                SstEntry.make secondPhysical 2UL (ValueSome [||])
            |]

        let f = ok (writeSstable dir 10L 0 0.01 2 entries)

        let engine =
            { engine with
                Version = Version.Empty |> Version.addFile f
            }

        let store = openStoreWith dir (DiskStorageEngine engine :> IStorageEngine)

        // prefixだけの不正なスロット（行の復号でCorruptionError）を先頭に置く。
        let _, txn = ok (TransactionManager.beginTxnChecked (TransactionManager.create ()))
        let prefix = ok (KeyBuilder.ofValues [ SqlValue.Text "a" ])

        let slots =
            Transaction.put (Keyspace.index "users_email") prefix [||] txn
            |> Transaction.slotsOf (Keyspace.index "users_email")

        let scan =
            ok (
                RowIndex.scanByIndexPrefixWithSlots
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

[<Fact>]
let ``RowDml.scanByIndexRange: transactionの索引書き込みをstoreのキー間に挿入する`` () =
    withStore "dml-index-range-insert" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = ok (TransactionManager.beginTxnChecked mgr)

        let txn0 =
            [ 1, 10; 2, 20; 3, 30 ]
            |> List.fold
                (fun t (id, age) ->
                    insertRow store usersWithAgeIndex t (rowOf id (sprintf "u%d@example.com" id) age)
                    |> ok)
                txn0

        commitInto store 1UL txn0

        let _, txn1 = ok (TransactionManager.beginTxnChecked mgr)

        let txn1 =
            insertRow store usersWithAgeIndex txn1 (rowOf 4 "u4@example.com" 15) |> ok

        let rows =
            RowIndex.scanByIndexRangeWithTxnMask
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
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        let ages = rows |> Array.toList |> List.map (fun r -> asInt r.[2])
        let ids = rows |> Array.toList |> List.map (fun r -> asInt r.[0])
        Assert.Equal<int64 list>([ 10L; 15L; 20L; 30L ], ages)
        Assert.Equal<int64 list>([ 1L; 4L; 2L; 3L ], ids))

[<Fact>]
let ``RowDml.scanByIndexRange: 削除した行の索引エントリを残さずにoverlayする`` () =
    withStore "dml-index-range-delete" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = ok (TransactionManager.beginTxnChecked mgr)

        let txn0 =
            [ 1, 10; 2, 20; 3, 30 ]
            |> List.fold
                (fun t (id, age) ->
                    insertRow store usersWithAgeIndex t (rowOf id (sprintf "u%d@example.com" id) age)
                    |> ok)
                txn0

        commitInto store 1UL txn0

        let _, txn1 = ok (TransactionManager.beginTxnChecked mgr)

        let txn1 =
            deleteRow store usersWithAgeIndex txn1 (rowOf 2 "u2@example.com" 20) |> ok

        commitInto store 7UL txn1

        let _, txn2 = ok (TransactionManager.beginTxnChecked mgr)

        let txn2 =
            insertRow store usersWithAgeIndex txn2 (rowOf 4 "u4@example.com" 25) |> ok

        let rows =
            RowIndex.scanByIndexRangeWithTxnMask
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
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        let ages = rows |> Array.toList |> List.map (fun r -> asInt r.[2])
        let ids = rows |> Array.toList |> List.map (fun r -> asInt r.[0])
        Assert.Equal<int64 list>([ 10L; 25L; 30L ], ages)
        Assert.Equal<int64 list>([ 1L; 4L; 3L ], ids))

[<Fact>]
let ``RowDml.scanByPrimaryKeyDesc: transactionの更新・削除・挿入をキー降順でマージする`` () =
    withStore "dml-desc-txn" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = ok (TransactionManager.beginTxnChecked mgr)

        let txn0 =
            [ 2; 4; 6; 8; 10 ]
            |> List.fold
                (fun t i ->
                    insertRow store usersWithEmailIndex t (rowOf i (sprintf "u%d@example.com" i) i)
                    |> ok)
                txn0

        commitInto store 1UL txn0

        let _, txn1 = ok (TransactionManager.beginTxnChecked mgr)

        let txn1 =
            updateRow store usersWithEmailIndex txn1 (rowOf 4 "u4@example.com" 4) (rowOf 4 "u4@example.com" 44)
            |> ok

        let txn1 =
            deleteRow store usersWithEmailIndex txn1 (rowOf 6 "u6@example.com" 6) |> ok

        let txn1 =
            [ 1; 5; 12 ]
            |> List.fold
                (fun t i ->
                    insertRow store usersWithEmailIndex t (rowOf i (sprintf "u%d@example.com" i) i)
                    |> ok)
                txn1

        // 店に無いキーの削除スロット（tombstone）も降順マージで飛ばす。
        let txn1 = Transaction.remove usersWithEmailIndex.Storage (intKey 9) txn1

        let desc lower upper limit =
            RowPrimary.scanByPrimaryKeyDescWithTxnMask
                store
                usersWithEmailIndex
                lower
                upper
                limit
                (allTrue usersWithEmailIndex)
                None
                None
                txn1
            |> ok
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok
            |> Array.toList
            |> List.map (fun r -> asInt r.[0], asInt r.[2])

        Assert.Equal<(int64 * int64) list>(
            [ (12L, 12L); (10L, 10L); (8L, 8L); (5L, 5L); (4L, 44L); (2L, 2L); (1L, 1L) ],
            desc None None 0
        )

        // limitに達したら走査を閉じて打ち切る。
        Assert.Equal<(int64 * int64) list>([ (12L, 12L); (10L, 10L); (8L, 8L) ], desc None None 3)

        // 両端包含の範囲 [4, 8] を降順で返す。
        Assert.Equal<(int64 * int64) list>(
            [ (8L, 8L); (5L, 5L); (4L, 44L) ],
            desc (Some [| SqlValue.Int 4L |]) (Some [| SqlValue.Int 8L |]) 0
        ))

[<Fact>]
let ``RowDml.scanByPrimaryKeyDesc: storeが空でもtransactionの書き込みだけを降順で返す`` () =
    withStore "dml-desc-slots-only" (fun store ->
        let _, txn = ok (TransactionManager.beginTxnChecked (TransactionManager.create ()))
        let txn = insertRow store usersWithEmailIndex txn (rowOf 3 "u3@example.com" 3) |> ok
        let txn = insertRow store usersWithEmailIndex txn (rowOf 1 "u1@example.com" 1) |> ok
        let txn = Transaction.remove usersWithEmailIndex.Storage (intKey 2) txn

        let rows =
            RowPrimary.scanByPrimaryKeyDescWithTxnMask
                store
                usersWithEmailIndex
                None
                None
                0
                (allTrue usersWithEmailIndex)
                None
                None
                txn
            |> ok
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        let ids = rows |> Array.toList |> List.map (fun r -> asInt r.[0])
        Assert.Equal<int64 list>([ 3L; 1L ], ids))

[<Fact>]
let ``RowDml.scanByIndexDesc: transactionの索引書き込みもキー降順でマージする`` () =
    withStore "dml-index-desc-txn" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn0 = ok (TransactionManager.beginTxnChecked mgr)

        let txn0 =
            [ 1, 10; 2, 20; 3, 30 ]
            |> List.fold
                (fun t (id, age) ->
                    insertRow store usersWithAgeIndex t (rowOf id (sprintf "u%d@example.com" id) age)
                    |> ok)
                txn0

        commitInto store 1UL txn0

        let _, txn1 = ok (TransactionManager.beginTxnChecked mgr)

        let txn1 =
            updateRow store usersWithAgeIndex txn1 (rowOf 2 "u2@example.com" 20) (rowOf 2 "u2@example.com" 25)
            |> ok

        let txn1 =
            deleteRow store usersWithAgeIndex txn1 (rowOf 3 "u3@example.com" 30) |> ok

        let txn1 =
            insertRow store usersWithAgeIndex txn1 (rowOf 4 "u4@example.com" 15) |> ok

        let txn1 =
            insertRow store usersWithAgeIndex txn1 (rowOf 5 "u5@example.com" 20) |> ok

        let desc lower upper limit =
            RowIndex.scanByIndexDescWithTxnMask
                store
                usersWithAgeIndex
                ageIndex
                lower
                upper
                limit
                (allTrue usersWithAgeIndex)
                None
                None
                txn1
            |> ok
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok
            |> Array.toList
            |> List.map (fun r -> asInt r.[0], asInt r.[2])

        Assert.Equal<(int64 * int64) list>([ (2L, 25L); (5L, 20L); (4L, 15L); (1L, 10L) ], desc None None 0)
        Assert.Equal<(int64 * int64) list>([ (2L, 25L); (5L, 20L) ], desc None None 2)
        // 索引値の範囲 [15, 25] を降順で返す。
        Assert.Equal<(int64 * int64) list>(
            [ (2L, 25L); (5L, 20L); (4L, 15L) ],
            desc (Some [| SqlValue.Int 15L |]) (Some [| SqlValue.Int 25L |]) 0
        ))
