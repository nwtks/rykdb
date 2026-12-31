// ===========================================================================
// DmlUpdate.fs（UPDATE文の行書き込み）
// ===========================================================================

module RykDb.DmlUpdateTests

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

/// alice(20) / bob(30) の2行を入れてcommitする（UPDATEの土台）。
let private seedPeople (store: RowStore) (mgr: TransactionManager) =
    let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)

    let txn, _ =
        ok (
            InsertConflict.insertWithConflict
                plainPeopleSchema
                None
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
    DmlUpdate.updateWith
        schema
        assignments
        where
        where
        None
        (fun mask ->
            RowPrimary.scanByPrimaryKeyWithTxnMask ctx.Store schema 0 mask ctx.Visible (Some ctx.Scope) ctx.Txn)
        ctx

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

[<Fact>]
let ``DmlUpdate.updateWith: UPDATEはWHEREに合う行だけを変える`` () =
    withStore "upd" (fun store ->

        // まず2行入れる
        let mgr0 = seedPeople store (TransactionManager.create ())
        // ageが25以上の行のageを1増やす。mgr0を引き継ぐ
        //（新しいTransactionManagerはSeqNoが1から始まり、更新が消える）。
        let mgr1, txn1 = ok (TransactionManager.beginTxnChecked mgr0)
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

        let rows =
            ok (scanByPrimaryKey store plainPeopleSchema 0 None)
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok
        // 1行目はage 20（WHEREに合わないので変更なし）
        Assert.Equal<int64>(20L, asInt rows.[0].[2])
        // 2行目は30 -> 31
        Assert.Equal<int64>(31L, asInt rows.[1].[2]))

[<Fact>]
let ``DmlUpdate.updateWith: 索引列が変わらない更新では索引エントリを書かない`` () =
    withStore "dml-index-skip" (fun store ->
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let row = rowOf 1 "a@example.com" 10
        commitAt store 1UL (insertRow store usersWithEmailIndex txn row |> ok)

        let _, updateTxn = ok (TransactionManager.beginTxnChecked mgr)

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
let ``DmlUpdate.updateWith: UNIQUE検査は文開始時のスロットを1回だけ変換する`` () =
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
        let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)

        let rows =
            [ 1..40 ]
            |> List.map (fun i ->
                [
                    Expr.Literal(Literal.Int(int64 i))
                    Expr.Literal(Literal.String(sprintf "name%03d" i))
                    Expr.Literal(Literal.Int(int64 i))
                ])

        let txn, _ =
            ok (InsertConflict.insertWithConflict schema None None rows (ctxOf store txn))

        let mgr = commitInto store mgr txn
        // transactionに大量の索引スロットを持たせる。
        let _, txn2 = ok (TransactionManager.beginTxnChecked mgr)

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
let ``DmlUpdate.updateWith: UPDATE対象がtransaction上限を超えるとCapacityError`` () =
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
