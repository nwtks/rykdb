// ===========================================================================
// RowKey.fs（主キー・索引キーの符号化）
// ===========================================================================

module RykDb.RowKeyTests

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

/// 1行をtransactionに積む（まだDBには入らない）。
let private insertWithKey (key: byte array) (txn: Transaction) (schema: TableSchema) (row: SqlValue array) =
    RowDml.prepareIndexAccess schema
    >>= fun accesses -> RowDml.insertWithKeyPrepared key txn schema accesses row

/// 主キーを計算して1行をtransactionに積む。
let private insertRow (schema: TableSchema) (txn: Transaction) (row: SqlValue array) =
    insertWithKey (RowKey.primary schema row |> ok) txn schema row

/// 走査済みの行をそのまま使って更新する（主キー検索をやり直さない）。
/// 主キーは変更できない（DELETE + INSERTを使う）。
let private updateRow (txn: Transaction) (schema: TableSchema) (oldRow: SqlValue array) (newRow: SqlValue array) =
    RowDml.prepareIndexAccess schema
    >>= fun accesses -> RowDml.updateRowPrepared txn schema accesses oldRow newRow

/// 走査済みの行をそのまま使って削除する（主キー検索をやり直さない）。
let private deleteRow (txn: Transaction) (schema: TableSchema) (oldRow: SqlValue array) =
    RowDml.prepareIndexAccess schema
    >>= fun accesses -> RowDml.deleteRowPrepared txn schema accesses oldRow

/// transactionのバッファをDBに流し込む。
let private commitInto (store: RowStore) (nextSeq: uint64) (txn: Transaction) =
    let batches = Transaction.toEntries nextSeq txn |> fst
    RowStore.writeBatches batches store |> ok |> ignore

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
let ``RowKey.primary: 主キー列を符号化する`` () =
    let schema = peopleSchema
    let row = [| SqlValue.Int 7L; SqlValue.Text "alice"; SqlValue.Int 20L |]
    let k = RowKey.primary schema row |> ok
    Assert.True(k.Length > 0)
