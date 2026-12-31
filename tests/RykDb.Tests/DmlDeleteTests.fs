// ===========================================================================
// DmlDelete.fs（DELETE文の行書き込み）
// ===========================================================================

module RykDb.DmlDeleteTests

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

/// alice(20) / bob(30) の2行を入れてcommitする（DELETEの土台）。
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

let private delete (ctx: ExecContext) (schema: TableSchema) (where: Expr option) =
    DmlDelete.deleteWith
        schema
        where
        where
        None
        (fun mask ->
            RowPrimary.scanByPrimaryKeyWithTxnMask ctx.Store schema 0 mask ctx.Visible (Some ctx.Scope) ctx.Txn)
        ctx

let private scanByPrimaryKey (store: RowStore) (schema: TableSchema) (limit: int) (visible: uint64 option) =
    RowPrimary.scanByPrimaryKeyMasked store schema limit (Array.create schema.Columns.Length true) visible

[<Fact>]
let ``DmlDelete.deleteWith: DELETEはWHEREに合う行を消す`` () =
    withStore "del" (fun store ->

        // seedのTransactionManagerを引き継ぐ
        //（新しいTransactionManagerはSeqNoが1から始まり、tombstoneが消える）。
        let mgr0 = seedPeople store (TransactionManager.create ())
        let mgr1, txn1 = ok (TransactionManager.beginTxnChecked mgr0)
        let ctx = ctxOf store txn1

        let txn2, n =
            ok (delete ctx plainPeopleSchema (Some(Expr.Binary(BinaryOp.Eq, col "id", Expr.Literal(Literal.Int 1L)))))

        Assert.Equal<int>(1, n)

        commitInto store mgr1 txn2 |> ignore

        let rows =
            ok (scanByPrimaryKey store plainPeopleSchema 0 None)
            |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
            |> ok

        Assert.Equal<int>(1, rows.Length)
        Assert.Equal("bob", asText rows.[0].[1]))

[<Fact>]
let ``DmlDelete.deleteWith: DELETE対象がtransaction上限を超えるとCapacityError`` () =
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
