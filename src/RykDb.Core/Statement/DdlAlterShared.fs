// ===========================================================================
// DdlAlterShared — ALTER TABLEの行書き換え・commit基盤、上限見積り、共通検査。
// 依存: Catalog / CatalogStore / DbError / ExecState / RowStore / RowStoreScan / SstEntry / SstScan / TableSchema / Transaction / TransactionManager
// ===========================================================================

namespace RykDb.Core

module internal DdlAlterShared =
    /// 上限超過エラーにALTER用の説明を足す。
    let private alterCapacityOf (e: DbError) =
        if e.Kind = ErrorKind.CapacityError then
            { e with
                Message =
                    sprintf
                        "ALTER TABLEは全行を1つのtransactionで書き換えます（上限%dMiB）。%s"
                        (Transaction.DefaultLimitBytes / (1024L * 1024L))
                        e.Message
            }
        else
            e

    /// commit後の状態を作る。
    let private committedStateOf (catalog: Catalog) (store: RowStore) (mgr: TransactionManager) (state: ExecState) =
        { state with
            Committed =
                { state.Committed with
                    Store = store
                    Manager = mgr
                    Catalog = catalog
                }
        }

    /// 行の書き換えとカタログ更新を1 transactionでcommitする。
    let commitRewrite (catalog: Catalog) (build: Transaction -> Result<Transaction, DbError>) (state: ExecState) =
        result {
            let! mgr, txn = TransactionManager.beginTxnChecked state.Manager
            let! txn2 = build txn

            let! store, mgr2 =
                RowStoreWrite.commitToStoreWith
                    state.DeferDurability
                    state.Root
                    state.ActiveRegistration
                    mgr
                    txn2
                    state.Store
                |> Result.mapError alterCapacityOf

            return committedStateOf catalog store mgr2 state
        }

    /// 条件が真なら指定のエラーを返す。
    let rejectIfWith (error: unit -> DbError) (condition: bool) =
        if condition then error () |> err else OkUnit

    /// 条件が真なら制約違反エラーを返す。
    let rejectIf (message: string) (condition: bool) =
        result {
            if condition then
                return! DbError.constraintViolation message |> err
            else
                return ()
        }

    /// ALTERで行数を合わせるときの、想定外の列数のエラー。
    let private widthError (schema: TableSchema) (row: Row) (expected: int) =
        sprintf "テーブル%sの行の列数が想定外です（%d列、期待%d列）" schema.Name row.Length expected
        |> DbError.corruption
        |> err

    /// 行幅を検査して変換を適用する（想定外の幅はCorruptionError）。
    let widthCheckedTransformOf
        (schema: TableSchema)
        (oldWidth: int)
        (newWidth: int)
        (transform: Row -> Row)
        (row: Row)
        =
        if row.Length = newWidth then ret None
        elif row.Length = oldWidth then ret (Some(transform row))
        else widthError schema row oldWidth

    /// チャンク内のエントリを進めてtransactionに積む。
    [<TailCall>]
    let rec private rewriteSpaceChunk
        (cancel: System.Threading.CancellationToken)
        (space: string)
        (transform: Row -> Result<Row option, DbError>)
        (entries: SstEntry array)
        (i: int)
        (stop: int)
        (txn: Transaction)
        =
        if cancel.IsCancellationRequested then
            DbError.cancelled "ALTER TABLEはキャンセルされました" |> err
        elif i >= stop then
            ret txn
        else
            match SstEntry.value entries.[i] with
            | ValueSome row ->
                match transform row with
                | Ok(Some next) ->
                    match
                        Transaction.put space (SstEntry.key entries.[i]) next txn
                        |> Transaction.checkLimit
                    with
                    | Ok txn2 -> rewriteSpaceChunk cancel space transform entries (i + 1) stop txn2
                    | Error e -> err e
                | Ok None -> rewriteSpaceChunk cancel space transform entries (i + 1) stop txn
                | Error e -> err e
            | ValueNone -> rewriteSpaceChunk cancel space transform entries (i + 1) stop txn

    /// keyspaceの走査を畳み込んでtransactionに積む。
    [<TailCall>]
    let rec private rewriteSpaceLoop
        (cancel: System.Threading.CancellationToken)
        (space: string)
        (transform: Row -> Result<Row option, DbError>)
        (txn: Transaction)
        (scan: SstScan)
        =
        if cancel.IsCancellationRequested then
            DbError.cancelled "ALTER TABLEはキャンセルされました" |> err
        else
            match SstScan.nextStep scan with
            | SstStepEntries(entries, start, stop, rest) ->
                match rewriteSpaceChunk cancel space transform entries start stop txn with
                | Ok txn2 -> rewriteSpaceLoop cancel space transform txn2 rest
                | Error e -> err e
            | SstStepDone -> ret txn
            | SstStepError e -> err e

    /// keyspaceの全行を変換してtransactionに積む。
    /// `transform` がNoneを返した行は書き換えない（対象外・変換済み）。
    let private rewriteSpace
        (cancel: System.Threading.CancellationToken)
        (space: string)
        (transform: Row -> Result<Row option, DbError>)
        (txn: Transaction)
        (store: RowStore)
        =
        result {
            let! scan = RowStoreScan.scan space [||] 0 store
            return! SstScan.withScan (rewriteSpaceLoop cancel space transform txn) scan
        }

    /// 行を書き換えてカタログと統計をtransactionへ記録する。
    let private rewriteAndRecord
        (tableName: string)
        (schema: TableSchema)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        result {
            let! rewritten = rewriteSpace state.Cancel schema.Storage transform txn state.Store

            return
                rewritten
                |> CatalogStore.putTableInTxn nextDefn
                |> CatalogStore.removeStatsInTxn tableName
        }

    /// 行書き換えtransactionを組み立てる（ADD / DROP COLUMNで共有）。
    let rewriteBuildOf
        (tableName: string)
        (withIndexes: TableSchema)
        (columns: ColumnDefinition list)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        let nextSchema = { withIndexes with Columns = columns }
        rewriteAndRecord tableName nextSchema nextDefn transform state txn

    /// ALTERの行書き換えが1transactionの上限を超える見込みか。
    /// 統計（ANALYZE）があるときだけ判定する。
    let private alterEstimateExceedsLimit =
        function
        | Some s when s.RowCount > 0L && s.RowBytes > 0.0 ->
            float s.RowCount * s.RowBytes >= float Transaction.DefaultLimitBytes
        | _ -> false

    /// ALTERの上限超過メッセージ。
    let private alterCapacityError (tableName: string) =
        sprintf
            "ALTER TABLEは全行を1つのtransactionで書き換えます。テーブル%sは上限（%dMiB）を超える見込みです（ANALYZEの統計による見積り）"
            tableName
            (Transaction.DefaultLimitBytes / (1024L * 1024L))
        |> DbError.capacity

    /// 行書き換えを伴う操作が上限を見込んで超えるならエラーにする。
    let checkAlterEstimate (a: AlterTable) (state: ExecState) =
        match a.Action with
        | AlterTableAction.RenameColumn _
        | AlterTableAction.RenameTable _
        | AlterTableAction.SetDefault _
        | AlterTableAction.DropDefault _
        | AlterTableAction.SetNotNull _
        | AlterTableAction.DropNotNull _ -> OkUnit
        | _ when alterEstimateExceedsLimit (Catalog.findStats a.Table state.Catalog) ->
            alterCapacityError a.Table |> err
        | _ -> OkUnit
