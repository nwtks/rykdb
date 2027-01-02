// ===========================================================================
// ExecState — 実行結果・上限・実行状態の型。
// 依存: Catalog / DbError / MemoryBudget / Op / RowStore / SqlLiteral / SqlValue / SqlValueCompare / SstEntry / SstScan / Transaction / TransactionManager / TxnState / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// SELECT結果の上限。
/// `Int64.MaxValue` は無制限。0は1行も許さない。
type internal ResultLimits =
    {
        MaxRows: int64
        MaxBytes: int64
        /// 演算子が使ってよいメモリ作業領域とスピル先。
        Budget: MemoryBudget
        /// 相関サブクエリのdecorrelationを有効にする。
        Decorrelate: bool
        /// ANALYZEなど長時間処理のキャンセル。
        Cancel: System.Threading.CancellationToken
        /// 長時間処理の進捗（処理名, 処理済み行数）。
        Progress: (string * int64 -> unit) option
    }

module internal ResultLimits =
    /// 上限なしの `ResultLimits`。
    let Unlimited =
        {
            MaxRows = System.Int64.MaxValue
            MaxBytes = System.Int64.MaxValue
            Budget = MemoryBudget.Default
            Decorrelate = true
            Cancel = System.Threading.CancellationToken.None
            Progress = None
        }

/// ストリーミングSELECTの実行状態。
/// `Session.RowReader` が保持し、読み終わるか破棄されるまでsnapshot登録と走査の破棄を遅延させる。
type internal SelectStream =
    {
        Columns: string array
        Op: Op
        Scope: ScanScope
        /// `Scope` の破棄とsnapshot登録の解除。複数回呼んでも安全。
        Cleanup: unit -> unit
    }

/// 1回の文実行の入力（確定状態 + 接続ローカルのtransaction + 実行中の登録）。
type internal ExecState =
    {
        Committed: Committed
        Txn: TxnState
        /// 実行中の文のActiveSnapshot登録（暗黙transaction・DDLの排他判定用）。
        Registration: ActiveRegistration option
        /// 文のキャンセルトークン（DDLのチャンク境界で確認する）。
        Cancel: System.Threading.CancellationToken
    }

    member this.Root = this.Committed.Root
    member this.Store = this.Committed.Store
    member this.Manager = this.Committed.Manager
    member this.DeferDurability = this.Committed.DeferDurability

    /// 有効なカタログ（transaction中はBEGIN時点、外は確定版）。
    member this.Catalog =
        if this.Txn.Active.IsSome then
            this.Txn.CatalogAtBegin
        else
            this.Committed.Catalog

    member this.Active = this.Txn.Active
    member this.Pending = this.Txn.Pending
    member this.ActiveRegistration = this.Registration

    /// COMMIT前のDMLが触った行数（接続ローカルの `TxnState` が持つ）。
    member this.StatsDeltas = this.Txn.StatsDeltas

module internal ExecState =
    /// 確定状態だけから実行状態を作る（transactionなし）。
    let ofCommitted (state: Committed) =
        {
            Committed = state
            Txn = TxnState.None
            Registration = None
            Cancel = System.Threading.CancellationToken.None
        }

    /// 行から列iの値数と非NULL値を取り出す。
    let private columnValuesOf (i: int) (rows: Row list) =
        let values =
            rows |> List.choose (fun row -> if i < row.Length then Some row.[i] else None)

        let nonNull =
            values |> List.choose (fun v -> if SqlValue.isNull v then None else Some v)

        values.Length, nonNull

    /// INSERTのみのときにNULL数を加算する。
    let private addInsertNulls (allInserts: bool) (nulls: int64) (column: ColumnStats) =
        if allInserts && nulls > 0L then
            { column with
                Nulls = column.Nulls + nulls
            }
        else
            column

    /// ヒストグラムの外側の境界を新しい最小/最大へ広げる（上限64個）。
    /// 内側の境界は等頻度のまま使う。
    let private widenHistogram (histogram: float list) (lo: float) (hi: float) =
        match histogram with
        | [] -> []
        | first :: _ ->
            let bounded = if lo < first then lo :: histogram else histogram

            let bounded =
                match List.tryLast bounded with
                | Some last when hi > last -> bounded @ [ hi ]
                | _ -> bounded

            let count = List.length bounded

            if count <= 64 then
                bounded
            else
                List.take 32 bounded @ List.skip (count - 32) bounded

    /// 非NULLの数値から最小・最大・ヒストグラムを広げる。
    let private widenColumnRange (nonNull: SqlValue list) (column: ColumnStats) =
        let numeric = nonNull |> List.choose (SqlValueCompare.asNumeric >> Option.map float)

        match numeric with
        | [] -> column
        | first :: rest ->
            let lo, hi = rest |> List.fold (fun (lo, hi) v -> min lo v, max hi v) (first, first)

            let minValue =
                match column.Min with
                | Some m -> min m lo
                | None -> lo

            let maxValue =
                match column.Max with
                | Some m -> max m hi
                | None -> hi

            { column with
                Min = Some minValue
                Max = Some maxValue
                Histogram = widenHistogram column.Histogram minValue maxValue
            }

    /// INSERTのみのときに既存MCVの件数を加算する。
    let private addInsertMcvCounts (allInserts: bool) (nonNull: SqlValue list) (column: ColumnStats) =
        if allInserts && not (List.isEmpty column.Mcv) then
            let counts = System.Collections.Generic.Dictionary<string, int64>()

            for v in nonNull do
                let key = SqlLiteral.toSqlLiteral v

                counts.[key] <-
                    (match counts.TryGetValue key with
                     | true, n -> n
                     | _ -> 0L)
                    + 1L

            { column with
                Mcv =
                    column.Mcv
                    |> List.map (fun (value, count) ->
                        match counts.TryGetValue value with
                        | true, n -> value, count + n
                        | _ -> value, count)
            }
        else
            column

    /// コミットされた行で列統計を増分更新する。
    /// - 数値列の最小/最大とヒストグラム外側は広げる（INSERT/UPDATE どちらでも安全）。
    /// - 純粋なINSERT（変更行数 = 行数増）なら NULL数と既存MCVの件数も加算する。
    /// NDVは完全な値集合を持たないため更新しない（`ANALYZE`まで古いまま）。
    let private widenColumnStats (allInserts: bool) (rows: Row list) (columns: ColumnStats list) =
        columns
        |> List.mapi (fun i column ->
            let valueCount, nonNull = columnValuesOf i rows
            let nulls = int64 valueCount - int64 nonNull.Length

            column
            |> addInsertNulls allInserts nulls
            |> widenColumnRange nonNull
            |> addInsertMcvCounts allInserts nonNull)

    /// transactionの書き込み行で列統計を広げる（新しい行の値だけを使う）。
    let private widenedTableStatsOf (txn: Transaction) (defn: TableDefinition) (allInserts: bool) (stats: TableStats) =
        let keyspace = Catalog.tableStorage defn
        let rows = Transaction.slotsOf keyspace txn |> List.choose (fun (_, row) -> row)

        if List.isEmpty rows then
            stats
        else
            { stats with
                Columns = widenColumnStats allInserts rows stats.Columns
            }

    /// 統計の変更行数と行数増減を反映する。
    let private updatedTableStatsOf
        (txn: Transaction)
        (defn: TableDefinition)
        (stats: TableStats)
        (rowsChanged: int64)
        (rowDelta: int64)
        =
        let allInserts = rowDelta > 0L && rowsChanged = rowDelta
        let stats = widenedTableStatsOf txn defn allInserts stats

        { stats with
            Changes = stats.Changes + rowsChanged
            RowCount = max 0L (stats.RowCount + rowDelta)
        }

    /// commit前にstats差分をtransactionとカタログへ適用する。
    /// Group commitのleaderが複数transactionを順に準備するために使う。
    let prepareCommitStats (txn: Transaction) (state: ExecState) =
        state.StatsDeltas
        |> Map.fold
            (fun (txn, catalog) table delta ->
                match Catalog.findStats table catalog, Catalog.findTable table catalog with
                | Some stats, Some defn ->
                    let rowsChanged, rowDelta = delta
                    let next = updatedTableStatsOf txn defn stats rowsChanged rowDelta
                    CatalogStore.putStatsInTxn next txn, Catalog.addStats next catalog
                | _ -> txn, catalog)
            (txn, state.Committed.Catalog)

    /// DMLが触った行数と行数増減を積む。
    /// COMMITまで接続ローカルに持つ。
    /// `rows` は影響行数、`rowDelta` はINSERTなら+行数、DELETEなら-行数、UPDATEなら0。
    let addStatsDelta (table: string) (rows: int) (rowDelta: int) (state: ExecState) =
        if rows <= 0 || Option.isNone (Catalog.findStats table state.Catalog) then
            state
        else
            let key = table.ToLowerInvariant()

            let changed, delta =
                state.Txn.StatsDeltas |> Map.tryFind key |> Option.defaultValue (0L, 0L)

            let next = changed + int64 rows, delta + int64 rowDelta

            { state with
                Txn =
                    { state.Txn with
                        StatsDeltas = Map.add key next state.Txn.StatsDeltas
                    }
            }

    /// 統計を取り直したテーブルの未反映の行数を捨てる。
    let clearStatsDeltas (tables: string list) (state: ExecState) =
        if List.isEmpty tables || Map.isEmpty state.Txn.StatsDeltas then
            state
        else
            let cleared = tables |> List.map (fun t -> t.ToLowerInvariant()) |> Set.ofList

            { state with
                Txn =
                    { state.Txn with
                        StatsDeltas = state.Txn.StatsDeltas |> Map.filter (fun k _ -> not (Set.contains k cleared))
                    }
            }

    /// transactionをmanagerで確定し、確定状態を返す。
    let commitTransaction (txn: Transaction) (state: ExecState) =
        result {
            let txn, catalog = prepareCommitStats txn state

            let! store, manager =
                RowStoreWrite.commitToStoreWith
                    state.Committed.DeferDurability
                    state.Committed.Root
                    state.Registration
                    state.Committed.Manager
                    txn
                    state.Committed.Store

            return
                { state.Committed with
                    Store = store
                    Manager = manager
                    Catalog = catalog
                }
        }

    /// カタログを保存し、保存後のStoreと新しいCatalogでstateを作り直す。
    /// CREATE / DROPすべてが使う「保存 → state更新」の定型。
    let saved (next: Catalog) (state: ExecState) =
        result {
            let! store =
                CatalogStore.saveWith state.DeferDurability state.Committed.Store state.Committed.Catalog next

            return
                { state with
                    Committed =
                        { state.Committed with
                            Store = store
                            Catalog = next
                            Manager =
                                TransactionManager.synchronize (RowStoreWrite.lastSeqNo store) state.Committed.Manager
                        }
                }
        }

    /// DDLを排他の内側で実行する。
    let exclusiveDdl (state: ExecState) (run: ExecState -> Result<ExecState, DbError>) =
        state.Store.Runtime.WithExclusive(fun () ->
            if state.Store.Runtime.TransactionExists(state.Root, state.ActiveRegistration) then
                DbError.conflict "実行中のtransactionがあります。COMMITまたはROLLBACKしてからDDLを実行してください" |> err
            else
                run state)

    /// backfillをcommitする1チャンクの行数。
    [<Literal>]
    let private BackfillChunkRows = 8192

    /// 1チャンクの目安バイト数（行数上限と併用する）。
    /// 巨大なBLOB行が8192件集まっても一度に溜め込まない。
    [<Literal>]
    let private BackfillChunkBytes = 8L * 1024L * 1024L

    /// 1チャンク分をtransactionにしてcommitする。
    let private commitChunk
        (apply: Transaction -> 'a -> Result<Transaction, DbError>)
        (chunk: 'a list)
        (state: ExecState)
        =
        result {
            let! mgr, txn =
                TransactionManager.beginTxnCheckedWithLimit (System.Int64.MaxValue |> Some) state.Manager

            let! txn2 = foldOk apply txn chunk

            let! store, mgr2 =
                RowStoreWrite.commitToStoreWith
                    state.DeferDurability
                    state.Root
                    state.ActiveRegistration
                    mgr
                    txn2
                    state.Store

            return
                { state with
                    Committed =
                        { state.Committed with
                            Store = store
                            Manager = mgr2
                        }
                }
        }

    /// Opから最大n行・目安バイト数までを取り出す。
    [<TailCall>]
    let rec private takeOpChunkLoop (acc: Row list) (bytes: int64) (n: int) (op: Op) =
        if n <= 0 || bytes >= BackfillChunkBytes then
            ret (List.rev acc, op)
        else
            match Op.next op with
            | OpStep.OpRow(row, rest) ->
                takeOpChunkLoop (row :: acc) (bytes + int64 (ValueCodec.managedRowBytes row)) (n - 1) rest
            | OpStep.OpDone -> ret (List.rev acc, Op.Empty)
            | OpStep.OpError e -> err e

    /// Opから最大n行・目安バイト数までを取り出す。
    let private takeOpChunk = takeOpChunkLoop [] 0L

    /// Opをチャンク単位で消費する（全件を実体化しない）。
    [<TailCall>]
    let rec applyOpChunks (apply: Transaction -> Row -> Result<Transaction, DbError>) (op: Op) (state: ExecState) =
        if state.Cancel.IsCancellationRequested then
            DbError.cancelled "DDLはキャンセルされました" |> err
        else
            match takeOpChunk BackfillChunkRows op with
            | Ok([], _) -> ret state
            | Ok(chunk, rest) ->
                match commitChunk apply chunk state with
                | Ok st -> applyOpChunks apply rest st
                | Error e -> err e
            | Error e -> err e

    /// チャンクから最大n件・目安バイト数までを逆順リストへ積む。
    [<TailCall>]
    let rec private takeScanEntries
        (acc: SstEntry list)
        (bytes: int64)
        (n: int)
        (entries: SstEntry array)
        (i: int)
        (stop: int)
        =
        if i >= stop || n <= 0 || bytes >= BackfillChunkBytes then
            acc, bytes, n
        else
            let e = entries.[i]
            takeScanEntries (e :: acc) (bytes + int64 (SstEntry.approximateBytes e)) (n - 1) entries (i + 1) stop

    /// 走査から最大n件・目安バイト数までを取り出す。
    /// エラー時は走査を解放する。
    /// チャンクの途中で止まったときは、そのチャンクの先の継続を返す。
    [<TailCall>]
    let rec private takeScanChunkLoop (acc: SstEntry list) (bytes: int64) (n: int) (scan: SstScan) =
        if n <= 0 || bytes >= BackfillChunkBytes then
            ret (List.rev acc, scan)
        else
            match SstScan.nextStep scan with
            | SstStepEntries(entries, start, stop, rest) ->
                let acc', bytes', n' = takeScanEntries acc bytes n entries start stop
                takeScanChunkLoop acc' bytes' n' rest
            | SstStepDone -> ret (List.rev acc, SstScan.Empty)
            | SstStepError e ->
                SstScan.dispose scan
                err e

    /// 走査から最大n件・目安バイト数までを取り出す。
    let private takeScanChunk = takeScanChunkLoop [] 0L

    /// keyspaceの全エントリをチャンク単位でtombstone消去する。
    [<TailCall>]
    let rec private clearSpaceChunksLoop (startKey: byte array) (space: string) (state: ExecState) =
        if state.Cancel.IsCancellationRequested then
            DbError.cancelled "keyspaceの消去はキャンセルされました" |> err
        else
            match RowStoreScan.scanKeys space startKey 0 state.Store with
            | Ok scan ->
                match takeScanChunk BackfillChunkRows scan with
                | Ok(chunk, rest) ->
                    SstScan.dispose rest

                    match List.tryLast chunk with
                    | Some lastEntry ->
                        let lastKey = SstEntry.key lastEntry

                        match
                            commitChunk
                                (fun txn key -> ret (Transaction.remove space key txn))
                                (chunk |> List.map SstEntry.key)
                                state
                        with
                        | Ok st -> clearSpaceChunksLoop lastKey space st
                        | Error e -> err e
                    | None -> ret state
                | Error e -> err e
            | Error e -> err e

    /// keyspaceをチャンク単位で全消去する（DDL用）。
    let clearSpaceChunksResult = clearSpaceChunksLoop [||]
