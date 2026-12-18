// ===========================================================================
// ExecState — 実行結果・上限・実行状態の型。
// ===========================================================================

namespace RykDb.Core

/// 文の実行結果。
/// <remarks>
/// コンストラクタは非公開。構築は `Empty` / `Create` / `Affected` / `OfRows` だけ。
/// `Create` は復号済みの `LoadedRow` だけを受け取るので、 `SqlValue.Unloaded` を含む結果は型として作れない。
/// </remarks>
[<Sealed>]
type StatementResult internal (rowsAffected: int, columns: string array, rows: Row array) =
    static member Empty = StatementResult(0, [||], [||])

    /// 更新・削除などの対象件数（SELECTでは行数）。
    member _.RowsAffected = rowsAffected

    /// 列名（行を持たない結果では空）。
    member _.Columns = columns

    /// 復号済みの行（`LoadedRow` で検証済み）。
    member _.Rows = rows

    member _.ToDisplayLines() =
        if Array.isEmpty columns then
            [ sprintf "(%d rows)" rowsAffected ]
        else
            let header = System.String.Join(" | ", columns)

            let body =
                rows
                |> Array.map (Array.map SqlLiteral.toSqlLiteral >> String.concat ", " >> fun s -> "  " + s)

            header :: System.String('-', header.Length) :: Array.toList body

module internal StatementResult =
    /// 復号済みの行から作る（結果行の正規の構築経路）。
    let create (rowsAffected: int) (columns: string array) (rows: LoadedRow array) =
        StatementResult(rowsAffected, columns, rows |> Array.map _.toArray)

    /// 行を持たない結果（DML / DDL / バッチの集約）。
    let affected (rowsAffected: int) =
        StatementResult(rowsAffected, [||], [||])

    /// 生の行から作る。復号済みかを検査する。
    let ofRows (rowsAffected: int) (columns: string array) (rows: Row array) =
        rows
        |> Array.map LoadedRow.create
        |> all
        |> Result.map (fun loaded ->
            StatementResult(rowsAffected, columns, loaded |> List.toArray |> Array.map _.toArray))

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

/// 確定済み（commit済み）のDB状態。
/// <remarks>
/// 接続ローカルのtransactionを持たない。
/// 「確定状態にtransactionが載っている」状態を型で作れないようにするため、
/// transactionは `TxnState`、実行時の合成は `ExecState` に分ける。
/// </remarks>
type internal Committed =
    {
        Root: string
        Store: RowStore
        Catalog: Catalog
        Manager: TransactionManager
        /// WALのfsyncをSessionのグループコミットに任せるか。
        DeferDurability: bool
    }

/// 接続ローカルのtransaction状態。
/// <remarks>
/// 確定状態（`Committed`）は `DatabaseHost` が共有し、ここには接続だけが持つ transactionを置く。
///`Snapshot.SeqNo` はBEGIN時に固定されるので、実行のたびに最新のStoreへ載せ替えても
/// 可視性（repeatable read）は変わらない。
/// </remarks>
type internal TxnState =
    {
        /// BEGIN時点のカタログ。transaction中はDDLが拒否されるので変化しない。
        CatalogAtBegin: Catalog
        /// 明示transaction。
        Active: Transaction option
        /// 未commitの変更を積んだtransaction。
        Pending: Transaction option
        /// 進行中transactionのActiveSnapshot登録のリース。
        /// 接続（`Session`）がCloseされずにGCされた場合も、
        /// 最後のリースが回収された時点で登録が外れる（`RegistrationLease`）。
        Lease: RegistrationLease option
        /// COMMIT前のDMLが触った行数と行数増減（小文字のテーブル名 -> (変更行数, 行数増減)）。
        /// 接続ローカルに置くので、明示transactionでも文を跨いで残る。
        /// COMMITで統計の `Changes` / `RowCount` に畳み込み、ROLLBACKで捨てる。
        StatsDeltas: Map<string, int64 * int64>
        /// 読み取り専用のtransaction（`BEGIN READ ONLY`）。
        /// 書き込み・DDLを拒否し、`TransactionManager.Active` にも入らない。
        ReadOnly: bool
    }

module internal TxnState =
    /// transactionを持たない状態。
    let None: TxnState =
        {
            CatalogAtBegin = Catalog.Empty
            Active = None
            Pending = None
            Lease = None
            StatsDeltas = Map.empty
            ReadOnly = false
        }

    /// transaction中か。
    let inTransaction (state: TxnState) = state.Active.IsSome

    /// 現在のtransaction（未commitの変更を含む）。
    let currentTxn (state: TxnState) =
        match state.Pending with
        | Some pending -> Some pending
        | None -> state.Active

/// 1回の文実行の入力（確定状態 + 接続ローカルのtransaction + 実行中の登録）。
/// <remarks>
/// `Registration` は実行中の文（暗黙transactionを含む）の一時的な登録で、確定状態には載らない。
/// 読み取りは既存の名前（`Store` / `Catalog` / `Active` など）をそのまま使える。
/// 更新は `Committed` / `Txn` を組み直す。
/// </remarks>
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

    /// ヒストグラムの外側の境界を新しい最小/最大へ広げる（上限64個）。
    /// 内側の境界は等頻度のまま使う。
    let private widenHistogram (histogram: float list) (lo: float) (hi: float) =
        match histogram with
        | [] -> []
        | _ ->
            let bounded =
                (if lo < List.head histogram then
                     lo :: histogram
                 else
                     histogram)
                |> fun h -> if hi > List.last h then h @ [ hi ] else h

            if List.length bounded <= 64 then
                bounded
            else
                List.take 32 bounded @ (bounded |> List.skip (List.length bounded - 32))

    /// コミットされた行で列統計を増分更新する。
    /// - 数値列の最小/最大とヒストグラム外側は広げる（INSERT/UPDATE どちらでも安全）。
    /// - 純粋なINSERT（変更行数 = 行数増）なら NULL数と既存MCVの件数も加算する。
    /// NDVは完全な値集合を持たないため更新しない（`ANALYZE`まで古いまま）。
    let private widenColumnStats (allInserts: bool) (rows: Row list) (columns: ColumnStats list) =
        columns
        |> List.mapi (fun i column ->
            let values =
                rows |> List.choose (fun row -> if i < row.Length then Some row.[i] else None)

            let nonNull =
                values |> List.choose (fun v -> if SqlValue.isNull v then None else Some v)

            let nulls = int64 values.Length - int64 nonNull.Length

            let column =
                if allInserts && nulls > 0L then
                    { column with
                        Nulls = column.Nulls + nulls
                    }
                else
                    column

            let numeric = nonNull |> List.choose (SqlValueCompare.asNumeric >> Option.map float)

            let column =
                match numeric with
                | [] -> column
                | _ ->
                    let lo = List.min numeric
                    let hi = List.max numeric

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

            let column =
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

            column)

    /// transactionの書き込み行で列統計を広げる（新しい行の値だけを使う）。
    let private widenedStatsOf (txn: Transaction) (defn: TableDefinition) (allInserts: bool) (stats: TableStats) =
        let keyspace = Catalog.tableStorage defn
        let rows = Transaction.slotsOf keyspace txn |> List.choose (fun (_, row) -> row)

        if List.isEmpty rows then
            stats
        else
            { stats with
                Columns = widenColumnStats allInserts rows stats.Columns
            }

    /// 統計の更新行数をtransactionに積む（COMMITと同じatomicallyに反映する）。
    /// 統計の無いテーブルは対象外（鮮度を示す相手が無い）。
    let private applyStatsDeltas (txn: Transaction) (state: ExecState) =
        state.StatsDeltas
        |> Map.fold
            (fun (txn, catalog) table delta ->
                match Catalog.findStats table catalog, Catalog.findTable table catalog with
                | Some stats, Some defn ->
                    let rowsChanged, rowDelta = delta
                    let rowsChanged = int64 rowsChanged
                    let allInserts = rowDelta > 0L && rowsChanged = rowDelta
                    let stats = widenedStatsOf txn defn allInserts stats

                    let next =
                        { stats with
                            Changes = stats.Changes + rowsChanged
                            RowCount = max 0L (stats.RowCount + rowDelta)
                        }

                    Catalog.putStatsInTxn next txn, Catalog.addStats next catalog
                | _ -> txn, catalog)
            (txn, state.Committed.Catalog)

    /// DMLが触った行数と行数増減を積む（COMMITまで接続ローカルに持つ）。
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

    /// commit前にstats差分をtransactionとカタログへ適用する。
    /// Group commitのleaderが複数transactionを順に準備するために使う。
    let prepareCommitStats (txn: Transaction) (state: ExecState) = applyStatsDeltas txn state

    /// transactionをmanagerで確定し、確定状態を返す。
    let commitTransaction (txn: Transaction) (state: ExecState) =
        result {
            let txn, catalog = prepareCommitStats txn state

            let! store, manager =
                RowStore.commitToStoreWith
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
    /// （CREATE / DROPすべてが使う「保存 → state更新」の定型）
    /// <remarks>
    /// カタログのエントリはTransactionを介さず `Catalog.save` がengineの `NextSeqNo` から採番する。
    /// そのままではManagerの採番がカタログより前を指し、データとカタログでSeqNoが重複する。
    /// 保存後にManagerをengineの高水位まで進め、snapshotもそれに追随させる。
    /// 書き込みはstateの `DeferDurability` に従う
    /// （ホスト経由ならfsyncはグループコミットの1回にまとまる）。
    /// </remarks>
    let saved (next: Catalog) (state: ExecState) =
        result {
            let! store =
                Catalog.saveWith state.DeferDurability state.Committed.Store state.Committed.Catalog next

            return
                { state with
                    Committed =
                        { state.Committed with
                            Store = store
                            Catalog = next
                            Manager = TransactionManager.synchronize (RowStore.lastSeqNo store) state.Committed.Manager
                        }
                }
        }

    /// DDLを排他の内側で実行する。
    /// <remarks>
    /// - 書き込み中の文があれば、それが終わるまで待つ（`RootRuntime` の共有ロック）。
    /// - 文を跨いで残っている明示transaction（BEGINのまま）があれば 待たずにConflictError にする。
    ///   古いスキーマで計算した索引エントリをcommitされると、索引に載らない行ができるため。
    ///   待つと、commitされないまま残ったtransactionで永久に止まるので失敗側に倒す。
    /// - 文の実行中だけの登録（読み取り・暗黙transaction）は拒否しない。
    ///   共有ロックを保持しているので、この排他ロックが完了を待てる
    ///   （判定は登録の種別。GC境界は種別を問わない `OldestExcept`）。
    /// - 新しいtransactionの開始と文の実行は排他の間ブロックされる（実行後は新しいカタログを見る）。
    /// </remarks>
    let private exclusiveDdlWith (state: ExecState) (run: ExecState -> Result<'a, DbError>) =
        state.Store.Runtime.WithExclusive(fun () ->
            if state.Store.Runtime.TransactionExists(state.Root, state.ActiveRegistration) then
                DbError.conflict "実行中のtransactionがあります。COMMITまたはROLLBACKしてからDDLを実行してください" |> err
            else
                run state)

    /// DDLを排他の下で実行する
    /// （文を跨ぐ明示transactionがあれば待たずにConflictError）。
    let exclusiveDdl (state: ExecState) (run: ExecState -> Result<ExecState, DbError>) = exclusiveDdlWith state run

    /// backfillをcommitする1チャンクの行数。
    let private BackfillChunkRows = 8192

    /// 1チャンクの目安バイト数（行数上限と併用する）。
    /// 巨大なBLOB行が8192件集まっても一度に溜め込まない。
    let private BackfillChunkBytes = 8L * 1024L * 1024L

    /// 1チャンク分をtransactionにしてcommitする。
    let private commitChunk
        (apply: Transaction -> 'a -> Result<Transaction, DbError>)
        (chunk: 'a list)
        (st: ExecState)
        =
        result {
            let! mgr, txn =
                TransactionManager.beginTxnCheckedWithLimit (System.Int64.MaxValue |> Some) st.Manager

            let! txn2 = foldOk apply txn chunk

            let! store, mgr2 =
                RowStore.commitToStoreWith st.DeferDurability st.Root st.ActiveRegistration mgr txn2 st.Store

            return
                { st with
                    Committed =
                        { st.Committed with
                            Store = store
                            Manager = mgr2
                        }
                }
        }

    /// 走査から最大n件・目安バイト数までを取り出す（エラー時は走査を解放する）。
    [<TailCall>]
    let rec private takeScanChunkLoop (acc: SstEntry list) (bytes: int64) (n: int) (scan: SstScan) =
        if n <= 0 || bytes >= BackfillChunkBytes then
            ret (List.rev acc, scan)
        else
            match SstScan.next scan with
            | Ok None -> ret (List.rev acc, SstScan.Empty)
            | Ok(Some(e, rest)) ->
                takeScanChunkLoop (e :: acc) (bytes + int64 (SstEntry.approximateBytes e)) (n - 1) rest
            | Error e ->
                SstScan.dispose scan
                err e

    /// 走査から最大n件・目安バイト数までを取り出す。
    let private takeScanChunk = takeScanChunkLoop [] 0L

    /// Opから最大n行・目安バイト数までを取り出す。
    [<TailCall>]
    let rec private takeOpChunkLoop (acc: Row list) (bytes: int64) (n: int) (op: Op) =
        if n <= 0 || bytes >= BackfillChunkBytes then
            ret (List.rev acc, op)
        else
            match Op.next op with
            | OpStep.OpError e -> err e
            | OpStep.OpDone -> ret (List.rev acc, Op.Empty)
            | OpStep.OpRow(row, rest) ->
                takeOpChunkLoop (row :: acc) (bytes + int64 (ValueCodec.managedRowBytes row)) (n - 1) rest

    /// Opから最大n行・目安バイト数までを取り出す。
    let private takeOpChunk = takeOpChunkLoop [] 0L

    /// Opをチャンク単位で消費する（全件を実体化しない）。
    [<TailCall>]
    let rec applyOpChunks (apply: Transaction -> Row -> Result<Transaction, DbError>) (op: Op) (state: ExecState) =
        if state.Cancel.IsCancellationRequested then
            err (DbError.cancelled "DDLはキャンセルされました")
        else
            match takeOpChunk BackfillChunkRows op with
            | Ok([], _) -> ret state
            | Ok(chunk, rest) ->
                match commitChunk apply chunk state with
                | Ok st' -> applyOpChunks apply rest st'
                | Error e -> err e
            | Error e -> err e

    /// keyspaceの全エントリをチャンク単位でtombstone消去する。
    /// <remarks>
    /// 同じkeyspaceを走査しながら書くため、1チャンク書くたびに新しいstoreで `lastKey` から走査し直す。
    /// 走査中にcompactionがファイルを消しても、古いスナップショットのファイルを開き続けない。
    /// 起動時の後始末は `RowStore.clearKeyspaceChunks` を使う
    /// （その時点には `ExecState` が無い）。
    /// </remarks>
    [<TailCall>]
    let rec private clearSpaceChunksLoop (startKey: byte array) (space: string) (state: ExecState) =
        if state.Cancel.IsCancellationRequested then
            err (DbError.cancelled "keyspaceの消去はキャンセルされました")
        else
            match RowStore.scanKeys space startKey 0 state.Store with
            | Ok scan ->
                match takeScanChunk BackfillChunkRows scan with
                | Ok(chunk, rest) ->
                    SstScan.dispose rest

                    match List.tryLast chunk with
                    | None -> ret state
                    | Some lastEntry ->
                        let lastKey = SstEntry.key lastEntry

                        match
                            commitChunk
                                (fun txn key -> ret (Transaction.remove space key txn))
                                (chunk |> List.map SstEntry.key)
                                state
                        with
                        | Ok st' -> clearSpaceChunksLoop lastKey space st'
                        | Error e -> err e
                | Error e -> err e
            | Error e -> err e

    /// keyspaceをチャンク単位で全消去する（DDL用）。
    let clearSpaceChunksResult = clearSpaceChunksLoop [||]
