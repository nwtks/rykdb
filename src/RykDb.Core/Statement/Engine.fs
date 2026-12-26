// ===========================================================================
// Engine — 文の実行層（文の振り分け・暗黙transaction・COMMIT/ROLLBACK）。
// 依存: DbError / DdlAlter / DdlIndex / DdlTable / EngineDml / EngineExplain / EngineMeta / EnginePlanCache / EngineSelect / ExecContext / ExecState / Snapshot / StatementResult / TransactionManager
// ===========================================================================

namespace RykDb.Core

module internal Engine =
    /// 状態だけを返すDDL結果にする。
    let private noRows = Result.map (fun s -> s, StatementResult.Empty)

    /// `SHOW STATUS` の行（name / value）。
    /// ストレージとトランザクションの診断値を、どの実行経路でも取得できる範囲で並べる。
    let private statusRowsOf (state: ExecState) =
        let engine = state.Store.Engine
        let d = engine.Diagnostics
        let version = engine.PublishedState.Version
        let status = TransactionManager.status state.Manager
        let levelFiles = version.Files |> Array.map (fun files -> string files.Length)

        let levelBytes =
            version.Files |> Array.map (fun files -> string (files |> Array.sumBy _.Size))

        [
            "active_write_transactions", string status.ActiveCount
            "last_commit_seq", string status.LastCommitSeqNo
            "history_keys", string status.LastCommittedKeys
            "memtable_bytes", string d.MemtableBytes
            "memtable_limit_bytes", string d.MemtableLimitBytes
            "wal_files", string d.WalFileCount
            "wal_bytes", string d.WalBytes
            "level_files", System.String.Join(",", levelFiles)
            "level_bytes", System.String.Join(",", levelBytes)
            "orphan_files", string d.OrphanFileCount
            "cache_hits", string d.CacheHits
            "cache_misses", string d.CacheMisses
            "cache_bytes", string d.CacheBytes
            "cache_capacity_bytes", string d.CacheCapacityBytes
        ]
        |> List.map (fun (name, value) -> [| SqlValue.Text name; SqlValue.Text value |])
        |> Array.ofList

    /// DDLを実行し、(状態, 結果) を返す。
    let private runDdlWithState (state: ExecState) (run: ExecState -> Result<ExecState * StatementResult, DbError>) =
        if state.Active.IsSome then
            DbError.create
                ErrorKind.SyntaxError
                "トランザクション中はDDL（CREATE / DROP / ALTER）を実行できません。COMMITまたはROLLBACKしてから実行してください"
            |> err
        else
            run state

    /// DDLを実行する（結果は空）。
    let private runDdl (state: ExecState) (run: ExecState -> Result<ExecState, DbError>) =
        runDdlWithState state (run >> Result.map (fun next -> next, StatementResult.Empty))

    /// 1文をtransaction付きで実行する。
    let private runStatement (limits: ResultLimits) (txn: Transaction) (state: ExecState) =
        let state = { state with Cancel = limits.Cancel }

        function
        | Statement.Select stmt -> EngineSelect.runSelect limits stmt txn state
        | Statement.Insert stmt ->
            EngineDml.runDml
                limits
                stmt.Table.Name
                txn
                state
                id
                stmt.Returning
                EngineDml.ReturnInserted
                (fun ctx ->
                    ExecContext.schemaOf stmt.Table.Name ctx
                    >>= fun schema -> EngineDml.returningBeforeRows ctx schema None)
                (EngineDml.runInsert stmt)
        | Statement.Update stmt ->
            EngineDml.runDml
                limits
                stmt.Table.Name
                txn
                state
                (fun _ -> 0)
                stmt.Returning
                EngineDml.ReturnUpdated
                (fun ctx ->
                    ExecContext.schemaOf stmt.Table.Name ctx
                    >>= fun schema -> EngineDml.returningBeforeRows ctx schema stmt.Where)
                (EngineDml.runUpdate stmt)
        | Statement.Delete stmt ->
            EngineDml.runDml
                limits
                stmt.Table.Name
                txn
                state
                (fun n -> -n)
                stmt.Returning
                EngineDml.ReturnDeleted
                (fun ctx ->
                    ExecContext.schemaOf stmt.Table.Name ctx
                    >>= fun schema -> EngineDml.returningBeforeRows ctx schema stmt.Where)
                (EngineDml.runDelete stmt)
        | Statement.CreateTable c -> DdlTable.createTable c |> runDdl state
        | Statement.DropTable(n, ifE) -> DdlTable.dropTable n ifE |> runDdl state
        | Statement.AlterTable a -> DdlAlter.alterTable a |> runDdl state
        | Statement.CreateIndex ci -> DdlIndex.createIndex ci |> runDdl state
        | Statement.DropIndex(n, ifE) -> DdlIndex.dropIndex n ifE |> runDdl state
        | Statement.AlterIndex a -> DdlAlter.alterIndex a |> runDdl state
        | Statement.Explain stmt -> EngineExplain.runExplain limits stmt txn state
        | Statement.ExplainAnalyze stmt -> EngineExplain.runExplainAnalyze limits stmt txn state
        | Statement.ShowTables -> EngineMeta.showTables state.Catalog |> Result.map (fun result -> state, result)
        | Statement.ShowIndexes table ->
            EngineMeta.showIndexes table state.Catalog
            |> Result.map (fun result -> state, result)
        | Statement.Describe table ->
            EngineMeta.describe table state.Catalog
            |> Result.map (fun result -> state, result)
        | Statement.ShowCreateTable table ->
            EngineMeta.showCreateTable table state.Catalog
            |> Result.map (fun result -> state, result)
        | Statement.ShowStatus ->
            EngineMeta.showStatus (statusRowsOf state)
            |> Result.map (fun result -> state, result)
        | Statement.Begin _
        | Statement.Commit
        | Statement.Rollback
        | Statement.Savepoint _
        | Statement.RollbackTo _
        | Statement.ReleaseSavepoint _ -> ret state |> noRows
        | Statement.Analyze _ ->
            runDdlWithState state (fun _ -> DbError.internalError "ANALYZEはDatabaseHost経由で実行してください" |> err)
        | Statement.Checkpoint ->
            runDdlWithState state (fun _ -> DbError.internalError "CHECKPOINTはDatabaseHost経由で実行してください" |> err)
        | Statement.Vacuum ->
            runDdlWithState state (fun _ -> DbError.internalError "VACUUMはDatabaseHost経由で実行してください" |> err)

    /// 実行開始時の状態を作る。
    let private startStateOf (mgr: TransactionManager) (registration: ActiveRegistration) (state: ExecState) =
        { state with
            Committed = { state.Committed with Manager = mgr }
            Registration = Some registration
        }

    /// 読み取り専用なら元の状態を、それ以外はcommit後の状態を返す。
    let private finishStatement
        (isReadOnly: bool)
        (midState: ExecState)
        (result: StatementResult)
        (txn: Transaction)
        (state: ExecState)
        =
        if isReadOnly then
            ret (state, result)
        else
            let toCommit = midState.Pending |> Option.defaultValue txn

            ExecState.commitTransaction toCommit midState
            |> Result.map (fun committed -> ExecState.ofCommitted committed, result)

    /// 1文を実行し、読み取り専用なら状態を戻し、それ以外はcommitする。
    let private executeStatementRun
        (limits: ResultLimits)
        (stmt: Statement)
        (registration: ActiveRegistration)
        (isReadOnly: bool)
        (mgr: TransactionManager)
        (txn: Transaction)
        (state: ExecState)
        =
        result {
            let! midState, result =
                runStatement limits txn (startStateOf mgr registration state) stmt

            return! finishStatement isReadOnly midState result txn state
        }

    /// 状態を変えない文か（SELECT / EXPLAIN / SHOW / DESCRIBE）。
    let private isReadOnlyStatement =
        function
        | Statement.Select _
        | Statement.Explain _ -> true
        | Statement.ExplainAnalyze _ -> true
        | Statement.ShowTables
        | Statement.ShowIndexes _
        | Statement.Describe _
        | Statement.ShowCreateTable _
        | Statement.ShowStatus -> true
        | _ -> false

    /// DDLかどうか（DDLと読み取りは共有ロックを取らない）。
    let private isDdlStatement =
        function
        | Statement.CreateTable _
        | Statement.DropTable _
        | Statement.CreateIndex _
        | Statement.DropIndex _
        | Statement.AlterIndex _
        | Statement.AlterTable _
        | Statement.Analyze _ -> true
        | _ -> false

    /// 暗黙transactionで1文を実行する（登録は文の実行中だけ持つ）。
    let private runImplicitStatement
        (limits: ResultLimits)
        (stmt: Statement)
        (isReadOnly: bool)
        (mgr: TransactionManager)
        (txn: Transaction)
        (state: ExecState)
        =
        match state.Registration with
        | Some registration -> executeStatementRun limits stmt registration isReadOnly mgr txn state
        | None ->
            let registration =
                state.Store.Runtime.Register(state.Root, txn.Snapshot.SeqNo, ActiveRegistrationKind.Statement)

            try
                executeStatementRun limits stmt registration isReadOnly mgr txn state
            finally
                state.Store.Runtime.Unregister registration

    /// 1文を実行する。
    /// transaction中ならその中で、そうでなければ暗黙transactionで実行する。
    /// 読み取り専用transactionでは書き込みを拒否する。
    /// 暗黙transactionのsnapshot登録は文の実行中だけ存在する
    /// （登録はロックの内側で作り、成功・失敗・例外のいずれでも外す）。
    let executeStatementWithLimits (limits: ResultLimits) (stmt: Statement) (state: ExecState) =
        match state.Active with
        | Some activeTxn ->
            if state.Txn.ReadOnly && not (isReadOnlyStatement stmt) then
                DbError.create ErrorKind.SyntaxError "読み取り専用のtransactionでは書き込みできません。COMMITまたはROLLBACKしてから実行してください"
                |> err
            else
                let running = state.Pending |> Option.defaultValue activeTxn
                runStatement limits running state stmt
        | None ->
            TransactionManager.beginTxnChecked state.Manager
            >>= fun (mgr, txn) ->
                let isReadOnly = isReadOnlyStatement stmt

                let run () =
                    runImplicitStatement limits stmt isReadOnly mgr txn state

                if isDdlStatement stmt || isReadOnly then
                    run ()
                else
                    state.Store.Runtime.WithShared run

    /// 読み取り経路用: 単純なSELECTは計画キャッシュを使う。
    /// transaction中やキャッシュ対象外は通常経路へ。
    let executeReadStatementWithPlanCache
        (limits: ResultLimits)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, EnginePlanCache.CachedSelectPlan>)
        (stmt: Statement)
        (state: ExecState)
        =
        match stmt, state.Active with
        | Statement.Select sel, Some activeTxn when EnginePlanCache.cacheableSelect sel ->
            let running = state.Pending |> Option.defaultValue activeTxn
            EnginePlanCache.runSelectWithCache limits (Some cache) (box stmt) sel running state
        | Statement.Select sel, None when EnginePlanCache.cacheableSelect sel ->
            TransactionManager.beginTxnChecked state.Manager
            >>= fun (mgr, txn) ->
                let registration, owns =
                    EngineSelect.selectRegistration txn state state.Registration

                let startState = EngineSelect.selectStartState mgr registration state

                try
                    EnginePlanCache.runSelectWithCache limits (Some cache) (box stmt) sel txn startState
                    |> Result.map (fun (_, result) -> state, result)
                finally
                    EngineSelect.unregisterIfOwned registration owns state
        | _ -> executeStatementWithLimits limits stmt state

    /// 接続のtransaction登録を解除する。
    let private unregisterActive (state: ExecState) =
        state.ActiveRegistration |> Option.iter state.Store.Runtime.Unregister

    /// 接続のtransactionをcommitし、接続ローカルを確定状態へ進める。
    let executeCommit (state: ExecState) =
        match state.Active with
        | None -> ret state
        | Some activeTxn ->
            let txn = state.Pending |> Option.defaultValue activeTxn

            ExecState.commitTransaction txn state
            |> Result.map (fun committed ->
                unregisterActive state
                ExecState.ofCommitted committed)

    /// 接続のtransactionをabortし、接続ローカルを確定状態へ戻す。
    let executeRollback (state: ExecState) =
        match state.Active with
        | None -> state
        | Some txn ->
            let mgr = TransactionManager.abort txn state.Manager
            unregisterActive state
            ExecState.ofCommitted { state.Committed with Manager = mgr }
