// ===========================================================================
// Engine — 文の実行層（SELECT / DML / DDL / transaction）。
// ===========================================================================

namespace RykDb.Core

module internal Engine =
    /// 読み取り経路のSELECT計画キャッシュの1エントリ。
    /// カタログ参照が変わったら捨てる（DDL・統計更新の両方で無効になる）。
    type CachedSelectPlan =
        { Catalog: Catalog; Plan: PlannedQuery }

    /// 計画キャッシュの上限（超えたら全消し）。
    [<Literal>]
    let private PlanCacheCapacity = 64

    /// 式にサブクエリが無いか（計画キャッシュ対象の判定用）。
    let private exprOk (e: Expr) = not (Expr.hasAnySubquery e)

    /// 実テーブル参照か（派生テーブルは計画時に文脈を抱えるため対象外）。
    let private sourceOk =
        function
        | TableSource.Named _ -> true
        | TableSource.Derived _ -> false

    /// 計画キャッシュに載せられるSELECTか。
    /// サブクエリ・派生テーブル・集合演算は計画時に実行結果や文脈を抱えるため対象外。
    let private cacheableSelect (stmt: SelectStatement) =
        List.isEmpty stmt.SetOperations
        && Option.forall sourceOk stmt.From
        && stmt.Joins |> List.forall (fun j -> sourceOk j.Table && exprOk j.On)
        && stmt.Items |> List.forall (fun item -> exprOk item.Expression)
        && Option.forall exprOk stmt.Where
        && stmt.GroupBy |> List.forall exprOk
        && Option.forall exprOk stmt.Having
        && stmt.OrderBy |> List.forall (fun key -> exprOk key.Expression)
        && Option.forall exprOk stmt.Limit
        && Option.forall exprOk stmt.Offset

    let private baseContextOf
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (txn: Transaction)
        (state: ExecState)
        =
        ExecContext.create state.Store (Snapshot.toVisible txn.Snapshot)
        |> ExecContext.withTransaction txn
        |> ExecContext.withCatalog state.Catalog
        |> ExecContext.withDecorrelate decorrelate
        |> ExecContext.withCancel cancel

    /// 予算とScopeを反映した文脈を作る。
    let private budgetContextOf (budget: MemoryBudget) (ctx: ExecContext) =
        ExecContext.withBudget { budget with Scope = Some ctx.Scope } ctx

    /// テーブルのschemaを実行文脈へ登録する。
    let private addTable (state: ExecState) (ctx: ExecContext) (t: TableDefinition) =
        Catalog.toSchema t
        >>= fun schema ->
            let withIndexes =
                { schema with
                    Indexes = Catalog.indexSchemasOf t.Name state.Catalog
                }

            ret (ExecContext.withSchema t.Name withIndexes ctx)

    /// 確定カタログの全テーブルを登録した実行文脈を作る。
    let private contextOf
        (budget: MemoryBudget)
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (state: ExecState)
        (txn: Transaction)
        =
        let ctx = baseContextOf cancel decorrelate txn state |> budgetContextOf budget
        state.Catalog.Tables |> foldOk (addTable state) ctx

    /// 自前で作ったsnapshot登録だけを解除する。
    let private unregisterIfOwned (registration: ActiveRegistration) (owns: bool) (state: ExecState) =
        if owns then
            state.Store.Runtime.Unregister registration

    /// 走査のScopeと自前登録を解放する。
    let private cleanupSelectRun (registration: ActiveRegistration) (owns: bool) (ctx: ExecContext) (state: ExecState) =
        ctx.Scope.DisposeAll()
        unregisterIfOwned registration owns state

    /// 計画結果からストリーミングSELECTのハンドルを作る。
    let private selectRunResult
        (registration: ActiveRegistration)
        (owns: bool)
        (columns: string array)
        (op: Op)
        (ctx: ExecContext)
        (state: ExecState)
        =
        ret
            {
                Columns = columns
                Op = op
                Scope = ctx.Scope
                Cleanup = fun () -> cleanupSelectRun registration owns ctx state
            }

    /// ストリーミングSELECTを開く（読み取りはDDLの排他を取らない）。
    /// registrationは呼び出し側が既に持っているバッチの登録（Noneなら自分で作る）。
    let private openSelectRun
        (budget: MemoryBudget)
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (startState: ExecState)
        (txn: Transaction)
        (registration: ActiveRegistration)
        (ownsRegistration: bool)
        (stmt: SelectStatement)
        (state: ExecState)
        =
        match contextOf budget cancel decorrelate startState txn with
        | Error e ->
            unregisterIfOwned registration ownsRegistration state
            err e
        | Ok ctx ->
            match Plan.runSelect stmt ctx with
            | Error e ->
                cleanupSelectRun registration ownsRegistration ctx state
                err e
            | Ok(columns, op) -> selectRunResult registration ownsRegistration columns op ctx state

    /// バッチ登録を再利用するか、文専用の登録を作る。
    let private selectRegistration (txn: Transaction) (state: ExecState) =
        function
        | Some r -> r, false
        | None -> state.Store.Runtime.Register(state.Root, txn.Snapshot.SeqNo, ActiveRegistrationKind.Statement), true

    /// 開始transactionと登録を反映した実行状態を作る。
    let private selectStartState (mgr: TransactionManager) (registration: ActiveRegistration) (state: ExecState) =
        { state with
            Committed = { state.Committed with Manager = mgr }
            Registration = Some registration
        }

    /// SELECTをmaterializeせずにストリーミング用のOpとして開く。
    /// 呼び出し側は返された `Cleanup` を必ず呼び、snapshot登録と走査を解放する。
    /// `existing` にバッチの登録を渡すと、文ごとの重複登録を作らない（解放もしない）。
    let openSelect
        (budget: MemoryBudget)
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (stmt: SelectStatement)
        (existing: ActiveRegistration option)
        (state: ExecState)
        =
        if state.Active.IsSome then
            err (DbError.internalError "transaction中のSELECTはRowReaderで開けません")
        else
            TransactionManager.beginTxnChecked state.Manager
            >>= fun (mgr, txn) ->
                let registration, owns = selectRegistration txn state existing
                let startState = selectStartState mgr registration state

                try
                    openSelectRun budget cancel decorrelate startState txn registration owns stmt state
                with _ ->
                    unregisterIfOwned registration owns state
                    reraise ()

    /// SELECTの計画だけを組み立てる（実行しない）。
    /// <remarks>
    /// ベンチ・診断用の入口。
    /// 返した計画の `Context` はsnapshotを固定したまま再利用できるので、
    /// `OptimizerExec.exec` + `Op.toArrayLimited` を繰り返せば
    /// 「parse / planを除いた実行」だけを測れる。
    /// 実行のたびに `plan.Context.Scope.DisposeAll()` を呼ぶこと。
    /// snapshotを登録しないため、読み取りの間に書き込みが入る用途には使わない。
    /// </remarks>
    /// 計画用の固定snapshot文脈を作る。
    let private preparePlanContext (strategy: JoinOrderStrategy) (state: ExecState) =
        let snapshot =
            {
                SeqNo = state.Manager.LastCommitSeqNo
            }

        Transaction.create 0UL<txnId> snapshot
        |> contextOf MemoryBudget.Default System.Threading.CancellationToken.None true state
        |> Result.map (ExecContext.withJoinOrder strategy)

    /// 計画を組み立て、実行前に必要な文脈を準備する。
    let private preparedPlan (stmt: SelectStatement) (ctx: ExecContext) =
        match Plan.explainSelect stmt ctx with
        | Ok plan ->
            ret
                { plan with
                    Context = OptimizerExec.prepareContext plan.Context plan.Input plan.Tree
                }
        | Error e ->
            ctx.Scope.DisposeAll()
            err e

    let prepareSelectWith (strategy: JoinOrderStrategy) (stmt: SelectStatement) (state: ExecState) =
        preparePlanContext strategy state >>= preparedPlan stmt

    /// SELECTの計画だけを組み立てる（既定の結合順戦略）。
    let prepareSelect = prepareSelectWith JoinOrderStrategy.Dp

    /// Opの結果を上限付きで材料化し、出力境界の行を作る。
    let private materializeSelect (limits: ResultLimits) (columns: string array) (op: Op) (state: ExecState) =
        Op.toArrayLimited limits.MaxRows limits.MaxBytes op
        >>= (Array.map (SqlValue.copyRow >> LoadedRow.create)
             >> Array.toList
             >> all
             >> Result.map (fun checkedRows ->
                 state, StatementResult.create checkedRows.Length columns (List.toArray checkedRows)))

    /// SELECTを実行して結果をmaterializeする。
    let private runSelect (limits: ResultLimits) (stmt: SelectStatement) (txn: Transaction) (state: ExecState) =
        contextOf limits.Budget limits.Cancel limits.Decorrelate state txn
        >>= fun ctx ->
            try
                Plan.runSelect stmt ctx
                >>= fun (columns, op) -> materializeSelect limits columns op state
            finally
                ctx.Scope.DisposeAll()

    /// SELECTを実行する。`cache` があれば単純なSELECTの計画を再利用する。
    /// キャッシュはカタログ参照が同じ間だけ有効（DDL・統計更新で無効）。
    let private runSelectWithCache
        (limits: ResultLimits)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan> option)
        (key: obj)
        (stmt: SelectStatement)
        (txn: Transaction)
        (state: ExecState)
        =
        contextOf limits.Budget limits.Cancel limits.Decorrelate state txn
        >>= fun ctx ->
            try
                let planResult =
                    match cache with
                    | Some c when cacheableSelect stmt ->
                        match c.TryGetValue key with
                        | true, entry when obj.ReferenceEquals(entry.Catalog, state.Catalog) -> Ok entry.Plan
                        | _ ->
                            Plan.explainSelect stmt ctx
                            >>= fun plan ->
                                let plan =
                                    { plan with
                                        Context = OptimizerExec.prepareContext plan.Context plan.Input plan.Tree
                                    }

                                if c.Count >= PlanCacheCapacity then
                                    c.Clear()

                                c.[key] <- { Catalog = state.Catalog; Plan = plan }
                                ret plan
                    | _ -> Plan.explainSelect stmt ctx

                planResult
                >>= fun plan ->
                    let template = plan.Context

                    let execCtx =
                        { ctx with
                            Schemas = template.Schemas
                            ScanNeeds = template.ScanNeeds
                            JoinPlans = template.JoinPlans
                            CorrelatedPlans = template.CorrelatedPlans
                            JoinOrder = template.JoinOrder
                            Decorrelate = template.Decorrelate
                        }

                    OptimizerExec.exec execCtx plan.Tree plan.Input
                    |> Result.map (fun op -> plan.Header.Columns |> Array.map _.Name, op)
                    >>= fun (columns, op) -> materializeSelect limits columns op state
            finally
                ctx.Scope.DisposeAll()

    /// VALUESの式を解決する。
    let private resolveInsertValues (rows: Expr list list) (ctx: ExecContext) =
        rows
        |> List.map (fun row -> row |> List.map (Plan.resolveDmlExpr ctx) |> all)
        |> all

    /// ON CONFLICT DO UPDATEの代入式を解決する。
    let private resolveConflictClause (schema: TableSchema) (conflict: ConflictClause option) (ctx: ExecContext) =
        match conflict with
        | None -> ret None
        | Some c ->
            match c.Action with
            | ConflictAction.DoNothing -> ret (Some c)
            | ConflictAction.DoUpdate assignments ->
                let target = Schema.ofTable schema.Name None schema

                assignments
                |> List.map (fun (name, e) -> Plan.resolveDmlExprWith target ctx e |> Result.map (fun e2 -> name, e2))
                |> all
                |> Result.map (fun resolved ->
                    Some
                        { c with
                            Action = ConflictAction.DoUpdate resolved
                        })

    /// INSERT ... SELECTの入力を開いて挿入する。
    let private insertSelectRows
        (schema: TableSchema)
        (columns: string list option)
        (conflict: ConflictClause option)
        (sel: SelectStatement)
        (ctx: ExecContext)
        =
        result {
            let! sourceColumns, op = Plan.runSelect sel ctx
            return! DmlOpsInsert.insertSelectWithConflict schema columns conflict sourceColumns.Length op ctx
        }

    /// INSERTを実行する。
    let private runInsert (stmt: InsertStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let! conflict = resolveConflictClause schema stmt.Conflict ctx

            return!
                match stmt.Source with
                | InsertSource.Values rows ->
                    result {
                        let! resolved = resolveInsertValues rows ctx
                        return! DmlOpsInsert.insertWithConflict schema stmt.Columns conflict resolved ctx
                    }
                | InsertSource.Select sel -> insertSelectRows schema stmt.Columns conflict sel ctx
        }

    /// UPDATEを実行する。
    let private runUpdate (stmt: UpdateStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let target = Schema.ofTable schema.Name None schema

            let! assignments =
                stmt.Assignments
                |> List.map (fun (name, e) -> Plan.resolveDmlExprWith target ctx e |> Result.map (fun e2 -> name, e2))
                |> all

            let! whereE, evalWhere, qualifiedWhere, scan =
                DmlCandidateScan.prepare schema target stmt.Where ctx

            return! DmlOpsUpdate.updateWith schema assignments whereE evalWhere qualifiedWhere ctx scan
        }

    /// DELETEを実行する。
    let private runDelete (stmt: DeleteStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let target = Schema.ofTable schema.Name None schema

            let! whereE, evalWhere, qualifiedWhere, scan =
                DmlCandidateScan.prepare schema target stmt.Where ctx

            return! DmlOpsDelete.deleteWith schema whereE evalWhere qualifiedWhere ctx scan
        }

    /// DMLの共通部分: 文脈を作り、変更をpending transactionに畳んで影響行数を返す。
    /// RETURNINGの対象行をどう選ぶか。
    type private ReturningMode =
        | ReturnInserted
        | ReturnUpdated
        | ReturnDeleted

    /// RETURNINGの式を、変更後の行を走査して評価する。
    /// INSERTは before に無い主キー、UPDATEは before にある主キー、
    /// DELETEは before の行そのものを評価する。
    let private returningResult
        (ctx: ExecContext)
        (schema: TableSchema)
        (items: Expr list)
        (mode: ReturningMode)
        (beforeRows: Row array)
        (txn: Transaction)
        =
        result {
            let target = Schema.ofTable schema.Name None schema
            let prepared = EvalPrepare.prepare target items

            let! rows =
                match
                    RowDml.scanByPrimaryKeyWithTxnMask
                        ctx.Store
                        schema
                        -1
                        (Array.create schema.Columns.Length true)
                        ctx.Visible
                        (Some ctx.Scope)
                        txn
                with
                | Error e -> Error e
                | Ok op -> Op.toArrayLimited -1L -1L op

            let beforeKeys =
                beforeRows
                |> Array.map (TableSchema.primaryKeyOf schema >> KeyBuilder.ofValues)
                |> Array.choose (function
                    | Ok k -> Some k
                    | Error _ -> None)
                |> Set.ofArray

            let beforeByKey =
                beforeRows
                |> Array.choose (fun row ->
                    match KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) with
                    | Ok k -> Some(k, row)
                    | Error _ -> None)
                |> Map.ofArray

            let rows =
                match mode with
                | ReturnDeleted -> beforeRows
                | ReturnInserted ->
                    rows
                    |> Array.filter (fun row ->
                        match KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) with
                        | Ok k ->
                            match Map.tryFind k beforeByKey with
                            | None -> true
                            | Some beforeRow -> not (Array.forall2 (=) beforeRow row)
                        | Error _ -> false)
                | ReturnUpdated ->
                    rows
                    |> Array.filter (fun row ->
                        match KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) with
                        | Ok k -> Set.contains k beforeKeys
                        | Error _ -> false)

            let evaluated =
                rows
                |> Array.map (fun row ->
                    items
                    |> List.map (fun e -> Eval.evalWith prepared row e)
                    |> all
                    |> Result.map List.toArray)

            let! values = evaluated |> all
            let columns = items |> List.map Expr.toDisplayString |> List.toArray
            return! StatementResult.ofRows values.Length columns (List.toArray values)
        }

    /// RETURNING用に、文の実行前の行を走査する。
    let private returningBeforeRows (ctx: ExecContext) (schema: TableSchema) (where: Expr option) =
        result {
            let target = Schema.ofTable schema.Name None schema
            let! whereE, evalWhere, _, scan = DmlCandidateScan.prepare schema target where ctx
            let! rows = scan (Array.create schema.Columns.Length true)
            let! rows = Op.toArrayLimited -1L -1L rows
            let resolve = EvalPrepare.prepare target (whereE |> Option.toList)

            return
                rows
                |> Array.choose (fun row ->
                    match evalWhere with
                    | Some e ->
                        match Eval.matchesWithV resolve row e with
                        | DbOk true -> Some row
                        | _ -> None
                    | None -> Some row)
        }

    let private runDml
        (limits: ResultLimits)
        (table: string)
        (txn: Transaction)
        (state: ExecState)
        (rowDeltaOf: int -> int)
        (returning: Expr list option)
        (returningMode: ReturningMode)
        (returningRows: ExecContext -> Result<Row array, DbError>)
        (run: ExecContext -> Result<(Transaction * int), DbError>)
        =
        contextOf limits.Budget limits.Cancel limits.Decorrelate state txn
        >>= fun ctx ->
            try
                result {
                    match returning with
                    | None ->
                        let! outcome = run ctx
                        let txn2, n = outcome

                        let next =
                            { state with
                                Txn = { state.Txn with Pending = Some txn2 }
                            }

                        return ExecState.addStatsDelta table n (rowDeltaOf n) next, StatementResult.affected n
                    | Some items ->
                        let! beforeRows = returningRows ctx
                        let! outcome = run ctx
                        let txn2, n = outcome

                        let next =
                            { state with
                                Txn = { state.Txn with Pending = Some txn2 }
                            }

                        let! result =
                            match ExecContext.schemaOf table ctx with
                            | Error e -> Error e
                            | Ok schema -> returningResult ctx schema items returningMode beforeRows txn2

                        return ExecState.addStatsDelta table n (rowDeltaOf n) next, result
                }
            finally
                ctx.Scope.DisposeAll()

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

    /// 状態だけを返すDDL結果にする。
    let private noRows = Result.map (fun s -> s, StatementResult.Empty)

    /// 推定の元になった統計が古いときの1行（無ければNone）。
    /// `ANALYZE` 以降にコミットされたDMLの行数を出す。
    let private staleStatsLine (state: ExecState) =
        let stale =
            state.Catalog.Stats
            |> List.filter (fun s -> s.Changes > 0L)
            |> List.sortBy _.Table.ToLowerInvariant()
            |> List.map (fun s -> sprintf "%s(+%d)" s.Table s.Changes)

        match stale with
        | [] -> None
        | _ -> Some(sprintf "Stats stale: %s" (String.concat ", " stale))

    /// 行の文字列をEXPLAINの結果にする。
    let private planResult (lines: string list) (state: ExecState) =
        lines
        |> List.map (fun line -> LoadedRow.create [| SqlValue.Text line |])
        |> all
        |> Result.map (fun loaded -> state, StatementResult.create loaded.Length [| "plan" |] (List.toArray loaded))

    /// EXPLAIN: 実行計画を組み立て、木を1行1ノードの文字列にして返す。
    /// クエリ本体は実行しない（ただしサブクエリは計画時に評価される）。
    let private runExplain (limits: ResultLimits) (stmt: SelectStatement) (txn: Transaction) (state: ExecState) =
        contextOf limits.Budget limits.Cancel limits.Decorrelate state txn
        >>= fun ctx ->
            try
                Plan.explainSelect stmt ctx
                >>= fun plan ->
                    let lines = PlanExplain.explain plan.Tree plan.Input plan.Context

                    let notes =
                        [
                            PlanExplain.joinOrderNote plan.Context.JoinOrder plan.Tree
                            staleStatsLine state
                        ]
                        |> List.choose id

                    planResult (lines @ notes) state
            finally
                ctx.Scope.DisposeAll()

    /// 実測行数表からノードの行数を引く。
    let private actualCountOf (counts: System.Collections.Generic.Dictionary<obj, int64>) (tree: Logical) =
        match counts.TryGetValue(box tree) with
        | true, n -> Some n
        | false, _ -> None

    /// 実測時間表からノードのタイマー値を引く。
    let private actualTimeOf (times: System.Collections.Generic.Dictionary<obj, int64>) (tree: Logical) =
        match times.TryGetValue(box tree) with
        | true, ticks -> Some ticks
        | false, _ -> None

    /// EXPLAIN ANALYZEの出力行を組み立てる。
    let private explainAnalyzeResult
        (counts: System.Collections.Generic.Dictionary<obj, int64>)
        (times: System.Collections.Generic.Dictionary<obj, int64>)
        (plan: PlannedQuery)
        (rows: Row array)
        (elapsed: System.TimeSpan)
        (state: ExecState)
        =
        let lines =
            PlanExplain.explainWithCounts (actualCountOf counts) (actualTimeOf times) plan.Tree plan.Input plan.Context

        let notes =
            [
                PlanExplain.joinOrderNote plan.Context.JoinOrder plan.Tree
                staleStatsLine state
            ]
            |> List.choose id

        let summary =
            sprintf "Execution: rows=%d elapsed=%.3fms" rows.Length elapsed.TotalMilliseconds

        planResult (lines @ notes @ [ summary ]) state

    /// EXPLAIN ANALYZE: クエリを実行し、走査と結合の実測行数を推定に添える。
    /// 結果はmaterializeするが返さない（末尾に件数と経過時間の1行を足す）。
    let private runExplainAnalyze (limits: ResultLimits) (stmt: SelectStatement) (txn: Transaction) (state: ExecState) =
        contextOf limits.Budget limits.Cancel limits.Decorrelate state txn
        >>= fun ctx ->
            try
                Plan.explainSelect stmt ctx
                >>= fun plan ->
                    let counts =
                        System.Collections.Generic.Dictionary<obj, int64> HashIdentity.Reference

                    let times = System.Collections.Generic.Dictionary<obj, int64> HashIdentity.Reference
                    let clock = System.Diagnostics.Stopwatch.StartNew()

                    let executed =
                        OptimizerExec.execWithCounts plan.Context counts times plan.Tree plan.Input
                        >>= Op.toArrayLimited limits.MaxRows limits.MaxBytes

                    clock.Stop()

                    match executed with
                    | Error e -> Error e
                    | Ok rows -> explainAnalyzeResult counts times plan rows clock.Elapsed state
            finally
                ctx.Scope.DisposeAll()

    /// 1文をtransaction付きで実行する。
    let private runStatement (limits: ResultLimits) (txn: Transaction) (state: ExecState) =
        let state = { state with Cancel = limits.Cancel }

        function
        | Statement.Select stmt -> runSelect limits stmt txn state
        | Statement.Insert stmt ->
            runDml
                limits
                stmt.Table.Name
                txn
                state
                id
                stmt.Returning
                ReturnInserted
                (fun ctx ->
                    ExecContext.schemaOf stmt.Table.Name ctx
                    >>= fun schema -> returningBeforeRows ctx schema None)
                (runInsert stmt)
        | Statement.Update stmt ->
            runDml
                limits
                stmt.Table.Name
                txn
                state
                (fun _ -> 0)
                stmt.Returning
                ReturnUpdated
                (fun ctx ->
                    ExecContext.schemaOf stmt.Table.Name ctx
                    >>= fun schema -> returningBeforeRows ctx schema stmt.Where)
                (runUpdate stmt)
        | Statement.Delete stmt ->
            runDml
                limits
                stmt.Table.Name
                txn
                state
                (fun n -> -n)
                stmt.Returning
                ReturnDeleted
                (fun ctx ->
                    ExecContext.schemaOf stmt.Table.Name ctx
                    >>= fun schema -> returningBeforeRows ctx schema stmt.Where)
                (runDelete stmt)
        | Statement.CreateTable c -> DdlTable.createTable c |> runDdl state
        | Statement.DropTable(n, ifE) -> DdlTable.dropTable n ifE |> runDdl state
        | Statement.AlterTable a -> DdlAlter.alterTable a |> runDdl state
        | Statement.CreateIndex ci -> DdlIndex.createIndex ci |> runDdl state
        | Statement.DropIndex(n, ifE) -> DdlIndex.dropIndex n ifE |> runDdl state
        | Statement.AlterIndex a -> DdlAlter.alterIndex a |> runDdl state
        | Statement.Explain stmt -> runExplain limits stmt txn state
        | Statement.ExplainAnalyze stmt -> runExplainAnalyze limits stmt txn state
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
        | Statement.Begin _
        | Statement.Commit
        | Statement.Rollback
        | Statement.Savepoint _
        | Statement.RollbackTo _
        | Statement.ReleaseSavepoint _ -> ret state |> noRows
        | Statement.Analyze _ ->
            runDdlWithState state (fun _ -> err (DbError.internalError "ANALYZEはDatabaseHost経由で実行してください"))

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
        | Statement.ShowCreateTable _ -> true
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
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan>)
        (stmt: Statement)
        (state: ExecState)
        =
        match stmt, state.Active with
        | Statement.Select sel, Some activeTxn when cacheableSelect sel ->
            let running = state.Pending |> Option.defaultValue activeTxn
            runSelectWithCache limits (Some cache) (box stmt) sel running state
        | Statement.Select sel, None when cacheableSelect sel ->
            TransactionManager.beginTxnChecked state.Manager
            >>= fun (mgr, txn) ->
                let registration, owns = selectRegistration txn state state.Registration
                let startState = selectStartState mgr registration state

                try
                    runSelectWithCache limits (Some cache) (box stmt) sel txn startState
                    |> Result.map (fun (_, result) -> state, result)
                finally
                    unregisterIfOwned registration owns state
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
