// ===========================================================================
// Engine — 文の実行層（SELECT / DML / DDL / transaction）。
// ===========================================================================

namespace RykDb.Core

module internal Engine =
    /// テーブルの schema を実行文脈へ登録する。
    let private addTable (state: ExecState) (ctx: ExecContext) (t: TableDefinition) =
        Catalog.toSchema t
        >>= fun schema ->
            let withIndexes =
                { schema with
                    Indexes = Catalog.indexSchemasOf t.Name state.Catalog
                }

            ret (ExecContext.withSchema t.Name withIndexes ctx)

    /// 確定カタログの全テーブルを登録した実行文脈を作る。
    let private contextOf (budget: MemoryBudget) (decorrelate: bool) (state: ExecState) (txn: Transaction) =
        let baseCtx =
            ExecContext.create state.Store (Snapshot.toVisible txn.Snapshot)
            |> ExecContext.withTransaction txn
            |> ExecContext.withCatalog state.Catalog
            |> ExecContext.withDecorrelate decorrelate

        let ctx =
            ExecContext.withBudget
                { budget with
                    Scope = Some baseCtx.Scope
                }
                baseCtx

        state.Catalog.Tables |> foldOk (addTable state) ctx

    /// SELECT を実行して結果を materialize する。
    let private runSelect (limits: ResultLimits) (state: ExecState) (txn: Transaction) (stmt: SelectStatement) =
        contextOf limits.Budget limits.Decorrelate state txn
        >>= fun ctx ->
            try
                Plan.runSelect ctx stmt
                >>= fun (columns, op) ->
                    Op.toArrayLimited limits.MaxRows limits.MaxBytes op
                    >>= (Array.map (SqlValue.copyRow >> LoadedRow.create)
                         >> Array.toList
                         >> all
                         >> Result.map (fun checkedRows ->
                             state, StatementResult.create checkedRows.Length columns (checkedRows |> List.toArray)))
            finally
                ctx.Scope.DisposeAll()

    /// 推定の元になった統計が古いときの 1行（無ければ None）。
    /// `ANALYZE` 以降にコミットされた DML の行数を出す。
    let private staleStatsLine (state: ExecState) =
        let stale =
            state.Catalog.Stats
            |> List.filter (fun s -> s.Changes > 0L)
            |> List.sortBy (fun s -> s.Table.ToLowerInvariant())
            |> List.map (fun s -> sprintf "%s(+%d)" s.Table s.Changes)

        match stale with
        | [] -> None
        | _ -> Some(sprintf "Stats stale: %s" (String.concat ", " stale))

    /// EXPLAIN: 実行計画を組み立て、木を 1行 1ノードの文字列にして返す。
    /// クエリ本体は実行しない（ただしサブクエリは計画時に評価される）。
    let private runExplain (limits: ResultLimits) (state: ExecState) (txn: Transaction) (stmt: SelectStatement) =
        contextOf limits.Budget limits.Decorrelate state txn
        >>= fun ctx ->
            try
                Plan.explainSelect ctx stmt
                >>= fun plan ->
                    let lines = OptimizerExplain.explain plan.Context plan.Tree plan.Input

                    let lines =
                        staleStatsLine state
                        |> Option.map List.singleton
                        |> Option.defaultValue []
                        |> (@) lines

                    lines
                    |> List.map (fun line -> LoadedRow.create [| SqlValue.Text line |])
                    |> all
                    |> Result.map (fun loaded ->
                        state, StatementResult.create loaded.Length [| "plan" |] (List.toArray loaded))
            finally
                ctx.Scope.DisposeAll()

    /// 実測行数表からノードの行数を引く。
    let private actualCountOf (counts: System.Collections.Generic.Dictionary<obj, int64>) (tree: Logical) =
        match counts.TryGetValue(box tree) with
        | true, n -> Some n
        | false, _ -> None

    /// EXPLAIN ANALYZE: クエリを実行し、走査と結合の実測行数を推定に添える。
    /// 結果は materialize するが返さない（末尾に件数と経過時間の 1行を足す）。
    let private runExplainAnalyze (limits: ResultLimits) (state: ExecState) (txn: Transaction) (stmt: SelectStatement) =
        contextOf limits.Budget limits.Decorrelate state txn
        >>= fun ctx ->
            try
                Plan.explainSelect ctx stmt
                >>= fun plan ->
                    let counts =
                        System.Collections.Generic.Dictionary<obj, int64>(HashIdentity.Reference)

                    let clock = System.Diagnostics.Stopwatch.StartNew()

                    let executed =
                        OptimizerExec.execWithCounts plan.Context counts plan.Tree plan.Input
                        >>= Op.toArrayLimited limits.MaxRows limits.MaxBytes

                    clock.Stop()

                    match executed with
                    | Error e -> Error e
                    | Ok rows ->
                        let lines =
                            OptimizerExplain.explainWithCounts (actualCountOf counts) plan.Context plan.Tree plan.Input

                        let stale =
                            staleStatsLine state |> Option.map List.singleton |> Option.defaultValue []

                        let summary =
                            sprintf "Execution: rows=%d elapsed=%.3fms" rows.Length clock.Elapsed.TotalMilliseconds

                        let loaded =
                            lines @ stale @ [ summary ]
                            |> List.map (fun line -> LoadedRow.create [| SqlValue.Text line |])

                        match all loaded with
                        | Error e -> Error e
                        | Ok loadedRows ->
                            Ok(state, StatementResult.create loadedRows.Length [| "plan" |] (Array.ofList loadedRows))
            finally
                ctx.Scope.DisposeAll()

    /// SELECT の計画だけを組み立てる（実行しない）。
    /// <remarks>
    /// ベンチ・診断用の入口。
    /// 返した計画の `Context` は snapshot を固定したまま再利用できるので、
    /// `Optimizer.exec` + `Op.toArrayLimited` を繰り返せば
    /// 「parse / plan を除いた実行」だけを測れる。
    /// 実行のたびに `plan.Context.Scope.DisposeAll()` を呼ぶこと。
    /// snapshot を登録しないため、読み取りの間に書き込みが入る用途には使わない。
    /// </remarks>
    let prepareSelectWith (strategy: JoinOrderStrategy) (state: ExecState) (stmt: SelectStatement) =
        let snapshot =
            {
                SeqNo = state.Manager.LastCommitSeqNo
            }

        Transaction.create 0UL<txnId> snapshot
        |> contextOf MemoryBudget.Default true state
        |> Result.map (ExecContext.withJoinOrder strategy)
        >>= fun ctx ->
            match Plan.explainSelect ctx stmt with
            | Ok plan ->
                ret
                    { plan with
                        Context = OptimizerExec.prepareContext plan.Context plan.Input plan.Tree
                    }
            | Error e ->
                ctx.Scope.DisposeAll()
                err e

    /// SELECT の計画だけを組み立てる（既定の結合順戦略）。
    let prepareSelect (state: ExecState) (stmt: SelectStatement) =
        prepareSelectWith JoinOrderStrategy.Dp state stmt

    /// ストリーミング SELECT を開く（読み取りはDDLの排他を取らない）。
    /// registration は呼び出し側が既に持っているバッチの登録（None なら自分で作る）。
    let private openSelectRun
        (budget: MemoryBudget)
        (decorrelate: bool)
        (state: ExecState)
        (startState: ExecState)
        (txn: Transaction)
        (registration: ActiveRegistration)
        (ownsRegistration: bool)
        (stmt: SelectStatement)
        =
        let cleanupScope (ctx: ExecContext) =
            ctx.Scope.DisposeAll()

            if ownsRegistration then
                state.Store.Runtime.Unregister registration

        match contextOf budget decorrelate startState txn with
        | Error e ->
            if ownsRegistration then
                state.Store.Runtime.Unregister registration

            err e
        | Ok ctx ->
            match Plan.runSelect ctx stmt with
            | Error e ->
                cleanupScope ctx
                err e
            | Ok(columns, op) ->
                ret
                    {
                        Columns = columns
                        Op = op
                        Scope = ctx.Scope
                        Cleanup = fun () -> cleanupScope ctx
                    }

    /// SELECT を materialize せずにストリーミング用の Op として開く。
    /// 呼び出し側は返された `Cleanup` を必ず呼び、snapshot 登録と走査を解放する。
    /// `existing` にバッチの登録を渡すと、文ごとの重複登録を作らない（解放もしない）。
    let openSelect
        (budget: MemoryBudget)
        (decorrelate: bool)
        (state: ExecState)
        (stmt: SelectStatement)
        (existing: ActiveRegistration option)
        =
        if state.Active.IsSome then
            err (DbError.internalError "transaction 中の SELECT は RowReader で開けません")
        else
            let mgr, txn = TransactionManager.beginTxn state.Manager

            let registration, owns =
                match existing with
                | Some r -> r, false
                | None ->
                    state.Store.Runtime.Register(state.Root, txn.Snapshot.SeqNo, ActiveRegistrationKind.Statement), true

            let startState =
                { state with
                    Committed = { state.Committed with Manager = mgr }
                    Registration = Some registration
                }

            try
                openSelectRun budget decorrelate state startState txn registration owns stmt
            with _ ->
                if owns then
                    state.Store.Runtime.Unregister registration

                reraise ()

    /// WHERE の式を対象 schema で解決する。
    let private resolveWhere (target: Schema) (ctx: ExecContext) =
        function
        | None -> ret None
        | Some e -> Plan.resolveDmlExprWith target ctx e |> Result.map Some

    /// 索引走査で被覆列だけを参照する conjunct を求める。
    /// 修飾済み WHERE を分割し、索引列 + 主キーだけを見る述語を fetch の前に回す。
    let private coveredPreFilter (schema: TableSchema) (indexName: string) (where: Expr) =
        match schema.Indexes |> List.tryFind (fun i -> i.Name = indexName) with
        | None -> None
        | Some idx ->
            let covered =
                (idx.Columns |> List.choose (TableSchema.indexOf schema)) @ schema.PrimaryKey
                |> Set.ofList

            let target = Schema.ofTable schema.Name None schema

            Predicate.splitConjuncts where
            |> List.filter (fun conjunct ->
                conjunct
                |> Expr.fold
                    (fun acc node ->
                        match node with
                        | Expr.Column c ->
                            match Schema.resolve c target with
                            | Ok i -> Set.add i acc
                            | Error _ -> acc
                        | _ -> acc)
                    Set.empty
                |> Set.forall (fun i -> Set.contains i covered))
            |> Predicate.joinConjuncts

    /// 索引走査を開き、足りない列を主キーから取り補う。
    let private indexCandidateScan
        (ctx: ExecContext)
        (schemaName: string)
        (mask: bool array)
        (indexName: string)
        (preFilter: Expr option)
        (build: bool array -> Result<Op, DbError>)
        =
        result {
            let! table = ExecContext.schemaOf schemaName ctx
            let! scanMask, fetchMask = ExecContext.indexAccessMasks ctx schemaName indexName mask

            let! op = build scanMask

            let! op =
                match preFilter with
                | None -> ret op
                | Some p -> OpsFilter.filter (Schema.ofTable schemaName None table) p op

            if fetchMask |> Array.exists id then
                return! ExecContext.fetchMissing ctx schemaName fetchMask op
            else
                return op
        }

    let private dmlCandidateScanMasked
        (ctx: ExecContext)
        (schema: TableSchema)
        (method: ScanMethod)
        (preFilterOf: string -> Expr option)
        (mask: bool array)
        =
        match method with
        | ScanMethod.SeqScan ->
            Dml.scanByPrimaryKeyWithTxnMask ctx.Store schema 0 mask ctx.Visible (Some ctx.Scope) ctx.Txn
        | ScanMethod.PkLookup values ->
            result {
                let! row =
                    Dml.getByPrimaryKeyWithTxnMask ctx.Store schema values mask ctx.Visible ctx.Txn

                match row with
                | Some r -> return Op.ofRow r
                | None -> return Op.Empty
            }
        | ScanMethod.RangeScan(_, startKey, endKey) ->
            Dml.scanByPrimaryKeyRangeWithTxnMask
                ctx.Store
                schema
                startKey
                endKey
                0
                mask
                ctx.Visible
                (Some ctx.Scope)
                ctx.Txn
        | ScanMethod.IndexLookup(indexName, values) ->
            indexCandidateScan ctx schema.Name mask indexName (preFilterOf indexName) (fun scanMask ->
                ExecContext.byIndexMasked ctx schema.Name indexName values 0 scanMask)
        | ScanMethod.IndexRangeScan(indexName, lower, upper) ->
            indexCandidateScan ctx schema.Name mask indexName (preFilterOf indexName) (fun scanMask ->
                ExecContext.byIndexRangeMasked ctx schema.Name indexName lower upper 0 scanMask)

    /// 相関 EXISTS / IN をセミ/アンチ結合で評価し、DML の候補行を絞る。
    /// 結合の結果は元の連言と厳密に一致するので、呼び出し側はその連言を
    /// `WHERE` の再評価から外せる（`dmlDecorrelate`）。
    let private narrowDmlCandidates
        (ctx: ExecContext)
        (schema: TableSchema)
        (sources: (bool * Expr * PlannedQuery) list)
        (scan: Op)
        =
        let leftSchema = Schema.ofTable schema.Name None schema

        sources
        |> List.fold
            (fun acc (isAnti, on, right) ->
                acc
                >>= fun left ->
                    OptimizerExec.exec right.Context right.Tree right.Input
                    >>= fun rightOp ->
                        let rightSchema = right.Output

                        match Analyzer.joinKeyPairsComparable leftSchema rightSchema on with
                        | Some keys ->
                            OpsJoinSemiAnti.semiJoinHash
                                ctx.Budget
                                isAnti
                                leftSchema
                                left
                                keys.LeftIndices
                                rightSchema
                                rightOp
                                keys.RightIndices
                                on
                                keys.Residual
                        | None -> OpsJoinSemiAnti.semiJoin ctx.Budget isAnti leftSchema left rightSchema rightOp on)
            (ret scan)

    /// `WHERE` から絞り込みに使う連言を取り出し、残りの `WHERE` と対にする。
    /// 絞り込みに使った連言は再評価しない（セミ/アンチ結合と同じ判定になるため）。
    let private dmlDecorrelate (ctx: ExecContext) (schema: TableSchema) =
        function
        | None -> None, []
        | Some w -> Decorrelate.candidateSourcesFor ctx (Schema.ofTable schema.Name None schema) w

    /// UPDATE / DELETE の候補行を、WHERE から選んだ走査方法で開く。
    /// WHERE は呼び出し側が行ごとに再評価するので、走査は候補の十分条件にだけ使う
    /// （範囲の閉区間など、走査が広めに返しても結果は変わらない）。
    let private dmlCandidateScan
        (ctx: ExecContext)
        (schema: TableSchema)
        (where: Expr option)
        (sources: (bool * Expr * PlannedQuery) list)
        =
        let method, qualifiedWhere =
            match where with
            | None -> ScanMethod.SeqScan, None
            | Some w ->
                let binding: TableBinding =
                    {
                        Ref = { Name = schema.Name; Alias = None }
                        RealName = schema.Name
                        Schema = schema
                    }

                match Binder.qualify (Schema.ofTable schema.Name None schema) w with
                | Error _ -> ScanMethod.SeqScan, None
                | Ok qualified ->
                    match Analyzer.chooseScanMethod binding ctx.Catalog [ qualified ] with
                    | Ok method -> method, Some qualified
                    | Error _ -> ScanMethod.SeqScan, None

        let preFilterOf indexName =
            qualifiedWhere |> Option.bind (coveredPreFilter schema indexName)

        let scan = dmlCandidateScanMasked ctx schema method preFilterOf
        (fun mask -> scan mask >>= narrowDmlCandidates ctx schema sources), qualifiedWhere

    /// INSERT を実行する。
    let private runInsert (stmt: InsertStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx

            return!
                match stmt.Source with
                | InsertSource.Values rows ->
                    result {
                        let! resolved =
                            rows
                            |> List.map (fun row -> row |> List.map (Plan.resolveDmlExpr ctx) |> all)
                            |> all

                        return! DmlOpsInsert.insert ctx schema stmt.Columns resolved
                    }
                | InsertSource.Select sel ->
                    result {
                        let! sourceColumns, op = Plan.runSelect ctx sel
                        return! DmlOpsInsert.insertSelect ctx schema stmt.Columns sourceColumns.Length op
                    }
        }

    /// UPDATE を実行する。
    let private runUpdate (stmt: UpdateStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let target = Schema.ofTable schema.Name None schema

            let! assignments =
                stmt.Assignments
                |> List.map (fun (name, e) -> Plan.resolveDmlExprWith target ctx e |> Result.map (fun e2 -> name, e2))
                |> all

            let! whereE = resolveWhere target ctx stmt.Where
            let evalWhere, sources = dmlDecorrelate ctx schema whereE
            let scan, qualifiedWhere = dmlCandidateScan ctx schema evalWhere sources
            return! DmlOpsUpdate.updateWith scan ctx schema assignments whereE evalWhere qualifiedWhere
        }

    /// DELETE を実行する。
    let private runDelete (stmt: DeleteStatement) (ctx: ExecContext) =
        result {
            let! schema = ExecContext.schemaOf stmt.Table.Name ctx
            let target = Schema.ofTable schema.Name None schema
            let! whereE = resolveWhere target ctx stmt.Where
            let evalWhere, sources = dmlDecorrelate ctx schema whereE
            let scan, qualifiedWhere = dmlCandidateScan ctx schema evalWhere sources
            return! DmlOpsDelete.deleteWith scan ctx schema whereE evalWhere qualifiedWhere
        }

    /// DML の共通部分: 文脈を作り、変更を pending transaction に畳んで影響行数を返す。
    let private runDml
        (limits: ResultLimits)
        (state: ExecState)
        (txn: Transaction)
        (table: string)
        (run: ExecContext -> Result<(Transaction * int), DbError>)
        =
        contextOf limits.Budget limits.Decorrelate state txn
        >>= fun ctx ->
            try
                result {
                    let! outcome = run ctx
                    let txn2, n = outcome

                    let next =
                        { state with
                            Txn = { state.Txn with Pending = Some txn2 }
                        }

                    return ExecState.addStatsDelta table n next, StatementResult.affected n
                }
            finally
                ctx.Scope.DisposeAll()

    /// DDL を実行し、(状態, 結果) を返す。
    let private runDdlWithState (state: ExecState) (run: ExecState -> Result<ExecState * StatementResult, DbError>) =
        if state.Active.IsSome then
            err (
                DbError.create
                    ErrorKind.SyntaxError
                    "トランザクション中は DDL（CREATE / DROP / ALTER）を実行できません。COMMIT または ROLLBACK してから実行してください"
            )
        else
            run state

    /// DDL を実行する（結果は空）。
    let private runDdl (state: ExecState) (run: ExecState -> Result<ExecState, DbError>) =
        runDdlWithState state (run >> Result.map (fun next -> next, StatementResult.Empty))

    /// 状態だけを返す DDL 結果にする。
    let private noRows = Result.map (fun s -> s, StatementResult.Empty)

    /// 列の数値範囲を表示用文字列にする。
    let private columnRangeText (c: ColumnStats) =
        match c.Min, c.Max with
        | Some lo, Some hi -> sprintf "%s=[%g,%g]" c.Name lo hi
        | _ -> ""

    /// ANALYZE の結果の見出し。
    let private analyzeColumns =
        [|
            "table"
            "rows"
            "columns"
            "ndv"
            "nulls"
            "ranges"
            "indexes"
            "histograms"
            "mcv"
            "row_bytes"
            "analyzed_at"
        |]

    /// 列ごとの NDV を `名前=値` の並びにする。
    let private columnNdvText (s: TableStats) =
        s.Columns
        |> List.map (fun c -> sprintf "%s=%d" c.Name c.NDV)
        |> String.concat ","

    /// 列ごとの NULL 数を `名前=値` の並びにする。
    let private columnNullsText (s: TableStats) =
        s.Columns
        |> List.map (fun c -> sprintf "%s=%d" c.Name c.Nulls)
        |> String.concat ","

    /// 列の数値範囲を並べる。
    let private columnRangesText (s: TableStats) =
        s.Columns
        |> List.map columnRangeText
        |> List.filter ((<>) "")
        |> String.concat ","

    /// 索引ごとの prefix NDV を並べる。
    let private indexPrefixText (s: TableStats) =
        s.Indexes
        |> List.map (fun i -> sprintf "%s=%A" i.Name i.PrefixNDV)
        |> String.concat ","

    /// ヒストグラムを持つ列の件数を並べる。
    let private histogramText (s: TableStats) =
        s.Columns
        |> List.filter (fun c -> not (List.isEmpty c.Histogram))
        |> List.map (fun c -> sprintf "%s:%d" c.Name (List.length c.Histogram))
        |> String.concat ","

    /// MCV を持つ列の件数を並べる。
    let private mcvText (s: TableStats) =
        s.Columns
        |> List.filter (fun c -> not (List.isEmpty c.Mcv))
        |> List.map (fun c -> sprintf "%s:%d" c.Name (List.length c.Mcv))
        |> String.concat ","

    /// 解析時刻を ISO 8601 で表す。
    let private analyzedAtText (s: TableStats) =
        match s.AnalyzedAt with
        | Some t -> t.UtcDateTime.ToString("o", System.Globalization.CultureInfo.InvariantCulture)
        | None -> ""

    /// ANALYZE の結果 1行。
    let private analyzeRow (s: TableStats) =
        [|
            SqlValue.Text s.Table
            SqlValue.Int s.RowCount
            SqlValue.Int(int64 s.Columns.Length)
            SqlValue.Text(columnNdvText s)
            SqlValue.Text(columnNullsText s)
            SqlValue.Text(columnRangesText s)
            SqlValue.Text(indexPrefixText s)
            SqlValue.Text(histogramText s)
            SqlValue.Text(mcvText s)
            SqlValue.Int(int64 (System.Math.Round s.RowBytes))
            SqlValue.Text(analyzedAtText s)
        |]

    /// ANALYZE の結果（見出しと 1テーブル 1行）を作る。
    let analyzeResultRows (stats: TableStats list) =
        StatementResult.ofRows 0 analyzeColumns (stats |> List.map analyzeRow |> Array.ofList)

    /// 1文を transaction 付きで実行する。
    let private runStatement (limits: ResultLimits) (state: ExecState) (txn: Transaction) =
        function
        | Statement.Select stmt -> runSelect limits state txn stmt
        | Statement.Explain stmt -> runExplain limits state txn stmt
        | Statement.ExplainAnalyze stmt -> runExplainAnalyze limits state txn stmt
        | Statement.Insert stmt -> runDml limits state txn stmt.Table.Name (runInsert stmt)
        | Statement.Update stmt -> runDml limits state txn stmt.Table.Name (runUpdate stmt)
        | Statement.Delete stmt -> runDml limits state txn stmt.Table.Name (runDelete stmt)
        | Statement.CreateTable c -> DdlTable.createTable c |> runDdl state
        | Statement.DropTable(n, ifE) -> DdlTable.dropTable n ifE |> runDdl state
        | Statement.CreateIndex ci -> DdlIndex.createIndex ci |> runDdl state
        | Statement.DropIndex(n, ifE) -> DdlIndex.dropIndex n ifE |> runDdl state
        | Statement.AlterIndex a -> DdlAlter.alterIndex a |> runDdl state
        | Statement.AlterTable a -> DdlAlter.alterTable a |> runDdl state
        | Statement.Analyze _ ->
            runDdlWithState state (fun _ -> err (DbError.internalError "ANALYZE は DatabaseHost 経由で実行してください"))
        | Statement.ShowTables -> EngineMeta.showTables state.Catalog |> Result.map (fun result -> state, result)
        | Statement.ShowIndexes table ->
            EngineMeta.showIndexes state.Catalog table
            |> Result.map (fun result -> state, result)
        | Statement.Describe table ->
            EngineMeta.describe state.Catalog table
            |> Result.map (fun result -> state, result)
        | Statement.ShowCreateTable table ->
            EngineMeta.showCreateTable state.Catalog table
            |> Result.map (fun result -> state, result)
        | Statement.Begin _
        | Statement.Commit
        | Statement.Rollback -> ret state |> noRows

    /// 1文を実行し、読み取り専用なら状態を戻し、それ以外は commit する。
    let private executeStatementRun
        (limits: ResultLimits)
        (state: ExecState)
        (txn: Transaction)
        (stmt: Statement)
        (mgr: TransactionManager)
        (registration: ActiveRegistration)
        (isReadOnly: bool)
        =
        result {
            let startState =
                { state with
                    Committed = { state.Committed with Manager = mgr }
                    Registration = Some registration
                }

            let! midState, result = runStatement limits startState txn stmt

            if isReadOnly then
                return state, result
            else
                let toCommit = midState.Pending |> Option.defaultValue txn
                let! committed = ExecState.commitTransaction toCommit midState
                return ExecState.ofCommitted committed, result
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

    /// 1文を実行する。
    /// transaction 中ならその中で、そうでなければ暗黙 transaction で実行する。
    /// 読み取り専用 transaction では書き込みを拒否する。
    /// 暗黙 transaction の snapshot 登録は文の実行中だけ存在する
    /// （登録はロックの内側で作り、成功・失敗・例外のいずれでも外す）。
    let executeStatementWithLimits (limits: ResultLimits) (state: ExecState) (stmt: Statement) =
        match state.Active with
        | Some activeTxn ->
            if state.Txn.ReadOnly && not (isReadOnlyStatement stmt) then
                DbError.create ErrorKind.SyntaxError "読み取り専用の transaction では書き込みできません。COMMIT または ROLLBACK してから実行してください"
                |> err
            else
                let running = state.Pending |> Option.defaultValue activeTxn
                runStatement limits state running stmt
        | None ->
            let mgr, txn = TransactionManager.beginTxn state.Manager
            let isReadOnly = isReadOnlyStatement stmt

            let isDdl =
                match stmt with
                | Statement.CreateTable _
                | Statement.DropTable _
                | Statement.CreateIndex _
                | Statement.DropIndex _
                | Statement.AlterIndex _
                | Statement.AlterTable _
                | Statement.Analyze _ -> true
                | _ -> false

            let run () =
                match state.Registration with
                | Some registration -> executeStatementRun limits state txn stmt mgr registration isReadOnly
                | None ->
                    let registration =
                        state.Store.Runtime.Register(state.Root, txn.Snapshot.SeqNo, ActiveRegistrationKind.Statement)

                    try
                        executeStatementRun limits state txn stmt mgr registration isReadOnly
                    finally
                        state.Store.Runtime.Unregister registration

            if isDdl || isReadOnly then
                run ()
            else
                state.Store.Runtime.WithShared run

    /// 接続の transaction を commit し、接続ローカルを確定状態へ進める。
    let executeCommit (state: ExecState) =
        match state.Active with
        | None -> ret state
        | Some activeTxn ->
            let txn = state.Pending |> Option.defaultValue activeTxn

            ExecState.commitTransaction txn state
            |> Result.map (fun committed ->
                state.ActiveRegistration |> Option.iter state.Store.Runtime.Unregister
                ExecState.ofCommitted committed)

    /// 接続の transaction を abort し、接続ローカルを確定状態へ戻す。
    let executeRollback (state: ExecState) =
        match state.Active with
        | None -> state
        | Some txn ->
            let mgr = TransactionManager.abort txn state.Manager
            state.ActiveRegistration |> Option.iter state.Store.Runtime.Unregister
            ExecState.ofCommitted { state.Committed with Manager = mgr }
