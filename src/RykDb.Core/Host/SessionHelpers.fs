// ===========================================================================
// SessionHelpers — 接続状態の読み書き・予算・パラメータ検証・解析キャッシュ・純粋ヘルパー。
// 依存: SessionTypes / SessionOptions / DatabaseHost / DbError / Engine / Parser / StatementResult / Transaction / ValueCodec
// ===========================================================================

namespace RykDb.Core

module internal SessionHelpers =
    /// 解析結果キャッシュの上限（超えたら最古の1件を追い出す）。
    [<Literal>]
    let private ParseCacheCapacity = 512

    /// `SessionOptions` から実行用の上限を作る。
    let private limitsOfOptions (options: SessionOptions) : ResultLimits =
        {
            MaxRows =
                if options.MaxResultRows < 0L then
                    System.Int64.MaxValue
                else
                    options.MaxResultRows
            MaxBytes =
                if options.MaxResultBytes < 0L then
                    System.Int64.MaxValue
                else
                    options.MaxResultBytes
            Budget =
                {
                    Work = options.WorkMemBytes
                    Sort = options.SortBufferBytes
                    Directory = options.SpillDirectory
                    Scope = None
                }
            Decorrelate = options.Decorrelate
            Cancel = options.Cancel
            Progress = options.OnAnalyzeProgress
        }

    /// 接続の実行状態を作る。
    let create (host: DatabaseHost) (options: SessionOptions) (ownsHost: bool) : SessionRuntime =
        let limits = limitsOfOptions options

        {
            Host = host
            Options = options
            OwnsHost = ownsHost
            StateGate = obj ()
            WriteGate = obj ()
            ParseCache = System.Collections.Generic.Dictionary<obj, ParseCacheEntry>()
            SelectPlanCache =
                System.Collections.Concurrent.ConcurrentDictionary<obj, CachedSelectPlan> HashIdentity.Reference
            Limits = limits
            InitialBudget =
                {
                    RowsLeft = limits.MaxRows
                    BytesLeft = limits.MaxBytes
                }
            Local = LocalSession.Open TxnState.None
            Readers = 0
            AutoAnalyzeRunning = 0
        }

    /// 閉じたセッションに対するエラーを作る。
    let closedError () =
        DbError.internalError "Sessionは閉じられています"

    /// 接続がtransaction中か。
    let inTransaction (runtime: SessionRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Local with
            | LocalSession.Closed -> false
            | LocalSession.Open state -> TxnState.inTransaction state)

    /// Close済みか。
    let isClosed (runtime: SessionRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Local with
            | LocalSession.Closed -> true
            | LocalSession.Open _ -> false)

    /// WriteGate内で現在の接続状態を読む。
    /// Closedならエラー。
    let currentLocal (runtime: SessionRuntime) =
        match lock runtime.StateGate (fun () -> runtime.Local) with
        | LocalSession.Closed -> closedError () |> err
        | LocalSession.Open state -> ret state

    /// 接続ローカルのtransaction状態を更新する。
    let setLocalTxn (runtime: SessionRuntime) (next: TxnState) =
        lock runtime.StateGate (fun () -> runtime.Local <- LocalSession.Open next)

    /// 実行結果の行数とバイト数を予算から差し引く。
    let consumeBudget (result: StatementResult) (budget: ResultBudget) =
        if Array.isEmpty result.Columns then
            budget
        else
            let rows = int64 result.Rows.Length
            let bytes = result.Rows |> Array.sumBy (ValueCodec.managedRowBytes >> int64)

            {
                RowsLeft = max 0L (budget.RowsLeft - rows)
                BytesLeft = max 0L (budget.BytesLeft - bytes)
            }

    /// バッチの結果を1つの結果へまとめる。
    let summarize (results: StatementResult list) =
        let selects = results |> List.filter (fun r -> not (Array.isEmpty r.Columns))

        match selects with
        | [ s ] -> s
        | _ -> StatementResult.affected (results |> List.sumBy _.RowsAffected)

    /// パラメータ配列を先頭から検査する。
    [<TailCall>]
    let rec private validateParameter (parameters: SqlValue array) (i: int) =
        if i >= parameters.Length then
            OkUnit
        else
            match parameters.[i] with
            | SqlValue.Unloaded -> DbError.typeError "パラメータにSqlValue.Unloadedは指定できません" |> err
            | SqlValue.Text s when isNull s -> DbError.typeError "パラメータのTEXTにnullは指定できません" |> err
            | SqlValue.Blob b when isNull b -> DbError.typeError "パラメータのBLOBにnull配列は指定できません" |> err
            | _ -> validateParameter parameters (i + 1)

    /// パラメータに `SqlValue.Unloaded`（内部専用の未復号マーカー）が含まれていないか検査する。
    /// 呼び出し側が誤って内部値を持ち込むと、行のマスク漏れと同じ事故になるため拒否する。
    /// `Blob` の配列は呼び出し側と共有しない（`Row.copyRow` で複製する）。
    let validateParameters (parameters: SqlValue array) =
        if isNull parameters then
            DbError.typeError "parametersにnullは指定できません" |> err
        elif parameters.Length = 0 then
            OkUnit
        else
            validateParameter parameters 0

    /// SQLを解析する。
    /// 解析結果は接続内の上限付きLRUキャッシュから再利用する。
    /// キャッシュするのはASTだけで、計画は毎回現在のカタログ・統計から組み立てる。
    let private parseCached (runtime: SessionRuntime) (key: obj) (parse: unit -> Result<Statement list, DbError>) =
        lock runtime.StateGate (fun () ->
            result {
                match runtime.ParseCache.TryGetValue key with
                | true, entry ->
                    entry.LastUsed <- System.Diagnostics.Stopwatch.GetTimestamp()
                    return entry.Statements
                | false, _ ->
                    let! statements = parse ()

                    if runtime.ParseCache.Count >= ParseCacheCapacity then
                        let victim = runtime.ParseCache |> Seq.minBy (fun kv -> kv.Value.LastUsed)
                        runtime.ParseCache.Remove victim.Key |> ignore

                    runtime.ParseCache.[key] <-
                        ParseCacheEntry(statements, System.Diagnostics.Stopwatch.GetTimestamp())

                    return statements
            })

    /// 位置パラメータ付きSQLを解析する。
    /// 同じSQL・同じ値なら解析結果を再利用する。
    let parseStatementsFor (parameters: SqlValue array) (sql: string) (runtime: SessionRuntime) =
        if parameters.Length = 0 then
            parseCached runtime (box sql) (fun () -> Parser.parseStatementsWith [||] sql)
        else
            let key = ParameterizedParseKey(sql, parameters) :> obj
            parseCached runtime key (fun () -> Parser.parseStatementsWith parameters sql)

    [<TailCall>]
    let rec private validateNamedParameter =
        function
        | [] -> OkUnit
        | (_, SqlValue.Unloaded) :: _ -> DbError.typeError "パラメータにSqlValue.Unloadedは指定できません" |> err
        | (_, SqlValue.Text s) :: _ when isNull s -> DbError.typeError "パラメータのTEXTにnullは指定できません" |> err
        | (_, SqlValue.Blob b) :: _ when isNull b -> DbError.typeError "パラメータのBLOBにnull配列は指定できません" |> err
        | _ :: rest -> validateNamedParameter rest

    /// 名前付きパラメータを検査し、Blobの配列を呼び出し側と切り離す。
    let prepareNamedParameters (named: Map<string, SqlValue>) =
        result {
            if obj.ReferenceEquals(named, null) then
                return! DbError.typeError "parametersにnullは指定できません" |> err
            else
                do! validateNamedParameter (Map.toList named)

                if Map.isEmpty named then
                    return named
                else
                    return Map.map (fun _ value -> SqlValue.copyValue value) named
        }

    /// 名前付きパラメータSQLを解析する。
    /// 同じSQL・同じ値なら解析結果を再利用する。
    let parseStatementsForNamed (named: Map<string, SqlValue>) (sql: string) (runtime: SessionRuntime) =
        let key = NamedParseKey(sql, named) :> obj
        parseCached runtime key (fun () -> Parser.parseStatementsWithNamed [||] named sql)

    /// 上限から実行用の制限を作る。
    /// 残予算を反映する。
    let limitsOfBudget (limits: ResultLimits) (budget: ResultBudget) =
        {
            MaxRows = max 0L budget.RowsLeft
            MaxBytes = max 0L budget.BytesLeft
            Budget = limits.Budget
            Decorrelate = limits.Decorrelate
            Cancel = limits.Cancel
            Progress = limits.Progress
        }

    /// 呼び出し単位のキャンセルトークンを反映した実行用制限。
    /// トークンが有効なら `SessionOptions.Cancel` より優先する。
    let limitsWithCancel (cancel: System.Threading.CancellationToken) (runtime: SessionRuntime) =
        if cancel.CanBeCanceled then
            { runtime.Limits with Cancel = cancel }
        else
            runtime.Limits

    /// COMMITの結果を接続ローカルの状態遷移へ変換する。
    let commitOutcome (setState: TxnState -> unit) (result: StatementResult) =
        function
        | CommitOutcome.Committed next -> ret (next, result)
        | CommitOutcome.CommittedUnsynced(next, e)
        | CommitOutcome.RolledBack(next, e) ->
            setState next
            err e

    /// COMMITの結果を接続状態へ反映する。
    let applyCommitOutcome (runtime: SessionRuntime) =
        function
        | CommitOutcome.Committed next ->
            setLocalTxn runtime next
            OkUnit
        | CommitOutcome.CommittedUnsynced(next, e)
        | CommitOutcome.RolledBack(next, e) ->
            setLocalTxn runtime next
            err e

    /// セーブポイント操作を接続ローカルのtransactionへ適用する。
    let runSavepoint (state: TxnState) (op: Transaction -> Result<Transaction, DbError>) =
        result {
            if state.ReadOnly then
                return! DbError.create ErrorKind.SyntaxError "読み取り専用transactionではセーブポイントを使えません" |> err
            else
                match TxnState.currentTxn state with
                | Some txn ->
                    let! next = op txn
                    return { state with Pending = Some next }, StatementResult.Empty
                | None -> return! DbError.create ErrorKind.SyntaxError "transactionの外ではセーブポイントを使えません" |> err
        }

    /// 書き込み先のデータを読む文か。
    let isDmlStatement =
        function
        | Statement.Insert _
        | Statement.Update _
        | Statement.Delete _ -> true
        | _ -> false

    /// 排他が必要なDDLか。
    let isDdlStatement =
        function
        | Statement.CreateTable _
        | Statement.DropTable _
        | Statement.CreateIndex _
        | Statement.DropIndex _
        | Statement.AlterIndex _
        | Statement.AlterTable _ -> true
        | _ -> false

    /// 競合再試行の待機（指数backoff: 1, 2, 4, 8, 16ミリ秒で上限）。
    /// 高頻度の競合でThread.YieldのspinがCPUを食うのを防ぐ。
    let backoffForRetry (attempt: int) =
        let shift = min (max attempt 0) 4
        System.Threading.Thread.Sleep(1 <<< shift)

    /// snapshot age の上限を超えているか。
    let snapshotAgeExceeded (state: TxnState) (runtime: SessionRuntime) =
        if runtime.Options.MaxSnapshotAge < 0L then
            false
        else
            match state.Active with
            | Some txn ->
                let age = runtime.Host.Committed.Manager.LastCommitSeqNo - txn.Snapshot.SeqNo
                age > uint64 runtime.Options.MaxSnapshotAge
            | None -> false

    /// 実行前後のtransaction状態から遷移を判定する。
    let transactionChange (wasInTransaction: bool) (nowInTransaction: bool) =
        match wasInTransaction, nowInTransaction with
        | false, true -> SessionTransactionChange.Started
        | true, false -> SessionTransactionChange.Ended
        | _ -> SessionTransactionChange.NoChange

    /// 統計が古くなったテーブル（無ければNone）。
    /// 変更行数が下限以上で、行数の20%以上が変わったものを変更行数の多い順に選ぶ。
    let staleTableOfAutoAnalyze (catalog: Catalog) (runtime: SessionRuntime) =
        let minChanges = runtime.Options.AutoAnalyzeMinChanges

        if minChanges <= 0L then
            None
        else
            catalog.Stats
            |> List.filter (fun s -> s.Changes >= minChanges && (s.RowCount <= 0L || s.Changes * 5L >= s.RowCount))
            |> List.sortByDescending _.Changes
            |> List.tryHead
            |> Option.map _.Table

    /// SELECT / EXPLAIN / SHOW / DESCRIBEだけのバッチか。
    let isReadOnlyBatch =
        List.forall (function
            | Statement.Select _
            | Statement.Explain _ -> true
            | Statement.ExplainAnalyze _ -> true
            | Statement.ShowTables
            | Statement.ShowIndexes _
            | Statement.Describe _
            | Statement.ShowCreateTable _
            | Statement.ShowStatus -> true
            | _ -> false)

    /// fsync失敗後でも受け付ける文（transactionを閉じるROLLBACKだけ）。
    /// ROLLBACKはWALを書かないので、失敗状態でも安全に通せる。
    let isClosingStatement =
        function
        | Statement.Rollback -> true
        | _ -> false

    /// rollbackとhost closeの結果を最初のエラーだけ返す。
    let closeOutcome (rollback: Result<unit, DbError>) (closeResult: Result<unit, DbError>) =
        match rollback, closeResult with
        | Ok(), Ok() -> OkUnit
        | Ok(), Error e
        | Error e, _ -> err e

    /// Close時に接続状態をClosedへ遷移させ、旧状態を返す（二重CloseはNone）。
    let captureForClose (runtime: SessionRuntime) =
        lock runtime.StateGate (fun () ->
            match runtime.Local with
            | LocalSession.Closed -> None
            | LocalSession.Open state ->
                runtime.Local <- LocalSession.Closed
                Some state)

    /// 実行中の読み取りが終わるまで待つ。
    let drainReaders (runtime: SessionRuntime) =
        lock runtime.StateGate (fun () ->
            while runtime.Readers > 0 do
                System.Threading.Monitor.Wait runtime.StateGate |> ignore)
