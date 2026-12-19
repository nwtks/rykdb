// ===========================================================================
// Session — 公開エントリポイント。
// ライブラリ利用者・CLI・TCPサーバはこの層だけを見る。
//
// * committed stateは `DatabaseHost`（internal）が隠し、
//   Sessionは接続ローカルのtransactionだけを持つ。
// * SELECTのみのExecuteは並行実行でき、書き込み・transaction操作・Closeは直列化される。
//   明示transactionの中のSELECT / DMLも、ホストの書き込みgateを取らずに実行できる。
//   読み取りは入口で状態とスナップショット（ファイルpin）を同じ短いロック区間で取る。
// * Closeは実行中の読み取りが終わるのを待つ。1つのSessionは1つの論理接続。
// * Executeは複数文を順に実行し、途中で失敗してもそれ以前に成功した文の状態は失わない。
// 依存: DatabaseHost / DbError / DurabilityProfile / Engine / ExecState / LoadedRow / MemoryBudget / Memtable / Op / Parser / PublishedState / Snapshot / SpillRun / SqlValue / StatementResult / StorageEngineOpenOptions / Transaction / TransactionManager / TxnState / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// Sessionの結果上限と作業メモリ。
[<NoEquality; NoComparison>]
type SessionOptions =
    {
        /// 1回のExecuteで保持するSELECT行数の上限。
        /// `-1` で無制限（`-2` 以下はエラー）。
        MaxResultRows: int64
        /// 1回のExecuteで保持するSELECT行のメモリ概算上限。
        /// `-1` で無制限（`-2` 以下はエラー）。
        MaxResultBytes: int64
        /// JOIN / DISTINCT / GROUP BY / INが作業用に保持してよいメモリの概算上限（バイト）。
        /// 超えた分は一時ファイルへ退避する。`-1` で無制限（`-2` 以下はエラー）。
        WorkMemBytes: int64
        /// ORDER BYの受け皿（メモリ内で整列する上限）。
        /// 超えた分は一時ファイルのrunへ退避する。`-1` で無制限（`-2` 以下はエラー）。
        SortBufferBytes: int64
        /// 一時ファイルの置き場所（`None` はOSの一時ディレクトリ）。
        SpillDirectory: string option
        /// 相関サブクエリのdecorrelationを有効にする（診断・A/B用。既定はtrue）。
        Decorrelate: bool
        /// 実行中の文をキャンセルするトークン
        /// （SELECT・EXPLAIN ANALYZE・UPDATE / DELETEの候補走査・ANALYZEが対象）。
        /// `CancellationTokenSource.CancelAfter` と組み合わせるとタイムアウトになる。
        Cancel: System.Threading.CancellationToken
        /// ANALYZEの進捗（処理名, 処理済み行数）。
        OnAnalyzeProgress: (string * int64 -> unit) option
        /// 統計が古くなったテーブルを自動でANALYZEする変更行数の下限。
        /// 0で無効。行数の20%以上が変わった場合だけ対象にする。
        /// 自動ANALYZEは`SAMPLE 10000`で行い、失敗しても文自体は成功のままにする。
        AutoAnalyzeMinChanges: int64
        /// 明示transactionのsnapshotが古くなってよいcommit数の上限。
        /// 超えたtransactionの次の文は `CapacityError` になる。
        /// `-1` で無制限（`-2` 以下はエラー）。
        MaxSnapshotAge: int64
        /// autocommit DMLが競合したときに文全体を再試行する回数。
        /// 0で再試行しない。
        MaxAutoRetries: int
        /// DDLが実行中の書き込みtransactionを待つ時間（ミリ秒。既定5000）。
        /// 0で待たずに`ConflictError`、`-1`で無制限に待つ。
        DdlWaitTimeoutMs: int64
        /// commitの永続化モード（既定はFull）。
        DurabilityMode: DurabilityMode
        /// グループコミットのリーダーがfsync前に待つ時間（マイクロ秒。既定0）。
        CommitBatchDelayMicros: int
        /// SSTableのデータブロック圧縮方式（既定はDeflate）。
        BlockCompression: BlockCompression
        /// ブロックキャッシュの上限バイト数（0で無効。既定16MiB）。
        BlockCacheBytes: int64
        /// クラッシュ時の永続化保証レベル（既定はProcessCrash）。
        DurabilityProfile: DurabilityProfile
        /// 上限超過時にmemtableを凍結してbackground flushを任せるか。
        BackgroundFlush: bool
        /// compaction workerの定期起床間隔（ミリ秒。0で無効）。
        CompactionIntervalMs: int
        /// compaction失敗時の指数的backoffの上限（ミリ秒）。
        CompactionMaxBackoffMs: int
        /// compaction出力の平均レート上限（バイト/秒。0で無制限）。
        CompactionBytesPerSecond: int64
        /// L0ファイル数がこの値以上なら書き込みを待つ（0で無効）。
        L0SlowdownThreshold: int
        /// L0ファイル数がこの値以上なら書き込みを拒否する（0で無効）。
        L0StopThreshold: int
        /// 凍結memtable数の上限（0で無効）。
        MaxFrozenCount: int
        /// 凍結memtableの合計バイト上限（0で無効）。
        MaxFrozenBytes: int64
        /// 並列compactionのworker数（1で単一worker）。
        CompactionWorkers: int
    }

    /// 既定値（結果100万行 / 256MiB、作業256MiB、ソート受け皿64MiB）。
    static member Default =
        {
            MaxResultRows = 1_000_000L
            MaxResultBytes = 256L * 1024L * 1024L
            WorkMemBytes = MemoryBudget.Default.Work
            SortBufferBytes = MemoryBudget.Default.Sort
            SpillDirectory = None
            Decorrelate = true
            Cancel = System.Threading.CancellationToken.None
            OnAnalyzeProgress = None
            AutoAnalyzeMinChanges = 1000L
            MaxSnapshotAge = -1L
            MaxAutoRetries = 5
            DdlWaitTimeoutMs = 5000L
            DurabilityMode = DurabilityMode.Full
            CommitBatchDelayMicros = 0
            BlockCompression = BlockCompression.Deflate
            BlockCacheBytes = 16L * 1024L * 1024L
            DurabilityProfile = DurabilityProfile.ProcessCrash
            BackgroundFlush = true
            CompactionIntervalMs = 1000
            CompactionMaxBackoffMs = 30000
            CompactionBytesPerSecond = 0L
            L0SlowdownThreshold = 0
            L0StopThreshold = 0
            MaxFrozenCount = 8
            MaxFrozenBytes = 256L * 1024L * 1024L
            CompactionWorkers = 1
        }

module internal SessionOptions =
    /// 上限値が有効か検査する（`-1` 未満はエラー）。
    let validate (options: SessionOptions) =
        if options.MaxResultRows < -1L then
            DbError.capacity "MaxResultRowsは -1（無制限）以上でなければなりません" |> err
        elif options.MaxResultBytes < -1L then
            DbError.capacity "MaxResultBytesは -1（無制限）以上でなければなりません" |> err
        elif options.WorkMemBytes < -1L then
            DbError.capacity "WorkMemBytesは -1（無制限）以上でなければなりません" |> err
        elif options.SortBufferBytes < -1L then
            DbError.capacity "SortBufferBytesは -1（無制限）以上でなければなりません" |> err
        elif options.AutoAnalyzeMinChanges < 0L then
            DbError.capacity "AutoAnalyzeMinChangesは0以上でなければなりません" |> err
        elif options.MaxSnapshotAge < -1L then
            DbError.capacity "MaxSnapshotAgeは -1（無制限）以上でなければなりません" |> err
        elif options.MaxAutoRetries < 0 then
            DbError.capacity "MaxAutoRetriesは0以上でなければなりません" |> err
        elif options.DdlWaitTimeoutMs < -1L then
            DbError.capacity "DdlWaitTimeoutMsは -1（無制限）以上でなければなりません" |> err
        elif options.CommitBatchDelayMicros < 0 then
            DbError.capacity "CommitBatchDelayMicrosは0以上でなければなりません" |> err
        elif options.BlockCacheBytes < 0L then
            DbError.capacity "BlockCacheBytesは0以上でなければなりません" |> err
        elif options.CompactionIntervalMs < 0 then
            DbError.capacity "CompactionIntervalMsは0以上でなければなりません" |> err
        elif options.CompactionMaxBackoffMs < 0 then
            DbError.capacity "CompactionMaxBackoffMsは0以上でなければなりません" |> err
        elif options.CompactionBytesPerSecond < 0L then
            DbError.capacity "CompactionBytesPerSecondは0以上でなければなりません" |> err
        elif options.L0SlowdownThreshold < 0 then
            DbError.capacity "L0SlowdownThresholdは0以上でなければなりません" |> err
        elif options.L0StopThreshold < 0 then
            DbError.capacity "L0StopThresholdは0以上でなければなりません" |> err
        elif options.MaxFrozenCount < 0 then
            DbError.capacity "MaxFrozenCountは0以上でなければなりません" |> err
        elif options.MaxFrozenBytes < 0L then
            DbError.capacity "MaxFrozenBytesは0以上でなければなりません" |> err
        elif options.CompactionWorkers < 1 then
            DbError.capacity "CompactionWorkersは1以上でなければなりません" |> err
        elif
            match options.DurabilityProfile with
            | DurabilityProfile.PowerLoss sync -> not sync.SupportsDirectorySync
            | DurabilityProfile.ProcessCrash -> false
        then
            DbError.typeError "DurabilityProfile.PowerLossにはディレクトリ同期対応のバックエンドが必要です" |> err
        else
            ret ()

    /// SessionOptionsからStorageEngineの起動設定を作る。
    let engineOptionsOf (options: SessionOptions) =
        { StorageEngineOpenOptions.Default with
            Compression = options.BlockCompression
            BlockCacheBytes = options.BlockCacheBytes
            SyncBackend = DurabilityProfile.syncOf options.DurabilityProfile
            BackgroundFlush = options.BackgroundFlush
            CompactionIntervalMs = options.CompactionIntervalMs
            CompactionMaxBackoffMs = options.CompactionMaxBackoffMs
            CompactionBytesPerSecond = options.CompactionBytesPerSecond
            L0SlowdownThreshold = options.L0SlowdownThreshold
            L0StopThreshold = options.L0StopThreshold
            MaxFrozenCount = options.MaxFrozenCount
            MaxFrozenBytes = options.MaxFrozenBytes
            CompactionWorkers = options.CompactionWorkers
        }

/// `RowReader` の読み取り状態。
/// <remarks>
/// 「読んでいる / 読み終えた / 閉じた」を1つの値で表す。
/// `Reading` だけが走査とsnapshotを保持している（他2状態は解放済み）。
/// </remarks>
[<NoEquality; NoComparison>]
type private RowReaderState =
    /// 読み取り中。
    | Reading of Op
    /// 読み取りを終えた（リソースは解放済み）。
    | Exhausted
    /// `Dispose` / 読み取りエラーでリソースを解放した。
    | Closed

/// SELECT結果を1行ずつ読むリーダー。
/// <remarks>
/// `Session.TryOpenReader` が返す。
/// 読み終わるか `Dispose` するまでsnapshotと走査リソースを保持する。
/// 1つのインスタンスを複数スレッドから同時に使ってはならない。
/// </remarks>
type RowReader internal (columns: string array, op: Op, release: unit -> unit) =
    /// リーダーの状態（Reading / Exhausted / Closed）。
    let mutable state = Reading op

    /// リソースを解放して次の状態にする。
    /// `Reading` 以外（既に解放済み）なら何もしないので、
    /// `release` は1回しか呼ばれない。
    let releaseTo (next: RowReaderState) =
        match state with
        | Reading _ ->
            state <- next
            release ()
        | Exhausted
        | Closed -> ()

    /// 列名。
    member _.Columns = columns

    /// 次の行を読む。
    /// 終端では `Ok None` を返し、リソースを自動で解放する。
    /// 明示的に `Dispose` した後に呼ぶとエラーになる。
    member _.TryRead() =
        match state with
        | Exhausted -> ret None
        | Closed -> err (DbError.internalError "RowReaderは閉じられています")
        | Reading current ->
            match Op.next current with
            | OpStep.OpError e ->
                releaseTo Closed
                err e
            | OpStep.OpDone ->
                releaseTo Exhausted
                ret None
            | OpStep.OpRow(row, nxt) ->
                match LoadedRow.create (SqlValue.copyRow row) with
                | Error e ->
                    releaseTo Closed
                    err e
                | Ok loaded ->
                    state <- Reading nxt
                    ret (Some loaded)

    /// ファイナライザ（リソースを解放する）。
    override _.Finalize() =
        try
            releaseTo Closed
        with _ ->
            ()

    interface System.IDisposable with
        /// リソースを解放し、ファイナライザを抑制する。
        member this.Dispose() =
            releaseTo Closed
            System.GC.SuppressFinalize this

type private ResultBudget = { RowsLeft: int64; BytesLeft: int64 }

/// `Execute` の前後でtransactionの状態がどう変わったか。
/// <remarks>
/// `Execute` の内部でtransactionの遷移を判定するために使う
/// （公開APIには出さない）。
/// </remarks>
[<RequireQualifiedAccess>]
type private SessionTransactionChange =
    /// transactionの状態は変わっていない。
    | NoChange
    /// この実行でtransactionが始まった。
    | Started
    /// この実行でtransactionが終わった（COMMIT / ROLLBACK）。
    | Ended

/// `Session` の接続ローカル状態。
/// <remarks>
/// `Closed` は終端で、以後の操作はすべてエラーになる。
/// 「閉じたか」と `TxnState` を別々に持つと、閉じた後も `local` を読めてしまう。
/// 実行中の読み取り数（`readers`）はカウンタなので `Session` 側で別に持つ。
/// </remarks>
[<RequireQualifiedAccess>]
type private LocalSession =
    | Open of TxnState
    | Closed

/// データベースへのセッション（1接続）。
/// <remarks>
/// 実際のコミット状態（Store / Catalog / Manager）は `DatabaseHost` が共有し、
/// ここには接続だけが持つtransactionを置く。
/// SELECTのみの `Execute` は複数スレッドから並行実行できる。
/// 書き込み・transaction操作・`Close` は接続内で直列化される。
/// 実行中のtransactionがある間も接続内では直列化されるが、
/// SELECT / DMLはホストの書き込みgateを取らない
/// （read-your-writesは接続ローカルの `Pending` で保つ）。
/// </remarks>
type Session private (host: DatabaseHost, options: SessionOptions, ownsHost: bool) =
    /// 接続ローカル（`local` / `readers`）を保護する短いロック。
    /// 読み取りは入口と出口でしか取らないので、実行中の書き込みに待たされない。
    let stateGate = obj ()

    /// 書き込み・transaction操作・Closeを接続内で直列化するロック。
    let writeGate = obj ()

    /// 接続だけが持つ状態（Open / Closed、実行中のtransaction）。
    let mutable local = LocalSession.Open TxnState.None

    /// パラメータなしSQLの解析結果キャッシュ（計画は毎回組み立てる）。
    /// ASTはスキーマに依存しないので、DDLの後も安全に再利用できる。
    let parseCache = System.Collections.Generic.Dictionary<string, Statement list>()

    /// 解析結果キャッシュの上限（超えたら全消し）。
    let parseCacheCapacity = 128

    /// 単純なSELECTの計画キャッシュ。
    /// 対象はサブクエリ・派生テーブル・集合演算を含まないSELECTだけで、
    /// カタログ参照が変わると無効になる（DDL・統計更新・書き込みのcommitで入れ替わる）。
    /// キーは解析キャッシュが返す `Statement` の参照。
    let selectPlanCache =
        System.Collections.Concurrent.ConcurrentDictionary<obj, Engine.CachedSelectPlan> HashIdentity.Reference

    /// 実行中の読み取り数（Closeは0になるまで待つ）。
    let mutable readers = 0

    /// 自動ANALYZEの実行中フラグ（同じ接続の複数スレッドで二重に走らせない）。
    let mutable autoAnalyzeRunning = 0

    /// `SessionOptions` を実行用の上限へ変換したもの。
    let limits =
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

    /// 1文ごとの結果上限（行・バイト）。
    let initialBudget =
        {
            RowsLeft = limits.MaxRows
            BytesLeft = limits.MaxBytes
        }

    /// 上限から実行用の制限を作る（残予算を反映する）。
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
    let limitsWithCancel (cancel: System.Threading.CancellationToken) =
        if cancel.CanBeCanceled then
            { limits with Cancel = cancel }
        else
            limits

    /// 閉じたセッションに対するエラーを作る。
    let closedError () =
        DbError.internalError "Sessionは閉じられています"

    /// 接続がtransaction中か。
    let inTransaction () =
        lock stateGate (fun () ->
            match local with
            | LocalSession.Closed -> false
            | LocalSession.Open state -> TxnState.inTransaction state)

    /// Close済みか。
    let isClosed () =
        lock stateGate (fun () ->
            match local with
            | LocalSession.Closed -> true
            | LocalSession.Open _ -> false)

    /// writeGate内で現在の接続状態を読む（Closedならエラー）。
    let currentLocal () =
        match lock stateGate (fun () -> local) with
        | LocalSession.Closed -> err (closedError ())
        | LocalSession.Open state -> ret state

    /// 接続ローカルのtransaction状態を更新する。
    let setLocalTxn (next: TxnState) =
        lock stateGate (fun () -> local <- LocalSession.Open next)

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
    let rec validateParameter (parameters: SqlValue array) (i: int) =
        if i >= parameters.Length then
            ret ()
        else
            match parameters.[i] with
            | SqlValue.Unloaded -> err (DbError.typeError "パラメータにSqlValue.Unloadedは指定できません")
            | SqlValue.Text s when isNull s -> err (DbError.typeError "パラメータのTEXTにnullは指定できません")
            | SqlValue.Blob b when isNull b -> err (DbError.typeError "パラメータのBLOBにnull配列は指定できません")
            | _ -> validateParameter parameters (i + 1)

    /// パラメータに `SqlValue.Unloaded`（内部専用の未復号マーカー）が含まれていないか検査する。
    /// 呼び出し側が誤って内部値を持ち込むと、行のマスク漏れと同じ事故になるため拒否する。
    /// `Blob` の配列は呼び出し側と共有しない（`SqlValue.copyRow` で複製する）。
    let validateParameters (parameters: SqlValue array) =
        if isNull parameters then
            err (DbError.typeError "parametersにnullは指定できません")
        else
            validateParameter parameters 0

    /// SQLを解析する（パラメータなしのときは接続内でキャッシュする）。
    /// キャッシュするのはASTだけで、計画は毎回現在のカタログ・統計から組み立てる。
    let parseStatementsFor (parameters: SqlValue array) (sql: string) =
        if parameters.Length = 0 then
            lock stateGate (fun () ->
                match parseCache.TryGetValue sql with
                | true, statements -> ret statements
                | false, _ ->
                    Parser.parseStatements sql
                    >>= fun statements ->
                        if parseCache.Count >= parseCacheCapacity then
                            parseCache.Clear()

                        parseCache.[sql] <- statements
                        ret statements)
        else
            Parser.parseStatementsWith parameters sql

    /// 読み取りの入口。
    /// closedならエラー、transaction中ならNone（接続内で直列化する経路へ）。
    /// スナップショット取得とreadersの加算を同じロック区間で行う
    /// （間にcommit + flush + compactionが入ると、古いsnapshotに必要な版が消え得るため）。
    let tryEnterRead () =
        lock stateGate (fun () ->
            match local with
            | LocalSession.Closed -> err (closedError ())
            | LocalSession.Open state when TxnState.inTransaction state -> ret None
            | LocalSession.Open _ ->
                host.AcquireReadSnapshotWith()
                >>= fun (readState, registration, lease) ->
                    readers <- readers + 1
                    ret (Some(readState, registration, lease)))

    /// 読み取りの出口。
    /// leaseを返してreadersを減らす。
    let exitRead (lease: System.IDisposable) =
        lease.Dispose()

        lock stateGate (fun () ->
            readers <- readers - 1

            if readers = 0 then
                System.Threading.Monitor.PulseAll stateGate)

    /// RowReaderのリソースを解放する。
    let readerRelease (stream: SelectStream) (lease: System.IDisposable) =
        try
            stream.Cleanup()
        finally
            exitRead lease

    /// 捕捉したスナップショットに対してSELECTを開き、RowReaderを作る。
    let openReaderOnSnapshot (limits: ResultLimits) (stmt: SelectStatement) =
        match tryEnterRead () with
        | Ok None -> ret None
        | Ok(Some(readState, registration, lease)) ->
            let opened =
                protect (fun () ->
                    Engine.openSelect
                        limits.Budget
                        limits.Cancel
                        limits.Decorrelate
                        stmt
                        (Some registration)
                        (ExecState.ofCommitted readState))
                >>= id

            match opened with
            | Error e ->
                exitRead lease
                err e
            | Ok stream -> ret (Some(new RowReader(stream.Columns, stream.Op, fun () -> readerRelease stream lease)))
        | Error e -> err e

    /// ゲート・解析・スナップショット取得をまとめる。
    let tryOpenReader (baseLimits: ResultLimits) (sql: string) (parameters: SqlValue array) =
        if isClosed () then
            err (closedError ())
        else
            match host.DurabilityFailure with
            | Some e -> err e
            | None ->
                validateParameters parameters
                >>= fun () ->
                    let parameters = SqlValue.copyRow parameters

                    match parseStatementsFor parameters sql with
                    | Ok [ Statement.Select stmt ] -> openReaderOnSnapshot baseLimits stmt
                    | Ok _ -> ret None
                    | Error e -> err e

    /// COMMITの結果を接続ローカルの状態遷移へ変換する。
    let commitOutcome (setState: TxnState -> unit) (result: StatementResult) =
        function
        | CommitOutcome.Committed next -> ret (next, result)
        | CommitOutcome.CommittedUnsynced(next, e)
        | CommitOutcome.RolledBack(next, e) ->
            setState next
            err e

    /// セーブポイント操作を接続ローカルのtransactionへ適用する。
    let runSavepoint (state: TxnState) (op: Transaction -> Result<Transaction, DbError>) =
        if state.ReadOnly then
            DbError.create ErrorKind.SyntaxError "読み取り専用transactionではセーブポイントを使えません" |> err
        else
            match TxnState.currentTxn state with
            | Some txn ->
                op txn
                |> Result.map (fun next -> { state with Pending = Some next }, StatementResult.Empty)
            | None -> DbError.create ErrorKind.SyntaxError "transactionの外ではセーブポイントを使えません" |> err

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

    [<TailCall>]
    let rec attemptAutoCommitDml
        (setState: TxnState -> unit)
        (stmt: Statement)
        (limits: ResultLimits)
        (cache: System.Collections.Concurrent.ConcurrentDictionary<obj, Engine.CachedSelectPlan> option)
        (current: TxnState)
        (attempts: int)
        =
        match host.BeginImplicit current with
        | Error e when e.Kind = ErrorKind.ConflictError && attempts < options.MaxAutoRetries ->
            backoffForRetry attempts
            attemptAutoCommitDml setState stmt limits cache current (attempts + 1)
        | Error e -> err e
        | Ok local ->
            match host.ExecuteLocalWithPlanCache local limits stmt cache with
            | Error e ->
                host.Rollback local |> ignore
                err e
            | Ok(local2, result) ->
                match host.Commit local2 with
                | Error e ->
                    host.Rollback local2 |> ignore
                    err e
                | Ok(outcome, _) ->
                    match outcome with
                    | CommitOutcome.Committed next -> ret (next, result)
                    | CommitOutcome.CommittedUnsynced(next, e) ->
                        setState next
                        err e
                    | CommitOutcome.RolledBack(next, e) ->
                        setState next

                        if e.Kind = ErrorKind.ConflictError && attempts < options.MaxAutoRetries then
                            backoffForRetry attempts
                            attemptAutoCommitDml setState stmt limits cache next (attempts + 1)
                        else
                            err e

    /// autocommit DMLを暗黙transactionで実行し、競合時は文全体を再試行する。
    /// 文の実行はホストの `writeGate` を取らず、BEGINとCOMMITだけが短くgateを取る。
    let executeAutoCommitDml
        (baseLimits: ResultLimits)
        (setState: TxnState -> unit)
        (usePlanCache: bool)
        (budget: ResultBudget)
        (state: TxnState)
        (stmt: Statement)
        =
        let limits = limitsOfBudget baseLimits budget
        let cache = if usePlanCache then Some selectPlanCache else None
        attemptAutoCommitDml setState stmt limits cache state 0

    /// 1文をホストへ振り分けて実行する。
    let executeExclusiveStatement
        (baseLimits: ResultLimits)
        (setState: TxnState -> unit)
        (usePlanCache: bool)
        (budget: ResultBudget)
        (state: TxnState)
        =
        function
        | Statement.Begin(readOnly, isolation) ->
            host.Begin(state, readOnly, isolation)
            |> Result.map (fun next -> next, StatementResult.Empty)
        | Statement.Commit ->
            host.Commit state
            >>= fun (outcome, result) -> commitOutcome setState result outcome
        | Statement.Rollback ->
            match host.Rollback state with
            | Ok result -> Ok result
            | Error e ->
                if state.ReadOnly then
                    setState TxnState.None

                err e
        | Statement.Savepoint name -> runSavepoint state (fun txn -> ret (Transaction.savepoint name txn))
        | Statement.RollbackTo name -> runSavepoint state (Transaction.rollbackTo name)
        | Statement.ReleaseSavepoint name -> runSavepoint state (Transaction.releaseSavepoint name)
        | Statement.Analyze(name, sample) when not (TxnState.inTransaction state) ->
            host.Analyze state (limitsOfBudget baseLimits budget) (name, sample)
        | stmt when not (TxnState.inTransaction state) && isDmlStatement stmt ->
            executeAutoCommitDml baseLimits setState usePlanCache budget state stmt
        | stmt when TxnState.inTransaction state ->
            host.ExecuteLocalWithPlanCache
                state
                (limitsOfBudget baseLimits budget)
                stmt
                (if usePlanCache then Some selectPlanCache else None)
        | stmt when isDdlStatement stmt ->
            host.ExecuteDdl state (limitsOfBudget baseLimits budget) stmt options.DdlWaitTimeoutMs
        | stmt -> host.ExecuteNonTransaction state (limitsOfBudget baseLimits budget) stmt

    /// snapshot age の上限を超えているか。
    let snapshotAgeExceeded (state: TxnState) =
        if options.MaxSnapshotAge < 0L then
            false
        else
            match state.Active with
            | Some txn ->
                let age = host.Committed.Manager.LastCommitSeqNo - txn.Snapshot.SeqNo
                age > uint64 options.MaxSnapshotAge
            | None -> false

    /// 接続内で文を1つずつ直列化して実行する（末尾再帰）。
    /// transaction中のSELECT / DMLはホストのwriteGateを取らず、
    /// 接続ローカルの `Pending` だけを更新する。
    /// ANALYZEは全表走査をホストのwriteGateの外で行う。
    /// BEGIN / COMMIT / ROLLBACKとtransaction外の他の文はホストのwriteGateを通る。
    [<TailCall>]
    let rec runExclusiveLoop
        (baseLimits: ResultLimits)
        (setState: TxnState -> unit)
        (usePlanCache: bool)
        (budget: ResultBudget)
        (acc: StatementResult list)
        (state: TxnState)
        =
        function
        | [] -> ret (List.rev acc)
        | stmt :: tail ->
            let isClosing =
                match stmt with
                | Statement.Commit
                | Statement.Rollback -> true
                | _ -> false

            if not isClosing && snapshotAgeExceeded state then
                DbError.capacity (
                    sprintf
                        "transactionのsnapshotが古すぎます（上限 %d commit）。ROLLBACKして新しいtransactionでやり直してください"
                        options.MaxSnapshotAge
                )
                |> err
            else
                match executeExclusiveStatement baseLimits setState usePlanCache budget state stmt with
                | Ok(next, result) ->
                    setState next

                    runExclusiveLoop
                        baseLimits
                        setState
                        usePlanCache
                        (consumeBudget result budget)
                        (result :: acc)
                        next
                        tail

                | Error e -> err e

    /// 実行前後のtransaction状態から遷移を判定する。
    let transactionChange (wasInTransaction: bool) (nowInTransaction: bool) =
        match wasInTransaction, nowInTransaction with
        | false, true -> SessionTransactionChange.Started
        | true, false -> SessionTransactionChange.Ended
        | _ -> SessionTransactionChange.NoChange

    /// 統計が古くなったテーブル（無ければNone）。
    /// 変更行数が下限以上で、行数の20%以上が変わったものを変更行数の多い順に選ぶ。
    let staleTableOfAutoAnalyze (catalog: Catalog) =
        let minChanges = options.AutoAnalyzeMinChanges

        if minChanges <= 0L then
            None
        else
            catalog.Stats
            |> List.filter (fun s -> s.Changes >= minChanges && (s.RowCount <= 0L || s.Changes * 5L >= s.RowCount))
            |> List.sortByDescending (fun s -> s.Changes)
            |> List.tryHead
            |> Option.map _.Table

    /// 統計が古ければ1テーブルだけ自動ANALYZEする（best effort）。
    /// 失敗しても元の文の結果は変えない（次回以降に再試行する）。
    /// <remarks>
    /// `DbError` だけでなく例外（`OnAnalyzeProgress` のコールバックなど）も握る。
    /// 例外を呼び出し側へ伝えると、COMMIT済みの文の結果が
    /// `executeStatements` の変換で `InternalError` に変わってしまう。
    /// 接続ローカル（`TxnState`）は書き換えない。
    /// transaction外の状態は常に `TxnState.None`（`StatsDeltas` は空）で、
    /// 統計の更新はホストの確定状態にだけ載る。
    /// ここでANALYZE開始時に捕捉した状態を書き戻すと、
    /// 走査中に同じ接続で始まったBEGINやCOMMIT、Closeを上書きしてしまう
    /// （自動ANALYZEは `Session.writeGate` の外で走る）。
    /// </remarks>
    let autoAnalyzeIfNeeded (baseLimits: ResultLimits) =
        if System.Threading.Interlocked.CompareExchange(&autoAnalyzeRunning, 1, 0) = 0 then
            try
                protect (fun () ->
                    match currentLocal () with
                    | Ok state when not (TxnState.inTransaction state) ->
                        match staleTableOfAutoAnalyze host.Committed.Catalog with
                        | Some table ->
                            host.Analyze state (limitsOfBudget baseLimits initialBudget) (Some table, Some 10000)
                            |> ignore
                        | None -> ()
                    | _ -> ())
                |> ignore
            finally
                System.Threading.Interlocked.Exchange(&autoAnalyzeRunning, 0) |> ignore

    /// 接続内で文を直列化する経路。
    /// 文を1つずつ実行し、成功するたびに接続ローカルの状態を更新する。
    /// transaction中のSELECT / DMLはhostのwriteGateを取らない。
    /// WALのfsync待ちはhostがwriteGateの外で行う。
    let runExclusive (baseLimits: ResultLimits) (usePlanCache: bool) (statements: Statement list) =
        let executed =
            lock writeGate (fun () ->
                currentLocal ()
                >>= fun state ->
                    let wasInTransaction = TxnState.inTransaction state

                    runExclusiveLoop baseLimits setLocalTxn usePlanCache initialBudget [] state statements
                    >>= fun results -> ret (summarize results, transactionChange wasInTransaction (inTransaction ())))

        let mayChangeStats =
            statements
            |> List.exists (function
                | Statement.Insert _
                | Statement.Update _
                | Statement.Delete _
                | Statement.Commit -> true
                | _ -> false)

        executed
        >>= fun result ->
            if mayChangeStats then
                autoAnalyzeIfNeeded baseLimits

            ret result

    /// 読み取り経路の文を順に実行する。
    /// バッチの登録を渡して、文ごとの登録を作らない。
    [<TailCall>]
    let rec runReadLoop
        (baseLimits: ResultLimits)
        (usePlanCache: bool)
        (readState: Committed)
        (registration: ActiveRegistration)
        (budget: ResultBudget)
        (acc: StatementResult list)
        =
        function
        | [] -> ret (List.rev acc)
        | stmt :: tail ->
            let state =
                { ExecState.ofCommitted readState with
                    Registration = Some registration
                }

            let limits = limitsOfBudget baseLimits budget

            let executed =
                if usePlanCache then
                    Engine.executeReadStatementWithPlanCache limits selectPlanCache stmt state
                else
                    Engine.executeStatementWithLimits limits stmt state

            match executed with
            | Ok(_, result) ->
                runReadLoop
                    baseLimits
                    usePlanCache
                    readState
                    registration
                    (consumeBudget result budget)
                    (result :: acc)
                    tail
            | Error e -> err e

    /// 読み取り経路。
    /// SELECT / EXPLAINだけを、捕捉したスナップショットに対してロックなしで実行する。
    let runRead (baseLimits: ResultLimits) (usePlanCache: bool) (statements: Statement list) =
        match tryEnterRead () with
        | Ok None -> runExclusive baseLimits usePlanCache statements
        | Ok(Some(readState, registration, lease)) ->
            try
                runReadLoop baseLimits usePlanCache readState registration initialBudget [] statements
                >>= fun results -> ret (summarize results, SessionTransactionChange.NoChange)
            finally
                exitRead lease
        | Error e -> err e

    /// SELECT / EXPLAIN / SHOW / DESCRIBEだけのバッチか。
    let isReadOnlyBatch =
        List.forall (function
            | Statement.Select _
            | Statement.Explain _ -> true
            | Statement.ExplainAnalyze _ -> true
            | Statement.ShowTables
            | Statement.ShowIndexes _
            | Statement.Describe _
            | Statement.ShowCreateTable _ -> true
            | _ -> false)

    /// 解析済みの文を実行する（ゲート＝closed / durabilityを確認した後）。
    /// <remarks>
    /// 想定外の例外がゲート（`writeGate` / `readers` / lease）を跨いで呼び出し側へ漏れると、
    /// `Close` が永久に待つなど後続の操作が壊れる。
    /// `Session` の境界で `InternalError` に変換し、例外を送らない契約にする。
    /// </remarks>
    let executeStatements (baseLimits: ResultLimits) (usePlanCache: bool) (statements: Statement list) =
        try
            if isReadOnlyBatch statements then
                runRead baseLimits usePlanCache statements
            else
                runExclusive baseLimits usePlanCache statements
        with ex ->
            err (DbError.internalError ex.Message)

    /// fsync失敗後でも受け付ける文（transactionを閉じるROLLBACKだけ）。
    /// ROLLBACKはWALを書かないので、失敗状態でも安全に通せる。
    let isClosingStatement =
        function
        | Statement.Rollback -> true
        | _ -> false

    /// 解析済みの文を実行する（ゲート＝closed / durabilityを確認した後）。
    /// <remarks>
    /// fsync失敗後もtransactionを閉じるROLLBACKだけは受け付ける。
    /// 残したままだと接続がtransactionを閉じられず、切断するまで回収できない。
    /// ROLLBACKはWALを書かないので安全に通せる。
    /// それ以外の文は従来どおり同じエラーで失敗する。
    /// </remarks>
    let execute (baseLimits: ResultLimits) (sql: string) (parameters: SqlValue array) =
        if isClosed () then
            err (closedError ())
        else
            validateParameters parameters
            >>= fun () ->
                let parameters = SqlValue.copyRow parameters

                parseStatementsFor parameters sql
                >>= fun statements ->
                    match host.DurabilityFailure with
                    | Some e when not (List.forall isClosingStatement statements) -> err e
                    | _ -> executeStatements baseLimits (parameters.Length = 0) statements

    /// 名前付きパラメータ（`:name`）付きで文を実行する。
    let executeNamed (baseLimits: ResultLimits) (sql: string) (named: Map<string, SqlValue>) =
        if isClosed () then
            err (closedError ())
        else
            Parser.parseStatementsWithNamed [||] named sql
            >>= fun statements ->
                match host.DurabilityFailure with
                | Some e when not (List.forall isClosingStatement statements) -> err e
                | _ -> executeStatements baseLimits false statements

    /// トランザクションを始める（読み取り専用かどうかと分離レベルを指定する）。
    let beginTransaction (readOnly: bool) (isolation: IsolationLevel) =
        lock writeGate (fun () ->
            currentLocal ()
            >>= fun state ->
                host.Begin(state, readOnly, isolation)
                |> Result.map (fun next ->
                    setLocalTxn next
                    ()))

    /// COMMITの結果を接続状態へ反映する。
    let applyCommitOutcome =
        function
        | CommitOutcome.Committed next ->
            setLocalTxn next
            ret ()
        | CommitOutcome.CommittedUnsynced(next, e)
        | CommitOutcome.RolledBack(next, e) ->
            setLocalTxn next
            err e

    /// Close時に接続状態をClosedへ遷移させ、旧状態を返す（二重CloseはNone）。
    let captureForClose () =
        lock stateGate (fun () ->
            match local with
            | LocalSession.Closed -> None
            | LocalSession.Open state ->
                local <- LocalSession.Closed
                Some state)

    /// 実行中の読み取りが終わるまで待つ。
    let drainReaders () =
        lock stateGate (fun () ->
            while readers > 0 do
                System.Threading.Monitor.Wait stateGate |> ignore)

    /// rollbackとhost closeの結果を最初のエラーだけ返す。
    let closeOutcome (rollback: Result<unit, DbError>) (closeResult: Result<unit, DbError>) =
        match rollback, closeResult with
        | Error e, _ -> err e
        | Ok(), Error e -> err e
        | Ok(), Ok() -> ret ()

    /// COMMIT。
    /// <remarks>
    /// write-write競合で失敗した場合、hostがtransactionをabortする。
    /// 接続はtransaction外へ戻り、`ConflictError` が返る
    /// （同じsnapshotのまま再COMMITしても永久に競合するため）。
    /// </remarks>
    let commit () =
        lock writeGate (fun () ->
            currentLocal ()
            >>= fun state -> host.Commit state >>= fun (outcome, _) -> applyCommitOutcome outcome)
        >>= fun () ->
            autoAnalyzeIfNeeded limits
            ret ()

    /// ROLLBACK。
    /// <remarks>
    /// transactionが無い場合は何もしない（自動rollback済みでも後始末を失敗させない）。
    /// DBが閉じている場合でも、読み取り専用transactionは接続ローカルを閉じてからエラーを返す。
    /// </remarks>
    let rollback () =
        lock writeGate (fun () ->
            currentLocal ()
            >>= fun state ->
                match host.Rollback state with
                | Ok(next, _) ->
                    setLocalTxn next
                    ret ()
                | Error e ->
                    if state.ReadOnly then
                        setLocalTxn TxnState.None

                    err e)

    /// transactionを開始し、競合時にbodyを再試行する（末尾再帰）。
    [<TailCall>]
    let rec withTransactionRetry
        (isolation: IsolationLevel)
        (maxRetries: int)
        (attempt: int)
        (body: unit -> Result<'T, DbError>)
        =
        match beginTransaction false isolation with
        | Error e -> Error e
        | Ok() ->
            match body () with
            | Error e ->
                rollback () |> ignore

                if e.Kind = ErrorKind.ConflictError && attempt < maxRetries then
                    backoffForRetry attempt
                    withTransactionRetry isolation maxRetries (attempt + 1) body
                else
                    Error e
            | Ok value ->
                match commit () with
                | Ok() -> Ok value
                | Error e ->
                    rollback () |> ignore

                    if e.Kind = ErrorKind.ConflictError && attempt < maxRetries then
                        backoffForRetry attempt
                        withTransactionRetry isolation maxRetries (attempt + 1) body
                    else
                        Error e

    /// このセッションを閉じる。
    /// <remarks>
    /// 進行中のtransactionはrollbackしてから閉じる。
    /// 実行中の読み取りがある場合は、それらが完了するまで待つ。
    /// 二重Closeは安全。Close後の呼び出しはエラーになる。
    /// `Session.OpenWith` で開いたセッション（ホストを所有）はDB全体を閉じる。
    /// `SessionPool.CreateSession` で作ったセッションは、自分のtransactionをrollbackするだけで、
    /// DBは `SessionPool.Close` まで開いたままになる。
    /// </remarks>
    let close () =
        lock writeGate (fun () ->
            match captureForClose () with
            | None -> ret ()
            | Some state ->
                drainReaders ()

                let rollback =
                    if TxnState.inTransaction state then
                        match host.Rollback state with
                        | Ok _ -> ret ()
                        | Error _ when host.IsClosed -> ret ()
                        | Error e -> err e
                    else
                        ret ()

                state.Lease |> Option.iter _.Release()
                let closeResult = if ownsHost then host.Close() else ret ()
                closeOutcome rollback closeResult)

    /// DBを開く（background compaction有効、既定の上限）。
    static member OpenWith(root: string) =
        Session.OpenWith(root, SessionOptions.Default)

    /// DBを開く（background compaction有効、指定した上限）。
    static member OpenWith(root: string, options: SessionOptions) =
        SessionOptions.validate options
        >>= fun () ->
            SpillRun.sweepStale options.SpillDirectory

            DatabaseHost.openWithBackgroundWithOptions
                root
                None
                options.DurabilityMode
                options.CommitBatchDelayMicros
                (SessionOptions.engineOptionsOf options)
            |> Result.map (fun host -> new Session(host, options, true))

    /// テスト・ベンチ用: 同期compactionで開く（ホストを所有する）。
    static member internal OpenWithSync(root: string, options: SessionOptions) =
        SessionOptions.validate options
        >>= fun () ->
            SpillRun.sweepStale options.SpillDirectory

            DatabaseHost.openWithOptions root None (SessionOptions.engineOptionsOf options)
            |> Result.map (fun host -> new Session(host, options, true))

    /// テスト・内部用: 既に開いた `RowStore` からSessionを作る（ホストを所有する）。
    static member internal OpenWithStore(root: string, options: SessionOptions, store: RowStore) =
        SessionOptions.validate options
        >>= fun () ->
            DatabaseHost.openWithStore root store None
            |> Result.map (fun host -> new Session(host, options, true))

    /// テスト・内部用: 既に開いた `DatabaseHost` から接続を作る。
    /// `ownsHost = false` なら `Close` は自分のtransactionをrollbackするだけで、DBは閉じない。
    static member internal Create(host: DatabaseHost, options: SessionOptions, ownsHost: bool) =
        new Session(host, options, ownsHost)

    /// 実行中のtransactionがあるか。
    member _.InTransaction = inTransaction ()

    /// 直近のflush失敗（成功したらNone）。
    /// WALへcommit済みのため書き込みは継続できるが、SSTable化が失敗している。
    member _.LastFlushError = host.Committed.Store.Engine.LastFlushError

    /// 直近のbackground compactionの失敗（成功したらNone）。
    /// 同期compactionで開いた場合は常にNone。
    member _.LastCompactionError =
        host.Committed.Store.Host |> Option.bind _.LastCompactionError

    /// 計画キャッシュのエントリ数（テスト用）。
    member internal _.SelectPlanCacheCount = selectPlanCache.Count

    /// トランザクションと競合履歴の診断スナップショット。
    /// 長いtransactionがあると `SnapshotAge` が大きくなり、GCと履歴が滞留する。
    member _.Diagnostics() =
        let status = TransactionManager.status host.Committed.Manager

        let snapshotAge =
            if status.ActiveCount = 0 then
                0UL
            else
                status.LastCommitSeqNo - status.OldestActiveSnapshot

        {
            ActiveWriteTransactions = status.ActiveCount
            OldestActiveSnapshot = status.OldestActiveSnapshot
            SnapshotAge = snapshotAge
            LastCommitSeqNo = status.LastCommitSeqNo
            LastCommittedKeys = status.LastCommittedKeys
            LastWriteKeyspaces = status.LastWriteKeyspaces
            RangeConflictScannedKeys = status.RangeConflictScannedKeys
            ConflictFloor = status.ConflictFloor
            HistoryGcThreshold = status.HistoryGcThreshold
            DdlPending = host.DdlPending
            SnapshotRetries = host.SnapshotRetryCount
            CommitCount = host.CommitCount
            CommitConflictCount = host.CommitConflictCount
            CommitBatches = host.CommitBatches
            MaxCommitBatchSize = host.MaxCommitBatchSize
            DdlWaitCount = host.DdlWaitCount
        }

    /// ストレージの診断スナップショット（レベル構成・memtable・WAL・compaction状態）。
    member _.StorageDiagnostics() =
        let state = host.Committed
        let engine = state.Store.Engine
        let engineDiagnostics = engine.Diagnostics

        let version =
            match state.Store.Host with
            | Some coordinator -> coordinator.Current.Version
            | None -> engine.PublishedState.Version

        let levelFiles = version.Files |> Array.map Array.length
        let levelBytes = version.Files |> Array.map (Array.sumBy _.Size)
        let l0Files = if levelFiles.Length = 0 then 0 else levelFiles.[0]

        let compactionRunning =
            state.Store.Host |> Option.exists (fun coordinator -> coordinator.IsWorking)

        let frozen =
            match state.Store.Host with
            | Some coordinator -> coordinator.Current.Frozen
            | None -> engine.PublishedState.Frozen

        let frozenBytes =
            frozen |> List.sumBy (fun batch -> int64 (Memtable.approxBytes batch.Mem))

        {
            LevelFiles = levelFiles
            LevelBytes = levelBytes
            MemtableBytes = engineDiagnostics.MemtableBytes
            MemtableLimitBytes = engineDiagnostics.MemtableLimitBytes
            FrozenCount = List.length frozen
            FrozenBytes = frozenBytes
            L0Files = l0Files
            WalFileCount = engineDiagnostics.WalFileCount
            WalBytes = engineDiagnostics.WalBytes
            CompactionRunning = compactionRunning
            LastFlushError = engine.LastFlushError
            LastCompactionError = state.Store.Host |> Option.bind _.LastCompactionError
            OrphanFileCount = engineDiagnostics.OrphanFileCount
            CacheHits = engineDiagnostics.CacheHits
            CacheMisses = engineDiagnostics.CacheMisses
            CacheEvictions = engineDiagnostics.CacheEvictions
            CacheBytes = engineDiagnostics.CacheBytes
            CacheCapacityBytes = engineDiagnostics.CacheCapacityBytes
        }

    /// 確定済みmemtableを強制的にSSTableへflushする。
    /// 接続ローカルの未commit transactionは変更しない。
    /// 失敗時は直近の失敗を `LastFlushError` に残してエラーを返す。
    member _.Flush() =
        lock writeGate (fun () ->
            currentLocal ()
            >>= fun _ ->
                match host.DurabilityFailure with
                | Some e -> err e
                | None -> host.Flush())

    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    /// 接続の未commit transactionは含めない。
    member _.BackupTo(targetDir: string) =
        lock writeGate (fun () ->
            currentLocal ()
            >>= fun _ ->
                match host.DurabilityFailure with
                | Some e -> err e
                | None -> host.BackupTo targetDir)

    /// 現在のVersionが参照するすべてのSSTableの全データブロックを検証する。
    /// 読み取り専用で、破損を検出しても修復はしない。
    /// 実行中はsnapshotのVersionをpinし、検証中にcompactionがファイルを削除しないようにする。
    member _.Verify() =
        if isClosed () then
            err (closedError ())
        else
            host.AcquireReadSnapshotWith()
            >>= fun (readState, _, lease) ->
                try
                    readState.Store.Engine.Verify()
                    |> Result.map (fun stats ->
                        {
                            FilesChecked = stats.FilesChecked
                            BlocksChecked = stats.BlocksChecked
                            EntriesChecked = stats.EntriesChecked
                            OrphanFileCount = readState.Store.Engine.Diagnostics.OrphanFileCount
                        })
                finally
                    lease.Dispose()

    /// fsync失敗からの回復を試みる。
    /// <remarks>
    /// fsync失敗後は `Execute` / `TryOpenReader` が同じエラーで拒否される。
    /// この呼び出しが成功すると、失敗時点のWAL位置を同期し直して通常の書き込みへ戻る。
    /// 失敗位置が不明な場合とClose後はエラーを返す。
    /// </remarks>
    member _.RecoverDurability() =
        if isClosed () then
            err (closedError ())
        else
            host.RecoverDurability()

    /// テーブル一覧を返す。
    member _.TableNames() =
        lock stateGate (fun () ->
            match local with
            | LocalSession.Closed -> err (closedError ())
            | LocalSession.Open _ -> ret (host.Committed.Catalog.Tables |> List.map _.Name))

    /// 単一のSELECTをmaterializeせずにストリーミング用に開く。
    /// <remarks>
    /// 対象は「文が1つだけで、それがSELECT」の場合のみ。
    /// それ以外（複数文・非SELECT・空SQL・transaction中）は `Ok None` を返すので、
    /// 呼び出し側は `Execute` にフォールバックする。
    /// 結果は `SessionOptions` の `MaxResultRows` / `MaxResultBytes` で制限しない
    /// （保持せずに1行ずつ返すため）。
    /// 必要ならSQLの `LIMIT` を使う。
    /// 返した `RowReader` は使い終わったら `Dispose` すること。
    /// </remarks>
    member _.TryOpenReader(sql: string) = tryOpenReader limits sql [||]

    /// キャンセルトークンを指定して単一SELECTをストリーミング用に開く。
    /// トークンは `SessionOptions.Cancel` より優先される。
    member _.TryOpenReader(sql: string, cancel: System.Threading.CancellationToken) =
        tryOpenReader (limitsWithCancel cancel) sql [||]

    /// パラメータ付きで単一SELECTをストリーミング用に開く。
    /// SQL中の `?` の扱いは `Execute(sql, parameters)` と同じ。
    /// 値はSQL文字列へ連結せず `Expr.Value` として埋め込むため、
    /// 値の内容でSQLの構文が変わることはない。
    member _.TryOpenReader(sql: string, parameters: SqlValue array) = tryOpenReader limits sql parameters

    /// パラメータとキャンセルトークンを指定して単一SELECTをストリーミング用に開く。
    member _.TryOpenReader(sql: string, parameters: SqlValue array, cancel: System.Threading.CancellationToken) =
        tryOpenReader (limitsWithCancel cancel) sql parameters

    /// 単一文または複数文を実行する。
    /// <remarks>
    /// 文は順に実行され、成功するたびに接続ローカルの状態とcommitted stateが更新される。
    /// 途中の文が失敗した場合、それ以前に成功した文の状態は保持される。
    /// `BEGIN` 済みならtransactionは開いたままになるので、
    /// 必要に応じて `Rollback()` すること。
    /// SELECTだけのバッチは、実行中の書き込みと並行して実行される。
    /// </remarks>
    member _.Execute(sql: string) =
        execute limits sql [||] |> Result.map fst

    /// キャンセルトークンを指定して単一文または複数文を実行する。
    /// <remarks>
    /// トークンは `SessionOptions.Cancel` より優先され、この呼び出しだけに効く。
    /// `CancellationTokenSource(TimeSpan)` や `CancelAfter` と組み合わせるとタイムアウトになる。
    /// キャンセル時は `Cancelled` を返し、部分結果は返さない。
    /// </remarks>
    member _.Execute(sql: string, cancel: System.Threading.CancellationToken) =
        execute (limitsWithCancel cancel) sql [||] |> Result.map fst

    /// パラメータ付きで単一文または複数文を実行する。
    /// <remarks>
    /// SQL中の `?` は、出現順に `parameters` の値へ置き換えられる。
    /// 個数が一致しない場合は `TypeError` になる。
    /// 値はSQLリテラルと同じく式として評価される
    /// （`LIMIT ?` や `LIKE ?`、`INSERT ... VALUES (?, ?)` にも使える）。
    /// 値はSQL文字列へ連結せず `Expr.Value` として埋め込むため、
    /// 値の内容でSQLの構文が変わることはない。
    /// </remarks>
    member _.Execute(sql: string, parameters: SqlValue array) =
        execute limits sql parameters |> Result.map fst

    /// パラメータとキャンセルトークンを指定して単一文または複数文を実行する。
    /// トークンは `SessionOptions.Cancel` より優先され、この呼び出しだけに効く。
    member _.Execute(sql: string, parameters: SqlValue array, cancel: System.Threading.CancellationToken) =
        execute (limitsWithCancel cancel) sql parameters |> Result.map fst

    /// 名前付きパラメータ付きで単一文または複数文を実行する。
    /// <remarks>
    /// SQL中の `:name` は `parameters` の同じ名前の値へ置き換えられる。
    /// 値は `Expr.Value` として埋め込むため、SQLの構文は変わらない。
    /// `?` と `:name` の混在はできない。
    /// </remarks>
    member _.Execute(sql: string, parameters: Map<string, SqlValue>) =
        executeNamed limits sql parameters |> Result.map fst

    /// トランザクションを始める。
    member _.Begin() =
        beginTransaction false IsolationLevel.Snapshot

    /// トランザクションを始める。
    /// `readOnly` がtrueならDMLとDDLを拒否し、DDLの可否判定でも数えない。
    member _.Begin(readOnly: bool) =
        beginTransaction readOnly IsolationLevel.Snapshot

    /// トランザクションを始める（分離レベルを指定する）。
    member _.Begin(isolation: IsolationLevel) = beginTransaction false isolation

    /// トランザクションを始める（読み取り専用と分離レベルを指定する）。
    member _.Begin(readOnly: bool, isolation: IsolationLevel) = beginTransaction readOnly isolation

    /// transactionを開始し、競合時は全体を再試行する。
    /// `body` は同じ接続で文を実行し、DB外の副作用を持たないこと
    /// （再試行でbodyが複数回呼ばれる）。
    member _.WithTransaction<'T>(isolation: IsolationLevel, maxRetries: int, body: unit -> Result<'T, DbError>) =
        if maxRetries < 0 then
            DbError.capacity "maxRetriesは0以上でなければなりません" |> err
        else
            withTransactionRetry isolation maxRetries 0 body

    /// Snapshot Isolationでtransactionを開始し、競合時は最大3回まで再試行する。
    member this.WithTransaction<'T>(body: unit -> Result<'T, DbError>) : Result<'T, DbError> =
        this.WithTransaction(IsolationLevel.Snapshot, 3, body)

    /// COMMIT。
    /// <remarks>
    /// write-write競合で失敗した場合、hostがtransactionをabortする。
    /// 接続はtransaction外へ戻り、`ConflictError` が返る
    /// （同じsnapshotのまま再COMMITしても永久に競合するため）。
    /// </remarks>
    member _.Commit() = commit ()

    /// ROLLBACK。
    /// <remarks>
    /// transactionが無い場合は何もしない（自動rollback済みでも後始末を失敗させない）。
    /// DBが閉じている場合でも、読み取り専用transactionは接続ローカルを閉じてからエラーを返す。
    /// </remarks>
    member _.Rollback() = rollback ()

    /// このセッションを閉じる。
    /// <remarks>
    /// 進行中のtransactionはrollbackしてから閉じる。
    /// 実行中の読み取りがある場合は、それらが完了するまで待つ。
    /// 二重Closeは安全。Close後の呼び出しはエラーになる。
    /// `Session.OpenWith` で開いたセッション（ホストを所有）はDB全体を閉じる。
    /// `SessionPool.CreateSession` で作ったセッションは、自分のtransactionをrollbackするだけで、
    /// DBは `SessionPool.Close` まで開いたままになる。
    /// </remarks>
    member _.Close() = close ()

    interface System.IDisposable with
        member this.Dispose() = this.Close() |> ignore

    /// 解析済みの1文を実行する（テスト・ベンチ用。`Execute` と同じゲートを通る）。
    member internal _.ExecuteStatement(stmt: Statement) =
        if isClosed () then
            err (closedError ())
        else
            match host.DurabilityFailure with
            | Some e when not (isClosingStatement stmt) -> err e
            | _ -> executeStatements limits false [ stmt ] |> Result.map fst

    /// SELECTの計画だけを組み立てる（テスト・ベンチ用）。
    /// <remarks>
    /// 書き込みを挟まない用途に限る（固定snapshotをActiveSnapshotに登録しない）。
    /// </remarks>
    member internal _.PrepareSelect(stmt: SelectStatement) =
        Engine.prepareSelect stmt (ExecState.ofCommitted host.Committed)

    /// 結合順の戦略を指定して SELECTの計画だけを組み立てる（テスト・ベンチ用）。
    member internal _.PrepareSelectWith(strategy: JoinOrderStrategy, stmt: SelectStatement) =
        Engine.prepareSelectWith strategy stmt (ExecState.ofCommitted host.Committed)
