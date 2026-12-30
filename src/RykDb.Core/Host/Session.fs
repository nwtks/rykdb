// ===========================================================================
// Session — 公開エントリポイント（クラス殻と公開APIの委譲）。
// ライブラリ利用者・CLI・TCPサーバはこの層だけを見る。
// 依存: DatabaseHost / RowReader / SessionExec / SessionHelpers / SessionOptions / SessionServices / SessionTypes / SpillRun
//
// * committed stateは `DatabaseHost`（internal）が隠し、
//   Sessionは接続ローカルのtransactionだけを持つ。
// * SELECTのみのExecuteは並行実行でき、書き込み・transaction操作・Closeは直列化される。
//   明示transactionの中のSELECT / DMLも、ホストの書き込みgateを取らずに実行できる。
//   読み取りは入口で状態とスナップショット（ファイルpin）を同じ短いロック区間で取る。
// * Closeは実行中の読み取りが終わるのを待つ。1つのSessionは1つの論理接続。
// * Executeは複数文を順に実行し、途中で失敗してもそれ以前に成功した文の状態は失わない。
// ===========================================================================

namespace RykDb.Core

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
    let runtime = SessionHelpers.create host options ownsHost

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
                (Some options.Observability)
            |> Result.map (fun host -> new Session(host, options, true))

    /// テスト・ベンチ用: background compaction無効（同期flush）で開く（ホストを所有する）。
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
    member _.InTransaction = SessionHelpers.inTransaction runtime

    /// 直近のflush失敗（成功したらNone）。
    /// WALへcommit済みのため書き込みは継続できるが、SSTable化が失敗している。
    member _.LastFlushError = SessionServices.lastFlushError runtime

    /// 直近のbackground compactionの失敗（成功したらNone）。
    /// background compaction無効で開いた場合は常にNone。
    member _.LastCompactionError = SessionServices.lastCompactionError runtime

    /// 計画キャッシュのエントリ数（テスト用）。
    member internal _.SelectPlanCacheCount = runtime.SelectPlanCache.Count

    /// トランザクションと競合履歴の診断スナップショット。
    /// 長いtransactionがあると `SnapshotAge` が大きくなり、GCと履歴が滞留する。
    member _.Diagnostics() = SessionServices.diagnostics runtime

    /// ストレージの診断スナップショット（レベル構成・memtable・WAL・compaction状態）。
    member _.StorageDiagnostics() =
        SessionServices.storageDiagnostics runtime

    /// 診断スナップショット（両診断を1つの取得時刻でまとめたもの）。
    member _.DiagnosticsSnapshot() =
        SessionServices.diagnosticsSnapshot runtime

    /// 確定済みmemtableを強制的にSSTableへflushする。
    /// 接続ローカルの未commit transactionは変更しない。
    /// 失敗時は直近の失敗を `LastFlushError` に残してエラーを返す。
    member _.Flush() = SessionServices.flush runtime

    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    /// 接続の未commit transactionは含めない。
    member _.BackupTo(targetDir: string) =
        SessionServices.backupTo targetDir runtime

    /// 現在のVersionが参照するすべてのSSTableの全データブロックを検証する。
    /// 読み取り専用で、破損を検出しても修復はしない。
    /// 実行中はsnapshotのVersionをpinし、検証中にcompactionがファイルを削除しないようにする。
    member _.Verify() = SessionServices.verify runtime

    /// fsync失敗からの回復を試みる。
    /// <remarks>
    /// fsync失敗後は `Execute` / `TryOpenReader` が同じエラーで拒否される。
    /// この呼び出しが成功すると、失敗時点のWAL位置を同期し直して通常の書き込みへ戻る。
    /// 失敗位置が不明な場合とClose後はエラーを返す。
    /// </remarks>
    member _.RecoverDurability() =
        SessionServices.recoverDurability runtime

    /// テーブル一覧を返す。
    member _.TableNames() = SessionServices.tableNames runtime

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
    member _.TryOpenReader(sql: string) =
        SessionExecRead.tryOpenReader runtime.Limits sql [||] runtime

    /// キャンセルトークンを指定して単一SELECTをストリーミング用に開く。
    /// トークンは `SessionOptions.Cancel` より優先される。
    member _.TryOpenReader(sql: string, cancel: System.Threading.CancellationToken) =
        SessionExecRead.tryOpenReader (SessionHelpers.limitsWithCancel cancel runtime) sql [||] runtime

    /// パラメータ付きで単一SELECTをストリーミング用に開く。
    /// SQL中の `?` の扱いは `Execute(sql, parameters)` と同じ。
    /// 値はSQL文字列へ連結せず `Expr.Value` として埋め込むため、
    /// 値の内容でSQLの構文が変わることはない。
    member _.TryOpenReader(sql: string, parameters: SqlValue array) =
        SessionExecRead.tryOpenReader runtime.Limits sql parameters runtime

    /// パラメータとキャンセルトークンを指定して単一SELECTをストリーミング用に開く。
    member _.TryOpenReader(sql: string, parameters: SqlValue array, cancel: System.Threading.CancellationToken) =
        SessionExecRead.tryOpenReader (SessionHelpers.limitsWithCancel cancel runtime) sql parameters runtime

    /// 名前付きパラメータ付きで単一SELECTをストリーミング用に開く。
    /// SQL中の `:name` の扱いは `Execute(sql, parameters)` と同じ。
    /// 値はSQL文字列へ連結せず `Expr.Value` として埋め込むため、
    /// 値の内容でSQLの構文が変わることはない。
    member _.TryOpenReader(sql: string, parameters: Map<string, SqlValue>) =
        SessionExecRead.tryOpenReaderNamed runtime.Limits sql parameters runtime

    /// 名前付きパラメータとキャンセルトークンを指定して単一SELECTをストリーミング用に開く。
    /// トークンは `SessionOptions.Cancel` より優先される。
    member _.TryOpenReader(sql: string, parameters: Map<string, SqlValue>, cancel: System.Threading.CancellationToken) =
        SessionExecRead.tryOpenReaderNamed (SessionHelpers.limitsWithCancel cancel runtime) sql parameters runtime

    /// 単一文または複数文を実行する。
    /// <remarks>
    /// 文は順に実行され、成功するたびに接続ローカルの状態とcommitted stateが更新される。
    /// 途中の文が失敗した場合、それ以前に成功した文の状態は保持される。
    /// `BEGIN` 済みならtransactionは開いたままになるので、
    /// 必要に応じて `Rollback()` すること。
    /// SELECTだけのバッチは、実行中の書き込みと並行して実行される。
    /// </remarks>
    member _.Execute(sql: string) =
        SessionExec.execute runtime.Limits sql [||] runtime |> Result.map fst

    /// キャンセルトークンを指定して単一文または複数文を実行する。
    /// <remarks>
    /// トークンは `SessionOptions.Cancel` より優先され、この呼び出しだけに効く。
    /// `CancellationTokenSource(TimeSpan)` や `CancelAfter` と組み合わせるとタイムアウトになる。
    /// キャンセル時は `Cancelled` を返し、部分結果は返さない。
    /// </remarks>
    member _.Execute(sql: string, cancel: System.Threading.CancellationToken) =
        SessionExec.execute (SessionHelpers.limitsWithCancel cancel runtime) sql [||] runtime
        |> Result.map fst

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
        SessionExec.execute runtime.Limits sql parameters runtime |> Result.map fst

    /// パラメータとキャンセルトークンを指定して単一文または複数文を実行する。
    /// トークンは `SessionOptions.Cancel` より優先され、この呼び出しだけに効く。
    member _.Execute(sql: string, parameters: SqlValue array, cancel: System.Threading.CancellationToken) =
        SessionExec.execute (SessionHelpers.limitsWithCancel cancel runtime) sql parameters runtime
        |> Result.map fst

    /// 名前付きパラメータ付きで単一文または複数文を実行する。
    /// <remarks>
    /// SQL中の `:name` は `parameters` の同じ名前の値へ置き換えられる。
    /// 値は `Expr.Value` として埋め込むため、SQLの構文は変わらない。
    /// `?` と `:name` の混在はできない。
    /// </remarks>
    member _.Execute(sql: string, parameters: Map<string, SqlValue>) =
        SessionExec.executeNamed runtime.Limits sql parameters runtime |> Result.map fst

    /// 名前付きパラメータとキャンセルトークンを指定して単一文または複数文を実行する。
    /// トークンは `SessionOptions.Cancel` より優先され、この呼び出しだけに効く。
    member _.Execute(sql: string, parameters: Map<string, SqlValue>, cancel: System.Threading.CancellationToken) =
        SessionExec.executeNamed (SessionHelpers.limitsWithCancel cancel runtime) sql parameters runtime
        |> Result.map fst

    /// トランザクションを始める。
    member _.Begin() =
        SessionExec.beginTransaction false IsolationLevel.Snapshot runtime

    /// トランザクションを始める。
    /// `readOnly` がtrueならDMLとDDLを拒否し、DDLの可否判定でも数えない。
    member _.Begin(readOnly: bool) =
        SessionExec.beginTransaction readOnly IsolationLevel.Snapshot runtime

    /// トランザクションを始める（分離レベルを指定する）。
    member _.Begin(isolation: IsolationLevel) =
        SessionExec.beginTransaction false isolation runtime

    /// トランザクションを始める（読み取り専用と分離レベルを指定する）。
    member _.Begin(readOnly: bool, isolation: IsolationLevel) =
        SessionExec.beginTransaction readOnly isolation runtime

    /// transactionを開始し、競合時は全体を再試行する。
    /// `body` は同じ接続で文を実行し、DB外の副作用を持たないこと
    /// （再試行でbodyが複数回呼ばれる）。
    member _.WithTransaction<'T>(isolation: IsolationLevel, maxRetries: int, body: unit -> Result<'T, DbError>) =
        if maxRetries < 0 then
            DbError.capacity "maxRetriesは0以上でなければなりません" |> err
        else
            SessionExec.withTransactionRetry 0 isolation maxRetries body runtime

    /// Snapshot Isolationでtransactionを開始し、競合時は最大3回まで再試行する。
    member this.WithTransaction<'T>(body: unit -> Result<'T, DbError>) : Result<'T, DbError> =
        this.WithTransaction(IsolationLevel.Snapshot, 3, body)

    /// COMMIT。
    /// <remarks>
    /// write-write競合で失敗した場合、hostがtransactionをabortする。
    /// 接続はtransaction外へ戻り、`ConflictError` が返る
    /// （同じsnapshotのまま再COMMITしても永久に競合するため）。
    /// </remarks>
    member _.Commit() = SessionExec.commit runtime

    /// ROLLBACK。
    /// <remarks>
    /// transactionが無い場合は何もしない（自動rollback済みでも後始末を失敗させない）。
    /// DBが閉じている場合でも、読み取り専用transactionは接続ローカルを閉じてからエラーを返す。
    /// </remarks>
    member _.Rollback() = SessionExec.rollback runtime

    /// このセッションを閉じる。
    /// <remarks>
    /// 進行中のtransactionはrollbackしてから閉じる。
    /// 実行中の読み取りがある場合は、それらが完了するまで待つ。
    /// 二重Closeは安全。Close後の呼び出しはエラーになる。
    /// `Session.OpenWith` で開いたセッション（ホストを所有）はDB全体を閉じる。
    /// `SessionPool.CreateSession` で作ったセッションは、自分のtransactionをrollbackするだけで、
    /// DBは `SessionPool.Close` まで開いたままになる。
    /// </remarks>
    member _.Close() = SessionExec.close runtime

    interface System.IDisposable with
        member this.Dispose() = this.Close() |> ignore

    /// 解析済みの1文を実行する（テスト・ベンチ用。`Execute` と同じゲートを通る）。
    member internal _.ExecuteStatement(stmt: Statement) =
        SessionExec.executeStatement stmt runtime |> Result.map fst

    /// SELECTの計画だけを組み立てる（テスト・ベンチ用）。
    /// <remarks>
    /// 書き込みを挟まない用途に限る（固定snapshotをActiveSnapshotに登録しない）。
    /// </remarks>
    member internal _.PrepareSelect(stmt: SelectStatement) =
        SessionServices.prepareSelect stmt runtime

    /// 結合順の戦略を指定して SELECTの計画だけを組み立てる（テスト・ベンチ用）。
    member internal _.PrepareSelectWith(strategy: JoinOrderStrategy, stmt: SelectStatement) =
        SessionServices.prepareSelectWith strategy stmt runtime
