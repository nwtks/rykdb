// ===========================================================================
// Session — 公開エントリポイントのシグネチャ。
// 依存: DatabaseHost / RowReader / SessionOptions / SessionTypes / StatementResult
// ===========================================================================

namespace RykDb.Core

/// データベースへのセッション（1接続）。
[<Class>]
type Session =
    /// DBを開く（background compaction有効、既定の上限）。
    static member OpenWith: root: string -> Result<Session, DbError>
    /// DBを開く（background compaction有効、指定した上限）。
    static member OpenWith: root: string * options: SessionOptions -> Result<Session, DbError>
    /// テスト・ベンチ用: background compaction無効（同期flush）で開く（ホストを所有する）。
    static member internal OpenWithSync: root: string * options: SessionOptions -> Result<Session, DbError>

    /// テスト・内部用: 既に開いた `RowStore` からSessionを作る（ホストを所有する）。
    static member internal OpenWithStore:
        root: string * options: SessionOptions * store: RowStore -> Result<Session, DbError>

    /// テスト・内部用: 既に開いた `DatabaseHost` から接続を作る。
    static member internal Create: host: DatabaseHost * options: SessionOptions * ownsHost: bool -> Session

    /// 実行中のtransactionがあるか。
    member InTransaction: bool
    /// 直近のflush失敗（成功したらNone）。
    member LastFlushError: DbError option
    /// 直近のbackground compactionの失敗（成功したらNone）。
    member LastCompactionError: DbError option
    /// 計画キャッシュのエントリ数（テスト用）。
    member internal SelectPlanCacheCount: int
    /// トランザクションと競合履歴の診断スナップショット。
    member Diagnostics: unit -> TransactionDiagnostics
    /// ストレージの診断スナップショット。
    member StorageDiagnostics: unit -> StorageDiagnostics
    /// 診断スナップショット（両診断を1つの取得時刻でまとめたもの）。
    member DiagnosticsSnapshot: unit -> DiagnosticsSnapshot
    /// 確定済みmemtableを強制的にSSTableへflushする。
    member Flush: unit -> Result<unit, DbError>
    /// 確定済み内容を新しいディレクトリへオンラインバックアップする。
    member BackupTo: targetDir: string -> Result<BackupReport, DbError>
    /// 現在のVersionが参照するすべてのSSTableの全データブロックを検証する。
    member Verify: unit -> Result<StorageVerifyReport, DbError>
    /// fsync失敗からの回復を試みる。
    member RecoverDurability: unit -> Result<unit, DbError>
    /// テーブル一覧を返す。
    member TableNames: unit -> Result<string list, DbError>
    /// 単一のSELECTをmaterializeせずにストリーミング用に開く。
    member TryOpenReader: sql: string -> Result<RowReader option, DbError>
    /// キャンセルトークンを指定して単一SELECTをストリーミング用に開く。
    member TryOpenReader: sql: string * cancel: System.Threading.CancellationToken -> Result<RowReader option, DbError>
    /// パラメータ付きで単一SELECTをストリーミング用に開く。
    member TryOpenReader: sql: string * parameters: SqlValue array -> Result<RowReader option, DbError>

    /// パラメータとキャンセルトークンを指定して単一SELECTをストリーミング用に開く。
    member TryOpenReader:
        sql: string * parameters: SqlValue array * cancel: System.Threading.CancellationToken ->
            Result<RowReader option, DbError>

    /// 名前付きパラメータ付きで単一SELECTをストリーミング用に開く。
    member TryOpenReader: sql: string * parameters: Map<string, SqlValue> -> Result<RowReader option, DbError>

    /// 名前付きパラメータとキャンセルトークンを指定して単一SELECTをストリーミング用に開く。
    member TryOpenReader:
        sql: string * parameters: Map<string, SqlValue> * cancel: System.Threading.CancellationToken ->
            Result<RowReader option, DbError>

    /// 単一文または複数文を実行する。
    member Execute: sql: string -> Result<StatementResult, DbError>
    /// キャンセルトークンを指定して単一文または複数文を実行する。
    member Execute: sql: string * cancel: System.Threading.CancellationToken -> Result<StatementResult, DbError>
    /// パラメータ付きで単一文または複数文を実行する。
    member Execute: sql: string * parameters: SqlValue array -> Result<StatementResult, DbError>

    /// パラメータとキャンセルトークンを指定して単一文または複数文を実行する。
    member Execute:
        sql: string * parameters: SqlValue array * cancel: System.Threading.CancellationToken ->
            Result<StatementResult, DbError>

    /// 名前付きパラメータ付きで単一文または複数文を実行する。
    member Execute: sql: string * parameters: Map<string, SqlValue> -> Result<StatementResult, DbError>

    /// 名前付きパラメータとキャンセルトークンを指定して単一文または複数文を実行する。
    member Execute:
        sql: string * parameters: Map<string, SqlValue> * cancel: System.Threading.CancellationToken ->
            Result<StatementResult, DbError>

    /// トランザクションを始める。
    member Begin: unit -> Result<unit, DbError>
    /// トランザクションを始める（読み取り専用を指定）。
    member Begin: readOnly: bool -> Result<unit, DbError>
    /// トランザクションを始める（分離レベルを指定）。
    member Begin: isolation: IsolationLevel -> Result<unit, DbError>
    /// トランザクションを始める（読み取り専用と分離レベルを指定）。
    member Begin: readOnly: bool * isolation: IsolationLevel -> Result<unit, DbError>

    /// transactionを開始し、競合時は全体を再試行する。
    member WithTransaction<'T> :
        isolation: IsolationLevel * maxRetries: int * body: (unit -> Result<'T, DbError>) -> Result<'T, DbError>

    /// Snapshot Isolationでtransactionを開始し、競合時は最大3回まで再試行する。
    member WithTransaction<'T> : body: (unit -> Result<'T, DbError>) -> Result<'T, DbError>
    /// COMMIT。
    member Commit: unit -> Result<unit, DbError>
    /// ROLLBACK。
    member Rollback: unit -> Result<unit, DbError>
    /// このセッションを閉じる。
    member Close: unit -> Result<unit, DbError>
    interface System.IDisposable
    /// 解析済みの1文を実行する（テスト・ベンチ用）。
    member internal ExecuteStatement: stmt: Statement -> Result<StatementResult, DbError>
    /// SELECTの計画だけを組み立てる（テスト・ベンチ用）。
    member internal PrepareSelect: stmt: SelectStatement -> Result<PlannedQuery, DbError>

    /// 結合順の戦略を指定して SELECTの計画だけを組み立てる（テスト・ベンチ用）。
    member internal PrepareSelectWith:
        strategy: JoinOrderStrategy * stmt: SelectStatement -> Result<PlannedQuery, DbError>
