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
        /// ANALYZEのキャンセル。
        CancelAnalysis: System.Threading.CancellationToken
        /// ANALYZEの進捗（処理名, 処理済み行数）。
        OnAnalyzeProgress: (string * int64 -> unit) option
    }

    /// 既定値（結果100万行 / 256MiB、作業256MiB、ソート受け皿64MiB）。
    static member Default: SessionOptions

    /// 上限値の検証（内部用）。
    static member internal Validate: options: SessionOptions -> Result<unit, DbError>

/// SELECT結果を1行ずつ読むリーダー。
[<Class>]
type RowReader =
    /// 結果の列名。
    member Columns: string array
    /// 次の1行。終端は `Ok None`。
    member TryRead: unit -> Result<LoadedRow option, DbError>
    interface System.IDisposable

/// 1接続のセッション。
[<Class>]
type Session =
    /// DBを開く（background compaction有効、既定の上限）。
    static member OpenWith: root: string -> Result<Session, DbError>
    /// DBを開く（background compaction有効、指定した上限）。
    static member OpenWith: root: string * options: SessionOptions -> Result<Session, DbError>
    /// テスト・ベンチ用: 同期compactionで開く（ホストを所有する）。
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
    /// テーブル一覧を返す。
    member TableNames: unit -> Result<string list, DbError>
    /// 単一のSELECTをmaterializeせずに開く。
    member TryOpenReader: sql: string -> Result<RowReader option, DbError>
    /// パラメータ付きで単一のSELECTをmaterializeせずに開く。
    /// `?` は出現順に `parameters` の値へ置き換えられる。
    /// 値はSQL文字列へ連結せず式として埋め込むため、SQLインジェクションは起こらない。
    member TryOpenReader: sql: string * parameters: SqlValue array -> Result<RowReader option, DbError>
    /// 単一文または複数文を実行する。
    member Execute: sql: string -> Result<StatementResult, DbError>
    /// パラメータ付きで単一文または複数文を実行する。
    /// SQL中の `?` は出現順に `parameters` の値へ置き換えられる。
    /// 個数が一致しない場合は `TypeError` になる。
    /// 値はSQL文字列へ連結せず式として埋め込むため、SQLインジェクションは起こらない。
    member Execute: sql: string * parameters: SqlValue array -> Result<StatementResult, DbError>
    /// 解析済みの1文を実行する（テスト・ベンチ用）。
    member internal ExecuteStatement: stmt: Statement -> Result<StatementResult, DbError>
    /// SELECTの計画だけを組み立てる（テスト・ベンチ用。書き込みを挟まない用途限定）。
    member internal PrepareSelect: stmt: SelectStatement -> Result<PlannedQuery, DbError>

    /// 結合順戦略を指定して計画する（A/B・診断用）。
    member internal PrepareSelectWith:
        strategy: JoinOrderStrategy * stmt: SelectStatement -> Result<PlannedQuery, DbError>

    /// トランザクションを始める。
    member Begin: unit -> Result<unit, DbError>
    /// トランザクションを始める。
    /// `readOnly` がtrueならDMLとDDLを拒否する（DDLの実行可否判定では数えない）。
    member Begin: readOnly: bool -> Result<unit, DbError>
    /// COMMIT。
    /// write-write競合で失敗した場合、そのtransactionは自動的にrollbackされ、
    /// 接続はtransaction外へ戻る（`ConflictError` が返る）。
    member Commit: unit -> Result<unit, DbError>
    /// ROLLBACK。transactionが無ければ何もしない（成功）。
    member Rollback: unit -> Result<unit, DbError>
    /// このセッションを閉じる。
    /// この接続の実行中の読み取りを待つ。
    /// DBを所有するセッション（`OpenWith`）は、全接続の読み取りが終わるまで待ってからDBを閉じる。
    member Close: unit -> Result<unit, DbError>
    interface System.IDisposable
