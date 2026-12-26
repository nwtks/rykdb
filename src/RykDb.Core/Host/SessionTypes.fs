// ===========================================================================
// SessionTypes — 接続ローカルの実行状態・予算・キャッシュ・ゲート。
// 依存: DatabaseHost / Engine / ExecState / SessionOptions / Statement / TxnState
// ===========================================================================

namespace RykDb.Core

/// 1回のExecuteで残余する結果予算（行数・バイト数）。
type internal ResultBudget = { RowsLeft: int64; BytesLeft: int64 }

/// `Execute` の前後でtransactionの状態がどう変わったか。
/// <remarks>
/// `Execute` の内部でtransactionの遷移を判定するために使う
/// （公開APIには出さない）。
/// </remarks>
[<RequireQualifiedAccess>]
type internal SessionTransactionChange =
    /// transactionの状態は変わっていない。
    | NoChange
    /// この実行でtransactionが始まった。
    | Started
    /// この実行でtransactionが終わった（COMMIT / ROLLBACK）。
    | Ended

/// `Session` の接続ローカル状態。
/// <remarks>
/// `Closed` は終端で、以後の操作はすべてエラーになる。
/// 「閉じたか」と `TxnState` を別々に持つと、閉じた後も `Local` を読めてしまう。
/// 実行中の読み取り数（`Readers`）はカウンタなので `SessionRuntime` 側で別に持つ。
/// </remarks>
[<RequireQualifiedAccess>]
type internal LocalSession =
    | Open of TxnState
    | Closed

/// 解析キャッシュの1エントリ（最終使用時刻つき）。
[<Sealed>]
type internal ParseCacheEntry(statements: Statement list, lastUsed: int64) =
    member _.Statements = statements
    member val LastUsed = lastUsed with get, set

/// 位置パラメータ付きSQLの解析キャッシュキー。
[<Sealed>]
type internal ParameterizedParseKey(sql: string, parameters: SqlValue array) =
    member _.Sql = sql
    member _.Parameters = parameters

    override _.Equals o =
        match o with
        | :? ParameterizedParseKey as other ->
            System.String.Equals(sql, other.Sql, System.StringComparison.Ordinal)
            && parameters = other.Parameters
        | _ -> false

    override _.GetHashCode() =
        System.HashCode.Combine(sql.GetHashCode(), hash parameters)

/// 名前付きパラメータSQLの解析キャッシュキー。
[<Sealed>]
type internal NamedParseKey(sql: string, parameters: Map<string, SqlValue>) =
    member _.Sql = sql
    member _.Parameters = parameters

    override _.Equals o =
        match o with
        | :? NamedParseKey as other ->
            System.String.Equals(sql, other.Sql, System.StringComparison.Ordinal)
            && parameters = other.Parameters
        | _ -> false

    override _.GetHashCode() =
        System.HashCode.Combine(sql.GetHashCode(), hash parameters)

/// 接続が持つ可変状態・ゲート・キャッシュ・実行上限。
/// <remarks>
/// 接続ローカル（`Local` / `Readers`）の保護は `StateGate`、
/// 書き込み・transaction操作・Closeの直列化は `WriteGate`。
/// 実行中の読み取りは入口と出口でしか `StateGate` を取らないので、実行中の書き込みに待たされない。
/// </remarks>
type internal SessionRuntime =
    {
        /// 共有するホスト。
        Host: DatabaseHost
        /// 接続の設定。
        Options: SessionOptions
        /// 接続がホストを所有するか（CloseでDB全体を閉じるか）。
        OwnsHost: bool
        /// 接続ローカル（`Local` / `Readers`）を保護する短いロック。
        /// 読み取りは入口と出口でしか取らないので、実行中の書き込みに待たされない。
        StateGate: obj
        /// 書き込み・transaction操作・Closeを接続内で直列化するロック。
        WriteGate: obj
        /// SQLの解析結果キャッシュ（計画は毎回組み立てる）。
        /// キーはパラメータなしならSQL文字列、パラメータ付きならSQLと値を含む構造キー。
        /// ASTはスキーマに依存しないので、DDLの後も安全に再利用できる。
        ParseCache: System.Collections.Generic.Dictionary<obj, ParseCacheEntry>
        /// 単純なSELECTの計画キャッシュ。
        SelectPlanCache: System.Collections.Concurrent.ConcurrentDictionary<obj, EnginePlanCache.CachedSelectPlan>
        /// `SessionOptions` を実行用の上限へ変換したもの。
        Limits: ResultLimits
        /// 1文ごとの結果上限（行・バイト）。
        InitialBudget: ResultBudget
        /// 接続だけが持つ状態（Open / Closed、実行中のtransaction）。
        mutable Local: LocalSession
        /// 実行中の読み取り数（Closeは0になるまで待つ）。
        mutable Readers: int
        /// 自動ANALYZEの実行中フラグ（同じ接続の複数スレッドで二重に走らせない）。
        mutable AutoAnalyzeRunning: int
    }
