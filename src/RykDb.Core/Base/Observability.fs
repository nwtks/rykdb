// ===========================================================================
// Observability — 運用観測の境界（メトリクスと構造化ログ）。
// 依存: なし（BCLの System.Diagnostics.Metrics のみ。外部パッケージは追加しない）
// ===========================================================================

namespace RykDb.Core

/// 運用イベントの分類。
[<RequireQualifiedAccess>]
type OperationKind =
    | Commit
    | CommitConflict
    | Flush
    | Compaction
    | Backup
    | Verify
    | Ddl
    | Analyze

/// 運用イベントの名前（メトリクス・ログ共通）。
module OperationKind =
    /// 運用イベントの名前。
    let inline name (kind: OperationKind) =
        match kind with
        | OperationKind.Commit -> "commit"
        | OperationKind.CommitConflict -> "commit_conflict"
        | OperationKind.Flush -> "flush"
        | OperationKind.Compaction -> "compaction"
        | OperationKind.Backup -> "backup"
        | OperationKind.Verify -> "verify"
        | OperationKind.Ddl -> "ddl"
        | OperationKind.Analyze -> "analyze"

/// 構造化ログの1件。
type LogEntry =
    {
        Level: string
        Operation: string
        Message: string
        Fields: (string * obj) list
    }

/// 運用観測の境界。
/// <remarks>
/// Coreはここ経由でのみメトリクスとログを出す。
/// 既定は `Meter`（`RykDb`）への記録だけで、リスナーが無ければ何もしない。
/// ログは `OnLog` コールバックへ渡す。
/// 失敗しても業務処理を止めない（例外は握る）。
/// </remarks>
type Observability =
    {
        /// 構造化ログの受け取り先（`None` は出力しない）。
        OnLog: (LogEntry -> unit) option
    }

    /// 既定値（ログなし。メトリクスは `Meter` へ記録する）。
    static member Default = { OnLog = None }

module Observability =
    /// メトリクス名（`RykDb` Meter）。
    [<Literal>]
    let private MeterName = "RykDb"

    /// メトリクス発行元。
    let private meter = new System.Diagnostics.Metrics.Meter(MeterName)

    /// 操作名ごとのカウンタ表。
    let private operations =
        System.Collections.Concurrent.ConcurrentDictionary<string, System.Diagnostics.Metrics.Counter<int64>>()

    /// 操作名ごとの実行時間ヒストグラム表。
    let private durations =
        System.Collections.Concurrent.ConcurrentDictionary<string, System.Diagnostics.Metrics.Histogram<double>>()

    /// 操作名からカウンタを取得する（初回だけ作る）。
    let private counterOf (name: string) =
        operations.GetOrAdd(name, fun n -> meter.CreateCounter<int64>(sprintf "rykdb.%s.count" n))

    /// 操作名からヒストグラムを取得する（初回だけ作る）。
    let private histogramOf (name: string) =
        durations.GetOrAdd(name, fun n -> meter.CreateHistogram<double>(sprintf "rykdb.%s.duration_ms" n))

    /// 操作の発生を指定回数数える（0以下は何もしない）。
    let recordCount (kind: OperationKind) (count: int64) =
        if count > 0L then
            try
                (counterOf (OperationKind.name kind)).Add count
            with _ ->
                ()

    /// 操作の発生と所要時間（ミリ秒）を記録する。
    let recordDuration (kind: OperationKind) (elapsedMs: float) =
        try
            let name = OperationKind.name kind
            (counterOf name).Add 1L
            (histogramOf name).Record elapsedMs
        with _ ->
            ()

    /// 構造化ログを1行出す（コールバックが無ければ何もしない）。
    let private log
        (level: string)
        (kind: OperationKind)
        (message: string)
        (fields: (string * obj) list)
        (obs: Observability)
        =
        match obs.OnLog with
        | Some emit ->
            try
                emit
                    {
                        Level = level
                        Operation = OperationKind.name kind
                        Message = message
                        Fields = fields
                    }
            with _ ->
                ()
        | None -> ()

    /// 情報ログ。
    let info = log "info"

    /// 警告ログ。
    let warn = log "warn"

    /// エラーログ。
    let error = log "error"
