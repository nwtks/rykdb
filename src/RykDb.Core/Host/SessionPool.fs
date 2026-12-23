// ===========================================================================
// SessionPool — 同一DBを共有する接続の発行と終了。
// 依存: DatabaseHost / DbError / Session / SessionOptions
// ===========================================================================

namespace RykDb.Core

/// `SessionPool` が新しい接続を受け付けるか。
[<RequireQualifiedAccess>]
type private PoolLifecycle =
    | Open
    | Closed

/// 同一DBを共有する複数の `Session`（接続）を発行する。
/// <remarks>
/// 各 `Session` は独立したtransactionを持ち、
/// 採番・競合検出・WAL・memtableは全接続で共有する。
/// サーバは接続ごとに `CreateSession` し、切断時に `Session.Close` する。
/// `Close` はDB全体を閉じる（全接続の終了後に呼ぶ）。
/// </remarks>
type SessionPool private (host: DatabaseHost, options: SessionOptions) =
    /// `lifecycle` を保護するロック。
    let gate = obj ()

    /// プールのライフサイクル。
    let mutable lifecycle = PoolLifecycle.Open

    /// DBを開く（既定の上限）。
    static member OpenWith(root: string) =
        SessionPool.OpenWith(root, SessionOptions.Default)

    /// DBを開く（指定した上限）。
    static member OpenWith(root: string, options: SessionOptions) =
        SessionOptions.validate options
        >>= fun () ->
            DatabaseHost.openWithBackgroundWithOptions
                root
                None
                options.DurabilityMode
                options.CommitBatchDelayMicros
                (SessionOptions.engineOptionsOf options)
                (Some options.Observability)
            |> Result.map (fun host -> new SessionPool(host, options))

    /// 接続用のSessionを作る。使い終わったら `Session.Close` する。
    /// <remarks>
    /// `cancel` を渡すと、そのSessionの `SessionOptions.Cancel` を置き換える。
    /// サーバのシャットダウン時に実行中の走査を止めるために使う。
    /// </remarks>
    member _.CreateSession(?cancel: System.Threading.CancellationToken) =
        lock gate (fun () ->
            match lifecycle with
            | PoolLifecycle.Closed -> err (DbError.internalError "SessionPoolは閉じられています")
            | PoolLifecycle.Open ->
                let sessionOptions =
                    match cancel with
                    | Some token when token.CanBeCanceled -> { options with Cancel = token }
                    | _ -> options

                ret (Session.Create(host, sessionOptions, false)))

    /// DB全体を閉じる（接続中のSessionは以後エラーになる）。
    member _.Close() =
        let shouldClose =
            lock gate (fun () ->
                match lifecycle with
                | PoolLifecycle.Closed -> false
                | PoolLifecycle.Open ->
                    lifecycle <- PoolLifecycle.Closed
                    true)

        if shouldClose then host.Close() else ret ()

    interface System.IDisposable with
        member this.Dispose() = this.Close() |> ignore
