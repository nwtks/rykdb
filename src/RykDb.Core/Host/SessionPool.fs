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
        result {
            do! SessionOptions.validate options

            let! host =
                DatabaseHost.openWithBackgroundWithOptions
                    root
                    None
                    options.DurabilityMode
                    options.CommitBatchDelayMicros
                    (SessionOptions.engineOptionsOf options)
                    (Some options.Observability)

            return new SessionPool(host, options)
        }

    /// 接続用のSessionを作る。
    /// 使い終わったら `Session.Close` する。
    member _.CreateSession(?cancel: System.Threading.CancellationToken) =
        lock gate (fun () ->
            match lifecycle with
            | PoolLifecycle.Open ->
                let sessionOptions =
                    match cancel with
                    | Some token when token.CanBeCanceled -> { options with Cancel = token }
                    | _ -> options

                Session.Create(host, sessionOptions, false) |> ret
            | PoolLifecycle.Closed -> DbError.internalError "SessionPoolは閉じられています" |> err)

    /// DB全体を閉じる。
    /// 接続中のSessionは以後エラーになる。
    member _.Close() =
        let shouldClose =
            lock gate (fun () ->
                match lifecycle with
                | PoolLifecycle.Open ->
                    lifecycle <- PoolLifecycle.Closed
                    true
                | PoolLifecycle.Closed -> false)

        if shouldClose then host.Close() else OkUnit

    interface System.IDisposable with
        member this.Dispose() = this.Close() |> ignore
