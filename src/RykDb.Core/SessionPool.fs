// ===========================================================================
// SessionPool — 同一 DB を共有する接続の発行と終了。
// ===========================================================================

namespace RykDb.Core

/// `SessionPool` が新しい接続を受け付けるか。
[<RequireQualifiedAccess>]
type private PoolLifecycle =
    | Open
    | Closed

/// 同一 DB を共有する複数の `Session`（接続）を発行する。
/// <remarks>
/// 各 `Session` は独立した transaction を持ち、
/// 採番・競合検出・WAL・memtable は全接続で共有する。
/// サーバは接続ごとに `CreateSession` し、切断時に `Session.Close` する。
/// `Close` は DB 全体を閉じる（全接続の終了後に呼ぶ）。
/// </remarks>
type SessionPool internal (host: DatabaseHost, options: SessionOptions) =
    /// `lifecycle` を保護するロック。
    let gate = obj ()

    /// プールのライフサイクル。
    let mutable lifecycle = PoolLifecycle.Open

    /// DB を開く（既定の上限）。
    static member OpenWith(root: string) =
        SessionPool.OpenWith(root, SessionOptions.Default)

    /// DB を開く（指定した上限）。
    static member OpenWith(root: string, options: SessionOptions) =
        SessionOptions.Validate options
        >>= fun () ->
            DatabaseHost.OpenWithBackground root
            |> Result.map (fun host -> new SessionPool(host, options))

    /// 接続用の Session を作る。使い終わったら `Session.Close` する。
    member _.CreateSession() =
        lock gate (fun () ->
            match lifecycle with
            | PoolLifecycle.Closed -> err (DbError.internalError "SessionPool は閉じられています")
            | PoolLifecycle.Open -> ret (Session.Create(host, options, false)))

    /// DB 全体を閉じる（接続中の Session は以後エラーになる）。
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
