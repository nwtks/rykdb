namespace RykDb.Core

/// 同一DBを共有する複数の `Session`（接続）を発行する。
[<Class>]
type SessionPool =
    /// DBを開く（既定の上限）。
    static member OpenWith: root: string -> Result<SessionPool, DbError>
    /// DBを開く（指定した上限）。
    static member OpenWith: root: string * options: SessionOptions -> Result<SessionPool, DbError>
    /// 接続用のSessionを作る。
    member CreateSession: unit -> Result<Session, DbError>
    /// DB全体を閉じる。全接続の実行中の読み取りが終わるまで待つ。
    member Close: unit -> Result<unit, DbError>
    interface System.IDisposable
