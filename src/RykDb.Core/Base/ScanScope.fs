// ===========================================================================
// ScanScope — 1回のクエリで開いた資源（走査・一時ファイル）の台帳。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// 1回のクエリで開いた走査の台帳。
/// 消費者が早期終了しても `DisposeAll` で最新のcontinuationを閉じられるようにする。
/// 同じキーには最新の走査だけを保持する（古いcontinuationは同じファイルハンドルを共有する）。
type internal ScanScope() =
    /// 登録中の走査（キー → 最新のcontinuation）。
    let active =
        System.Collections.Concurrent.ConcurrentDictionary<obj, System.IDisposable>()

    /// 走査を登録する。
    /// 同じキーの古い登録は、より新しいcontinuationで置き換える。
    member _.Register(key: obj, resource: System.IDisposable) = active.[key] <- resource

    /// 登録を外してDisposeする。
    /// 未登録なら何もしない。
    member _.Release(key: obj) =
        match active.TryRemove key with
        | true, resource -> resource.Dispose()
        | _ -> ()

    /// 登録を外すがDisposeはしない。
    /// 正常終了でファイルを残す（後で使う／呼び出し側が消す）ときに使う。
    member _.Forget(key: obj) = active.TryRemove key |> ignore

    /// 登録されている走査をすべてDisposeする。
    member _.DisposeAll() =
        for entry in active do
            match active.TryRemove entry.Key with
            | true, resource -> resource.Dispose()
            | _ -> ()

    /// テスト用: 登録されている走査の数。
    member internal _.ActiveCount = active.Count
