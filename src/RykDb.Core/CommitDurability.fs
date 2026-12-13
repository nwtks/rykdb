// ===========================================================================
// CommitDurability — 複数commitのWAL位置をまとめるグループfsync。
// ===========================================================================

namespace RykDb.Core

[<RequireQualifiedAccess>]
type private SyncStep =
    | SyncWait
    | SyncDone
    | SyncLead of WalState
    | SyncFail of DbError

/// `Recover` の判断結果。
[<RequireQualifiedAccess>]
type private RecoverStep =
    | RecoverNotNeeded
    | RecoverLead of WalState
    | RecoverFail of DbError

/// グループコミットの進行状態。
/// <remarks>
/// `gate` の内側だけで遷移する。
/// 「同期中なのに失敗している」のような組み合わせを作れないよう、
/// 同期済み・登録済みの位置も同じDUにまとめる。
/// </remarks>
[<RequireQualifiedAccess>]
type private SyncState =
    /// 誰もfsyncしていない。`synced` は到達済みの位置、`pending` は登録済みの最大位置。
    | Idle of WalState option * WalState option
    /// 先頭の待機者が `target` までfsyncしている。
    | Leading of WalState option * WalState * WalState option
    /// fsyncに失敗した（以後の全待機者に同じエラーを返す）。
    /// 2番目は失敗したWAL位置（不明ならNone）。`Recover` は同じ位置を同期し直す。
    | Failed of DbError * WalState option

/// 複数のcommitのWAL位置をまとめ、リーダーが1回だけfsyncする。
/// 先に登録された位置を後から登録された位置が包含する場合、後者だけを同期すればよい。
type internal CommitDurability(sync: WalState -> Result<unit, DbError>) =
    /// 状態を保護するロック。
    let gate = obj ()

    /// グループコミットの進行状態。
    let mutable state = SyncState.Idle(None, None)

    /// 到達済みの位置がposを包含するか。
    let covers (pos: WalState) =
        function
        | Some(current: WalState) -> (current.FileNumber, current.Size) >= (pos.FileNumber, pos.Size)
        | None -> false

    /// 2つのWAL位置のうち後ろを返す。
    let later (a: WalState) (b: WalState) =
        if (a.FileNumber, a.Size) >= (b.FileNumber, b.Size) then
            a
        else
            b

    /// optionの位置がposより後ろならその位置を、そうでなければposを返す。
    let laterOr (pos: WalState) =
        function
        | Some current -> later current pos
        | None -> pos

    /// posがfsync済みになるまで待つ（先頭の待機者がリーダーとして同期する）。
    [<TailCall>]
    let rec awaitLoop (pos: WalState) =
        let step =
            lock gate (fun () ->
                match state with
                | SyncState.Failed(e, _) -> SyncStep.SyncFail e
                | SyncState.Idle(synced, _) when covers pos synced -> SyncStep.SyncDone
                | SyncState.Idle(synced, pending) ->
                    let target = laterOr pos pending
                    state <- SyncState.Leading(synced, target, pending)
                    SyncStep.SyncLead target
                | SyncState.Leading _ ->
                    System.Threading.Monitor.Wait gate |> ignore
                    SyncStep.SyncWait)

        match step with
        | SyncStep.SyncDone -> ret ()
        | SyncStep.SyncFail e -> err e
        | SyncStep.SyncWait -> awaitLoop pos
        | SyncStep.SyncLead target ->
            let result = protect (fun () -> sync target) >>= id

            lock gate (fun () ->
                state <-
                    match result with
                    | Ok() ->
                        match state with
                        | SyncState.Leading(synced, _, pending) -> SyncState.Idle(Some(laterOr target synced), pending)
                        | current -> current
                    | Error e ->
                        let failed =
                            match state with
                            | SyncState.Leading(_, _, pending) -> laterOr target pending
                            | _ -> target

                        SyncState.Failed(e, Some failed)

                System.Threading.Monitor.PulseAll gate)

            result

    /// 失敗していればそのエラーを返す。
    member _.Failure =
        lock gate (fun () ->
            match state with
            | SyncState.Failed(e, _) -> Some e
            | SyncState.Idle _
            | SyncState.Leading _ -> None)

    /// 登録済みの最大WAL位置（テスト・診断用）。
    member internal _.Pending =
        lock gate (fun () ->
            match state with
            | SyncState.Idle(_, pending)
            | SyncState.Leading(_, _, pending) -> pending
            | SyncState.Failed _ -> None)

    /// 同期対象の位置を登録する。
    member _.Register(pos: WalState) =
        lock gate (fun () ->
            match state with
            | SyncState.Idle(synced, pending) -> state <- SyncState.Idle(synced, Some(laterOr pos pending))
            | SyncState.Leading(synced, target, pending) ->
                state <- SyncState.Leading(synced, target, Some(laterOr pos pending))
            | SyncState.Failed _ -> ())

    /// 指定位置を同期し直して失敗状態を解除する。
    /// <remarks>
    /// 失敗状態では書き込みを受け付けないので、WALは失敗時から変わらない。
    /// 最後に失敗した位置を同じ手順でfsyncし直せれば、永続化は回復する。
    /// 失敗位置が不明（登録前の失敗）なら回復できない。
    /// 既に失敗状態でなければ何もしない。
    /// </remarks>
    member _.Recover() =
        let step =
            lock gate (fun () ->
                match state with
                | SyncState.Failed(_, Some pos) ->
                    state <- SyncState.Leading(None, pos, None)
                    RecoverStep.RecoverLead pos
                | SyncState.Failed(e, None) -> RecoverStep.RecoverFail e
                | SyncState.Idle _
                | SyncState.Leading _ -> RecoverStep.RecoverNotNeeded)

        match step with
        | RecoverStep.RecoverNotNeeded -> ret ()
        | RecoverStep.RecoverFail e -> err e
        | RecoverStep.RecoverLead pos ->
            let result = protect (fun () -> sync pos) >>= id

            lock gate (fun () ->
                state <-
                    match result with
                    | Ok() -> SyncState.Idle(Some pos, None)
                    | Error e ->
                        let failed =
                            match state with
                            | SyncState.Leading(_, _, pending) -> laterOr pos pending
                            | _ -> pos

                        SyncState.Failed(e, Some failed)

                System.Threading.Monitor.PulseAll gate)

            result

    /// 指定位置まで同期済みになるまで待つ。
    /// 最初の待機者がリーダーとなり、登録済みの最大位置まで同期する。
    member _.Await(pos: WalState) = awaitLoop pos
