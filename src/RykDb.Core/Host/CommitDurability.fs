// ===========================================================================
// CommitDurability — 複数commitのWAL位置をまとめるグループfsync。
// 依存: なし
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
type internal CommitDurability
    (sync: WalState -> Result<unit, DbError>, ?durabilityMode: DurabilityMode, ?batchDelayMicros: int) =
    /// 状態を保護するロック。
    let gate = obj ()

    /// 永続化モード。
    let mode = defaultArg durabilityMode DurabilityMode.Full

    /// リーダーがfsyncを始める前の待機時間（マイクロ秒）。
    let batchDelayMicros = max 0 (defaultArg batchDelayMicros 0)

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

    [<TailCall>]
    let rec spin (deadline: int64) =
        if System.Diagnostics.Stopwatch.GetTimestamp() < deadline then
            System.Threading.Thread.SpinWait 50
            spin deadline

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
            let target =
                if batchDelayMicros > 0 then
                    if batchDelayMicros >= 1000 then
                        System.Threading.Thread.Sleep(batchDelayMicros / 1000)
                    else
                        let deadline =
                            System.Diagnostics.Stopwatch.GetTimestamp()
                            + int64 batchDelayMicros * System.Diagnostics.Stopwatch.Frequency / 1_000_000L

                        spin deadline

                    lock gate (fun () ->
                        match state with
                        | SyncState.Leading(synced, _, pending) ->
                            let t = laterOr target pending
                            state <- SyncState.Leading(synced, t, pending)
                            t
                        | _ -> target)
                else
                    target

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
        if mode <> DurabilityMode.Full then
            None
        else
            lock gate (fun () ->
                match state with
                | SyncState.Failed(e, _) -> Some e
                | SyncState.Idle _
                | SyncState.Leading _ -> None)

    /// 登録済みの最大WAL位置（テスト・診断用）。
    member internal _.Pending =
        if mode <> DurabilityMode.Full then
            None
        else
            lock gate (fun () ->
                match state with
                | SyncState.Idle(_, pending)
                | SyncState.Leading(_, _, pending) -> pending
                | SyncState.Failed _ -> None)

    /// 同期対象の位置を登録する。
    member _.Register(pos: WalState) =
        if mode = DurabilityMode.Full then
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
        if mode <> DurabilityMode.Full then
            ret ()
        else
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
    member _.Await(pos: WalState) =
        if mode = DurabilityMode.Full then awaitLoop pos else ret ()

    /// Close時の同期。
    /// Fullは通常のグループコミット、Normalはその場で1回fsync、Offは何もしない。
    member this.SyncOnClose(pos: WalState) =
        match mode with
        | DurabilityMode.Off -> None
        | DurabilityMode.Full ->
            this.Register pos

            match this.Await pos with
            | Ok() -> None
            | Error e -> Some e
        | DurabilityMode.Normal ->
            match protect (fun () -> sync pos) >>= id with
            | Ok() -> None
            | Error e -> Some e
