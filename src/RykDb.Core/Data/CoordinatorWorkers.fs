// ===========================================================================
// CoordinatorWorkers — worker状態・activity・signal・cycle実行。
// 依存: CoordinatorInstall / CoordinatorPins / DbError / Memtable / Version / VersionEdit
// ===========================================================================

namespace RykDb.Core

/// VersionCoordinatorの共通処理。
/// workerのライフサイクル・activity・signal・flush/compactionサイクル。
module internal CoordinatorWorkers =
    /// workerのactivityビット。
    [<Literal>]
    let Idle = 0

    /// workerが処理中のactivityビット。
    [<Literal>]
    let private Busy = 1

    /// 処理待ちがあるactivityビット。
    [<Literal>]
    let private Pending = 2

    /// updateを適用したactivity。
    let private activityAfterUpdateOf update (activity: int) = update activity

    /// activityを差し替えたRunning状態。
    let private runningWithActivityOf (task: System.Threading.Tasks.Task) (activity: int) =
        WorkerState.Running(task, activity)

    /// workerのactivityを更新するループ本体。
    [<TailCall>]
    let rec updateActivity
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        (update: int -> int)
        =
        match workerCell.[workerKey] with
        | WorkerState.Running(task, activity) ->
            let next = activityAfterUpdateOf update activity

            if next = activity then
                activity
            elif
                workerCell.TryUpdate(workerKey, runningWithActivityOf task next, runningWithActivityOf task activity)
            then
                next
            else
                updateActivity workerCell workerKey update
        | WorkerState.NotStarted
        | WorkerState.Starting _
        | WorkerState.Stopped -> Idle

    /// Pendingを立てたactivity。
    let private pendingActivityOf (activity: int) = activity ||| Pending

    /// Pendingを立てたStarting状態。
    let private startingWithPending = WorkerState.Starting true

    /// 「追加の要求あり」を立てるループ本体。
    [<TailCall>]
    let rec markPending
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        =
        match workerCell.[workerKey] with
        | WorkerState.NotStarted
        | WorkerState.Stopped -> true
        | WorkerState.Starting true -> true
        | WorkerState.Starting false ->
            if workerCell.TryUpdate(workerKey, startingWithPending, WorkerState.Starting false) then
                false
            else
                markPending workerCell workerKey
        | WorkerState.Running(task, activity) ->
            if activity &&& Pending <> 0 then
                true
            elif
                workerCell.TryUpdate(
                    workerKey,
                    runningWithActivityOf task (pendingActivityOf activity),
                    runningWithActivityOf task activity
                )
            then
                false
            else
                markPending workerCell workerKey

    /// workerに起床を通知する。
    let signalWork (isPending: unit -> bool) (signal: System.Threading.SemaphoreSlim) =
        if not (isPending ()) && signal.CurrentCount = 0 then
            signal.Release() |> ignore

    /// 実行中の要求を片付ける。
    let finishWork
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        =
        updateActivity workerCell workerKey (fun current -> if current &&& Pending <> 0 then Pending else Idle)
        |> ignore

    /// Busyを立ててPendingを消したactivity。
    let private busyActivityOf (activity: int) = activity ||| Busy &&& ~~~Pending

    /// compaction失敗を記録する状態。
    let private compactionErrorStateOf (e: exn) (state: PublishedState) =
        { state with
            LastCompactionError = Some(DbError.internalError e.Message)
        }

    /// workerループの1ステップ。
    /// シグナルを待ち、タイムアウト時はエラー・凍結memtableの有無だけを見て再試行する。
    [<TailCall>]
    let rec coordinatorStep
        (signal: System.Threading.SemaphoreSlim)
        (cancel: System.Threading.CancellationTokenSource)
        (updateActivityF: (int -> int) -> int)
        (runCycle: int -> unit)
        (publishF: (PublishedState -> PublishedState) -> PublishedState)
        (currentF: unit -> PublishedState)
        (finishWorkF: unit -> unit)
        (baseIntervalMs: int)
        (maxBackoffMs: int)
        (waitMs: int)
        =
        let signaled =
            if waitMs <= 0 then
                signal.Wait()
                true
            else
                signal.Wait waitMs

        if cancel.IsCancellationRequested then
            ()
        else
            let state = currentF ()

            let shouldRun =
                signaled || state.LastCompactionError.IsSome || not (List.isEmpty state.Frozen)

            if shouldRun then
                updateActivityF busyActivityOf |> ignore

                try
                    runCycle 4
                with e ->
                    publishF (compactionErrorStateOf e) |> ignore

                finishWorkF ()

            let nextWait =
                if shouldRun && (currentF ()).LastCompactionError.IsSome then
                    let currentWait = if waitMs <= 0 then 100 else waitMs

                    let doubled =
                        if currentWait > System.Int32.MaxValue / 2 then
                            System.Int32.MaxValue
                        else
                            currentWait * 2

                    min doubled (max 100 maxBackoffMs)
                else
                    baseIntervalMs

            coordinatorStep
                signal
                cancel
                updateActivityF
                runCycle
                publishF
                currentF
                finishWorkF
                baseIntervalMs
                maxBackoffMs
                nextWait

    /// L0がslowdownしきい値を下回るまで待つ。
    [<TailCall>]
    let rec waitSlowdown
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (threshold: int)
        =
        if stateCell.[stateKey].Version.Files.[0].Length >= threshold then
            System.Threading.Thread.Sleep 1
            waitSlowdown stateCell stateKey threshold
        else
            ret ()

    /// 起動予約の状態。
    let private startingState = WorkerState.Starting false

    /// worker起動を予約する。
    [<TailCall>]
    let rec claimStart
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        =
        match workerCell.[workerKey] with
        | WorkerState.NotStarted ->
            if workerCell.TryUpdate(workerKey, startingState, WorkerState.NotStarted) then
                true
            else
                claimStart workerCell workerKey
        | WorkerState.Starting _
        | WorkerState.Running _
        | WorkerState.Stopped -> false

    /// 起動時のactivity（Pendingが立っていればそのまま）。
    let private activityForStartOf (pending: bool) = if pending then Pending else Idle

    /// 起動したtaskをworker状態へ結び付ける。
    [<TailCall>]
    let rec attachStart
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        (task: System.Threading.Tasks.Task)
        =
        match workerCell.[workerKey] with
        | WorkerState.Starting pending ->
            let activity = activityForStartOf pending

            if
                not (workerCell.TryUpdate(workerKey, runningWithActivityOf task activity, WorkerState.Starting pending))
            then
                attachStart workerCell workerKey task
        | _ -> ()

    /// workerを1本起動する（二重起動は無視する）。
    /// 長時間ブロックして回り続ける専用スレッドにする
    /// （スレッドプールだと混雑時に `WaitingToRun` のままcompactionが開始されないことがある）。
    let startWorker
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (wakeIntervalMs: int)
        (maxBackoffMs: int)
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        (signal: System.Threading.SemaphoreSlim)
        (cancel: System.Threading.CancellationTokenSource)
        (runCycle: int -> unit)
        =
        if claimStart workerCell workerKey then
            System.Threading.Tasks.Task.Factory.StartNew(
                (fun () ->
                    coordinatorStep
                        signal
                        cancel
                        (updateActivity workerCell workerKey)
                        runCycle
                        (CoordinatorPins.publish stateCell stateKey)
                        (fun () -> stateCell.[stateKey])
                        (fun () -> finishWork workerCell workerKey)
                        wakeIntervalMs
                        (max 100 maxBackoffMs)
                        wakeIntervalMs),
                System.Threading.CancellationToken.None,
                System.Threading.Tasks.TaskCreationOptions.LongRunning,
                System.Threading.Tasks.TaskScheduler.Default
            )
            |> attachStart workerCell workerKey

    /// 停止状態へ遷移できたか。
    let private tryStopWorker
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        (current: WorkerState)
        =
        workerCell.TryUpdate(workerKey, WorkerState.Stopped, current)

    /// 停止を予約し、実行中のtaskを取り出す。
    [<TailCall>]
    let rec claimShutdown
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        =
        let current = workerCell.[workerKey]

        match current with
        | WorkerState.Stopped -> None
        | WorkerState.NotStarted
        | WorkerState.Starting _ ->
            if tryStopWorker workerCell workerKey current then
                None
            else
                claimShutdown workerCell workerKey
        | WorkerState.Running(task, _) ->
            if tryStopWorker workerCell workerKey current then
                Some task
            else
                claimShutdown workerCell workerKey

    /// 停止済みのtaskをjoinする（例外は無視する）。
    let joinTask (task: System.Threading.Tasks.Task option) =
        task
        |> Option.iter (fun t ->
            try
                t.Wait()
            with _ ->
                ())

    /// workerが未起動・停止、または処理中でないか（テスト用）。
    let workerIdle (workerKey: string) (cell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>) =
        match cell.[workerKey] with
        | WorkerState.Running(_, activity) -> activity = Idle
        | WorkerState.NotStarted
        | WorkerState.Starting _
        | WorkerState.Stopped -> true

    /// workerが処理中または起床待ちか（診断用）。
    let workerBusy (workerKey: string) (cell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>) =
        not (workerIdle workerKey cell)

    /// compactionを1回実行する。
    /// 並列worker時は入力を予約し、他のworkerと同じ入力・範囲を重ねない。
    let private compactOnceOf (ctx: CycleContext) (baseState: PublishedState) =
        if ctx.CompactionWorkers > 1 then
            ctx.Storage.CompactReserved
                baseState.Version
                baseState.ActiveSnapshot
                (fun () -> CoordinatorPins.allocateFileNumber ctx.StateCell ctx.StateKey)
                (fun () -> ctx.Cancel.IsCancellationRequested)
                ctx.IsReserved
                ctx.TryReserveInputs
                ctx.ReleaseReserved
        else
            ctx.Storage.Compact
                baseState.Version
                baseState.ActiveSnapshot
                (fun () -> CoordinatorPins.allocateFileNumber ctx.StateCell ctx.StateKey)
                (fun () -> ctx.Cancel.IsCancellationRequested)

    /// 凍結memtableを1件SSTableへ書き、MANIFESTへ反映して公開する。
    /// 戻り値は「次の凍結memtableへ進んでよいか」。
    let private flushFrozenOnce (ctx: CycleContext) (installCtx: InstallContext) =
        match ctx.FrozenFlush with
        | None -> false
        | Some ops ->
            let state = ctx.StateCell.[ctx.StateKey]

            match state.Frozen with
            | [] -> false
            | batch :: _ ->
                let fileNumber = CoordinatorPins.allocateFileNumber ctx.StateCell ctx.StateKey

                match ops.WriteFrozen fileNumber batch with
                | Error e ->
                    CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                    false
                | Ok meta ->
                    CoordinatorPins.withGate installCtx.InstallGate (fun () ->
                        let current = ctx.StateCell.[ctx.StateKey]

                        if not (current.Frozen |> List.exists (fun f -> f.Id = batch.Id)) then
                            ctx.Storage.DeleteOutputs [ meta ]
                            true
                        else
                            match
                                ctx.Storage.ApplyManifest
                                    current.ManifestNumber
                                    current.Version
                                    (VersionEdit.addFile meta)
                            with
                            | ManifestApplyResult.Applied(version, manifestNumber) ->
                                CoordinatorPins.publish ctx.StateCell ctx.StateKey (fun s ->
                                    { s with
                                        Version = version
                                        ManifestNumber = manifestNumber
                                        Frozen = s.Frozen |> List.filter (fun f -> f.Id <> batch.Id)
                                        LastCompactionError = None
                                        LastCompactionSucceededTicks = System.DateTimeOffset.UtcNow.Ticks
                                    })
                                |> ignore

                                true
                            | ManifestApplyResult.NotApplied e ->
                                ctx.Storage.DeleteOutputs [ meta ]
                                CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                                false
                            | ManifestApplyResult.Unknown e ->
                                match ctx.Storage.OpenManifest() with
                                | Ok(version, manifestNumber) when
                                    Version.allFiles version
                                    |> List.exists (fun f -> f.FileNumber = meta.FileNumber)
                                    ->
                                    CoordinatorPins.publish ctx.StateCell ctx.StateKey (fun s ->
                                        { s with
                                            Version = version
                                            ManifestNumber = manifestNumber
                                            Frozen = s.Frozen |> List.filter (fun f -> f.Id <> batch.Id)
                                            LastCompactionError = None
                                            LastCompactionSucceededTicks = System.DateTimeOffset.UtcNow.Ticks
                                        })
                                    |> ignore

                                    true
                                | _ ->
                                    CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                                    false)

    /// エラー状態を公開してから参照0のファイルをsweepする。
    let private publishAndSweepOf (ctx: CycleContext) (error: DbError option) =
        CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey error
        CoordinatorPins.sweepFiles ctx.Storage.DeleteFile ctx.FileRefs

    /// compactionエラーを記録してsweepする。
    let private publishCompactionError (ctx: CycleContext) (error: DbError) = publishAndSweepOf ctx (Some error)

    /// 出力が無いサイクルを記録してsweepする。
    let private publishNoCompaction (ctx: CycleContext) = publishAndSweepOf ctx None

    /// compactionを最大 `remaining` 回まわす。
    /// 凍結memtableがあればcompactionより先にflushする。
    [<TailCall>]
    let rec runCycle (ctx: CycleContext) (installCtx: InstallContext) (remaining: int) =
        if remaining <= 0 then
            ()
        else
            let baseState = ctx.StateCell.[ctx.StateKey]

            if not (List.isEmpty baseState.Frozen) && ctx.FrozenFlush.IsSome then
                if flushFrozenOnce ctx installCtx && not ctx.Cancel.IsCancellationRequested then
                    runCycle ctx installCtx (remaining - 1)
            else
                match compactOnceOf ctx baseState with
                | Error e -> publishCompactionError ctx e
                | Ok result ->
                    try
                        if List.isEmpty result.Added && List.isEmpty result.Removed then
                            publishNoCompaction ctx
                        else
                            CoordinatorInstall.install installCtx (baseState, result)
                    finally
                        ctx.ReleaseReserved result.Removed

                    if ctx.BytesPerSecond > 0L then
                        let bytes = result.Added |> List.sumBy _.Size

                        if bytes > 0L then
                            let waitMs = min 60000L (bytes * 1000L / ctx.BytesPerSecond)

                            if waitMs > 0L then
                                ctx.Cancel.Token.WaitHandle.WaitOne(int waitMs) |> ignore

                    if not ctx.Cancel.IsCancellationRequested then
                        runCycle ctx installCtx (remaining - 1)

    /// 凍結memtableだけをflushするループ（compaction workerと分離して実行する）。
    [<TailCall>]
    let rec flushFrozenLoop (ctx: CycleContext) (installCtx: InstallContext) (remaining: int) =
        if remaining <= 0 || ctx.Cancel.IsCancellationRequested then
            ()
        else
            let state = ctx.StateCell.[ctx.StateKey]

            if not (List.isEmpty state.Frozen) && ctx.FrozenFlush.IsSome then
                if flushFrozenOnce ctx installCtx then
                    flushFrozenLoop ctx installCtx (remaining - 1)
            else
                ()

    /// 凍結memtableの件数と合計バイト。
    let frozenPressure
        (stateKey: string)
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        =
        let frozen = stateCell.[stateKey].Frozen

        let bytes =
            frozen |> List.sumBy (fun batch -> int64 (Memtable.approxBytes batch.Mem))

        List.length frozen, bytes

    /// 凍結memtableが上限に達しているか。
    let frozenOverLimit
        (maxFrozenCount: int)
        (maxFrozenBytes: int64)
        (stateKey: string)
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        =
        let count, bytes = frozenPressure stateKey stateCell

        maxFrozenCount > 0 && count >= maxFrozenCount
        || maxFrozenBytes > 0L && bytes >= maxFrozenBytes

    /// 凍結memtableが上限を下回るまで待つ（flush workerが drain する）。
    [<TailCall>]
    let rec waitFrozen
        (maxFrozenCount: int)
        (maxFrozenBytes: int64)
        (stateKey: string)
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        =
        if frozenOverLimit maxFrozenCount maxFrozenBytes stateKey stateCell then
            System.Threading.Thread.Sleep 1
            waitFrozen maxFrozenCount maxFrozenBytes stateKey stateCell
        else
            ret ()
