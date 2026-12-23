// ===========================================================================
// CoordinatorWorkers — worker状態・activity・signal・待機。
// 依存: CoordinatorPins / DbError / Memtable / Version
// ===========================================================================

namespace RykDb.Core

/// VersionCoordinatorの共通処理。
/// workerのライフサイクル・activity・signal・待機。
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
    let rec private updateActivity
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
    let private finishWork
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

    /// このステップでcycleを回すべきか（シグナル・エラー・凍結memtable）。
    let private shouldRunOf (signaled: bool) (state: PublishedState) =
        signaled || state.LastCompactionError.IsSome || not (List.isEmpty state.Frozen)

    /// cycleを1回実行し、activityとエラー状態を片付ける。
    let private runStepIfNeeded
        (updateActivityF: (int -> int) -> int)
        (runCycle: int -> unit)
        (publishF: (PublishedState -> PublishedState) -> PublishedState)
        (finishWorkF: unit -> unit)
        =
        updateActivityF busyActivityOf |> ignore

        try
            runCycle 4
        with e ->
            publishF (compactionErrorStateOf e) |> ignore

        finishWorkF ()

    /// 次回の待機時間を求める（compactionエラー時はバックオフする）。
    let private nextWaitOf
        (shouldRun: bool)
        (currentF: unit -> PublishedState)
        (waitMs: int)
        (baseIntervalMs: int)
        (maxBackoffMs: int)
        =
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

    /// workerループの1ステップ。
    /// シグナルを待ち、タイムアウト時はエラー・凍結memtableの有無だけを見て再試行する。
    [<TailCall>]
    let rec private coordinatorStep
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
            let shouldRun = shouldRunOf signaled (currentF ())

            if shouldRun then
                runStepIfNeeded updateActivityF runCycle publishF finishWorkF

            let nextWait = nextWaitOf shouldRun currentF waitMs baseIntervalMs maxBackoffMs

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
    let rec private claimStart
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
    let rec private attachStart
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
