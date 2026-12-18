// ===========================================================================
// VersionCoordinator — background compactionの共有状態。
//
// 不変のStorageEngine / Versionの外側に、MANIFESTに反映済みの現在状態だけを持つ。
// flushとcompaction workerはこのcoordinatorを通してVersionを公開する。
// ストレージ操作はCoordinatorStorage（StorageEngineが実装）へ委譲する。
//
// * 状態はConcurrentDictionaryの単一セル + TryUpdateの末尾再帰CASで更新する。
// * MANIFEST追記・installはinstallGateで直列化し、
//   ファイル番号採番はConcurrentDictionaryのCASで行う。
// * 読み取りはSELECTのみのバッチ単位でVersion全ファイルをpinする。
//   installは入力をretiredにし、refcountが0になってから実ファイルを消す。
// ===========================================================================

namespace RykDb.Core

/// background workerのスケジュールとL0 backpressureの設定。
type internal CoordinatorSchedule =
    {
        /// compaction workerの定期起床間隔（ミリ秒。0で無効）。
        WakeIntervalMs: int
        /// エラー時の指数的backoffの上限（ミリ秒）。
        MaxBackoffMs: int
        /// compaction出力の平均レート上限（バイト/秒。0で無制限）。
        BytesPerSecond: int64
        /// L0ファイル数がこの値以上なら書き込みを待つ（0で無効）。
        L0SlowdownThreshold: int
        /// L0ファイル数がこの値以上なら書き込みを拒否する（0で無効）。
        L0StopThreshold: int
        /// 凍結memtable数の上限（0で無効）。
        MaxFrozenCount: int
        /// 凍結memtableの合計バイト上限（0で無効）。
        MaxFrozenBytes: int64
        /// 並列compactionのworker数（1で単一worker）。
        CompactionWorkers: int
    }

module internal CoordinatorSchedule =
    let Default =
        {
            WakeIntervalMs = 0
            MaxBackoffMs = 30000
            BytesPerSecond = 0L
            L0SlowdownThreshold = 0
            L0StopThreshold = 0
            MaxFrozenCount = 8
            MaxFrozenBytes = 256L * 1024L * 1024L
            CompactionWorkers = 1
        }

/// 凍結memtableをSSTableへ書き出すcallback。
type internal FrozenFlushOps =
    {
        WriteFrozen: FileNumber -> FrozenMemtable -> Result<FileMetaData, DbError>
    }

/// 1ファイルのpin / retired状態。
type private FileRefState = { Pins: int; Retired: bool }

/// compaction workerの状態（未起動 / 起動中 / 実行中 / 停止を1つの値で持つ）。
[<RequireQualifiedAccess>]
type private WorkerState =
    /// まだ起動していない。
    | NotStarted
    /// タスクを作成中（起動の並行呼び出しで2本目を走らせないための予約）。
    | Starting of bool
    /// 起動済み。`activity` は `Idle` / `Busy` / `Pending` のビット和。
    | Running of System.Threading.Tasks.Task * int
    /// 停止済み（終端）。
    | Stopped

/// installに必要な共有状態。
type private InstallContext =
    {
        Storage: CoordinatorStorage
        InstallGate: System.Threading.SemaphoreSlim
        StateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>
        StateKey: string
        OldestSnapshot: unit -> uint64 option
        FileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>
    }

/// compaction 1サイクルに必要な共有状態。
type private CycleContext =
    {
        Storage: CoordinatorStorage
        StateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>
        StateKey: string
        Cancel: System.Threading.CancellationTokenSource
        FileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>
        /// 凍結memtableを書き出すcallback（background flush用）。
        FrozenFlush: FrozenFlushOps option
        /// compaction出力の平均レート上限（バイト/秒。0で無制限）。
        BytesPerSecond: int64
        /// 並列compactionのworker数（1なら予約なしの通常経路）。
        CompactionWorkers: int
        /// 他workerが予約済みの入力ファイルか。
        IsReserved: FileNumber -> bool
        /// 入力ファイルを予約する（既に予約済みならfalse）。
        TryReserveInputs: FileMetaData list -> bool
        /// 入力ファイルの予約を解放する。
        ReleaseReserved: FileMetaData list -> unit
    }

/// VersionCoordinatorの共通処理。
module private VersionCoordinatorHelpers =
    /// workerのactivityビット。
    [<Literal>]
    let Idle = 0

    /// workerが処理中のactivityビット。
    [<Literal>]
    let private Busy = 1

    /// 処理待ちがあるactivityビット。
    [<Literal>]
    let private Pending = 2

    /// `disposableOnce` が解放済みかを持つキー。
    [<Literal>]
    let private OnceGuardKey = "done"

    /// installGateを取ってfを実行する。
    let withGate (installGate: System.Threading.SemaphoreSlim) (f: unit -> 'T) =
        installGate.Wait()

        try
            f ()
        finally
            installGate.Release() |> ignore

    /// CASで公開する次の状態を作る。
    let private nextPublishedStateOf (update: PublishedState -> PublishedState) (current: PublishedState) =
        let updated =
            update
                { current with
                    Generation = current.Generation + 1L
                }

        { updated with
            Version =
                { updated.Version with
                    NextFileNumber = max updated.Version.NextFileNumber current.Version.NextFileNumber
                }
        }

    /// 状態をCASで更新するループ本体。
    [<TailCall>]
    let rec publish
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (update: PublishedState -> PublishedState)
        =
        let current = stateCell.[stateKey]
        let next = nextPublishedStateOf update current

        if stateCell.TryUpdate(stateKey, next, current) then
            next
        else
            publish stateCell stateKey update

    /// ファイル番号を進めた状態。
    let private stateWithNextFileNumberOf (current: PublishedState) (number: FileNumber) =
        { current with
            Version =
                { current.Version with
                    NextFileNumber = number + 1L
                }
        }

    /// ファイル番号を1つ予約するループ本体。
    [<TailCall>]
    let rec allocateFileNumber
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        =
        let current = stateCell.[stateKey]
        let number = current.Version.NextFileNumber
        let next = stateWithNextFileNumberOf current number

        if stateCell.TryUpdate(stateKey, next, current) then
            number
        else
            allocateFileNumber stateCell stateKey

    /// pin数を1増やしたファイル状態。
    let private pinnedFileStateOf (state: FileRefState) = { state with Pins = state.Pins + 1 }

    /// 新規pinのファイル状態。
    let private initialPinnedFile = { Pins = 1; Retired = false }

    /// ファイルのpin数を増やすループ本体。
    [<TailCall>]
    let rec private pinFile
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        =
        match fileRefs.TryGetValue fileNumber with
        | true, state ->
            if not (fileRefs.TryUpdate(fileNumber, pinnedFileStateOf state, state)) then
                pinFile fileRefs fileNumber
        | false, _ ->
            if not (fileRefs.TryAdd(fileNumber, initialPinnedFile)) then
                pinFile fileRefs fileNumber

    /// pin数を1増やしたVersion参照数。
    let private bumpedPinCountOf (count: int) = count + 1

    /// Versionの参照を増やすループ本体。
    [<TailCall>]
    let rec private pinVersion
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (version: Version)
        =
        match versionPins.TryGetValue version with
        | true, count ->
            if not (versionPins.TryUpdate(version, bumpedPinCountOf count, count)) then
                pinVersion versionPins fileRefs version
        | false, _ ->
            if versionPins.TryAdd(version, 1) then
                Version.allFiles version |> List.iter (fun f -> pinFile fileRefs f.FileNumber)
            else
                pinVersion versionPins fileRefs version

    /// pin数を1減らしたファイル状態。
    let private unpinnedFileStateOf (state: FileRefState) = { state with Pins = state.Pins - 1 }

    /// pin数0のファイル状態。
    let private zeroPinnedFileStateOf (state: FileRefState) = { state with Pins = 0 }

    /// retired済み・pin0のファイル状態。
    let private retiredEmptyFile = { Pins = 0; Retired = true }

    /// 参照状態を削除してファイルを消す（失敗したらretired状態で戻す）。
    let private deleteRemovedFileOf
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        (state: FileRefState)
        =
        if fileRefs.TryRemove(System.Collections.Generic.KeyValuePair(fileNumber, state)) then
            if not (deleteFile fileNumber) then
                fileRefs.TryAdd(fileNumber, retiredEmptyFile) |> ignore

            true
        else
            false

    /// retiredファイルを削除し、失敗したら状態を戻す。
    let private removeRetiredFile
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        (state: FileRefState)
        =
        deleteRemovedFileOf deleteFile fileRefs fileNumber (zeroPinnedFileStateOf state)

    /// ファイルの参照を減らすループ本体。
    [<TailCall>]
    let rec private releaseFile
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        =
        match fileRefs.TryGetValue fileNumber with
        | true, state ->
            if state.Pins <= 0 then
                false
            elif not (fileRefs.TryUpdate(fileNumber, unpinnedFileStateOf state, state)) then
                releaseFile deleteFile fileRefs fileNumber
            elif state.Pins > 1 then
                false
            elif state.Retired then
                removeRetiredFile deleteFile fileRefs fileNumber state
            else
                fileRefs.TryRemove(System.Collections.Generic.KeyValuePair(fileNumber, zeroPinnedFileStateOf state))
                |> ignore

                false
        | false, _ -> false

    /// retiredにしたファイル状態。
    let private retiredFileStateOf (state: FileRefState) = { state with Retired = true }

    /// ファイルをretiredにするループ本体。
    [<TailCall>]
    let rec private retireFile
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        =
        match fileRefs.TryGetValue fileNumber with
        | true, state ->
            if state.Retired then
                ()
            elif not (fileRefs.TryUpdate(fileNumber, retiredFileStateOf state, state)) then
                retireFile fileRefs fileNumber
        | false, _ ->
            if not (fileRefs.TryAdd(fileNumber, retiredEmptyFile)) then
                retireFile fileRefs fileNumber

    /// retiredかつ参照0のファイル1つを削除する。
    let private sweepOneFile
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (pair: System.Collections.Generic.KeyValuePair<FileNumber, FileRefState>)
        =
        if pair.Value.Retired && pair.Value.Pins = 0 then
            deleteRemovedFileOf deleteFile fileRefs pair.Key pair.Value |> ignore

    /// retiredかつ参照0のファイルを削除する（失敗したら次回に再試行）。
    let sweepFiles
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        =
        fileRefs.ToArray() |> Array.iter (sweepOneFile deleteFile fileRefs)

    /// Version参照数を1減らす。
    let private decrementedPinCountOf (count: int) = count - 1

    /// Versionの全ファイル参照を解放してsweepする。
    let private releaseVersionFiles
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (version: Version)
        =
        Version.allFiles version
        |> List.iter (fun f -> releaseFile deleteFile fileRefs f.FileNumber |> ignore)

        sweepFiles deleteFile fileRefs

    /// Versionの参照を減らすループ本体。
    [<TailCall>]
    let rec private releaseVersion
        (deleteFile: FileNumber -> bool)
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (version: Version)
        =
        match versionPins.TryGetValue version with
        | true, count when count > 1 ->
            if not (versionPins.TryUpdate(version, decrementedPinCountOf count, count)) then
                releaseVersion deleteFile versionPins fileRefs version
        | true, 1 ->
            if versionPins.TryRemove(System.Collections.Generic.KeyValuePair(version, 1)) then
                releaseVersionFiles deleteFile fileRefs version
            else
                releaseVersion deleteFile versionPins fileRefs version
        | _ -> ()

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
                        (publish stateCell stateKey)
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

    /// 二重Disposeで参照数を2回減らさないための1回限りの解放。
    let private disposableOnce (release: unit -> unit) =
        let guard = System.Collections.Concurrent.ConcurrentDictionary<string, bool>()

        { new System.IDisposable with
            member _.Dispose() =
                if guard.TryAdd(OnceGuardKey, true) then
                    release ()
        }

    /// 現在状態をpinしたleaseを作る。
    let private leaseForStateOf
        (deleteFile: FileNumber -> bool)
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (state: PublishedState)
        =
        state, disposableOnce (fun () -> releaseVersion deleteFile versionPins fileRefs state.Version)

    /// 現在Versionをpinしたleaseを取得するループ本体。
    [<TailCall>]
    let rec acquireCall
        (deleteFile: FileNumber -> bool)
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        =
        let state = stateCell.[stateKey]
        pinVersion versionPins fileRefs state.Version

        if obj.ReferenceEquals(stateCell.[stateKey], state) then
            leaseForStateOf deleteFile versionPins fileRefs state
        else
            releaseVersion deleteFile versionPins fileRefs state.Version
            acquireCall deleteFile stateCell stateKey versionPins fileRefs

    /// Versionが参照するファイル番号集合。
    let private fileNumbersOf (version: Version) =
        Version.allFiles version |> List.map _.FileNumber |> Set.ofList

    /// 現在の最古snapshot（登録が無ければActiveSnapshot）。
    let private oldestSnapshotAt (ctx: InstallContext) (current: PublishedState) =
        match ctx.OldestSnapshot() with
        | Some snapshot -> min current.ActiveSnapshot snapshot
        | None -> current.ActiveSnapshot

    /// 入力が現存し、最古snapshotが開始時より古くならないか。
    let private canInstall
        (currentNumbers: Set<FileNumber>)
        (baseState: PublishedState)
        (result: CompactionResult)
        (oldestNow: uint64)
        =
        result.Removed
        |> List.forall (fun f -> Set.contains f.FileNumber currentNumbers)
        && oldestNow >= baseState.ActiveSnapshot

    /// LastCompactionErrorだけを更新する。
    let private publishErrorOf
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (error: DbError option)
        =
        publish stateCell stateKey (fun state ->
            { state with
                LastCompactionError = error
            })
        |> ignore

    /// GC境界を下げて公開する（入力の消失・snapshotの前進でインストールできないとき）。
    /// スキップ理由を消すと診断も再試行要求も失われるので、競合エラーとして残す。
    let private publishSkippedInstall
        (ctx: InstallContext)
        (baseState: PublishedState)
        (result: CompactionResult)
        (oldestNow: uint64)
        =
        ctx.Storage.DeleteOutputs result.Added

        let reason =
            sprintf
                "compactionのinstallをスキップしました（最古snapshot=%d, 開始時=%d, 入力=%d）"
                oldestNow
                baseState.ActiveSnapshot
                (List.length result.Removed)
            |> DbError.conflict

        publish ctx.StateCell ctx.StateKey (fun state ->
            { state with
                ActiveSnapshot = min state.ActiveSnapshot oldestNow
                LastCompactionError = Some reason
            })
        |> ignore

    /// MANIFESTに反映済みのVersionを公開し、削除済みファイルをretireする。
    let private publishInstalled
        (ctx: InstallContext)
        (result: CompactionResult)
        (version: Version)
        (manifestNumber: ManifestNumber)
        =
        publish ctx.StateCell ctx.StateKey (fun state ->
            { state with
                Version = version
                ManifestNumber = manifestNumber
                LastCompactionError = None
            })
        |> ignore

        result.Removed |> List.iter (fun f -> retireFile ctx.FileRefs f.FileNumber)

    /// インストール失敗を記録する（出力は残す。MANIFESTを読めないときは孤児として扱う）。
    let private publishInstallFailure (ctx: InstallContext) (error: DbError) =
        publishErrorOf ctx.StateCell ctx.StateKey (Some error)

    /// MANIFEST番号だけ判明した不明インストールを記録する。
    let private publishUnknownInstall (ctx: InstallContext) (error: DbError) (manifestNumber: ManifestNumber) =
        publish ctx.StateCell ctx.StateKey (fun state ->
            { state with
                ManifestNumber = manifestNumber
                LastCompactionError = Some error
            })
        |> ignore

    /// CompactionInstallの結果を公開状態へ反映する。
    let private applyInstallOutcomeOf (ctx: InstallContext) (result: CompactionResult) =
        function
        | CompactionInstall.Outcome.Installed(version, manifestNumber) ->
            publishInstalled ctx result version manifestNumber
        | CompactionInstall.Outcome.NotInstalled error -> publishInstallFailure ctx error
        | CompactionInstall.Outcome.Unknown(error, Some manifestNumber) ->
            publishUnknownInstall ctx error manifestNumber
        | CompactionInstall.Outcome.Unknown(error, None) -> publishInstallFailure ctx error

    /// 出力ファイルが現在Versionの同レベルファイル（削除対象を除く）とキー範囲で重なるか。
    /// L1以降はファイルのキー範囲が重ならない不変条件があるので、並列compactionの
    /// 出力が既存ファイルと重なる場合はinstallをスキップする。
    let private outputsOverlap (current: Version) (result: CompactionResult) =
        let removed = result.Removed |> List.map _.FileNumber |> Set.ofList

        result.Added
        |> List.exists (fun added ->
            added.Level >= 1
            && current.Files.[added.Level]
               |> Array.exists (fun existing ->
                   not (Set.contains existing.FileNumber removed)
                   && Bytes.compare added.Largest existing.Smallest >= 0
                   && Bytes.compare existing.Largest added.Smallest >= 0))

    /// compaction結果をMANIFESTへ反映する。
    let private install (ctx: InstallContext) (baseState: PublishedState, result: CompactionResult) =
        withGate ctx.InstallGate (fun () ->
            let current = ctx.StateCell.[ctx.StateKey]
            let currentNumbers = fileNumbersOf current.Version
            let oldestNow = oldestSnapshotAt ctx current

            if not (canInstall currentNumbers baseState result oldestNow) then
                publishSkippedInstall ctx baseState result oldestNow
            elif outputsOverlap current.Version result then
                publishSkippedInstall ctx baseState result oldestNow
            else
                CompactionInstall.apply
                    ctx.Storage.ApplyManifest
                    ctx.Storage.OpenManifest
                    ctx.Storage.DeleteOutputs
                    current.ManifestNumber
                    current.Version
                    result
                |> applyInstallOutcomeOf ctx result)

        sweepFiles ctx.Storage.DeleteFile ctx.FileRefs

    /// compactionを1回実行する。
    /// 並列worker時は入力を予約し、他のworkerと同じ入力・範囲を重ねない。
    let private compactOnceOf (ctx: CycleContext) (baseState: PublishedState) =
        if ctx.CompactionWorkers > 1 then
            ctx.Storage.CompactReserved
                baseState.Version
                baseState.ActiveSnapshot
                (fun () -> allocateFileNumber ctx.StateCell ctx.StateKey)
                (fun () -> ctx.Cancel.IsCancellationRequested)
                ctx.IsReserved
                ctx.TryReserveInputs
                ctx.ReleaseReserved
        else
            ctx.Storage.Compact
                baseState.Version
                baseState.ActiveSnapshot
                (fun () -> allocateFileNumber ctx.StateCell ctx.StateKey)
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
                let fileNumber = allocateFileNumber ctx.StateCell ctx.StateKey

                match ops.WriteFrozen fileNumber batch with
                | Error e ->
                    publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                    false
                | Ok meta ->
                    withGate installCtx.InstallGate (fun () ->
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
                                publish ctx.StateCell ctx.StateKey (fun s ->
                                    { s with
                                        Version = version
                                        ManifestNumber = manifestNumber
                                        Frozen = s.Frozen |> List.filter (fun f -> f.Id <> batch.Id)
                                        LastCompactionError = None
                                    })
                                |> ignore

                                true
                            | ManifestApplyResult.NotApplied e ->
                                ctx.Storage.DeleteOutputs [ meta ]
                                publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                                false
                            | ManifestApplyResult.Unknown e ->
                                match ctx.Storage.OpenManifest() with
                                | Ok(version, manifestNumber) when
                                    Version.allFiles version
                                    |> List.exists (fun f -> f.FileNumber = meta.FileNumber)
                                    ->
                                    publish ctx.StateCell ctx.StateKey (fun s ->
                                        { s with
                                            Version = version
                                            ManifestNumber = manifestNumber
                                            Frozen = s.Frozen |> List.filter (fun f -> f.Id <> batch.Id)
                                            LastCompactionError = None
                                        })
                                    |> ignore

                                    true
                                | _ ->
                                    publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                                    false)

    /// エラー状態を公開してから参照0のファイルをsweepする。
    let private publishAndSweepOf (ctx: CycleContext) (error: DbError option) =
        publishErrorOf ctx.StateCell ctx.StateKey error
        sweepFiles ctx.Storage.DeleteFile ctx.FileRefs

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
                            install installCtx (baseState, result)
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

    /// 入力ファイルを1つずつ予約するループ本体（失敗時は予約済みの番号を返す）。
    [<TailCall>]
    let rec private reserveInputsLoop
        (reservedInputs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, byte>)
        (added: FileNumber list)
        =
        function
        | [] -> Ok added
        | n :: tail ->
            if reservedInputs.TryAdd(n, 0uy) then
                reserveInputsLoop reservedInputs (n :: added) tail
            else
                Error added

    /// 入力ファイルを予約する（1つでも予約済みがあれば何も予約せずfalse）。
    let tryReserveInputs
        (reservedInputs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, byte>)
        (files: FileMetaData list)
        =
        match files |> List.map _.FileNumber |> reserveInputsLoop reservedInputs [] with
        | Ok _ -> true
        | Error added ->
            added |> List.iter (fun n -> reservedInputs.TryRemove n |> ignore)
            false

    /// 入力ファイルの予約を解放する。
    let releaseReservedInputs
        (reservedInputs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, byte>)
        (files: FileMetaData list)
        =
        files |> List.iter (fun f -> reservedInputs.TryRemove f.FileNumber |> ignore)

/// background compactionの共有状態。
/// `initial` はopen直後のMANIFEST反映済み状態。
type internal VersionCoordinator
    (
        initial: PublishedState,
        oldestSnapshot: unit -> uint64 option,
        storage: CoordinatorStorage,
        ?schedule: CoordinatorSchedule,
        ?frozenFlush: FrozenFlushOps
    ) =
    let scheduleOptions = defaultArg schedule CoordinatorSchedule.Default

    /// 公開状態を入れるセルのキー。
    let stateKey = "current"

    /// 公開状態（1セル）。
    let stateCell =
        System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>()

    do stateCell.[stateKey] <- initial

    /// ファイル番号ごとの参照状態。
    let fileRefs =
        System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>()

    /// Version単位の参照数。最初のleaseでファイルをpinし、最後のleaseでreleaseする。
    /// 参照等価で数える（構造が同じ別のVersionを取り違えない）。
    let versionPins =
        System.Collections.Concurrent.ConcurrentDictionary<Version, int> HashIdentity.Reference

    /// worker状態を入れるセルのキー。
    let workerKey = "worker"

    /// workerのライフサイクルとactivityを1セルで持つ（遷移はCAS 1回）。
    let workerCell =
        System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>()

    do workerCell.[workerKey] <- WorkerState.NotStarted

    /// 凍結flush worker状態を入れるセルのキー。
    let flushWorkerKey = "flushWorker"

    /// 凍結flush workerのライフサイクルとactivity（compactionと分離）。
    let flushWorkerCell =
        System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>()

    do flushWorkerCell.[flushWorkerKey] <- WorkerState.NotStarted

    /// 凍結flush workerを停止するためのtoken。
    let flushCancel = new System.Threading.CancellationTokenSource()

    /// 凍結flush workerを起こすシグナル。
    let flushSignal = new System.Threading.SemaphoreSlim(0, System.Int32.MaxValue)

    /// MANIFEST反映・採番・installを直列化するgate。
    let installGate = new System.Threading.SemaphoreSlim(1, 1)

    /// workerを停止するためのtoken。
    let cancel = new System.Threading.CancellationTokenSource()

    /// workerを起こすシグナル。
    let signal = new System.Threading.SemaphoreSlim(0, System.Int32.MaxValue)

    /// 並列compaction中の入力ファイル予約。
    let reservedInputs =
        System.Collections.Concurrent.ConcurrentDictionary<FileNumber, byte>()

    /// install経路へ渡す共通文脈。
    let installCtx: InstallContext =
        {
            Storage = storage
            InstallGate = installGate
            StateCell = stateCell
            StateKey = stateKey
            OldestSnapshot = oldestSnapshot
            FileRefs = fileRefs
        }

    /// compactionサイクルへ渡す共通文脈（凍結flushは専用workerが担う）。
    let cycleCtx: CycleContext =
        {
            Storage = storage
            StateCell = stateCell
            StateKey = stateKey
            Cancel = cancel
            FileRefs = fileRefs
            FrozenFlush = None
            BytesPerSecond = scheduleOptions.BytesPerSecond
            CompactionWorkers = scheduleOptions.CompactionWorkers
            IsReserved = fun n -> reservedInputs.ContainsKey n
            TryReserveInputs = VersionCoordinatorHelpers.tryReserveInputs reservedInputs
            ReleaseReserved = VersionCoordinatorHelpers.releaseReservedInputs reservedInputs
        }

    /// 並列compactionの追加worker数（worker 0はこのクラスの既存worker）。
    let extraWorkerCount = max 0 (scheduleOptions.CompactionWorkers - 1)

    let extraWorkerCells =
        Array.init extraWorkerCount (fun _ ->
            let cell = System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>()
            cell.[workerKey] <- WorkerState.NotStarted
            cell)

    let extraWorkerSignals =
        Array.init extraWorkerCount (fun _ -> new System.Threading.SemaphoreSlim(0, System.Int32.MaxValue))

    let extraWorkerCancels =
        Array.init extraWorkerCount (fun _ -> new System.Threading.CancellationTokenSource())

    let extraCycleCtxs =
        Array.init extraWorkerCount (fun i ->
            { cycleCtx with
                Cancel = extraWorkerCancels.[i]
            })

    /// 凍結flushサイクルへ渡す共通文脈。
    let flushCycleCtx: CycleContext =
        { cycleCtx with
            Cancel = flushCancel
            FrozenFlush = frozenFlush
        }

    /// 現在の状態。
    member _.Current = stateCell.[stateKey]

    /// 直近のcompactionの失敗（成功したらNone）。
    member _.LastCompactionError = stateCell.[stateKey].LastCompactionError

    /// compaction workerが処理中または起床待ちか（診断用）。
    /// 並列worker時はいずれか1本が処理中ならtrue。
    member _.IsWorking =
        VersionCoordinatorHelpers.workerBusy workerKey workerCell
        || extraWorkerCells
           |> Array.exists (VersionCoordinatorHelpers.workerBusy workerKey)

    /// 凍結flush workerが処理中または起床待ちか（診断用）。
    member _.IsFlushing =
        match flushWorkerCell.[flushWorkerKey] with
        | WorkerState.Running(_, activity) -> activity <> VersionCoordinatorHelpers.Idle
        | WorkerState.NotStarted
        | WorkerState.Starting _
        | WorkerState.Stopped -> false

    /// install / MANIFEST追記を直列化する。
    member _.WithInstallGate(f: unit -> 'T) =
        VersionCoordinatorHelpers.withGate installGate f

    /// 公開状態をCASで更新する（世代を進め、ファイル番号の後退を防ぐ）。
    member _.Publish(update: PublishedState -> PublishedState) =
        VersionCoordinatorHelpers.publish stateCell stateKey update

    /// 次に使うファイル番号をCASで予約する。
    member _.AllocateFileNumber() =
        VersionCoordinatorHelpers.allocateFileNumber stateCell stateKey

    /// L0ファイル数・凍結memtableに応じて書き込みを待つ・拒否する。
    member _.CheckWritePressure() =
        let l0 = stateCell.[stateKey].Version.Files.[0].Length

        if scheduleOptions.L0StopThreshold > 0 && l0 >= scheduleOptions.L0StopThreshold then
            sprintf "L0ファイル数が上限に達しました（%d）" l0 |> DbError.capacity |> err
        elif
            VersionCoordinatorHelpers.frozenOverLimit
                scheduleOptions.MaxFrozenCount
                scheduleOptions.MaxFrozenBytes
                stateKey
                stateCell
        then
            let count, bytes = VersionCoordinatorHelpers.frozenPressure stateKey stateCell
            sprintf "凍結memtableが上限に達しました（%d件, %dバイト）" count bytes |> DbError.capacity |> err
        elif
            scheduleOptions.L0SlowdownThreshold > 0
            && l0 >= scheduleOptions.L0SlowdownThreshold
        then
            VersionCoordinatorHelpers.waitSlowdown stateCell stateKey scheduleOptions.L0SlowdownThreshold
        else
            ret ()

    /// 書き込み操作の前に、writeGateの外でL0・凍結memtableのslowdownを待つ。
    /// stopしきい値の拒否は `CheckWritePressureNonBlocking` に残す
    /// （commitのCapacityError→自動rollbackの扱いを変えないため）。
    member _.WaitForWritePressure() =
        let l0 = stateCell.[stateKey].Version.Files.[0].Length

        if scheduleOptions.L0StopThreshold > 0 && l0 >= scheduleOptions.L0StopThreshold then
            ret ()
        elif
            VersionCoordinatorHelpers.frozenOverLimit
                scheduleOptions.MaxFrozenCount
                scheduleOptions.MaxFrozenBytes
                stateKey
                stateCell
        then
            VersionCoordinatorHelpers.waitFrozen
                scheduleOptions.MaxFrozenCount
                scheduleOptions.MaxFrozenBytes
                stateKey
                stateCell
        elif
            scheduleOptions.L0SlowdownThreshold > 0
            && l0 >= scheduleOptions.L0SlowdownThreshold
        then
            VersionCoordinatorHelpers.waitSlowdown stateCell stateKey scheduleOptions.L0SlowdownThreshold
        else
            ret ()

    /// L0・凍結memtableのstopしきい値だけを検査する（待たない。commitのgateの内側で呼ぶ）。
    member _.CheckWritePressureNonBlocking() =
        let l0 = stateCell.[stateKey].Version.Files.[0].Length

        if scheduleOptions.L0StopThreshold > 0 && l0 >= scheduleOptions.L0StopThreshold then
            sprintf "L0ファイル数が上限に達しました（%d）" l0 |> DbError.capacity |> err
        elif
            VersionCoordinatorHelpers.frozenOverLimit
                scheduleOptions.MaxFrozenCount
                scheduleOptions.MaxFrozenBytes
                stateKey
                stateCell
        then
            let count, bytes = VersionCoordinatorHelpers.frozenPressure stateKey stateCell
            sprintf "凍結memtableが上限に達しました（%d件, %dバイト）" count bytes |> DbError.capacity |> err
        else
            ret ()

    /// 現在Versionのスナップショットと、そのVersionをpinしたleaseを返す。
    /// 同じVersionへの複数leaseはファイル数に比例しない（初回だけ全ファイルをpinする）。
    /// <remarks>
    /// installは「publish -> retire」の順に行うので、
    /// pinしてから状態が変わっていないことを確かめれば、
    /// installGateを取らずに「ファイルが消えないVersion」を掴める
    /// （SELECTがflushを待たない）。
    /// </remarks>
    member _.AcquireCall() =
        VersionCoordinatorHelpers.acquireCall storage.DeleteFile stateCell stateKey versionPins fileRefs

    /// compaction worker群と凍結flush workerへ起床を通知する。
    member _.Signal() =
        VersionCoordinatorHelpers.signalWork
            (fun () -> VersionCoordinatorHelpers.markPending workerCell workerKey)
            signal

        extraWorkerCells
        |> Array.iteri (fun i cell ->
            VersionCoordinatorHelpers.signalWork
                (fun () -> VersionCoordinatorHelpers.markPending cell workerKey)
                extraWorkerSignals.[i])

        VersionCoordinatorHelpers.signalWork
            (fun () -> VersionCoordinatorHelpers.markPending flushWorkerCell flushWorkerKey)
            flushSignal

    /// compaction workerと凍結flush workerを起動する（二重起動は無視する）。
    member _.Start() =
        VersionCoordinatorHelpers.startWorker
            stateCell
            stateKey
            scheduleOptions.WakeIntervalMs
            scheduleOptions.MaxBackoffMs
            workerCell
            workerKey
            signal
            cancel
            (VersionCoordinatorHelpers.runCycle cycleCtx installCtx)

        VersionCoordinatorHelpers.startWorker
            stateCell
            stateKey
            scheduleOptions.WakeIntervalMs
            scheduleOptions.MaxBackoffMs
            flushWorkerCell
            flushWorkerKey
            flushSignal
            flushCancel
            (fun n ->
                VersionCoordinatorHelpers.flushFrozenLoop flushCycleCtx installCtx n

                VersionCoordinatorHelpers.signalWork
                    (fun () -> VersionCoordinatorHelpers.markPending workerCell workerKey)
                    signal

                extraWorkerCells
                |> Array.iteri (fun i cell ->
                    VersionCoordinatorHelpers.signalWork
                        (fun () -> VersionCoordinatorHelpers.markPending cell workerKey)
                        extraWorkerSignals.[i]))

        for i in 0 .. extraWorkerCount - 1 do
            VersionCoordinatorHelpers.startWorker
                stateCell
                stateKey
                scheduleOptions.WakeIntervalMs
                scheduleOptions.MaxBackoffMs
                extraWorkerCells.[i]
                workerKey
                extraWorkerSignals.[i]
                extraWorkerCancels.[i]
                (VersionCoordinatorHelpers.runCycle extraCycleCtxs.[i] installCtx)

    /// workerを停止し、実行中ならjoinしてから参照0のファイルをsweepする。
    member _.Shutdown() =
        let task = VersionCoordinatorHelpers.claimShutdown workerCell workerKey

        let flushTask =
            VersionCoordinatorHelpers.claimShutdown flushWorkerCell flushWorkerKey

        let extraTasks =
            extraWorkerCells
            |> Array.mapi (fun i cell ->
                let t = VersionCoordinatorHelpers.claimShutdown cell workerKey
                extraWorkerCancels.[i].Cancel()
                extraWorkerSignals.[i].Release() |> ignore
                t)

        cancel.Cancel()
        flushCancel.Cancel()
        signal.Release() |> ignore
        flushSignal.Release() |> ignore
        VersionCoordinatorHelpers.joinTask task
        VersionCoordinatorHelpers.joinTask flushTask
        extraTasks |> Array.iter VersionCoordinatorHelpers.joinTask
        VersionCoordinatorHelpers.sweepFiles storage.DeleteFile fileRefs

    /// テスト用: 全workerが未起動・停止、または処理中でないか。
    member internal _.IsIdle =
        VersionCoordinatorHelpers.workerIdle workerKey workerCell
        && VersionCoordinatorHelpers.workerIdle flushWorkerKey flushWorkerCell
        && extraWorkerCells
           |> Array.forall (VersionCoordinatorHelpers.workerIdle workerKey)

    /// テスト用: 凍結flush + compactionサイクルを1回だけ同期的に実行する（workerは起動しない）。
    member internal _.RunCycleOnce() =
        let ctx =
            { cycleCtx with
                FrozenFlush = frozenFlush
            }

        VersionCoordinatorHelpers.runCycle ctx installCtx 1

    /// テスト用: 「signalを消費した後にPendingだけが残った」状態を作る。
    /// `Shutdown` がPendingを見て起床を省略するとworker joinが永久に待つので、
    /// その回帰を再現するために使う（セマフォには追加しない）。
    member internal _.MarkPendingWithoutSignal() =
        VersionCoordinatorHelpers.markPending workerCell workerKey |> ignore
