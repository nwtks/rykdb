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
// 依存: CoordinatorCycle / CoordinatorInstall / CoordinatorPins / CoordinatorSchedule / CoordinatorStorage / CoordinatorWorkers / DbError / Flush / PublishedState / StorageEngine / Version
// ===========================================================================

namespace RykDb.Core

/// background compactionの共有状態。
/// `initial` はopen直後のMANIFEST反映済み状態。
type internal VersionCoordinator
    (
        initial: PublishedState,
        oldestSnapshot: unit -> uint64 option,
        storage: CoordinatorStorage,
        ?schedule: CoordinatorSchedule,
        ?frozenFlush: FrozenFlushOps,
        ?observability: Observability
    ) =
    let scheduleOptions = defaultArg schedule CoordinatorSchedule.Default
    let observabilityValue = defaultArg observability Observability.Default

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
            TryReserveInputs = CoordinatorInstall.tryReserveInputs reservedInputs
            ReleaseReserved = CoordinatorInstall.releaseReservedInputs reservedInputs
            Observability = observabilityValue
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
        CoordinatorWorkers.workerBusy workerKey workerCell
        || extraWorkerCells |> Array.exists (CoordinatorWorkers.workerBusy workerKey)

    /// 凍結flush workerが処理中または起床待ちか（診断用）。
    member _.IsFlushing =
        match flushWorkerCell.[flushWorkerKey] with
        | WorkerState.Running(_, activity) -> activity <> CoordinatorWorkers.Idle
        | WorkerState.NotStarted
        | WorkerState.Starting _
        | WorkerState.Stopped -> false

    /// install / MANIFEST追記を直列化する。
    member _.WithInstallGate(f: unit -> 'T) = CoordinatorPins.withGate installGate f

    /// 公開状態をCASで更新する（世代を進め、ファイル番号の後退を防ぐ）。
    member _.Publish(update: PublishedState -> PublishedState) =
        CoordinatorPins.publish stateCell stateKey update

    /// 次に使うファイル番号をCASで予約する。
    member _.AllocateFileNumber() =
        CoordinatorPins.allocateFileNumber stateCell stateKey

    /// L0ファイル数・凍結memtableに応じて書き込みを待つ・拒否する。
    member _.CheckWritePressure() =
        let l0 = stateCell.[stateKey].Version.Files.[0].Length

        if scheduleOptions.L0StopThreshold > 0 && l0 >= scheduleOptions.L0StopThreshold then
            sprintf "L0ファイル数が上限に達しました（%d）" l0 |> DbError.capacity |> err
        elif
            CoordinatorWorkers.frozenOverLimit
                scheduleOptions.MaxFrozenCount
                scheduleOptions.MaxFrozenBytes
                stateKey
                stateCell
        then
            let count, bytes = CoordinatorWorkers.frozenPressure stateKey stateCell
            sprintf "凍結memtableが上限に達しました（%d件, %dバイト）" count bytes |> DbError.capacity |> err
        elif
            scheduleOptions.L0SlowdownThreshold > 0
            && l0 >= scheduleOptions.L0SlowdownThreshold
        then
            CoordinatorWorkers.waitSlowdown stateCell stateKey scheduleOptions.L0SlowdownThreshold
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
            CoordinatorWorkers.frozenOverLimit
                scheduleOptions.MaxFrozenCount
                scheduleOptions.MaxFrozenBytes
                stateKey
                stateCell
        then
            CoordinatorWorkers.waitFrozen
                scheduleOptions.MaxFrozenCount
                scheduleOptions.MaxFrozenBytes
                stateKey
                stateCell
        elif
            scheduleOptions.L0SlowdownThreshold > 0
            && l0 >= scheduleOptions.L0SlowdownThreshold
        then
            CoordinatorWorkers.waitSlowdown stateCell stateKey scheduleOptions.L0SlowdownThreshold
        else
            ret ()

    /// L0・凍結memtableのstopしきい値だけを検査する（待たない。commitのgateの内側で呼ぶ）。
    member _.CheckWritePressureNonBlocking() =
        let l0 = stateCell.[stateKey].Version.Files.[0].Length

        if scheduleOptions.L0StopThreshold > 0 && l0 >= scheduleOptions.L0StopThreshold then
            sprintf "L0ファイル数が上限に達しました（%d）" l0 |> DbError.capacity |> err
        elif
            CoordinatorWorkers.frozenOverLimit
                scheduleOptions.MaxFrozenCount
                scheduleOptions.MaxFrozenBytes
                stateKey
                stateCell
        then
            let count, bytes = CoordinatorWorkers.frozenPressure stateKey stateCell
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
        CoordinatorPins.acquireCall storage.DeleteFile stateCell stateKey versionPins fileRefs

    /// compaction worker群と凍結flush workerへ起床を通知する。
    member _.Signal() =
        CoordinatorWorkers.signalWork (fun () -> CoordinatorWorkers.markPending workerCell workerKey) signal

        extraWorkerCells
        |> Array.iteri (fun i cell ->
            CoordinatorWorkers.signalWork
                (fun () -> CoordinatorWorkers.markPending cell workerKey)
                extraWorkerSignals.[i])

        CoordinatorWorkers.signalWork
            (fun () -> CoordinatorWorkers.markPending flushWorkerCell flushWorkerKey)
            flushSignal

    /// compaction workerと凍結flush workerを起動する（二重起動は無視する）。
    member _.Start() =
        CoordinatorWorkers.startWorker
            stateCell
            stateKey
            scheduleOptions.WakeIntervalMs
            scheduleOptions.MaxBackoffMs
            workerCell
            workerKey
            signal
            cancel
            (fun n -> CoordinatorCycle.runCycle n installCtx cycleCtx)

        CoordinatorWorkers.startWorker
            stateCell
            stateKey
            scheduleOptions.WakeIntervalMs
            scheduleOptions.MaxBackoffMs
            flushWorkerCell
            flushWorkerKey
            flushSignal
            flushCancel
            (fun n ->
                CoordinatorCycle.flushFrozenLoop n installCtx flushCycleCtx
                CoordinatorWorkers.signalWork (fun () -> CoordinatorWorkers.markPending workerCell workerKey) signal

                extraWorkerCells
                |> Array.iteri (fun i cell ->
                    CoordinatorWorkers.signalWork
                        (fun () -> CoordinatorWorkers.markPending cell workerKey)
                        extraWorkerSignals.[i]))

        for i in 0 .. extraWorkerCount - 1 do
            CoordinatorWorkers.startWorker
                stateCell
                stateKey
                scheduleOptions.WakeIntervalMs
                scheduleOptions.MaxBackoffMs
                extraWorkerCells.[i]
                workerKey
                extraWorkerSignals.[i]
                extraWorkerCancels.[i]
                (fun n -> CoordinatorCycle.runCycle n installCtx extraCycleCtxs.[i])

    /// workerを停止し、実行中ならjoinしてから参照0のファイルをsweepする。
    member _.Shutdown() =
        let task = CoordinatorWorkers.claimShutdown workerCell workerKey
        let flushTask = CoordinatorWorkers.claimShutdown flushWorkerCell flushWorkerKey

        let extraTasks =
            extraWorkerCells
            |> Array.mapi (fun i cell ->
                let t = CoordinatorWorkers.claimShutdown cell workerKey
                extraWorkerCancels.[i].Cancel()
                extraWorkerSignals.[i].Release() |> ignore
                t)

        cancel.Cancel()
        flushCancel.Cancel()
        signal.Release() |> ignore
        flushSignal.Release() |> ignore
        CoordinatorWorkers.joinTask task
        CoordinatorWorkers.joinTask flushTask
        extraTasks |> Array.iter CoordinatorWorkers.joinTask
        CoordinatorPins.sweepFiles storage.DeleteFile fileRefs

    /// 閾値に関係なく全レベルを強制compactionする（VACUUM用・同期）。
    /// 古い版とtombstoneを回収する。workerと入力を共有しないよう予約して実行する。
    member _.Vacuum() =
        CoordinatorCycle.vacuumLoop installCtx cycleCtx

    /// テスト用: 全workerが未起動・停止、または処理中でないか。
    member internal _.IsIdle =
        CoordinatorWorkers.workerIdle workerKey workerCell
        && CoordinatorWorkers.workerIdle flushWorkerKey flushWorkerCell
        && extraWorkerCells |> Array.forall (CoordinatorWorkers.workerIdle workerKey)

    /// テスト用: 凍結flush + compactionサイクルを1回だけ同期的に実行する（workerは起動しない）。
    member internal _.RunCycleOnce() =
        { cycleCtx with
            FrozenFlush = frozenFlush
        }
        |> CoordinatorCycle.runCycle 1 installCtx

    /// テスト用: 「signalを消費した後にPendingだけが残った」状態を作る。
    /// `Shutdown` がPendingを見て起床を省略するとworker joinが永久に待つので、
    /// その回帰を再現するために使う（セマフォには追加しない）。
    member internal _.MarkPendingWithoutSignal() =
        CoordinatorWorkers.markPending workerCell workerKey |> ignore

/// VersionCoordinatorの生成と起動設定。
module internal VersionCoordinator =
    /// 凍結memtableをengineの設定でSSTableへ書き出すcallback。
    let private frozenFlushOf (engine: StorageEngine) =
        {
            WriteFrozen =
                fun fileNumber (batch: FrozenMemtable) ->
                    match
                        Flush.writeMemtableSstable
                            engine.Dir
                            fileNumber
                            engine.Compression
                            engine.Sync
                            (Some engine.Runtime.Cache)
                            batch.Mem
                    with
                    | Ok meta ->
                        engine.Runtime.LastFlushError <- None
                        ret meta
                    | Error e ->
                        engine.Runtime.LastFlushError <- Some e
                        err e
        }

    /// StorageEngineの起動設定からworkerのscheduleを作る。
    let private scheduleOf (options: StorageEngineOpenOptions) =
        {
            WakeIntervalMs = options.CompactionIntervalMs
            MaxBackoffMs = options.CompactionMaxBackoffMs
            BytesPerSecond = options.CompactionBytesPerSecond
            L0SlowdownThreshold = options.L0SlowdownThreshold
            L0StopThreshold = options.L0StopThreshold
            MaxFrozenCount = options.MaxFrozenCount
            MaxFrozenBytes = options.MaxFrozenBytes
            CompactionWorkers = options.CompactionWorkers
        }

    /// coordinatorが使うstorageを作る。
    let private coordinatorStorageOf (engine: StorageEngine) (factory: CoordinatorStorageFactory option) =
        match factory with
        | Some create -> create engine
        | None -> CoordinatorStorage.disk engine None None

    /// エンジンの現在状態からbackground compaction用のcoordinatorを作る。
    let create
        (engine: StorageEngine)
        (oldestSnapshot: unit -> uint64 option)
        (storageFactory: CoordinatorStorageFactory option)
        (options: StorageEngineOpenOptions)
        =
        let published = PublishedState.initial engine.Version engine.ManifestNumber

        new VersionCoordinator(
            { published with
                LastCommitSeqNo = StorageEngine.lastSeqNoOf engine
            },
            oldestSnapshot,
            coordinatorStorageOf engine storageFactory,
            schedule = scheduleOf options,
            frozenFlush = frozenFlushOf engine,
            observability = options.Observability
        )
