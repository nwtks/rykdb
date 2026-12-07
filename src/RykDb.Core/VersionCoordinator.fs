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
    }

/// VersionCoordinatorの共通処理。
module private VersionCoordinatorHelpers =
    /// workerのactivityビット。
    [<Literal>]
    let Idle = 0

    /// workerが処理中のactivityビット。
    [<Literal>]
    let Busy = 1

    /// 処理待ちがあるactivityビット。
    [<Literal>]
    let Pending = 2

    /// `disposableOnce` が解放済みかを持つキー。
    [<Literal>]
    let private OnceGuardKey = "done"

    /// 二重Disposeで参照数を2回減らさないための1回限りの解放。
    let disposableOnce (release: unit -> unit) =
        let guard = System.Collections.Concurrent.ConcurrentDictionary<string, bool>()

        { new System.IDisposable with
            member _.Dispose() =
                if guard.TryAdd(OnceGuardKey, true) then
                    release ()
        }

    /// installGateを取ってfを実行する。
    let withGate (installGate: System.Threading.SemaphoreSlim) (f: unit -> 'T) =
        installGate.Wait()

        try
            f ()
        finally
            installGate.Release() |> ignore

    /// 状態をCASで更新するループ本体。
    [<TailCall>]
    let rec publish
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (update: PublishedState -> PublishedState)
        =
        let current = stateCell.[stateKey]

        let updated =
            update
                { current with
                    Generation = current.Generation + 1L
                }

        let next =
            { updated with
                Version =
                    { updated.Version with
                        NextFileNumber = max updated.Version.NextFileNumber current.Version.NextFileNumber
                    }
            }

        if stateCell.TryUpdate(stateKey, next, current) then
            next
        else
            publish stateCell stateKey update

    /// ファイル番号を1つ予約するループ本体。
    [<TailCall>]
    let rec allocateFileNumber
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        =
        let current = stateCell.[stateKey]
        let number = current.Version.NextFileNumber

        let next =
            { current with
                Version =
                    { current.Version with
                        NextFileNumber = number + 1L
                    }
            }

        if stateCell.TryUpdate(stateKey, next, current) then
            number
        else
            allocateFileNumber stateCell stateKey

    /// ファイルのpin数を増やすループ本体。
    [<TailCall>]
    let rec pinFile
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        =
        match fileRefs.TryGetValue fileNumber with
        | true, state ->
            if not (fileRefs.TryUpdate(fileNumber, { state with Pins = state.Pins + 1 }, state)) then
                pinFile fileRefs fileNumber
        | false, _ ->
            if not (fileRefs.TryAdd(fileNumber, { Pins = 1; Retired = false })) then
                pinFile fileRefs fileNumber

    /// Versionの参照を増やすループ本体。
    [<TailCall>]
    let rec pinVersion
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (version: Version)
        =
        match versionPins.TryGetValue version with
        | true, count ->
            if not (versionPins.TryUpdate(version, count + 1, count)) then
                pinVersion versionPins fileRefs version
        | false, _ ->
            if versionPins.TryAdd(version, 1) then
                Version.allFiles version |> List.iter (fun f -> pinFile fileRefs f.FileNumber)
            else
                pinVersion versionPins fileRefs version

    /// ファイルの参照を減らすループ本体。
    [<TailCall>]
    let rec releaseFile
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        =
        match fileRefs.TryGetValue fileNumber with
        | true, state ->
            if state.Pins <= 0 then
                false
            elif not (fileRefs.TryUpdate(fileNumber, { state with Pins = state.Pins - 1 }, state)) then
                releaseFile deleteFile fileRefs fileNumber
            elif state.Pins > 1 then
                false
            elif state.Retired then
                if fileRefs.TryRemove(System.Collections.Generic.KeyValuePair(fileNumber, { state with Pins = 0 })) then
                    if not (deleteFile fileNumber) then
                        fileRefs.TryAdd(fileNumber, { Pins = 0; Retired = true }) |> ignore

                    true
                else
                    false
            else
                fileRefs.TryRemove(System.Collections.Generic.KeyValuePair(fileNumber, { state with Pins = 0 }))
                |> ignore

                false
        | false, _ -> false

    /// ファイルをretiredにするループ本体。
    [<TailCall>]
    let rec retireFile
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        =
        match fileRefs.TryGetValue fileNumber with
        | true, state ->
            if state.Retired then
                ()
            elif not (fileRefs.TryUpdate(fileNumber, { state with Retired = true }, state)) then
                retireFile fileRefs fileNumber
        | false, _ ->
            if not (fileRefs.TryAdd(fileNumber, { Pins = 0; Retired = true })) then
                retireFile fileRefs fileNumber

    /// retiredかつ参照0のファイルを削除する（失敗したら次回に再試行）。
    let sweepFiles
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        =
        fileRefs.ToArray()
        |> Array.iter (fun pair ->
            if pair.Value.Retired && pair.Value.Pins = 0 then
                if fileRefs.TryRemove(System.Collections.Generic.KeyValuePair(pair.Key, pair.Value)) then
                    if not (deleteFile pair.Key) then
                        fileRefs.TryAdd(pair.Key, { Pins = 0; Retired = true }) |> ignore)

    /// Versionの参照を減らすループ本体。
    [<TailCall>]
    let rec releaseVersion
        (deleteFile: FileNumber -> bool)
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (version: Version)
        =
        match versionPins.TryGetValue version with
        | true, count when count > 1 ->
            if not (versionPins.TryUpdate(version, count - 1, count)) then
                releaseVersion deleteFile versionPins fileRefs version
        | true, 1 ->
            if versionPins.TryRemove(System.Collections.Generic.KeyValuePair(version, 1)) then
                Version.allFiles version
                |> List.iter (fun f -> releaseFile deleteFile fileRefs f.FileNumber |> ignore)

                sweepFiles deleteFile fileRefs
            else
                releaseVersion deleteFile versionPins fileRefs version
        | _ -> ()

    /// Versionのファイル番号集合を返す。
    let fileNumbers (v: Version) =
        Version.allFiles v |> List.map _.FileNumber |> Set.ofList

    /// 2つのVersionが同じファイル集合か。
    let sameFileSet (a: Version) (b: Version) = fileNumbers a = fileNumbers b

    /// 停止要求が出ているか。
    let shouldStop (cancel: System.Threading.CancellationTokenSource) = cancel.IsCancellationRequested

    /// workerのactivityを更新するループ本体。
    [<TailCall>]
    let rec updateActivity
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        (update: int -> int)
        =
        match workerCell.[workerKey] with
        | WorkerState.Running(task, activity) ->
            let next = update activity

            if next = activity then
                activity
            elif
                workerCell.TryUpdate(workerKey, WorkerState.Running(task, next), WorkerState.Running(task, activity))
            then
                next
            else
                updateActivity workerCell workerKey update
        | WorkerState.NotStarted
        | WorkerState.Starting _
        | WorkerState.Stopped -> Idle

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
            if workerCell.TryUpdate(workerKey, WorkerState.Starting true, WorkerState.Starting false) then
                false
            else
                markPending workerCell workerKey
        | WorkerState.Running(task, activity) ->
            if activity &&& Pending <> 0 then
                true
            elif
                workerCell.TryUpdate(
                    workerKey,
                    WorkerState.Running(task, activity ||| Pending),
                    WorkerState.Running(task, activity)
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

    /// workerループの1ステップ。
    [<TailCall>]
    let rec coordinatorStep
        (signal: System.Threading.SemaphoreSlim)
        (cancel: System.Threading.CancellationTokenSource)
        (updateActivityF: (int -> int) -> int)
        (runCycle: int -> unit)
        (publishF: (PublishedState -> PublishedState) -> PublishedState)
        (finishWorkF: unit -> unit)
        =
        signal.Wait()

        if cancel.IsCancellationRequested then
            ()
        else
            updateActivityF (fun current -> current ||| Busy &&& ~~~Pending) |> ignore

            try
                runCycle 4
            with e ->
                publishF (fun state ->
                    { state with
                        LastCompactionError = Some(DbError.internalError e.Message)
                    })
                |> ignore

            finishWorkF ()
            coordinatorStep signal cancel updateActivityF runCycle publishF finishWorkF

    /// worker起動を予約する。
    [<TailCall>]
    let rec claimStart
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        =
        match workerCell.[workerKey] with
        | WorkerState.NotStarted ->
            if workerCell.TryUpdate(workerKey, WorkerState.Starting false, WorkerState.NotStarted) then
                true
            else
                claimStart workerCell workerKey
        | WorkerState.Starting _
        | WorkerState.Running _
        | WorkerState.Stopped -> false

    /// 起動したtaskをworker状態へ結び付ける。
    [<TailCall>]
    let rec attachStart
        (workerCell: System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>)
        (workerKey: string)
        (task: System.Threading.Tasks.Task)
        =
        match workerCell.[workerKey] with
        | WorkerState.Starting pending ->
            let activity = if pending then Pending else Idle

            if
                not (workerCell.TryUpdate(workerKey, WorkerState.Running(task, activity), WorkerState.Starting pending))
            then
                attachStart workerCell workerKey task
        | _ -> ()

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
            if workerCell.TryUpdate(workerKey, WorkerState.Stopped, current) then
                None
            else
                claimShutdown workerCell workerKey
        | WorkerState.Running(task, _) ->
            if workerCell.TryUpdate(workerKey, WorkerState.Stopped, current) then
                Some task
            else
                claimShutdown workerCell workerKey

    /// 現在Versionをpinしたleaseを取得するループ本体。
    [<TailCall>]
    let rec acquireCallLoop
        (deleteFile: FileNumber -> bool)
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        =
        let state = stateCell.[stateKey]
        pinVersion versionPins fileRefs state.Version

        if obj.ReferenceEquals(stateCell.[stateKey], state) then
            state, disposableOnce (fun () -> releaseVersion deleteFile versionPins fileRefs state.Version)
        else
            releaseVersion deleteFile versionPins fileRefs state.Version
            acquireCallLoop deleteFile stateCell stateKey versionPins fileRefs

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
                ActiveSnapshot = oldestNow
                LastCompactionError = Some reason
            })
        |> ignore

    /// インストール失敗を記録する（出力は残す。MANIFESTを読めないときは孤児として扱う）。
    let private publishInstallFailure (ctx: InstallContext) (error: DbError) =
        publish ctx.StateCell ctx.StateKey (fun state ->
            { state with
                LastCompactionError = Some error
            })
        |> ignore

    /// 出力を削除し、インストール失敗を記録する。
    let private publishInstallError (ctx: InstallContext) (result: CompactionResult) (error: DbError) =
        ctx.Storage.DeleteOutputs result.Added
        publishInstallFailure ctx error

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

    /// MANIFEST追記の結果がUnknownのとき、読み直して適用済みかを確かめる。
    /// <remarks>
    /// 読み直しはCURRENTを別のMANIFESTへ切り替えることがある
    /// （追記の巻き戻しで新しい世代を書いた場合）。
    /// その番号を捨てると、以後のflush / compactionがCURRENTの指さないMANIFESTへ追記し、
    /// 再オープン時にその出力がVersionから消える。
    /// </remarks>
    let private resolveUnknownInstall
        (ctx: InstallContext)
        (current: PublishedState)
        (edit: VersionEdit)
        (result: CompactionResult)
        (error: DbError)
        =
        let expected = VersionEdit.apply current.Version edit

        match ctx.Storage.OpenManifest() with
        | Ok(version, manifestNumber) when sameFileSet version expected ->
            publishInstalled ctx result expected manifestNumber
        | Ok(version, manifestNumber) ->
            let referenced = Version.allFiles version |> List.map _.FileNumber |> Set.ofList

            if
                result.Added
                |> List.exists (fun f -> Set.contains f.FileNumber referenced)
                |> not
            then
                ctx.Storage.DeleteOutputs result.Added

            publish ctx.StateCell ctx.StateKey (fun state ->
                { state with
                    ManifestNumber = manifestNumber
                    LastCompactionError = Some error
                })
            |> ignore
        | Error _ -> publishInstallFailure ctx error

    /// compaction結果をMANIFESTへ反映する。
    let install (ctx: InstallContext) (baseState: PublishedState, result: CompactionResult) =
        withGate ctx.InstallGate (fun () ->
            let current = ctx.StateCell.[ctx.StateKey]

            let currentNumbers =
                Version.allFiles current.Version |> List.map _.FileNumber |> Set.ofList

            let oldestNow = oldestSnapshotAt ctx current

            if not (canInstall currentNumbers baseState result oldestNow) then
                publishSkippedInstall ctx baseState result oldestNow
            else
                let edit =
                    {
                        VersionEdit.AddedFiles = result.Added
                        DeletedFiles = result.Removed
                    }

                match ctx.Storage.ApplyManifest current.ManifestNumber current.Version edit with
                | ManifestApplyResult.NotApplied e -> publishInstallError ctx result e
                | ManifestApplyResult.Unknown e -> resolveUnknownInstall ctx current edit result e
                | ManifestApplyResult.Applied(version, manifestNumber) ->
                    publishInstalled ctx result version manifestNumber)

        sweepFiles ctx.Storage.DeleteFile ctx.FileRefs

    /// compactionを最大 `remaining` 回まわす。
    [<TailCall>]
    let rec runCycle (ctx: CycleContext) (installCtx: InstallContext) (remaining: int) =
        if remaining <= 0 then
            ()
        else
            let baseState = ctx.StateCell.[ctx.StateKey]

            match
                ctx.Storage.Compact
                    baseState.Version
                    baseState.ActiveSnapshot
                    (fun () -> allocateFileNumber ctx.StateCell ctx.StateKey)
                    (fun () -> shouldStop ctx.Cancel)
            with
            | Error e ->
                publish ctx.StateCell ctx.StateKey (fun state ->
                    { state with
                        LastCompactionError = Some e
                    })
                |> ignore

                sweepFiles ctx.Storage.DeleteFile ctx.FileRefs
            | Ok result ->
                if List.isEmpty result.Added && List.isEmpty result.Removed then
                    publish ctx.StateCell ctx.StateKey (fun state ->
                        { state with
                            LastCompactionError = None
                        })
                    |> ignore

                    sweepFiles ctx.Storage.DeleteFile ctx.FileRefs
                else
                    install installCtx (baseState, result)

                    if not ctx.Cancel.IsCancellationRequested then
                        runCycle ctx installCtx (remaining - 1)

/// background compactionの共有状態。
/// `initial` はopen直後のMANIFEST反映済み状態。
type internal VersionCoordinator
    (initial: PublishedState, oldestSnapshot: unit -> uint64 option, storage: CoordinatorStorage) =
    /// 公開状態を入れるセルのキー。
    let stateKey = "current"

    /// worker状態を入れるセルのキー。
    let workerKey = "worker"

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

    /// workerのライフサイクルとactivityを1セルで持つ（遷移はCAS 1回）。
    let workerCell =
        System.Collections.Concurrent.ConcurrentDictionary<string, WorkerState>()

    do workerCell.[workerKey] <- WorkerState.NotStarted

    /// MANIFEST反映・採番・installを直列化するgate。
    let installGate = new System.Threading.SemaphoreSlim(1, 1)

    /// workerを停止するためのtoken。
    let cancel = new System.Threading.CancellationTokenSource()

    /// workerを起こすシグナル。
    let signal = new System.Threading.SemaphoreSlim(0, System.Int32.MaxValue)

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

    /// compactionサイクルへ渡す共通文脈。
    let cycleCtx: CycleContext =
        {
            Storage = storage
            StateCell = stateCell
            StateKey = stateKey
            Cancel = cancel
            FileRefs = fileRefs
        }

    /// 現在の状態。
    member _.Current = stateCell.[stateKey]

    /// 直近のcompactionの失敗（成功したらNone）。
    member _.LastCompactionError = stateCell.[stateKey].LastCompactionError

    /// install / MANIFEST追記を直列化する。
    member _.WithInstallGate(f: unit -> 'T) =
        VersionCoordinatorHelpers.withGate installGate f

    member _.Publish(update: PublishedState -> PublishedState) =
        VersionCoordinatorHelpers.publish stateCell stateKey update

    member _.AllocateFileNumber() =
        VersionCoordinatorHelpers.allocateFileNumber stateCell stateKey

    /// 現在Versionのスナップショットと、そのVersionをpinしたleaseを返す。
    /// 同じVersionへの複数leaseはファイル数に比例しない（初回だけ全ファイルをpinする）。
    /// <remarks>
    /// installは「publish -> retire」の順に行うので、
    /// pinしてから状態が変わっていないことを確かめれば、
    /// installGateを取らずに「ファイルが消えないVersion」を掴める
    /// （SELECTがflushを待たない）。
    /// </remarks>
    member _.AcquireCall() =
        VersionCoordinatorHelpers.acquireCallLoop storage.DeleteFile stateCell stateKey versionPins fileRefs

    /// 指定したVersionをpinするleaseを返す。
    /// 走査が呼び出し元のread leaseより長生きする場合に使う。
    /// pin / releaseはCASだけで完結するのでinstallGateを取らない
    /// （point lookupごとに呼ばれるため、MANIFEST追記と競合させない）。
    member _.AcquireVersion(version: Version) =
        VersionCoordinatorHelpers.pinVersion versionPins fileRefs version

        VersionCoordinatorHelpers.disposableOnce (fun () ->
            VersionCoordinatorHelpers.releaseVersion storage.DeleteFile versionPins fileRefs version)

    member _.Signal() =
        VersionCoordinatorHelpers.signalWork
            (fun () -> VersionCoordinatorHelpers.markPending workerCell workerKey)
            signal

    /// workerを起動する。長時間ブロックして回り続ける専用スレッドにする
    /// （スレッドプールだと混雑時に `WaitingToRun` のままcompactionが開始されないことがある）。
    /// 二重起動は無視する。
    member _.Start() =
        if VersionCoordinatorHelpers.claimStart workerCell workerKey then
            System.Threading.Tasks.Task.Factory.StartNew(
                (fun () ->
                    VersionCoordinatorHelpers.coordinatorStep
                        signal
                        cancel
                        (VersionCoordinatorHelpers.updateActivity workerCell workerKey)
                        (VersionCoordinatorHelpers.runCycle cycleCtx installCtx)
                        (VersionCoordinatorHelpers.publish stateCell stateKey)
                        (fun () -> VersionCoordinatorHelpers.finishWork workerCell workerKey)),
                System.Threading.CancellationToken.None,
                System.Threading.Tasks.TaskCreationOptions.LongRunning,
                System.Threading.Tasks.TaskScheduler.Default
            )
            |> VersionCoordinatorHelpers.attachStart workerCell workerKey

    member _.Shutdown() =
        let task = VersionCoordinatorHelpers.claimShutdown workerCell workerKey
        cancel.Cancel()
        signal.Release() |> ignore

        task
        |> Option.iter (fun t ->
            try
                t.Wait()
            with _ ->
                ())

        VersionCoordinatorHelpers.sweepFiles storage.DeleteFile fileRefs

    /// テスト用: compactionサイクルを1回だけ同期的に実行する（workerは起動しない）。
    member internal _.RunCycleOnce() =
        VersionCoordinatorHelpers.runCycle cycleCtx installCtx 1

    member internal _.IsIdle =
        match workerCell.[workerKey] with
        | WorkerState.Running(_, activity) -> activity = VersionCoordinatorHelpers.Idle
        | WorkerState.NotStarted
        | WorkerState.Starting _
        | WorkerState.Stopped -> true

    /// テスト用: 「signalを消費した後にPendingだけが残った」状態を作る。
    /// `Shutdown` がPendingを見て起床を省略するとworker joinが永久に待つので、
    /// その回帰を再現するために使う（セマフォには追加しない）。
    member internal _.MarkPendingWithoutSignal() =
        VersionCoordinatorHelpers.markPending workerCell workerKey |> ignore
