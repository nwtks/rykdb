// ===========================================================================
// CoordinatorCycle — compaction/flush/VACUUMの1サイクル実行と結果公開。
// 依存: CoordinatorInstall / CoordinatorPins / DbError / Version / VersionEdit
// ===========================================================================

namespace RykDb.Core

/// VersionCoordinatorの共通処理。
/// compaction/flush/VACUUMの1サイクル実行。
module internal CoordinatorCycle =
    /// compactionを1回実行する。
    /// 入力を予約して、他のworkerやVACUUMと同じ入力・範囲を重ねない
    /// （単一workerでも予約する。VACUUMも同時に動き得るため）。
    let private compactOnceOf (ctx: CycleContext) (baseState: PublishedState) =
        ctx.Storage.CompactReserved
            baseState.Version
            baseState.ActiveSnapshot
            (fun () -> CoordinatorPins.allocateFileNumber ctx.StateCell ctx.StateKey)
            (fun () -> ctx.Cancel.IsCancellationRequested)
            ctx.IsReserved
            ctx.TryReserveInputs
            ctx.ReleaseReserved

    /// VACUUMの1ステップの結果。
    [<RequireQualifiedAccess>]
    type private VacuumOutcome =
        /// 強制compactionの候補が無い（済み）。
        | Done
        /// 1回インストールした（続ける）。
        | Installed
        /// 入力を予約できなかった（workerが実行中。少し待って再試行する）。
        | Busy

    /// VACUUMの1ステップ: 強制compactionを1回行う。
    let private vacuumStep (ctx: CycleContext) (installCtx: InstallContext) =
        let state = ctx.StateCell.[ctx.StateKey]

        if not (ctx.Storage.HasForceJob state.Version) then
            ret VacuumOutcome.Done
        else
            match
                ctx.Storage.CompactForce
                    state.Version
                    state.ActiveSnapshot
                    (fun () -> CoordinatorPins.allocateFileNumber ctx.StateCell ctx.StateKey)
                    (fun () -> ctx.Cancel.IsCancellationRequested)
                    ctx.IsReserved
                    ctx.TryReserveInputs
                    ctx.ReleaseReserved
            with
            | Ok result ->
                if List.isEmpty result.Added && List.isEmpty result.Removed then
                    ret VacuumOutcome.Busy
                else
                    let beforeVersion = state.Version

                    try
                        CoordinatorInstall.install installCtx (state, result)
                        let afterVersion = ctx.StateCell.[ctx.StateKey].Version

                        if obj.ReferenceEquals(beforeVersion, afterVersion) then
                            ret VacuumOutcome.Done
                        else
                            ret VacuumOutcome.Installed
                    finally
                        ctx.ReleaseReserved result.Removed
            | Error e -> err e

    /// workerとの予約競合時に再試行する回数（1ミリ秒間隔）。
    [<Literal>]
    let private VacuumBusyRetries = 5000

    /// 強制compactionを繰り返す（VACUUM用・同期）。
    /// workerと予約が競合した回は少し待って再試行する（上限つき）。
    [<TailCall>]
    let rec private vacuumLoopBusy (remainingBusy: int) (ctx: CycleContext) (installCtx: InstallContext) =
        match vacuumStep ctx installCtx with
        | Ok VacuumOutcome.Done -> ret ()
        | Ok VacuumOutcome.Installed -> vacuumLoopBusy VacuumBusyRetries ctx installCtx
        | Ok VacuumOutcome.Busy ->
            if remainingBusy <= 0 then
                ret ()
            else
                System.Threading.Thread.Sleep 1
                vacuumLoopBusy (remainingBusy - 1) ctx installCtx
        | Error e -> err e

    /// 強制compactionを繰り返す（VACUUM用・同期）。
    let vacuumLoop = vacuumLoopBusy VacuumBusyRetries

    /// 凍結memtableを外したVersionを公開する。
    let private publishFrozenState
        (ctx: CycleContext)
        (batchId: int64)
        (version: Version)
        (manifestNumber: ManifestNumber)
        =
        CoordinatorPins.publish ctx.StateCell ctx.StateKey (fun s ->
            { s with
                Version = version
                ManifestNumber = manifestNumber
                Frozen = s.Frozen |> List.filter (fun f -> f.Id <> batchId)
                LastCompactionError = None
                LastCompactionSucceededTicks = System.DateTimeOffset.UtcNow.Ticks
            })
        |> ignore

        true

    /// MANIFEST適用結果を公開して、次の凍結memtableへ進んでよいかを返す。
    let private publishFrozenFlushResult (ctx: CycleContext) (batchId: int64) (meta: FileMetaData) =
        match
            ctx.Storage.ApplyManifest
                ctx.StateCell.[ctx.StateKey].ManifestNumber
                ctx.StateCell.[ctx.StateKey].Version
                (VersionEdit.addFile meta)
        with
        | ManifestApplyResult.Applied(version, manifestNumber) -> publishFrozenState ctx batchId version manifestNumber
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
                publishFrozenState ctx batchId version manifestNumber
            | _ ->
                CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                false

    /// 凍結memtableを1件SSTableへ書き、MANIFESTへ反映して公開する。
    /// 戻り値は「次の凍結memtableへ進んでよいか」。
    let private flushFrozenOnce (ctx: CycleContext) (installCtx: InstallContext) =
        match ctx.FrozenFlush with
        | Some ops ->
            let state = ctx.StateCell.[ctx.StateKey]

            match state.Frozen with
            | [] -> false
            | batch :: _ ->
                let fileNumber = CoordinatorPins.allocateFileNumber ctx.StateCell ctx.StateKey

                match ops.WriteFrozen fileNumber batch with
                | Ok meta ->
                    CoordinatorPins.withGate installCtx.InstallGate (fun () ->
                        let current = ctx.StateCell.[ctx.StateKey]

                        if not (current.Frozen |> List.exists (fun f -> f.Id = batch.Id)) then
                            ctx.Storage.DeleteOutputs [ meta ]
                            true
                        else
                            publishFrozenFlushResult ctx batch.Id meta)
                | Error e ->
                    CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                    false
        | None -> false

    /// エラー状態を公開してから参照0のファイルをsweepする。
    let private publishAndSweepOf (ctx: CycleContext) (error: DbError option) =
        CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey error
        CoordinatorPins.sweepFiles ctx.Storage.DeleteFile ctx.FileRefs

    /// compactionエラーを記録してsweepする。
    let private publishCompactionError (ctx: CycleContext) (error: DbError) = publishAndSweepOf ctx (Some error)

    /// 出力が無いサイクルを記録してsweepする。
    let private publishNoCompaction (ctx: CycleContext) = publishAndSweepOf ctx None

    /// 1回のcompaction結果を公開し、レート制限のために待機する。
    let private applyCompactionResult
        (ctx: CycleContext)
        (installCtx: InstallContext)
        (baseState: PublishedState)
        (result: CompactionResult)
        =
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
                | Ok result ->
                    applyCompactionResult ctx installCtx baseState result

                    if not ctx.Cancel.IsCancellationRequested then
                        runCycle ctx installCtx (remaining - 1)
                | Error e -> publishCompactionError ctx e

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
