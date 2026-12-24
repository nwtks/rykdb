// ===========================================================================
// CoordinatorCycle — compaction/flush/VACUUMの1サイクル実行と結果公開。
// 依存: CoordinatorInstall / CoordinatorPins / DbError / Observability / Version / VersionEdit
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

    /// 完了したflushを観測へ記録する。
    let private observeFlush (ctx: CycleContext) (elapsedMs: float) =
        Observability.recordDuration OperationKind.Flush elapsedMs
        Observability.info OperationKind.Flush "凍結memtableをflushしました" [ ("elapsedMs", box elapsedMs) ] ctx.Observability

    /// flush失敗を観測へ記録する。
    let private observeFlushError (ctx: CycleContext) (e: DbError) =
        Observability.error
            OperationKind.Flush
            "凍結memtableのflushに失敗しました"
            [ "code", box e.Code; "message", box e.Message ]
            ctx.Observability

    /// compactionの完了を観測へ記録する。
    let private observeCompaction (ctx: CycleContext) (elapsedMs: float) (result: CompactionResult) =
        Observability.recordDuration OperationKind.Compaction elapsedMs

        Observability.info
            OperationKind.Compaction
            "compactionを適用しました"
            [
                "added", box (List.length result.Added)
                "removed", box (List.length result.Removed)
                "droppedVersions", box result.DroppedVersions
                "droppedTombstones", box result.DroppedTombstones
                "elapsedMs", box elapsedMs
            ]
            ctx.Observability

    /// compactionの失敗を観測へ記録する。
    let private observeCompactionError (ctx: CycleContext) (e: DbError) =
        Observability.error
            OperationKind.Compaction
            "compactionに失敗しました"
            [ "code", box e.Code; "message", box e.Message ]
            ctx.Observability

    /// VACUUMの1ステップの結果。
    [<RequireQualifiedAccess>]
    type private VacuumOutcome =
        /// 強制compactionの候補が無い（済み）。
        | Done
        /// 1回インストールした（続ける。作ったファイル番号を返す）。
        | Installed of FileNumber list
        /// 入力を予約できなかった（workerが実行中。少し待って再試行する）。
        | Busy

    /// 同じVACUUM実行で作った最下位の出力を除く判定。
    let private producedSkip (produced: Set<FileNumber>) (level: int) (fileNumber: FileNumber) =
        level = Levels.Max && Set.contains fileNumber produced

    /// VACUUMで使うGC境界。
    /// 登録済みの最古snapshotと公開状態の境界の安全側を採る。
    /// 誰もsnapshotを持っていなければ最後のcommitの次まで進める
    /// （古いsnapshotが終了した後も公開状態の境界が残り、回収できないのを防ぐ）。
    let private vacuumActiveSnapshot (installCtx: InstallContext) (state: PublishedState) =
        let nextSeqNo =
            if state.LastCommitSeqNo = System.UInt64.MaxValue then
                state.LastCommitSeqNo
            else
                state.LastCommitSeqNo + 1UL

        match installCtx.OldestSnapshot() with
        | Some snapshot ->
            if state.ActiveSnapshot = 0UL then
                snapshot
            else
                min state.ActiveSnapshot snapshot
        | None ->
            if state.ActiveSnapshot = 0UL then
                nextSeqNo
            else
                max state.ActiveSnapshot nextSeqNo

    /// VACUUMの強制compaction結果をインストールし、続行可否を返す。
    let private installVacuumResult
        (ctx: CycleContext)
        (installCtx: InstallContext)
        (state: PublishedState)
        (result: CompactionResult)
        =
        let beforeVersion = state.Version

        try
            match CoordinatorInstall.install result state installCtx with
            | CoordinatorInstall.InstallOutcome.Installed ->
                let afterVersion = ctx.StateCell.[ctx.StateKey].Version

                if obj.ReferenceEquals(beforeVersion, afterVersion) then
                    ret VacuumOutcome.Done
                else
                    ret (VacuumOutcome.Installed(result.Added |> List.map _.FileNumber))
            | CoordinatorInstall.InstallOutcome.Skipped _ -> ret VacuumOutcome.Busy
            | CoordinatorInstall.InstallOutcome.Failed e -> err e
        finally
            ctx.ReleaseReserved result.Removed

    /// VACUUMの1ステップ: 強制compactionを1回行う。
    let private vacuumStep (ctx: CycleContext) (installCtx: InstallContext) (produced: Set<FileNumber>) =
        let state = ctx.StateCell.[ctx.StateKey]

        if not (ctx.Storage.HasForceJob state.Version (producedSkip produced)) then
            ret VacuumOutcome.Done
        else
            let selectable level fileNumber =
                ctx.IsReserved fileNumber || producedSkip produced level fileNumber

            ctx.Storage.CompactForce
                state.Version
                (vacuumActiveSnapshot installCtx state)
                (fun () -> CoordinatorPins.allocateFileNumber ctx.StateCell ctx.StateKey)
                (fun () -> ctx.Cancel.IsCancellationRequested)
                selectable
                ctx.TryReserveInputs
                ctx.ReleaseReserved
            >>= fun result ->
                if List.isEmpty result.Added && List.isEmpty result.Removed then
                    ret VacuumOutcome.Busy
                else
                    installVacuumResult ctx installCtx state result

    /// workerとの予約競合時に再試行する回数（1ミリ秒間隔）。
    [<Literal>]
    let private VacuumBusyRetries = 5000

    /// 強制compactionを繰り返す（VACUUM用・同期）。
    /// workerと予約が競合した回は少し待って再試行する（上限つき）。
    /// 作ったファイルは最下位では選ばない（同じファイルを繰り返さないため）。
    [<TailCall>]
    let rec private vacuumLoopBusy
        (remainingBusy: int)
        (produced: Set<FileNumber>)
        (ctx: CycleContext)
        (installCtx: InstallContext)
        =
        match vacuumStep ctx installCtx produced with
        | Ok VacuumOutcome.Done -> ret ()
        | Ok(VacuumOutcome.Installed added) ->
            let produced' = Set.union produced (Set.ofList added)
            vacuumLoopBusy VacuumBusyRetries produced' ctx installCtx
        | Ok VacuumOutcome.Busy ->
            if remainingBusy <= 0 then
                ret ()
            else
                System.Threading.Thread.Sleep 1
                vacuumLoopBusy (remainingBusy - 1) produced ctx installCtx
        | Error e -> err e

    /// 強制compactionを繰り返す（VACUUM用・同期）。
    let vacuumLoop (installCtx: InstallContext) (ctx: CycleContext) =
        vacuumLoopBusy VacuumBusyRetries Set.empty ctx installCtx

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

    /// 凍結memtableのflush結果。
    [<RequireQualifiedAccess>]
    type private FrozenFlushOutcome =
        /// 1件flushして公開した。
        | Flushed
        /// 既に公開解除されたbatchで、何もせず次へ進む。
        | Skipped
        /// flushに失敗した（診断へ記録済み）。
        | Failed of DbError
        /// 対象の凍結memtableが無い。
        | Stopped

    /// MANIFEST適用結果を公開し、失敗は理由を返す。
    let private publishFrozenFlushResult (ctx: CycleContext) (batchId: int64) (meta: FileMetaData) =
        match
            ctx.Storage.ApplyManifest
                ctx.StateCell.[ctx.StateKey].ManifestNumber
                ctx.StateCell.[ctx.StateKey].Version
                (VersionEdit.addFile meta)
        with
        | ManifestApplyResult.Applied(version, manifestNumber) ->
            publishFrozenState ctx batchId version manifestNumber
            ret ()
        | ManifestApplyResult.NotApplied e ->
            ctx.Storage.DeleteOutputs [ meta ]
            CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey (Some e)
            err e
        | ManifestApplyResult.Unknown e ->
            match ctx.Storage.OpenManifest() with
            | Ok(version, manifestNumber) when
                Version.allFiles version
                |> List.exists (fun f -> f.FileNumber = meta.FileNumber)
                ->
                publishFrozenState ctx batchId version manifestNumber
                ret ()
            | _ ->
                CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                err e

    /// 書き出した凍結memtableのmetaをInstallGate内で反映する。
    let private publishFrozenMeta
        (ctx: CycleContext)
        (installCtx: InstallContext)
        (batchId: int64)
        (meta: FileMetaData)
        =
        CoordinatorPins.withGate installCtx.InstallGate (fun () ->
            let current = ctx.StateCell.[ctx.StateKey]

            if not (current.Frozen |> List.exists (fun f -> f.Id = batchId)) then
                ctx.Storage.DeleteOutputs [ meta ]
                FrozenFlushOutcome.Skipped
            else
                match publishFrozenFlushResult ctx batchId meta with
                | Ok() -> FrozenFlushOutcome.Flushed
                | Error e -> FrozenFlushOutcome.Failed e)

    /// 凍結memtableを1件SSTableへ書き、MANIFESTへ反映して公開する。
    let private flushFrozenOnce (ctx: CycleContext) (installCtx: InstallContext) =
        match ctx.FrozenFlush with
        | Some ops ->
            let state = ctx.StateCell.[ctx.StateKey]

            match state.Frozen with
            | [] -> FrozenFlushOutcome.Stopped
            | batch :: _ ->
                let fileNumber = CoordinatorPins.allocateFileNumber ctx.StateCell ctx.StateKey

                match ops.WriteFrozen fileNumber batch with
                | Ok meta -> publishFrozenMeta ctx installCtx batch.Id meta
                | Error e ->
                    CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey (Some e)
                    FrozenFlushOutcome.Failed e
        | None -> FrozenFlushOutcome.Stopped

    /// エラー状態を公開してから参照0のファイルをsweepする。
    let private publishAndSweepOf (ctx: CycleContext) (error: DbError option) =
        CoordinatorInstall.publishErrorOf ctx.StateCell ctx.StateKey error
        CoordinatorPins.sweepFiles ctx.Storage.DeleteFile ctx.FileRefs

    /// compactionエラーを記録してsweepする。
    let private publishCompactionError (ctx: CycleContext) (error: DbError) = publishAndSweepOf ctx (Some error)

    /// 出力が無いサイクルを記録してsweepする。
    let private publishNoCompaction (ctx: CycleContext) = publishAndSweepOf ctx None

    /// compaction結果をインストールする（出力が無ければNone）。予約は必ず解放する。
    let private installCompactionResult
        (ctx: CycleContext)
        (installCtx: InstallContext)
        (baseState: PublishedState)
        (result: CompactionResult)
        =
        try
            if List.isEmpty result.Added && List.isEmpty result.Removed then
                publishNoCompaction ctx
                None
            else
                Some(CoordinatorInstall.install result baseState installCtx)
        finally
            ctx.ReleaseReserved result.Removed

    /// 出力バイト数に応じてレート制限のために待機する。
    let private waitCompactionRateLimit (ctx: CycleContext) (result: CompactionResult) =
        if ctx.BytesPerSecond > 0L then
            let bytes = result.Added |> List.sumBy _.Size

            if bytes > 0L then
                let waitMs = min 60000L (bytes * 1000L / ctx.BytesPerSecond)

                if waitMs > 0L then
                    ctx.Cancel.Token.WaitHandle.WaitOne(int waitMs) |> ignore

    /// 1回のcompaction結果を公開し、レート制限のために待機する。
    /// 出力が無い（対象が無かった）場合はNoneを返す。
    let private applyCompactionResult
        (ctx: CycleContext)
        (installCtx: InstallContext)
        (baseState: PublishedState)
        (result: CompactionResult)
        =
        let installResult = installCompactionResult ctx installCtx baseState result
        waitCompactionRateLimit ctx result
        installResult

    /// compaction結果とinstall結果を観測へ記録する。
    let private observeCompactionInstall (ctx: CycleContext) (elapsedMs: float) (result: CompactionResult) =
        function
        | Some CoordinatorInstall.InstallOutcome.Installed -> observeCompaction ctx elapsedMs result
        | Some(CoordinatorInstall.InstallOutcome.Failed e) -> observeCompactionError ctx e
        | Some(CoordinatorInstall.InstallOutcome.Skipped _)
        | None -> ()

    /// 凍結memtableのflush結果を観測へ記録する。
    let private observeFrozenFlush (ctx: CycleContext) (elapsedMs: float) =
        function
        | FrozenFlushOutcome.Flushed -> observeFlush ctx elapsedMs
        | FrozenFlushOutcome.Failed e -> observeFlushError ctx e
        | FrozenFlushOutcome.Skipped
        | FrozenFlushOutcome.Stopped -> ()

    /// compactionを最大 `remaining` 回まわす。
    /// 凍結memtableがあればcompactionより先にflushする。
    [<TailCall>]
    let rec runCycle (remaining: int) (installCtx: InstallContext) (ctx: CycleContext) =
        if remaining <= 0 then
            ()
        else
            let baseState = ctx.StateCell.[ctx.StateKey]

            if not (List.isEmpty baseState.Frozen) && ctx.FrozenFlush.IsSome then
                let started = System.Diagnostics.Stopwatch.StartNew()
                let outcome = flushFrozenOnce ctx installCtx
                observeFrozenFlush ctx started.Elapsed.TotalMilliseconds outcome

                match outcome with
                | FrozenFlushOutcome.Flushed
                | FrozenFlushOutcome.Skipped ->
                    if not ctx.Cancel.IsCancellationRequested then
                        runCycle (remaining - 1) installCtx ctx
                | FrozenFlushOutcome.Failed _
                | FrozenFlushOutcome.Stopped -> ()
            else
                let started = System.Diagnostics.Stopwatch.StartNew()

                match compactOnceOf ctx baseState with
                | Ok result ->
                    let elapsedMs = started.Elapsed.TotalMilliseconds
                    let installResult = applyCompactionResult ctx installCtx baseState result
                    observeCompactionInstall ctx elapsedMs result installResult

                    if not ctx.Cancel.IsCancellationRequested then
                        runCycle (remaining - 1) installCtx ctx
                | Error e ->
                    publishCompactionError ctx e
                    observeCompactionError ctx e

    /// 凍結memtableだけをflushするループ（compaction workerと分離して実行する）。
    [<TailCall>]
    let rec flushFrozenLoop (remaining: int) (installCtx: InstallContext) (ctx: CycleContext) =
        if remaining <= 0 || ctx.Cancel.IsCancellationRequested then
            ()
        else
            let state = ctx.StateCell.[ctx.StateKey]

            if not (List.isEmpty state.Frozen) && ctx.FrozenFlush.IsSome then
                let started = System.Diagnostics.Stopwatch.StartNew()
                let outcome = flushFrozenOnce ctx installCtx
                observeFrozenFlush ctx started.Elapsed.TotalMilliseconds outcome

                match outcome with
                | FrozenFlushOutcome.Flushed
                | FrozenFlushOutcome.Skipped -> flushFrozenLoop (remaining - 1) installCtx ctx
                | FrozenFlushOutcome.Failed _
                | FrozenFlushOutcome.Stopped -> ()
            else
                ()
