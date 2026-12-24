// ===========================================================================
// CoordinatorInstall — compaction install結果の公開・入力予約。
// 依存: Bytes / CompactionInstall / CoordinatorPins / DbError / Version
// ===========================================================================

namespace RykDb.Core

/// VersionCoordinatorの共通処理。
/// compaction installの結果反映と入力ファイル予約。
module internal CoordinatorInstall =
    /// compaction installの結果。
    [<RequireQualifiedAccess>]
    type internal InstallOutcome =
        /// MANIFESTへ反映して公開した。
        | Installed
        /// 並行install・snapshotの前進でスキップした（再試行可能）。
        | Skipped of reason: DbError
        /// MANIFESTの適用に失敗した（公開状態へ記録済み）。
        | Failed of error: DbError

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
    let publishErrorOf
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (error: DbError option)
        =
        CoordinatorPins.publish stateCell stateKey (fun state ->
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

        CoordinatorPins.publish ctx.StateCell ctx.StateKey (fun state ->
            { state with
                ActiveSnapshot = min state.ActiveSnapshot oldestNow
                LastCompactionError = Some reason
            })
        |> ignore

        reason

    /// MANIFESTに反映済みのVersionを公開し、削除済みファイルをretireする。
    let private publishInstalled
        (ctx: InstallContext)
        (result: CompactionResult)
        (version: Version)
        (manifestNumber: ManifestNumber)
        =
        CoordinatorPins.publish ctx.StateCell ctx.StateKey (fun state ->
            { state with
                Version = version
                ManifestNumber = manifestNumber
                LastCompactionError = None
                LastCompactionSucceededTicks = System.DateTimeOffset.UtcNow.Ticks
            })
        |> ignore

        result.Removed
        |> List.iter (fun f -> CoordinatorPins.retireFile ctx.FileRefs f.FileNumber)

    /// インストール失敗を記録する（出力は残す。MANIFESTを読めないときは孤児として扱う）。
    let private publishInstallFailure (ctx: InstallContext) (error: DbError) =
        publishErrorOf ctx.StateCell ctx.StateKey (Some error)

    /// MANIFEST番号だけ判明した不明インストールを記録する。
    let private publishUnknownInstall (ctx: InstallContext) (error: DbError) (manifestNumber: ManifestNumber) =
        CoordinatorPins.publish ctx.StateCell ctx.StateKey (fun state ->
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
            InstallOutcome.Installed
        | CompactionInstall.Outcome.NotInstalled error ->
            publishInstallFailure ctx error
            InstallOutcome.Failed error
        | CompactionInstall.Outcome.Unknown(error, Some manifestNumber) ->
            publishUnknownInstall ctx error manifestNumber
            InstallOutcome.Failed error
        | CompactionInstall.Outcome.Unknown(error, None) ->
            publishInstallFailure ctx error
            InstallOutcome.Failed error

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
    /// スキップと失敗を`InstallOutcome`で区別して返す（診断へも残る）。
    let install (ctx: InstallContext) (baseState: PublishedState, result: CompactionResult) =
        let outcome =
            CoordinatorPins.withGate ctx.InstallGate (fun () ->
                let current = ctx.StateCell.[ctx.StateKey]
                let currentNumbers = fileNumbersOf current.Version
                let oldestNow = oldestSnapshotAt ctx current

                if not (canInstall currentNumbers baseState result oldestNow) then
                    publishSkippedInstall ctx baseState result oldestNow |> InstallOutcome.Skipped
                elif outputsOverlap current.Version result then
                    publishSkippedInstall ctx baseState result oldestNow |> InstallOutcome.Skipped
                else
                    CompactionInstall.apply
                        ctx.Storage.ApplyManifest
                        ctx.Storage.OpenManifest
                        ctx.Storage.DeleteOutputs
                        current.ManifestNumber
                        current.Version
                        result
                    |> applyInstallOutcomeOf ctx result)

        CoordinatorPins.sweepFiles ctx.Storage.DeleteFile ctx.FileRefs
        outcome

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
