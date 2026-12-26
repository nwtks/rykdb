// ===========================================================================
// CompactionInstall — compaction結果のMANIFEST反映を1か所に集約する。
// 依存: Version / VersionEdit
//
// 同期compaction（StorageEngine）とbackground compaction（VersionCoordinator）が
// 同じ順序（MANIFESTを先に書き、追記に失敗したときだけ出力を消す）と
// Unknown時の再オープン判定を使う。
// 入力ファイルの削除・retireは呼び出し側の責任にする
// （同期は即時削除、backgroundはrefcountが0になってから削除する）。
// ===========================================================================

namespace RykDb.Core

module internal CompactionInstall =
    /// MANIFEST反映の結果。
    [<RequireQualifiedAccess>]
    type internal Outcome =
        /// MANIFESTへ反映済み。
        | Installed of version: Version * manifestNumber: ManifestNumber
        /// 追記前の内容が保たれている。出力は削除済み。
        | NotInstalled of error: DbError
        /// 追記が残ったか判別できない。
        /// 出力は、再オープンしたVersionが参照していなければ削除済み。
        /// [manifestNumber] は再オープンできたときの番号（以後の追記先に合わせる）。
        | Unknown of error: DbError * manifestNumber: ManifestNumber option

    /// Versionが参照するファイル番号の集合を取り出す。
    let private numbersOf = Version.allFiles >> List.map _.FileNumber >> Set.ofList

    /// 2つのVersionが同じファイル集合か。
    let private sameFileSet (a: Version) (b: Version) = numbersOf a = numbersOf b

    /// compaction結果をMANIFESTへ反映する。
    /// [applyManifest] はテスト用フックを含めてよい。
    /// [reopen] はUnknownのときにMANIFESTを検証付きで開き直す。
    /// [deleteOutputs] は採用しなかった出力を削除する（失敗は無視する）。
    let apply
        (applyManifest: ManifestNumber -> Version -> VersionEdit -> ManifestApplyResult)
        (reopen: unit -> Result<Version * ManifestNumber, DbError>)
        (deleteOutputs: FileMetaData list -> unit)
        (manifestNumber: ManifestNumber)
        (version: Version)
        (result: CompactionResult)
        =
        let edit =
            {
                VersionEdit.AddedFiles = result.Added
                DeletedFiles = result.Removed
            }

        match applyManifest manifestNumber version edit with
        | ManifestApplyResult.Applied(appliedVersion, appliedManifestNumber) ->
            Outcome.Installed(appliedVersion, appliedManifestNumber)
        | ManifestApplyResult.NotApplied error ->
            deleteOutputs result.Added
            Outcome.NotInstalled error
        | ManifestApplyResult.Unknown error ->
            let expected = VersionEdit.apply version edit

            match reopen () with
            | Ok(reopened, reopenedManifestNumber) when sameFileSet reopened expected ->
                Outcome.Installed(expected, reopenedManifestNumber)
            | Ok(reopened, reopenedManifestNumber) ->
                let referenced = numbersOf reopened

                if
                    result.Added
                    |> List.exists (fun f -> Set.contains f.FileNumber referenced)
                    |> not
                then
                    deleteOutputs result.Added

                Outcome.Unknown(error, Some reopenedManifestNumber)
            | Error _ -> Outcome.Unknown(error, None)
