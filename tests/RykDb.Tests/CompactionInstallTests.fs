// ===========================================================================
// CompactionInstall.fs
// ===========================================================================

module RykDb.CompactionInstallTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private emptyResult =
    {
        Added = []
        Removed = []
        DroppedVersions = 0
        DroppedTombstones = 0
    }

let private versionOf (files: FileMetaData list) =
    files |> List.fold (fun v f -> Version.addFile f v) Version.Empty

let private noReopen () : Result<Version * ManifestNumber, DbError> = failwith "reopenは呼ばれない"

[<Fact>]
let ``CompactionInstall.apply: Appliedは新しいVersionとMANIFEST番号を返す`` () =
    let removed = fmd 1L 0 1 1
    let added = fmd 2L 1 1 2
    let version = versionOf [ removed ]

    let applied =
        VersionEdit.apply
            version
            {
                AddedFiles = [ added ]
                DeletedFiles = [ removed ]
            }

    let deleted = ResizeArray<FileNumber>()

    let result =
        CompactionInstall.apply
            (fun _ _ _ -> ManifestApplyResult.Applied(applied, 9L<manifestNo>))
            noReopen
            (fun files -> files |> List.iter (fun f -> deleted.Add f.FileNumber))
            3L<manifestNo>
            version
            { emptyResult with
                Added = [ added ]
                Removed = [ removed ]
            }

    match result with
    | CompactionInstall.Outcome.Installed(published, manifestNumber) ->
        Assert.Equal<ManifestNumber>(9L<manifestNo>, manifestNumber)
        Assert.Equal<FileNumber list>([ added.FileNumber ], Version.allFiles published |> List.map _.FileNumber)
    | other -> failActual "Installed ではない" other

    Assert.Empty deleted

[<Fact>]
let ``CompactionInstall.apply: NotAppliedは出力を削除する`` () =
    let added = fmd 2L 1 1 2
    let deleted = ResizeArray<FileNumber>()
    let error = DbError.create ErrorKind.IoError "injected"

    let result =
        CompactionInstall.apply
            (fun _ _ _ -> ManifestApplyResult.NotApplied error)
            noReopen
            (fun files -> files |> List.iter (fun f -> deleted.Add f.FileNumber))
            1L<manifestNo>
            Version.Empty
            { emptyResult with Added = [ added ] }

    match result with
    | CompactionInstall.Outcome.NotInstalled actual -> Assert.Equal<ErrorKind>(ErrorKind.IoError, actual.Kind)
    | other -> failActual "NotInstalled ではない" other

    Assert.Equal<FileNumber list>([ added.FileNumber ], deleted |> Seq.toList)

[<Fact>]
let ``CompactionInstall.apply: 適用済みのUnknownは再オープンした番号でInstalledを返す`` () =
    let removed = fmd 1L 0 1 1
    let added = fmd 2L 1 1 2
    let version = versionOf [ removed ]

    let expected =
        VersionEdit.apply
            version
            {
                AddedFiles = [ added ]
                DeletedFiles = [ removed ]
            }

    let deleted = ResizeArray<FileNumber>()

    let result =
        CompactionInstall.apply
            (fun _ _ _ -> ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected"))
            (fun () -> Ok(expected, 4L<manifestNo>))
            (fun files -> files |> List.iter (fun f -> deleted.Add f.FileNumber))
            2L<manifestNo>
            version
            { emptyResult with
                Added = [ added ]
                Removed = [ removed ]
            }

    match result with
    | CompactionInstall.Outcome.Installed(published, manifestNumber) ->
        Assert.Equal<ManifestNumber>(4L<manifestNo>, manifestNumber)

        Assert.Equal<FileNumber list>([ added.FileNumber ], Version.allFiles published |> List.map _.FileNumber)
    | other -> failActual "Installed ではない" other

    Assert.Empty deleted

[<Fact>]
let ``CompactionInstall.apply: 未適用のUnknownは出力を削除して再オープン番号を返す`` () =
    let added = fmd 2L 1 1 2
    let deleted = ResizeArray<FileNumber>()

    let result =
        CompactionInstall.apply
            (fun _ _ _ -> ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected"))
            (fun () -> Ok(Version.Empty, 5L<manifestNo>))
            (fun files -> files |> List.iter (fun f -> deleted.Add f.FileNumber))
            2L<manifestNo>
            Version.Empty
            { emptyResult with Added = [ added ] }

    match result with
    | CompactionInstall.Outcome.Unknown(error, Some manifestNumber) ->
        Assert.Equal<ErrorKind>(ErrorKind.IoError, error.Kind)
        Assert.Equal<ManifestNumber>(5L<manifestNo>, manifestNumber)
    | other -> failActual "Unknown(Some) ではない" other

    Assert.Equal<FileNumber list>([ added.FileNumber ], deleted |> Seq.toList)

[<Fact>]
let ``CompactionInstall.apply: 再オープンしたVersionが出力を参照していれば削除しない`` () =
    let added = fmd 2L 1 1 2
    let unrelated = fmd 3L 1 3 4
    let deleted = ResizeArray<FileNumber>()

    let result =
        CompactionInstall.apply
            (fun _ _ _ -> ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected"))
            (fun () -> Ok(versionOf [ added; unrelated ], 6L<manifestNo>))
            (fun files -> files |> List.iter (fun f -> deleted.Add f.FileNumber))
            2L<manifestNo>
            Version.Empty
            { emptyResult with Added = [ added ] }

    match result with
    | CompactionInstall.Outcome.Unknown(_, Some manifestNumber) ->
        Assert.Equal<ManifestNumber>(6L<manifestNo>, manifestNumber)
    | other -> failActual "Unknown(Some) ではない" other

    Assert.Empty deleted

[<Fact>]
let ``CompactionInstall.apply: 再オープンできないUnknownは出力を残す`` () =
    let added = fmd 2L 1 1 2
    let deleted = ResizeArray<FileNumber>()

    let result =
        CompactionInstall.apply
            (fun _ _ _ -> ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected"))
            (fun () -> Error(DbError.create ErrorKind.CorruptionError "reopen-failed"))
            (fun files -> files |> List.iter (fun f -> deleted.Add f.FileNumber))
            2L<manifestNo>
            Version.Empty
            { emptyResult with Added = [ added ] }

    match result with
    | CompactionInstall.Outcome.Unknown(_, None) -> ()
    | other -> failActual "Unknown(None) ではない" other

    Assert.Empty deleted
