// ===========================================================================
// ManifestSnapshot.fs（MANIFESTファイルの新規作成・スナップショット書き出し）
// ===========================================================================

module RykDb.ManifestSnapshotTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``ManifestSnapshot.writeSnapshotDatabase: スナップショットMANIFESTとCURRENTを書く`` () =
    withDir "manifest-snapshot-database" (fun dir ->
        let version =
            [ fmd 1L 0 100 199; fmd 2L 1 200 299 ]
            |> List.fold (fun v f -> VersionEdit.apply v (VersionEdit.addFile f)) Version.Empty

        let manifestNumber =
            ok (ManifestSnapshot.writeSnapshotDatabase dir version (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<ManifestNumber>(1L<manifestNo>, manifestNumber)

        Assert.Equal<ManifestNumber option>(
            Some manifestNumber,
            ManifestCodec.readCurrentSlot dir ManifestCodec.CurrentSlotA
        )

        Assert.Equal<ManifestNumber option>(
            Some manifestNumber,
            ManifestCodec.readCurrentSlot dir ManifestCodec.CurrentSlotB
        )

        match ManifestCodec.readAll dir manifestNumber with
        | Ok(edits, truncated, _) ->
            Assert.False truncated
            let restored = edits |> List.fold VersionEdit.apply Version.Empty
            let numbers = Version.allFiles restored |> List.map _.FileNumber |> List.sort
            Assert.Equal<int64 list>([ 1L; 2L ], numbers)
        | Error e -> Assert.Fail(DbError.toDisplayString e))
