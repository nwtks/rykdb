// ===========================================================================
// ManifestGC.fs（MANIFESTとSSTableのガベージ回収）
// ===========================================================================

module RykDb.ManifestGCTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// openVerifiedWithSync が参照SSTableの存在を要求するため、追加ファイルのダミーを作る。
let private touchFiles (dir: string) (edit: VersionEdit) =
    edit.AddedFiles
    |> List.iter (fun f ->
        let path = FileMetaData.path dir f.FileNumber

        if not (System.IO.File.Exists path) then
            System.IO.File.WriteAllBytes(path, [| 0uy |]))

[<Fact>]
let ``ManifestGC.collectGarbageWithSync: 保持数を超えたMANIFESTと未参照SSTableだけを削除する`` () =
    withDir "manifest-gc" (fun dir ->
        let v0, m1 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let f10 = fmd 10L 0 1 2
        let f11 = fmd 11L 0 3 4
        let f12 = fmd 12L 0 5 6

        for num in [ 10L; 11L; 12L; 13L ] do
            System.IO.File.WriteAllBytes(FileMetaData.path dir num, [| 0uy |])

        let forceRotation (manifestNumber: ManifestNumber) =
            let path = System.IO.Path.Combine(dir, sprintf "MANIFEST-%06d" manifestNumber)

            System.IO.File.AppendAllText(path, System.String('\n', 4 * 1024 * 1024))

        let applyTracked (mn: ManifestNumber) (v: Version) (edit: VersionEdit) =
            match Manifest.logAndApplyWithSync dir mn v edit (BclStorageSync.Instance :> IStorageSync) with
            | ManifestApplyResult.Applied(next, nextMn) ->
                touchFiles dir edit
                next, nextMn
            | ManifestApplyResult.NotApplied e
            | ManifestApplyResult.Unknown e ->
                Assert.Fail(DbError.toDisplayString e)
                v, mn

        let v1, m1' = applyTracked m1 v0 (VersionEdit.addFile f10)
        Assert.Equal<ManifestNumber>(m1, m1')
        forceRotation m1
        let v2, m2 = applyTracked m1 v1 (VersionEdit.addFile f11)
        Assert.NotEqual<ManifestNumber>(m1, m2)
        forceRotation m2
        let v3, m3 = applyTracked m2 v2 (VersionEdit.addFile f12)
        forceRotation m3

        let v4, m4 =
            applyTracked
                m3
                v3
                {
                    AddedFiles = []
                    DeletedFiles = [ f10 ]
                }

        forceRotation m4

        let _, m5 =
            applyTracked
                m4
                v4
                {
                    AddedFiles = []
                    DeletedFiles = [ f12 ]
                }

        // 保持数を2にすると、新しいm5・m4だけが残る。
        ManifestGC.collectGarbageWithSync dir m5 2 (BclStorageSync.Instance :> IStorageSync)

        let manifestExists (n: ManifestNumber) =
            System.IO.File.Exists(System.IO.Path.Combine(dir, sprintf "MANIFEST-%06d" n))

        Assert.False(manifestExists m1)
        Assert.False(manifestExists m2)
        Assert.False(manifestExists m3)
        Assert.True(manifestExists m4)
        Assert.True(manifestExists m5)

        // f10はどの保持MANIFESTからも参照されないので削除する。
        Assert.False(System.IO.File.Exists(FileMetaData.path dir 10L))
        // f11は含まれる。
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 11L))
        // f12は古いm4から参照されるので残す。
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 12L))
        // f13はどのMANIFESTからも参照されない真の孤児なので触らない。
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 13L)))
