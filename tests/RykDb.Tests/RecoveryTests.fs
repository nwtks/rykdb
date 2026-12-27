// ===========================================================================
// Recovery.fs
// ===========================================================================

module RykDb.RecoveryTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private recover (dir: string) =
    Recovery.recoverWithSyncWithHook dir (BclStorageSync.Instance :> IStorageSync) None

[<Fact>]
let ``Recovery.recover: WALの不完全な末尾を切り詰めて次のcommitを失わない`` () =
    withDir "recovery-wal-tail" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 1) 1UL (intRow 1) |] engine)

        // フレームヘッダだけを末尾に足し、ペイロードが欠けた状態を作る。
        do
            use fs =
                new System.IO.FileStream(
                    Wal.path dir engine.Wal.FileNumber,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.ReadWrite
                )

            let garbage = [| 0xFFuy; 0xFFuy; 0xFFuy; 0xFFuy; 0uy; 0uy; 0uy; 0uy |]
            fs.Seek(0L, System.IO.SeekOrigin.End) |> ignore
            fs.Write(garbage, 0, garbage.Length)
            fs.Flush true

        let recovered = ok (recover dir)
        Assert.True((Memtable.getVisible (intKey 1) None recovered.Mem).IsSome, "WALのcommitが再生されていません")
        Assert.Equal<int64>(recovered.Wal.Size, System.IO.FileInfo(Wal.path dir recovered.Wal.FileNumber).Length)

        let reopened =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 1) [||] None reopened)).IsSome)

        let reopened =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 2) 2UL (intRow 2) |] reopened)

        ok (StorageEngine.close reopened)

        let reopened =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 1) [||] None reopened)).IsSome)
        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 2) [||] None reopened)).IsSome))

[<Fact>]
let ``Recovery.recover: MANIFESTが参照するSSTableが無ければCorruptionError`` () =
    withDir "recovery-missing-sst" (fun dir ->
        ensureDirectory dir

        let _ =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let _ =
            Manifest.logAndApplyWithSync
                dir
                1L<manifestNo>
                Version.Empty
                (VersionEdit.addFile (fmd 1L 0 1 1))
                (BclStorageSync.Instance :> IStorageSync)

        expectErrorKind ErrorKind.CorruptionError "欠落したSSTableを黙って捨てない" (recover dir))

[<Fact>]
let ``Recovery.recover: 参照されないSSTableを検疫し、保持期間を過ぎたら削除する`` () =
    withDir "recovery-orphan" (fun dir ->
        let _ =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let entries = [| SstEntry.make (intKey 1) 1UL (ValueSome(intRow 1)) |]
        let _ = writeSstable dir 999L 0 0.01 entries.Length entries |> ok
        ok (recover dir) |> ignore

        let quarantine = System.IO.Path.Combine(dir, ".orphans")
        let orphan = System.IO.Path.Combine(quarantine, "000999.sst")
        Assert.True(System.IO.File.Exists orphan, "孤児が検疫へ移されていません")

        System.IO.File.SetLastWriteTimeUtc(orphan, System.DateTime.UtcNow.AddDays -8.0)
        ok (recover dir) |> ignore
        Assert.False(System.IO.File.Exists orphan, "保持期間を過ぎた孤児が残っています"))
