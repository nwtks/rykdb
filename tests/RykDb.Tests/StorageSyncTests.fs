// ===========================================================================
// StorageSync.fs — ファイル・ディレクトリ同期バックエンドと永続化プロファイル
// ===========================================================================

module RykDb.StorageSyncTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private bclSync = BclStorageSync.Instance :> IStorageSync

[<Fact>]
let ``BclStorageSync: SyncFileは既存ファイルを同期し、存在しないファイルはIoError`` () =
    withDir "bcl-sync" (fun dir ->
        let path = System.IO.Path.Combine(dir, "file.txt")
        System.IO.File.WriteAllText(path, "data")
        Assert.False bclSync.SupportsDirectorySync
        ok (bclSync.SyncDirectory dir)
        ok (bclSync.SyncFile path)

        expectErrorKind
            ErrorKind.IoError
            "存在しないファイルを同期できません"
            (bclSync.SyncFile(System.IO.Path.Combine(dir, "missing.txt"))))

[<Fact>]
let ``NativeStorageSync: ファイルとディレクトリを同期し、存在しないパスはIoError`` () =
    withDir "native-sync" (fun dir ->
        let sync = NativeStorageSync() :> IStorageSync
        let path = System.IO.Path.Combine(dir, "file.txt")
        System.IO.File.WriteAllText(path, "data")
        Assert.True sync.SupportsDirectorySync
        ok (sync.SyncFile path)
        ok (sync.SyncDirectory dir)

        expectErrorKind
            ErrorKind.IoError
            "存在しないファイルを同期できません"
            (sync.SyncFile(System.IO.Path.Combine(dir, "missing.txt")))

        expectErrorKind
            ErrorKind.IoError
            "存在しないディレクトリを同期できません"
            (sync.SyncDirectory(System.IO.Path.Combine(dir, "missing-dir"))))

[<Fact>]
let ``DurabilityProfile: ProcessCrashはBcl、PowerLossは指定したバックエンドを使う`` () =
    let processCrash = DurabilityProfile.syncOf DurabilityProfile.ProcessCrash
    Assert.False processCrash.SupportsDirectorySync
    let native = NativeStorageSync() :> IStorageSync
    let powerLoss = DurabilityProfile.syncOf (DurabilityProfile.PowerLoss native)
    Assert.True(obj.ReferenceEquals(native, powerLoss), "PowerLossが指定したバックエンドを返していません")

[<Fact>]
let ``SessionOptions: PowerLossにディレクトリ同期非対応のバックエンドはTypeError`` () =
    withDir "powerloss-reject" (fun dir ->
        let options =
            { SessionOptions.Default with
                DurabilityProfile = DurabilityProfile.PowerLoss bclSync
            }

        expectErrorKind ErrorKind.TypeError "ディレクトリ同期非対応のPowerLossを拒否しません" (Session.OpenWithSync(dir, options)))

[<Fact>]
let ``SessionOptions: PowerLossのNativeStorageSyncでDBを開いて書き込める`` () =
    withDir "powerloss-open" (fun dir ->
        let options =
            { SessionOptions.Default with
                DurabilityProfile = DurabilityProfile.PowerLoss(NativeStorageSync() :> IStorageSync)
            }

        let session = ok (Session.OpenWithSync(dir, options))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
            let result = ok (session.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
        finally
            session.Close() |> ignore)
