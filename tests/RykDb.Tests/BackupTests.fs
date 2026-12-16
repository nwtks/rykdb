// ===========================================================================
// Backup.fs — オンラインバックアップとリストア
// ===========================================================================

module RykDb.BackupTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// バックアップ先・リストア先の一時ディレクトリを消さずに残す同期の失敗を模す。
type private FailingSync() =
    interface IStorageSync with
        member _.SyncFile _ =
            DbError.create ErrorKind.IoError "同期ファイルの書き出しに失敗しました" |> err

        member _.SyncDirectory _ =
            DbError.create ErrorKind.IoError "同期ディレクトリの書き出しに失敗しました" |> err

        member _.SupportsDirectorySync = true

/// 1表・2行の確定状態をバックアップする。
let private makeBackup (dir: string) =
    let dbDir = System.IO.Path.Combine(dir, "db")
    let backupDir = System.IO.Path.Combine(dir, "backup")
    let session = ok (Session.OpenWith dbDir)

    try
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1, 'a'), (2, 'b')") |> ignore
        ok (session.BackupTo backupDir) |> ignore
        backupDir
    finally
        session.Close() |> ignore

[<Fact>]
let ``Backup: restoreFromは新しいディレクトリへ復元する`` () =
    withDir "backup-restore-ok" (fun dir ->
        let backupDir = makeBackup dir
        let target = System.IO.Path.Combine(dir, "restored")
        ok (Backup.restoreFrom backupDir target)
        Assert.True(System.IO.Directory.Exists target, "リストア先が作成されていません")
        Assert.True(System.IO.File.Exists(System.IO.Path.Combine(target, ProcessLock.FormatFileName)))

        let session = ok (Session.OpenWithSync(target, SessionOptions.Default))

        try
            let result = ok (session.Execute "SELECT id, v FROM t ORDER BY id")
            Assert.Equal<int>(2, result.Rows.Length)
            Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
            Assert.Equal<string>("b", asText result.Rows.[1].[1])
        finally
            session.Close() |> ignore)

[<Fact>]
let ``Backup: restoreFromは既存のターゲットを変更しない`` () =
    withDir "backup-restore-exists" (fun dir ->
        let backupDir = makeBackup dir
        let target = System.IO.Path.Combine(dir, "restored")
        System.IO.Directory.CreateDirectory target |> ignore
        let keep = System.IO.Path.Combine(target, "keep.txt")
        System.IO.File.WriteAllText(keep, "keep")
        expectErrorKind ErrorKind.IoError "既存のターゲットを拒否しません" (Backup.restoreFrom backupDir target)
        Assert.Equal<string>("keep", System.IO.File.ReadAllText keep)

        Assert.False(
            System.IO.Directory.GetDirectories dir
            |> Array.exists (fun p -> System.IO.Path.GetFileName(p).StartsWith "restored.tmp-")
        ))

[<Fact>]
let ``Backup: restoreFromは無いバックアップをNotFoundで拒否する`` () =
    withDir "backup-restore-missing" (fun dir ->
        let backupDir = System.IO.Path.Combine(dir, "missing-backup")
        let target = System.IO.Path.Combine(dir, "restored")
        expectErrorKind ErrorKind.NotFound "無いバックアップを拒否しません" (Backup.restoreFrom backupDir target)
        Assert.False(System.IO.Directory.Exists target))

[<Fact>]
let ``Backup: restoreFromはformatマーカーの無いバックアップを拒否する`` () =
    withDir "backup-restore-no-format" (fun dir ->
        let backupDir = System.IO.Path.Combine(dir, "broken-backup")
        System.IO.Directory.CreateDirectory backupDir |> ignore
        let target = System.IO.Path.Combine(dir, "restored")

        expectErrorKind ErrorKind.CorruptionError "formatマーカーの無いバックアップを拒否しません" (Backup.restoreFrom backupDir target)

        Assert.False(System.IO.Directory.Exists target))

[<Fact>]
let ``Backup: restoreFromは壊れたSSTableを検証して拒否し一時ディレクトリを残さない`` () =
    withDir "backup-restore-corrupt" (fun dir ->
        let backupDir = makeBackup dir

        let sstPath =
            System.IO.Directory.GetFiles(backupDir, "*" + FileMetaData.SstExtension)
            |> Array.exactlyOne

        let bytes = System.IO.File.ReadAllBytes sstPath
        bytes.[0] <- bytes.[0] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(sstPath, bytes)

        let target = System.IO.Path.Combine(dir, "restored")
        expectErrorKind ErrorKind.CorruptionError "壊れたSSTableを検証せず復元しました" (Backup.restoreFrom backupDir target)

        Assert.False(
            System.IO.Directory.Exists target,
            sprintf "残ったエントリ: %A" (System.IO.Directory.GetFileSystemEntries dir)
        )

        Assert.False(
            System.IO.Directory.GetDirectories dir
            |> Array.exists (fun p -> System.IO.Path.GetFileName(p).StartsWith "restored.tmp-")
        ))

[<Fact>]
let ``Backup: backupHostは同期失敗時に一時ディレクトリとターゲットを残さない`` () =
    withDir "backup-sync-fail" (fun dir ->
        let target = System.IO.Path.Combine(dir, "backup")
        let failing = FailingSync() :> IStorageSync

        expectErrorKind ErrorKind.IoError "同期失敗を返しません" (Backup.backupHost "" Version.Empty 0UL target failing)

        Assert.False(System.IO.Directory.Exists target)
        Assert.Empty(System.IO.Directory.GetFileSystemEntries dir))
