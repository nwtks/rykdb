// ===========================================================================
// SyncOrderTests — IStorageSyncの呼び出し順序と失敗伝播（耐久性実証 L1）。
// ===========================================================================

module RykDb.SyncOrderTests

open System.IO
open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.DurabilitySupport

let private optionsWith (sync: IStorageSync) =
    { SessionOptions.Default with
        DurabilityProfile = DurabilityProfile.PowerLoss sync
        BackgroundFlush = false
        CompactionIntervalMs = 0
    }

/// 検証時の再オープン（既定のProcessCrash、backgroundなし）。
let private plainOptions =
    { SessionOptions.Default with
        BackgroundFlush = false
        CompactionIntervalMs = 0
    }

let private openWith dir sync =
    ok (Session.OpenWithSync(dir, optionsWith sync))

/// テーブル t だけを持つ閉じたDBを作る。
let private prepareWithTable (dir: string) =
    let sync = bclRecordingSync ()
    let session = openWith dir sync

    try
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore
    finally
        session.Close() |> ignore

/// テーブル t と1行を持つ閉じたDBを作る。
let private prepareWithRow (dir: string) =
    let sync = bclRecordingSync ()
    let session = openWith dir sync

    try
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
    finally
        session.Close() |> ignore

let private reopenPlain (dir: string) =
    ok (Session.OpenWithSync(dir, plainOptions))

[<Fact>]
let ``SyncOrder: COMMITは返答前にWALのSyncFileを完了する`` () =
    withDir "sync-order-commit" (fun dir ->
        let sync = bclRecordingSync ()
        let session = openWith dir sync

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            sync.Clear()
            ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            let events = sync.Events
            let summary = describeSyncEvents events
            Assert.True(events.Length > 0, "INSERT の同期イベントがありません")

            Assert.True(
                isWalSyncFile events.[events.Length - 1],
                sprintf "COMMIT の最後の同期が WAL の SyncFile ではありません: %s" summary
            )
        finally
            session.Close() |> ignore)

[<Fact>]
let ``SyncOrder: flushはSSTableのディレクトリ同期の後に旧WAL同期と新WAL作成を行う`` () =
    withDir "sync-order-flush" (fun dir ->
        let sync = bclRecordingSync ()
        let session = openWith dir sync

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            let walsBefore = Directory.GetFiles(dir, "*.wal")
            Assert.True(walsBefore.Length > 0, "事前の WAL がありません")
            sync.Clear()
            ok (session.Flush())
            let events = sync.Events
            let summary = describeSyncEvents events

            Assert.True(events.Length >= 3, sprintf "flush の同期イベントが足りません: %s" summary)
            Assert.True(isDirSync events.[0], sprintf "flush の最初の同期がディレクトリ同期ではありません: %s" summary)
            Assert.True(isWalSyncFile events.[1], sprintf "SST の後が旧 WAL の SyncFile ではありません: %s" summary)
            Assert.True(isDirSync events.[2], sprintf "旧 WAL の後に新 WAL のディレクトリ同期がありません: %s" summary)

            for path in walsBefore do
                Assert.True(File.Exists path, sprintf "flush で旧 WAL が削除されました: %s" (Path.GetFileName path))

            Assert.True(Directory.GetFiles(dir, "*.sst").Length >= 1, "flush 後に SSTable がありません")
        finally
            session.Close() |> ignore)

[<Fact>]
let ``SyncOrder: Closeは確定済みmemtableをflushしてWALを同期し旧WALを残す`` () =
    withDir "sync-order-close" (fun dir ->
        let sync = bclRecordingSync ()
        let session = openWith dir sync

        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        let walsBefore = Directory.GetFiles(dir, "*.wal")
        sync.Clear()
        ok (session.Close())
        let events = sync.Events
        let summary = describeSyncEvents events

        Assert.True(events |> Array.exists isDirSync, sprintf "Close でディレクトリ同期がありません: %s" summary)

        Assert.True(events |> Array.exists isWalSyncFile, sprintf "Close で WAL の SyncFile がありません: %s" summary)

        Assert.True(Directory.GetFiles(dir, "*.sst").Length >= 1, "Close 後に SSTable がありません")

        for path in walsBefore do
            Assert.True(File.Exists path, sprintf "Close で旧 WAL が削除されました: %s" (Path.GetFileName path))

        let reopened = reopenPlain dir

        try
            let result = ok (reopened.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
        finally
            reopened.Close() |> ignore)

[<Fact>]
let ``SyncOrder: オープン時の同期失敗はIoErrorまたは安全な続行になり再オープンできる`` () =
    withDir "sync-fail-open" (fun root ->
        let probeDir = subdir root "probe"
        let probeSync = bclRecordingSync ()
        let probe = openWith probeDir probeSync
        let openEvents = probeSync.Events.Length
        ok (probe.Close())
        Assert.True(openEvents > 0, "オープンで同期イベントが発生していません")
        let mutable errors = 0

        for n in 1..openEvents do
            let dir = subdir root (sprintf "run-%d" n)
            let sync = bclFailingSync n

            match Session.OpenWithSync(dir, optionsWith sync) with
            | Ok session -> session.Close() |> ignore
            | Error e ->
                Assert.Equal<ErrorKind>(ErrorKind.IoError, e.Kind)
                errors <- errors + 1

            // どの位置の失敗後も通常のバックエンドで再オープンできる。
            let reopened = reopenPlain dir

            try
                Assert.Equal<string list>([], ok (reopened.TableNames()))
            finally
                reopened.Close() |> ignore

        Assert.True(errors >= openEvents - 1, sprintf "オープン時の同期失敗がほとんど無視されました: %d/%d" errors openEvents))

[<Fact>]
let ``SyncOrder: commitのfsync失敗はErrorになりRecoverDurabilityで回復できる`` () =
    withDir "sync-fail-commit" (fun root ->
        let probeDir = subdir root "probe"
        prepareWithTable probeDir
        let probeSync = bclRecordingSync ()
        let probe = openWith probeDir probeSync
        let openEvents = probeSync.Events.Length
        probeSync.Clear()
        ok (probe.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        let insertEvents = probeSync.Events
        ok (probe.Close())

        let walIndex =
            match Array.tryFindIndex isWalSyncFile insertEvents with
            | Some i -> i
            | None -> failwithf "INSERT の WAL SyncFile がありません: %s" (describeSyncEvents insertEvents)

        let failAt = openEvents + walIndex + 1
        let runDir = subdir root "run"
        prepareWithTable runDir
        let failSync = bclFailingSync failAt
        let session = ok (Session.OpenWithSync(runDir, optionsWith failSync))

        try
            expectErrorKind
                ErrorKind.IoError
                "commit の fsync 失敗が IoError になりません"
                (session.Execute "INSERT INTO t VALUES (1, 10)")

            ok (session.RecoverDurability())
            let result = ok (session.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
        finally
            session.Close() |> ignore

        let reopened = reopenPlain runDir

        try
            let result = ok (reopened.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
        finally
            reopened.Close() |> ignore)

[<Fact>]
let ``SyncOrder: flushの各同期失敗はErrorを返し確定済み行は失われない`` () =
    withDir "sync-fail-flush" (fun root ->
        let probeDir = subdir root "probe"
        prepareWithRow probeDir
        let probeSync = bclRecordingSync ()
        let probe = openWith probeDir probeSync
        let openEvents = probeSync.Events.Length
        probeSync.Clear()
        ok (probe.Execute "INSERT INTO t VALUES (2, 20)") |> ignore
        let insertCount = probeSync.Events.Length
        probeSync.Clear()
        ok (probe.Flush())
        let flushEvents = probeSync.Events
        ok (probe.Close())
        Assert.True(flushEvents.Length > 0, "flush の同期イベントがありません")

        for n in 1 .. flushEvents.Length do
            let dir = subdir root (sprintf "run-%d" n)
            prepareWithRow dir
            let failSync = bclFailingSync (openEvents + insertCount + n)
            let session = ok (Session.OpenWithSync(dir, optionsWith failSync))

            try
                ok (session.Execute "INSERT INTO t VALUES (2, 20)") |> ignore

                expectErrorKind ErrorKind.IoError (sprintf "%d 番目の flush 同期失敗がエラーになりません" n) (session.Flush())
            finally
                session.Close() |> ignore

            let reopened = reopenPlain dir

            try
                let result = ok (reopened.Execute "SELECT COUNT(*) FROM t")
                Assert.Equal<int64>(2L, asInt result.Rows.[0].[0])
                ok (reopened.Verify()) |> ignore
            finally
                reopened.Close() |> ignore)
