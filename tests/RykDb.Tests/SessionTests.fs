// ===========================================================================
// Session.fsのテスト: 公開APIのカプセル化
//
// ハンドルを返さないこと、Close後の呼び出し、複数文の途中エラー、
// 同一Sessionの並行呼び出しを検証する。
// ===========================================================================

module RykDb.SessionTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``Session: 解析キャッシュはDDL後のスキーマ変更を反映する`` () =
    withSession "parse-cache" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (a INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1)"
        // 1回目でASTがキャッシュされる。
        let first = query db2 "SELECT * FROM t"
        Assert.Equal<string array>([| "a" |], first.Columns)
        Assert.Equal<int>(1, first.Rows.Length)
        // DDLの後もキャッシュしたASTを再利用し、計画は新しいスキーマで組み立てる。
        let db3 = exec db2 "ALTER TABLE t ADD COLUMN b INTEGER DEFAULT 7"
        let second = query db3 "SELECT * FROM t"
        Assert.Equal<string array>([| "a"; "b" |], second.Columns)
        Assert.Equal<int64>(7L, asInt second.Rows.[0].[1])
        // 同じSQLの再実行でも結果が変わらない。
        let third = query db3 "SELECT * FROM t"
        Assert.Equal<int>(1, third.Rows.Length))

[<Fact>]
let ``Session: 計画キャッシュは単純なSELECTだけを使いDDL後に再計画する`` () =
    withSession "plan-cache" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (a INTEGER PRIMARY KEY, b INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20)"
        let run (db: Session) (sql: string) = ok (db.Execute sql)

        Assert.Equal(0, db2.SelectPlanCacheCount)
        run db2 "SELECT * FROM t" |> ignore
        Assert.Equal(1, db2.SelectPlanCacheCount)
        // 同じSQLは同じエントリを使う。
        run db2 "SELECT * FROM t" |> ignore
        Assert.Equal(1, db2.SelectPlanCacheCount)

        run db2 "SELECT a FROM t WHERE a = 1" |> ignore
        Assert.Equal(2, db2.SelectPlanCacheCount)

        // サブクエリ・派生テーブル・集合演算・パラメータ付きはキャッシュしない。
        run db2 "SELECT COUNT(*) FROM t WHERE a IN (SELECT a FROM t)" |> ignore
        run db2 "SELECT * FROM (SELECT a FROM t) x" |> ignore
        run db2 "SELECT a FROM t UNION ALL SELECT a FROM t" |> ignore
        ok (db2.Execute("SELECT * FROM t WHERE a = ?", [| SqlValue.Int 1L |])) |> ignore
        Assert.Equal(2, db2.SelectPlanCacheCount)

        // DDL後はカタログが変わるので、同じSQLでも新しいスキーマで計画し直す。
        let db3 = exec db2 "ALTER TABLE t ADD COLUMN c INTEGER DEFAULT 7"
        let afterDdl = run db3 "SELECT * FROM t"
        Assert.Equal<string array>([| "a"; "b"; "c" |], afterDdl.Columns)
        Assert.Equal<int>(2, afterDdl.Rows.Length)

        // DML後も最新の行が見える（キャッシュされた計画でもcurrentのsnapshotで読む）。
        let db4 = exec db3 "INSERT INTO t VALUES (3,30,70)"
        let count = run db4 "SELECT COUNT(*) FROM t"
        Assert.Equal<int64>(3L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``Session: transaction内のSELECTも計画キャッシュを使う`` () =
    withSession "txn-plan-cache" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (a INTEGER PRIMARY KEY, b INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10), (2, 20)"
        let db3 = exec db2 "BEGIN"
        let run (db: Session) (sql: string) = ok (db.Execute sql)

        Assert.Equal(0, db3.SelectPlanCacheCount)
        run db3 "SELECT b FROM t WHERE a = 1" |> ignore
        Assert.Equal(1, db3.SelectPlanCacheCount)
        // 同じtransaction内の同じSQLは計画を再利用する。
        run db3 "SELECT b FROM t WHERE a = 1" |> ignore
        Assert.Equal(1, db3.SelectPlanCacheCount)

        // 未commitの変更も見える（計画はtransactionのsnapshotで実行される）。
        run db3 "INSERT INTO t VALUES (3, 30)" |> ignore
        let count = run db3 "SELECT COUNT(*) FROM t"
        Assert.Equal<int64>(3L, asInt count.Rows.[0].[0])
        ok (db3.Rollback()) |> ignore)

let private withDiskSession (tag: string) (f: Session -> unit) =
    withDir tag (fun dir ->
        let session = ok (Session.OpenWith dir)

        try
            f session
        finally
            session.Close() |> ignore)

let private withDiskSessionOptions options (tag: string) (f: Session -> unit) =
    withDir tag (fun dir ->
        let session = ok (Session.OpenWith(dir, options))

        try
            f session
        finally
            session.Close() |> ignore)

/// SSTableの書き込み時に呼ばれるディレクトリ同期だけをゲートで止める同期バックエンド。
/// WALのfsync（SyncFile）は即時に成功させる。
type private GatedDirectorySync() =
    let armed = new System.Threading.ManualResetEventSlim false
    let release = new System.Threading.ManualResetEventSlim false
    let entered = new System.Threading.ManualResetEventSlim false

    member _.Entered = entered
    member _.Arm() = armed.Set()
    member _.Release() = release.Set()

    interface IStorageSync with
        member _.SyncFile _ = ret ()

        member _.SyncDirectory _ =
            if armed.IsSet then
                entered.Set()
                release.Wait 10000 |> ignore

            ret ()

        member _.SupportsDirectorySync = true

/// 走査と書き込みを任意のタイミングで止めるためのゲート。
/// 並行性テストで「読み取りが書き込み中に進む」ことを決定的に確かめる。
type private EngineGates() =
    let scanGate = new System.Threading.ManualResetEventSlim true
    let writeGate = new System.Threading.ManualResetEventSlim true

    member val ScanEntered = new System.Threading.ManualResetEventSlim false
    member val WriteEntered = new System.Threading.ManualResetEventSlim false

    /// 走査の開始キーを見てブロックするかを決めるフィルタ（既定はすべてブロック）。
    member val ScanFilter: byte array -> bool = (fun _ -> true) with get, set

    member this.ShouldBlockScan(startKey: byte array) = this.ScanFilter startKey

    member this.BlockScans() =
        this.ScanEntered.Reset()
        scanGate.Reset()

    member _.ResumeScans() = scanGate.Set()

    member this.BlockWrites() =
        this.WriteEntered.Reset()
        writeGate.Reset()

    member _.ResumeWrites() = writeGate.Set()
    member _.WaitScan() = scanGate.Wait()
    member _.WaitWrite() = writeGate.Wait()

/// 内側のエンジンに委譲しつつ、ScanAt / WriteBatchだけゲートで止める。
type private GatedEngine(gates: EngineGates, inner: IStorageEngine) =
    interface IStorageEngine with
        member _.NextSeqNo = inner.NextSeqNo
        member _.LastSeqNo = inner.LastSeqNo
        member _.ActiveSnapshot = inner.ActiveSnapshot
        member _.PublishedState = inner.PublishedState
        member _.WalState = inner.WalState
        member _.LastFlushError = inner.LastFlushError
        member _.Diagnostics = inner.Diagnostics
        member _.SyncBackend = inner.SyncBackend
        member _.BackgroundFlushEnabled = inner.BackgroundFlushEnabled
        member _.SyncWal position = inner.SyncWal position
        member _.Verify() = inner.Verify()

        member _.FlushNow allocate =
            inner.FlushNow allocate
            |> Result.map (fun (next, error) -> GatedEngine(gates, next) :> IStorageEngine, error)

        member _.GetAtMasked key mask visible = inner.GetAtMasked key mask visible

        member _.GetManyMasked keys mask visible = inner.GetManyMasked keys mask visible

        member _.ScanAtValues startKey limit visible needsValues =
            if gates.ShouldBlockScan startKey then
                gates.ScanEntered.Set()
                gates.WaitScan()

            inner.ScanAtValues startKey limit visible needsValues

        member _.ScanAtMasked startKey limit mask visible =
            if gates.ShouldBlockScan startKey then
                gates.ScanEntered.Set()
                gates.WaitScan()

            inner.ScanAtMasked startKey limit mask visible

        member _.ScanDescValues startKey endKey limit visible needsValues =
            if gates.ShouldBlockScan(defaultArg startKey [||]) then
                gates.ScanEntered.Set()
                gates.WaitScan()

            inner.ScanDescValues startKey endKey limit visible needsValues

        member _.ScanDescMasked startKey endKey limit mask visible =
            if gates.ShouldBlockScan(defaultArg startKey [||]) then
                gates.ScanEntered.Set()
                gates.WaitScan()

            inner.ScanDescMasked startKey endKey limit mask visible

        member _.WriteBatch entries =
            gates.WriteEntered.Set()
            gates.WaitWrite()

            inner.WriteBatch entries
            |> Result.map (fun next -> GatedEngine(gates, next) :> IStorageEngine)

        member _.WriteBatchDeferred entries =
            gates.WriteEntered.Set()
            gates.WaitWrite()

            inner.WriteBatchDeferred entries
            |> Result.map (fun next -> GatedEngine(gates, next) :> IStorageEngine)

        member _.WithNextSeqNo next =
            GatedEngine(gates, inner.WithNextSeqNo next) :> IStorageEngine

        member _.WithActiveSnapshot snapshot =
            GatedEngine(gates, inner.WithActiveSnapshot snapshot) :> IStorageEngine

        member _.WithHostState state =
            GatedEngine(gates, inner.WithHostState state) :> IStorageEngine

        member _.FlushIfNeeded allocate =
            inner.FlushIfNeeded allocate
            |> Result.map (fun (next, flushed) -> GatedEngine(gates, next) :> IStorageEngine, flushed)

        member _.FreezeIfNeeded() = inner.FreezeIfNeeded()

        member _.MaybeFlush() =
            inner.MaybeFlush()
            |> Result.map (fun (next, error) -> GatedEngine(gates, next) :> IStorageEngine, error)

        member _.Close() = inner.Close()

/// ゲート付きメモリエンジンの上にSessionを組み立ててテストする。
let private withGatedSession (_tag: string) (f: Session -> EngineGates -> unit) =
    let gates = EngineGates()
    let root = "mem:" + System.Guid.NewGuid().ToString "N"
    let store = openStoreWith "" (GatedEngine(gates, memoryEngine ()) :> IStorageEngine)
    let session = ok (Session.OpenWithStore(root, SessionOptions.Default, store))

    try
        f session gates
    finally
        gates.ResumeScans()
        gates.ResumeWrites()
        session.Close() |> ignore

/// 1つのhostを共有する2接続を、ゲート付きメモリエンジンの上に組み立てる。
let private withGatedHost (_tag: string) (f: DatabaseHost -> Session -> Session -> EngineGates -> unit) =
    let gates = EngineGates()
    let root = "mem:" + System.Guid.NewGuid().ToString "N"
    let store = openStoreWith "" (GatedEngine(gates, memoryEngine ()) :> IStorageEngine)
    let host = ok (DatabaseHost.openWithStore root store None)
    let first = Session.Create(host, SessionOptions.Default, false)
    let second = Session.Create(host, SessionOptions.Default, false)

    try
        f host first second gates
    finally
        gates.ResumeScans()
        gates.ResumeWrites()
        first.Close() |> ignore
        second.Close() |> ignore
        host.Close() |> ignore

/// 例外を投げるかどうかのフラグ（書き込みで差し替わるengineを跨いで共有する）。
type private ThrowingGate() =
    member val Armed = false with get, set

/// 有効化すると読み取りで例外を投げるエンジン（例外経路の登録解除用）。
type private ThrowingEngine(gate: ThrowingGate, inner: IStorageEngine) =
    interface IStorageEngine with
        member _.NextSeqNo = inner.NextSeqNo
        member _.LastSeqNo = inner.LastSeqNo
        member _.ActiveSnapshot = inner.ActiveSnapshot
        member _.PublishedState = inner.PublishedState
        member _.WalState = inner.WalState
        member _.LastFlushError = inner.LastFlushError
        member _.Diagnostics = inner.Diagnostics
        member _.SyncBackend = inner.SyncBackend
        member _.BackgroundFlushEnabled = inner.BackgroundFlushEnabled
        member _.SyncWal position = inner.SyncWal position
        member _.Verify() = inner.Verify()

        member _.FlushNow allocate =
            inner.FlushNow allocate
            |> Result.map (fun (next, error) -> ThrowingEngine(gate, next) :> IStorageEngine, error)

        member _.GetAtMasked key mask visible =
            if gate.Armed then
                failwith "test: engine read failure"

            inner.GetAtMasked key mask visible

        member _.GetManyMasked keys mask visible =
            if gate.Armed then
                failwith "test: engine read failure"

            inner.GetManyMasked keys mask visible

        member _.ScanAtValues startKey limit visible needsValues =
            if gate.Armed then
                failwith "test: engine read failure"

            inner.ScanAtValues startKey limit visible needsValues

        member _.ScanAtMasked startKey limit mask visible =
            if gate.Armed then
                failwith "test: engine read failure"

            inner.ScanAtMasked startKey limit mask visible

        member _.ScanDescValues startKey endKey limit visible needsValues =
            if gate.Armed then
                failwith "test: engine read failure"

            inner.ScanDescValues startKey endKey limit visible needsValues

        member _.ScanDescMasked startKey endKey limit mask visible =
            if gate.Armed then
                failwith "test: engine read failure"

            inner.ScanDescMasked startKey endKey limit mask visible

        member _.WriteBatch entries =
            inner.WriteBatch entries
            |> Result.map (fun next -> ThrowingEngine(gate, next) :> IStorageEngine)

        member _.WriteBatchDeferred entries =
            inner.WriteBatchDeferred entries
            |> Result.map (fun next -> ThrowingEngine(gate, next) :> IStorageEngine)

        member _.WithNextSeqNo next =
            ThrowingEngine(gate, inner.WithNextSeqNo next) :> IStorageEngine

        member _.WithActiveSnapshot snapshot =
            ThrowingEngine(gate, inner.WithActiveSnapshot snapshot) :> IStorageEngine

        member _.WithHostState state =
            ThrowingEngine(gate, inner.WithHostState state) :> IStorageEngine

        member _.FlushIfNeeded allocate =
            inner.FlushIfNeeded allocate
            |> Result.map (fun (next, flushed) -> ThrowingEngine(gate, next) :> IStorageEngine, flushed)

        member _.FreezeIfNeeded() = inner.FreezeIfNeeded()

        member _.MaybeFlush() =
            inner.MaybeFlush()
            |> Result.map (fun (next, error) -> ThrowingEngine(gate, next) :> IStorageEngine, error)

        member _.Close() = inner.Close()

/// 例外を投げられるエンジンの上にhost / sessionを組み立てる。
let private withThrowingSession (_tag: string) (f: DatabaseHost -> Session -> ThrowingGate -> unit) =
    let gate = ThrowingGate()
    let root = "mem:" + System.Guid.NewGuid().ToString "N"

    let store =
        openStoreWith "" (ThrowingEngine(gate, memoryEngine ()) :> IStorageEngine)

    let host = ok (DatabaseHost.openWithStore root store None)
    let session = Session.Create(host, SessionOptions.Default, true)

    try
        f host session gate
    finally
        session.Close() |> ignore

/// ブロックして待つ処理は専用スレッドで動かす。
/// スレッドプールが他のテストで飽和していても開始が遅れない。
let private startDedicated (f: unit -> 'T) =
    System.Threading.Tasks.Task.Factory.StartNew(f, System.Threading.Tasks.TaskCreationOptions.LongRunning)

let private drainReader (reader: RowReader) =
    let rec loop acc =
        match ok (reader.TryRead()) with
        | None -> List.rev acc
        | Some row -> loop (row :: acc)

    loop []

[<Fact>]
let ``Session: ハンドルなしで連続実行できる`` () =
    withDiskSession "session-basic" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        let inserted = ok (session.Execute "INSERT INTO t VALUES (1, 10), (2, 20)")
        Assert.Equal<int>(2, inserted.RowsAffected)

        let selected = ok (session.Execute "SELECT id, v FROM t ORDER BY id")
        Assert.Equal<int>(2, selected.Rows.Length)
        Assert.Equal<int64>(10L, asInt selected.Rows.[0].[1])
        Assert.Equal<int64>(20L, asInt selected.Rows.[1].[1])
        Assert.Equal<string list>([ "t" ], ok (session.TableNames())))

[<Fact>]
let ``Session: flush / compactionの直近の失敗を公開する`` () =
    withDiskSession "session-diagnostics" (fun session ->
        // 正常に開いた直後はどちらも失敗していない。
        Assert.True(session.LastFlushError.IsNone)
        Assert.True(session.LastCompactionError.IsNone)

        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        Assert.True(session.LastFlushError.IsNone)
        // 同期compactionのSessionはworkerを持たないため常にNone。
        Assert.True(session.LastCompactionError.IsNone))

[<Fact>]
let ``Session: Flushは確定memtableをSSTへ書き出し診断に反映する`` () =
    withDir "session-flush" (fun dir ->
        let session = ok (Session.OpenWithSync(dir, SessionOptions.Default))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore

            let before = session.StorageDiagnostics()
            Assert.Equal(Levels.Count, before.LevelFiles.Length)
            Assert.Equal(0, before.L0Files)
            Assert.True(before.MemtableBytes > 0L, "flush前はmemtableにデータがある")
            Assert.True(before.WalFileCount >= 1)
            Assert.True(before.WalBytes > 0L)
            Assert.False(before.CompactionRunning)
            Assert.True(before.LastFlushError.IsNone)
            Assert.True(before.LastCompactionError.IsNone)

            ok (session.Flush())

            let after = session.StorageDiagnostics()
            Assert.Equal(1, after.L0Files)
            Assert.Equal(1, after.LevelFiles.[0])
            Assert.True(after.LevelBytes.[0] > 0L)
            Assert.Equal(0L, after.MemtableBytes)
            Assert.True(after.WalFileCount >= before.WalFileCount)
            Assert.True(after.LastFlushError.IsNone)

            let result = ok (session.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(2L, asInt result.Rows.[0].[0])
        finally
            session.Close() |> ignore

        // flush済みの内容は再オープン後も読める。
        let reopened = ok (Session.OpenWithSync(dir, SessionOptions.Default))

        try
            let result = ok (reopened.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(2L, asInt result.Rows.[0].[0])
        finally
            reopened.Close() |> ignore)

[<Fact>]
let ``Session: Flushは未commitのtransaction状態を変えない`` () =
    withDir "session-flush-txn" (fun dir ->
        let session = ok (Session.OpenWithSync(dir, SessionOptions.Default))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
            ok (session.Begin())
            ok (session.Execute "INSERT INTO t VALUES (2)") |> ignore
            ok (session.Flush())
            ok (session.Rollback())

            let result = ok (session.Execute "SELECT id FROM t ORDER BY id")
            Assert.Equal<int>(1, result.Rows.Length)
            Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
        finally
            session.Close() |> ignore)

[<Fact>]
let ``Session: Verifyは現行Versionの全ブロックを検証し破損を検出する`` () =
    withDir "session-verify" (fun dir ->
        let session = ok (Session.OpenWithSync(dir, SessionOptions.Default))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

            let values = [ for i in 1..300 -> sprintf "(%d, 'v%d')" i i ] |> String.concat ","

            ok (session.Execute("INSERT INTO t VALUES " + values)) |> ignore
            ok (session.Flush())

            let report = ok (session.Verify())
            Assert.Equal(1, report.FilesChecked)
            Assert.True(report.BlocksChecked >= 2, "複数ブロックを検証する")
            Assert.True(report.EntriesChecked > 300L, "行とカタログを含む")
            Assert.Equal(0, report.OrphanFileCount)

            let sstPath =
                System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension)
                |> Array.exactlyOne

            // データブロックの先頭を壊す。openPartialではなくVerifyが読んで検出する。
            let bytes = System.IO.File.ReadAllBytes sstPath
            bytes.[0] <- bytes.[0] ^^^ 0xFFuy
            System.IO.File.WriteAllBytes(sstPath, bytes)

            match session.Verify() with
            | Error e ->
                Assert.Equal(ErrorKind.CorruptionError, e.Kind)
                Assert.Contains(System.IO.Path.GetFileName sstPath, e.Message)
            | Ok _ -> Assert.Fail "破損したSSTableをVerifyが検出しませんでした"
        finally
            session.Close() |> ignore)

[<Fact>]
let ``Session: BackupToは未commitを含めずRestoreFromで復元できる`` () =
    withDir "session-backup" (fun dir ->
        let dbDir = System.IO.Path.Combine(dir, "db")
        let backupDir = System.IO.Path.Combine(dir, "backup")
        let restoreDir = System.IO.Path.Combine(dir, "restored")
        let session = ok (Session.OpenWith dbDir)

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore
            ok (session.Execute "INSERT INTO t VALUES (1, 'a'), (2, 'b')") |> ignore
            ok (session.Begin())
            ok (session.Execute "INSERT INTO t VALUES (3, 'uncommitted')") |> ignore
            let report = ok (session.BackupTo backupDir)
            Assert.True(report.FilesCopied > 0)
            Assert.True(report.BytesCopied > 0L)
            Assert.True(report.SnapshotSeqNo > 0UL)
            ok (session.Rollback())
        finally
            session.Close() |> ignore

        ok (Backup.restoreFrom backupDir restoreDir)
        let restored = ok (Session.OpenWithSync(restoreDir, SessionOptions.Default))

        try
            let result = ok (restored.Execute "SELECT id, v FROM t ORDER BY id")
            Assert.Equal<int>(2, result.Rows.Length)
            Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
            Assert.Equal<int64>(2L, asInt result.Rows.[1].[0])
        finally
            restored.Close() |> ignore)

[<Fact>]
let ``Session: BackupToは既存のバックアップ先を拒否する`` () =
    withDir "session-backup-exists" (fun dir ->
        let dbDir = System.IO.Path.Combine(dir, "db")
        let backupDir = System.IO.Path.Combine(dir, "backup")
        System.IO.Directory.CreateDirectory backupDir |> ignore
        let keep = System.IO.Path.Combine(backupDir, "keep.txt")
        System.IO.File.WriteAllText(keep, "keep")
        let session = ok (Session.OpenWith dbDir)

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
            expectErrorKind ErrorKind.IoError "既存のバックアップ先を拒否しません" (session.BackupTo backupDir)
            Assert.Equal<string>("keep", System.IO.File.ReadAllText keep)

            Assert.False(
                System.IO.Directory.GetDirectories dir
                |> Array.exists (fun p -> System.IO.Path.GetFileName(p).StartsWith "backup.tmp-")
            )
        finally
            session.Close() |> ignore)

[<Fact>]
let ``Session: BackupToはコピーに失敗したら一時ディレクトリを消す`` () =
    withDir "session-backup-copy-fail" (fun dir ->
        let dbDir = System.IO.Path.Combine(dir, "db")
        let backupDir = System.IO.Path.Combine(dir, "backup")
        let session = ok (Session.OpenWith dbDir)

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore
            ok (session.Execute "INSERT INTO t VALUES (1, 'a')") |> ignore
            ok (session.Flush())

            let sstPath =
                System.IO.Directory.GetFiles(dbDir, "*" + FileMetaData.SstExtension)
                |> Array.exactlyOne

            let bytes = System.IO.File.ReadAllBytes sstPath
            bytes.[0] <- bytes.[0] ^^^ 0xFFuy
            System.IO.File.WriteAllBytes(sstPath, bytes)

            expectErrorKind ErrorKind.CorruptionError "壊れたSSTableをバックアップしました" (session.BackupTo backupDir)
            Assert.False(System.IO.Directory.Exists backupDir)

            Assert.False(
                System.IO.Directory.GetDirectories dir
                |> Array.exists (fun p -> System.IO.Path.GetFileName(p).StartsWith "backup.tmp-")
            )
        finally
            session.Close() |> ignore)

[<Fact>]
let ``Session: BackgroundFlushはcommitをSST同期で待たせず凍結memtableを読める`` () =
    withDir "session-bg-flush" (fun dir ->
        let gated = GatedDirectorySync()

        let engineOptions =
            { StorageEngineOpenOptions.Default with
                MemLimitBytes = Some 1
                BackgroundFlush = true
                SyncBackend = gated :> IStorageSync
                CompactionIntervalMs = 0
            }

        let storeOptions =
            { RowStoreOptions.Background with
                EngineOptions = engineOptions
            }

        let store = ok (RowStore.openStoreWithBackgroundOptions storeOptions dir)
        let host = expectSome "store.Host" store.Host
        let session = ok (Session.OpenWithStore(dir, SessionOptions.Default, store))

        let waitIdle () =
            Assert.True(System.Threading.SpinWait.SpinUntil((fun () -> host.IsIdle), 10000), "workerがidleになりません")

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore
            waitIdle ()
            Assert.Empty host.Current.Frozen
            let l0Before = session.StorageDiagnostics().L0Files
            gated.Arm()

            let insertTask =
                System.Threading.Tasks.Task.Run(fun () -> session.Execute "INSERT INTO t VALUES (1, 'a')")

            Assert.True(insertTask.Wait 5000, "INSERTがSSTのディレクトリ同期を待っています")
            ok insertTask.Result |> ignore
            Assert.True(gated.Entered.Wait 5000, "背景flushがSST書き込みへ進みません")

            let frozenStats = session.StorageDiagnostics()
            Assert.Equal(1, frozenStats.FrozenCount)
            Assert.True(frozenStats.FrozenBytes > 0L, "凍結memtableのバイト数が0です")

            // 凍結中のmemtableから読める。
            let descending = ok (session.Execute "SELECT id, v FROM t ORDER BY id DESC")
            Assert.Equal<int>(1, descending.Rows.Length)
            Assert.Equal<int64>(1L, asInt descending.Rows.[0].[0])

            gated.Release()

            Assert.True(
                System.Threading.SpinWait.SpinUntil((fun () -> session.StorageDiagnostics().L0Files > l0Before), 10000),
                "凍結memtableがL0へflushされません"
            )

            waitIdle ()
            Assert.Empty host.Current.Frozen
            Assert.Equal(0, session.StorageDiagnostics().FrozenCount)
        finally
            gated.Release()
            session.Close() |> ignore

        let reopened = ok (Session.OpenWithSync(dir, SessionOptions.Default))

        try
            let result = ok (reopened.Execute "SELECT id FROM t ORDER BY id")
            Assert.Equal<int>(1, result.Rows.Length)
            Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
        finally
            reopened.Close() |> ignore)

[<Fact>]
let ``Session: BlockCompressionの設定でSSTableサイズが変わる`` () =
    withDir "session-compression" (fun dir ->
        let sstBytes (sub: string) (compression: BlockCompression) =
            let dbDir = System.IO.Path.Combine(dir, sub)

            let session =
                ok (
                    Session.OpenWithSync(
                        dbDir,
                        { SessionOptions.Default with
                            BlockCompression = compression
                        }
                    )
                )

            try
                ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore
                let text = System.String('a', 200)

                let values = [ for i in 1..100 -> sprintf "(%d, '%s')" i text ] |> String.concat ","

                ok (session.Execute("INSERT INTO t VALUES " + values)) |> ignore
                ok (session.Flush())
            finally
                session.Close() |> ignore

            System.IO.Directory.GetFiles(dbDir, "*" + FileMetaData.SstExtension)
            |> Array.sumBy (fun p -> System.IO.FileInfo(p).Length)

        let noneSize = sstBytes "none" BlockCompression.None
        let deflateSize = sstBytes "deflate" BlockCompression.Deflate
        let brotliSize = sstBytes "brotli" BlockCompression.Brotli
        Assert.True(noneSize > 0L, "無圧縮のSSTableがありません")
        Assert.True(deflateSize < noneSize, sprintf "Deflateが無圧縮より小さくありません（%d >= %d）" deflateSize noneSize)
        Assert.True(brotliSize < noneSize, sprintf "Brotliが無圧縮より小さくありません（%d >= %d）" brotliSize noneSize))

[<Fact>]
let ``Session: 複数文の結果はSELECTが1つならその結果、それ以外は合計`` () =
    withDiskSession "session-multi-summary" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1, 'a'), (2, 'b')") |> ignore

        let one = ok (session.Execute "SELECT id FROM t ORDER BY id")
        Assert.Equal<string array>([| "id" |], one.Columns)
        Assert.Equal<int>(2, one.Rows.Length)

        let two = ok (session.Execute "SELECT id FROM t; SELECT v FROM t")
        Assert.Empty two.Columns
        Assert.Empty two.Rows
        Assert.Equal<int>(4, two.RowsAffected)

        let mixed =
            ok (session.Execute "INSERT INTO t VALUES (3, 'c'); SELECT id FROM t ORDER BY id")

        Assert.Equal<string array>([| "id" |], mixed.Columns)
        Assert.Equal<int>(3, mixed.Rows.Length)
        Assert.Equal<int>(3, mixed.RowsAffected)

        let none =
            ok (session.Execute "INSERT INTO t VALUES (4, 'd'); INSERT INTO t VALUES (5, 'e')")

        Assert.Empty none.Columns
        Assert.Equal<int>(2, none.RowsAffected))

[<Fact>]
let ``Session: 複数文を ; で渡せる`` () =
    withDiskSession "session-multi" (fun session ->
        let sql =
            "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER); "
            + "INSERT INTO t VALUES (1, 1); "
            + "INSERT INTO t VALUES (2, 2)"

        ok (session.Execute sql) |> ignore
        let result = ok (session.Execute "SELECT id FROM t")
        Assert.Equal<int>(2, result.Rows.Length))

[<Fact>]
let ``Session: 大量の文を1度のExecuteで実行できる`` () =
    let n = 2_000

    withDiskSession "session-tail-exec" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)")
        |> ignore

        let sql = System.String.Join(";", Array.init n (fun _ -> "SELECT a FROM t"))
        ok (session.Execute sql) |> ignore
        Assert.Equal<string list>([ "t" ], ok (session.TableNames())))

[<Fact>]
let ``Session: 複数文の途中エラーでも最後の成功状態を保持する`` () =
    withDiskSession "session-partial" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        // INSERTは暗黙transactionでcommit済み。後続のSELECTが失敗する。
        expectError "複数文の途中エラーが成功になっています" (session.Execute "INSERT INTO t VALUES (1, 10); SELECT * FROM nope")

        // 古いハンドルに戻らず、commit済みのINSERTが見える。
        let count = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``Session: 複数文のBEGIN後エラーはtransactionを開いたままにする`` () =
    withDiskSession "session-partial-tx" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        expectError "BEGIN 後の途中エラーが成功になっています" (session.Execute "BEGIN; INSERT INTO t VALUES (1); SELECT * FROM nope")

        // 最後に成功したBEGINの状態を保持する。利用者が明示的にrollbackする。
        Assert.True session.InTransaction
        ok (session.Rollback())
        let count = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(0L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``Session: Begin / Commit / Rollbackが使える`` () =
    withDiskSession "session-tx" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Begin())
        Assert.True session.InTransaction
        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        let inside = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt inside.Rows.[0].[0])
        ok (session.Rollback())
        Assert.False session.InTransaction

        ok (session.Begin())
        ok (session.Execute "INSERT INTO t VALUES (2, 20)") |> ignore
        ok (session.Commit())
        Assert.False session.InTransaction

        let after = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt after.Rows.[0].[0]))

[<Fact>]
let ``Session: 読み取り専用transactionのCOMMITは他の接続の書き込みを待たない`` () =
    withGatedHost "session-read-only-commit" (fun _host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (first.Begin true) |> ignore
        gates.BlockWrites()

        let writer = startDedicated (fun () -> second.Execute "INSERT INTO t VALUES (1)")

        try
            Assert.True(gates.WriteEntered.Wait 5000, "書き込みが始まりません")
            let committed = startDedicated (fun () -> first.Commit())

            try
                Assert.True(committed.Wait 2000, "読み取り専用の COMMIT が他の接続の書き込みを待っています")
            finally
                gates.ResumeWrites()

            Assert.True(writer.Wait 10000, "書き込みが完了しません")

            match committed.Result with
            | Ok() -> ()
            | Error e -> Assert.Fail(sprintf "COMMIT が失敗しました: %s" (DbError.toDisplayString e))
        finally
            gates.ResumeWrites()
            writer.Wait 10000 |> ignore)

[<Fact>]
let ``Session: Close後の呼び出しはエラーになる`` () =
    withDir "session-close" (fun dir ->
        let session = ok (Session.OpenWith dir)
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Close())
        expectErrorKind ErrorKind.InternalError "Close 後の Execute が成功しました" (session.Execute "SELECT 1")
        expectErrorKind ErrorKind.InternalError "Close 後の Begin が成功しました" (session.Begin())
        expectErrorKind ErrorKind.InternalError "Close 後の Commit が成功しました" (session.Commit())
        expectErrorKind ErrorKind.InternalError "Close 後の Rollback が成功しました" (session.Rollback())
        expectErrorKind ErrorKind.InternalError "Close 後の TableNames が成功しました" (session.TableNames())
        expectErrorKind ErrorKind.InternalError "Close 後の TryOpenReader が成功しました" (session.TryOpenReader "SELECT 1")
        Assert.False session.InTransaction
        // 二重Closeは安全。
        ok (session.Close()))

[<Fact>]
let ``Session: Closeは開いたtransactionをrollbackする`` () =
    withDir "session-close-rollback" (fun dir ->
        let session = ok (Session.OpenWith dir)
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Begin())
        ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
        ok (session.Close())

        let reopened = ok (Session.OpenWith dir)

        try
            let count = ok (reopened.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(0L, asInt count.Rows.[0].[0])
        finally
            reopened.Close() |> ignore)

[<Fact>]
let ``Session: 同一Sessionを複数スレッドで使っても書き込みが消えない`` () =
    withDiskSession "session-thread" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        let rowCount = 64

        let tasks =
            [ 1..rowCount ]
            |> List.map (fun id ->
                System.Threading.Tasks.Task.Run(fun () ->
                    session.Execute(sprintf "INSERT INTO t VALUES (%d)" id) |> ok |> ignore))

        tasks |> Array.ofList |> System.Threading.Tasks.Task.WaitAll

        let count = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(int64 rowCount, asInt count.Rows.[0].[0]))

[<Fact>]
let ``Session: 読み取りは実行中の書き込みを待たない`` () =
    withGatedSession "session-read-during-write" (fun session gates ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
        gates.BlockWrites()

        let writer =
            startDedicated (fun () -> session.Execute "INSERT INTO t VALUES (2)" |> ok |> ignore)

        Assert.True(gates.WriteEntered.Wait 5000, "書き込みが始まりません")

        // 書き込みがWriteBatchで止まっている間にSELECTが完了する。
        let selected = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt selected.Rows.[0].[0])

        gates.ResumeWrites()
        Assert.True(writer.Wait 10000, "書き込みが完了しません")

        let after = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(2L, asInt after.Rows.[0].[0]))

[<Fact>]
let ``Session: BEGINはwriteGateを取るので実行中の書き込みを待ち、SELECTは待たない`` () =
    // transaction制御（BEGIN / COMMIT / ROLLBACK / DDL）はwriteGateの下で走るので、
    // 走査中（WriteBatch停止中）に開始すると待つ。SELECTのみのバッチはwriteGateを取らない。
    withGatedSession "session-begin-during-write" (fun session gates ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
        gates.BlockWrites()

        let writer =
            startDedicated (fun () -> session.Execute "INSERT INTO t VALUES (2)" |> ok |> ignore)

        Assert.True(gates.WriteEntered.Wait 5000, "書き込みが始まりません")

        // writeGateを握っている間はBEGINは完了しない。
        let begun = startDedicated (fun () -> session.Begin() |> ok |> ignore)
        Assert.False(begun.Wait 300, "BEGIN が writeGate を待たずに進んだ")

        // SELECTのみはwriteGateを取らないので、書き込み中でも進む。
        let selected = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt selected.Rows.[0].[0])

        gates.ResumeWrites()
        Assert.True(writer.Wait 10000, "書き込みが完了しません")
        Assert.True(begun.Wait 10000, "BEGIN が完了しません")

        ok (session.Rollback()))

[<Fact>]
let ``Session: transaction中のSELECTは他の接続の書き込みを待たない`` () =
    withGatedHost "session-txn-select" (fun _host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (first.Execute "INSERT INTO t VALUES (1)") |> ignore
        ok (first.Begin())
        gates.BlockWrites()

        let writer = startDedicated (fun () -> second.Execute "INSERT INTO t VALUES (2)")

        try
            Assert.True(gates.WriteEntered.Wait 5000, "書き込みが始まりません")

            let selected = startDedicated (fun () -> first.Execute "SELECT COUNT(*) FROM t")

            try
                Assert.True(selected.Wait 2000, "transaction 中の SELECT が他の接続の書き込みを待っています")
            finally
                gates.ResumeWrites()

            Assert.True(writer.Wait 10000, "書き込みが完了しません")

            match writer.Result with
            | Ok _ -> ()
            | Error e -> Assert.Fail(sprintf "書き込みが失敗しました: %s" (DbError.toDisplayString e))

            // transactionのsnapshotはBEGIN時のまま（repeatable read）。
            match selected.Result with
            | Ok result -> Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
            | Error e -> Assert.Fail(sprintf "SELECT が失敗しました: %s" (DbError.toDisplayString e))
        finally
            gates.ResumeWrites()
            writer.Wait(10000) |> ignore

        ok (first.Rollback()))

[<Fact>]
let ``Session: transaction中のDMLは他の接続の書き込みを待たない`` () =
    withGatedHost "session-txn-dml" (fun _host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (first.Execute "INSERT INTO t VALUES (1)") |> ignore
        ok (first.Begin())
        gates.BlockWrites()

        let writer = startDedicated (fun () -> second.Execute "INSERT INTO t VALUES (2)")

        try
            Assert.True(gates.WriteEntered.Wait 5000, "書き込みが始まりません")

            let inserted = startDedicated (fun () -> first.Execute "INSERT INTO t VALUES (3)")

            try
                Assert.True(inserted.Wait 2000, "transaction 中の DML が他の接続の書き込みを待っています")
            finally
                gates.ResumeWrites()

            Assert.True(writer.Wait 10000, "書き込みが完了しません")
            Assert.True(inserted.Wait 10000, "transaction 中の DML が完了しません")

            match inserted.Result with
            | Ok result -> Assert.Equal<int>(1, result.RowsAffected)
            | Error e -> Assert.Fail(sprintf "DML が失敗しました: %s" (DbError.toDisplayString e))
        finally
            gates.ResumeWrites()
            writer.Wait(10000) |> ignore

        ok (first.Commit())
        Assert.Equal<int64>(3L, scalar first "SELECT COUNT(*) FROM t"))

[<Fact>]
let ``Session: SELECTはDDLの排他中でも進む`` () =
    withDbHost "session-read-during-ddl" (fun host session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
        let runtime = host.Committed.Store.Runtime
        let entered = new System.Threading.ManualResetEventSlim false
        let release = new System.Threading.ManualResetEventSlim false

        let holder =
            startDedicated (fun () ->
                runtime.WithExclusive(fun () ->
                    entered.Set()
                    release.Wait()))

        try
            Assert.True(entered.Wait 5000, "DDL の排他を取得できません")

            let selected = startDedicated (fun () -> session.Execute "SELECT COUNT(*) FROM t")

            try
                Assert.True(selected.Wait 2000, "SELECT が DDL の排他を待っています")
            finally
                release.Set()

            Assert.True(holder.Wait 10000, "DDL の排他が完了しません")

            match selected.Result with
            | Ok result -> Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
            | Error e -> Assert.Fail(sprintf "SELECT が失敗しました: %s" (DbError.toDisplayString e))
        finally
            release.Set()
            holder.Wait(10000) |> ignore

        // 書き込みは従来どおりDDLの排他を待つ。
        let enteredWrite = new System.Threading.ManualResetEventSlim false
        let releaseWrite = new System.Threading.ManualResetEventSlim false

        let writeHolder =
            startDedicated (fun () ->
                runtime.WithExclusive(fun () ->
                    enteredWrite.Set()
                    releaseWrite.Wait()))

        try
            Assert.True(enteredWrite.Wait 5000, "DDL の排他を取得できません")
            let started = new System.Threading.ManualResetEventSlim false

            let writer =
                startDedicated (fun () ->
                    started.Set()
                    session.Execute "INSERT INTO t VALUES (2)")

            Assert.True(started.Wait 5000, "書き込みが開始しません")

            try
                Assert.False(writer.Wait 300, "書き込みが DDL の排他を待たずに進みました")
            finally
                releaseWrite.Set()

            Assert.True(writer.Wait 10000, "書き込みが完了しません")

            match writer.Result with
            | Ok _ -> ()
            | Error e -> Assert.Fail(sprintf "書き込みが失敗しました: %s" (DbError.toDisplayString e))
        finally
            releaseWrite.Set()
            writeHolder.Wait(10000) |> ignore)

[<Fact>]
let ``Session: ストリーミングSELECTはDDLの排他中でも開ける`` () =
    withDbHost "session-stream-during-ddl" (fun host session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
        let runtime = host.Committed.Store.Runtime
        let entered = new System.Threading.ManualResetEventSlim false
        let release = new System.Threading.ManualResetEventSlim false

        let holder =
            startDedicated (fun () ->
                runtime.WithExclusive(fun () ->
                    entered.Set()
                    release.Wait()))

        let opened =
            lazy (startDedicated (fun () -> session.TryOpenReader "SELECT id FROM t"))

        try
            Assert.True(entered.Wait 5000, "DDL の排他を取得できません")
            let reading = opened.Force()

            try
                Assert.True(reading.Wait 2000, "ストリーミング SELECT が DDL の排他を待っています")

                match reading.Result with
                | Error e -> Assert.Fail(sprintf "RowReader を開けません: %s" (DbError.toDisplayString e))
                | Ok None -> Assert.Fail "RowReader を開けませんでした"
                | Ok(Some reader) ->
                    use _ = reader
                    let rows = drainReader reader
                    Assert.Equal<int>(1, rows.Length)
            finally
                release.Set()

            Assert.True(holder.Wait 10000, "DDL の排他が完了しません")
        finally
            release.Set()
            holder.Wait(10000) |> ignore

            if opened.IsValueCreated then
                let reading = opened.Value

                if reading.Wait 10000 then
                    match reading.Result with
                    | Ok(Some reader) -> (reader :> System.IDisposable).Dispose()
                    | _ -> ())

[<Fact>]
let ``Session: 書き込みは実行中の読み取りを待たない`` () =
    withGatedSession "session-write-during-read" (fun session gates ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
        gates.BlockScans()

        let reader = startDedicated (fun () -> session.Execute "SELECT COUNT(*) FROM t")
        Assert.True(gates.ScanEntered.Wait 5000, "読み取りが始まりません")

        let inserted = ok (session.Execute "INSERT INTO t VALUES (2)")
        Assert.Equal<int>(1, inserted.RowsAffected)

        gates.ResumeScans()
        Assert.True(reader.Wait 10000, "読み取りが完了しません")

        // 読み取りはスナップショットなので、開始後にcommitされた行は見えない。
        match reader.Result with
        | Ok selected -> Assert.Equal<int64>(1L, asInt selected.Rows.[0].[0])
        | Error e -> Assert.Fail(sprintf "読み取りが失敗しました: %s" (DbError.toDisplayString e)))

[<Fact>]
let ``Session: Closeは実行中の読み取りの完了を待つ`` () =
    withGatedSession "session-close-drain" (fun session gates ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
        gates.BlockScans()

        let reader = startDedicated (fun () -> session.Execute "SELECT COUNT(*) FROM t")
        Assert.True(gates.ScanEntered.Wait 5000, "読み取りが始まりません")

        let closing = startDedicated (fun () -> session.Close())
        System.Threading.Thread.Sleep 200
        Assert.False(closing.IsCompleted, "Close が実行中の読み取りを待っていません")

        gates.ResumeScans()
        Assert.True(reader.Wait 10000, "読み取りが完了しません")
        Assert.True(closing.Wait 10000, "Close が完了しません")

        match reader.Result with
        | Ok selected -> Assert.Equal<int64>(1L, asInt selected.Rows.[0].[0])
        | Error e -> Assert.Fail(sprintf "読み取りが失敗しました: %s" (DbError.toDisplayString e))

        expectErrorKind ErrorKind.InternalError "Close 後の Execute が成功しました" (session.Execute "SELECT 1"))

[<Fact>]
let ``Session: ANALYZEの走査中でも他接続は書き込める`` () =
    withGatedHost "session-analyze-write" (fun _host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (first.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
        gates.BlockScans()

        let analyzed = startDedicated (fun () -> first.Execute "ANALYZE t")
        Assert.True(gates.ScanEntered.Wait 5000, "ANALYZE の走査が始まりません")

        // ANALYZEが走査で止まっている間でも、他接続の書き込みはホストのgateを待たない。
        let inserted =
            startDedicated (fun () -> second.Execute "INSERT INTO t VALUES (3, 30)")

        try
            Assert.True(inserted.Wait 2000, "ANALYZE が他の接続の書き込みを止めています")
        finally
            gates.ResumeScans()

        Assert.True(analyzed.Wait 10000, "ANALYZE が完了しません")

        match inserted.Result with
        | Ok result -> Assert.Equal<int>(1, result.RowsAffected)
        | Error e -> Assert.Fail(sprintf "書き込みが失敗しました: %s" (DbError.toDisplayString e))

        match analyzed.Result with
        | Ok result -> Assert.Equal<int>(1, result.Rows.Length)
        | Error e -> Assert.Fail(sprintf "ANALYZE が失敗しました: %s" (DbError.toDisplayString e)))

[<Fact>]
let ``Session: ANALYZEの収集中に列が変わったら統計を適用しない`` () =
    withGatedHost "session-analyze-alter" (fun host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (first.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
        ok (first.Execute "ANALYZE t") |> ignore
        Assert.False(host.Committed.Catalog.Stats.IsEmpty, "最初の ANALYZE で統計が入っていません")
        gates.BlockScans()

        let analyzed = startDedicated (fun () -> first.Execute "ANALYZE t")
        Assert.True(gates.ScanEntered.Wait 5000, "ANALYZE の走査が始まりません")

        // 走査中に列名を変える（カタログのみで行の書き換えはない）。
        let altered =
            startDedicated (fun () -> second.Execute "ALTER TABLE t RENAME COLUMN v TO w")

        try
            Assert.True(altered.Wait 2000, "ANALYZE が DDL を止めています")
        finally
            gates.ResumeScans()

        Assert.True(analyzed.Wait 10000, "ANALYZE が完了しません")

        match altered.Result with
        | Ok _ -> ()
        | Error e -> Assert.Fail(sprintf "ALTER が失敗しました: %s" (DbError.toDisplayString e))

        // 収集済みの統計は古い列名（v）を持つ。ALTER後のカタログ（w）と合わないので適用しない。
        // RENAMEは行を書き換えないため、元の統計は残り、列名だけwへ追随している。
        let stats =
            expectSome "RENAME 後も残る統計" (Catalog.findStats "t" host.Committed.Catalog)

        let columnNames = stats.Columns |> List.map (fun c -> c.Name)
        Assert.Contains("w", columnNames)
        Assert.DoesNotContain("v", columnNames)

        match analyzed.Result with
        | Ok result -> Assert.Equal<int>(1, result.Rows.Length)
        | Error e -> Assert.Fail(sprintf "ANALYZE が失敗しました: %s" (DbError.toDisplayString e)))

[<Fact>]
let ``Session: 実行中のDDL中でも他接続のSELECTは完了する`` () =
    withGatedHost "session-ddl-read" (fun _host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (first.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
        gates.BlockWrites()

        let created =
            startDedicated (fun () -> first.Execute "CREATE TABLE u (id INTEGER PRIMARY KEY)")

        Assert.True(gates.WriteEntered.Wait 5000, "DDL の書き込みが始まりません")

        // DDLが書き込みで止まっている間でも、他接続の読み取りはDDLの排他を待たない。
        let selected = startDedicated (fun () -> second.Execute "SELECT COUNT(*) FROM t")

        try
            Assert.True(selected.Wait 5000, "DDL が読み取りを止めています")
        finally
            gates.ResumeWrites()

        Assert.True(created.Wait 10000, "DDL が完了しません")

        match selected.Result with
        | Ok result -> Assert.Equal<int64>(2L, asInt result.Rows.[0].[0])
        | Error e -> Assert.Fail(sprintf "読み取りが失敗しました: %s" (DbError.toDisplayString e))

        match created.Result with
        | Ok _ -> ()
        | Error e -> Assert.Fail(sprintf "DDL が失敗しました: %s" (DbError.toDisplayString e)))

[<Fact>]
let ``Session: 読み取り中のsnapshot登録はバッチの1つだけ`` () =
    // 文ごとに登録すると、バッチの登録と合わせて2つになる（登録・解除のコストが倍）。
    withGatedHost "session-single-registration" (fun host first _second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (first.Execute "INSERT INTO t VALUES (1)") |> ignore
        let runtime = host.Committed.Store.Runtime
        let root = host.Committed.Root
        gates.BlockScans()

        let reader = startDedicated (fun () -> first.Execute "SELECT COUNT(*) FROM t")

        try
            Assert.True(gates.ScanEntered.Wait 5000, "読み取りが始まりません")
            Assert.Equal(1, runtime.SnapshotCount root)
        finally
            gates.ResumeScans()

        Assert.True(reader.Wait 10000, "読み取りが完了しません")
        Assert.Equal(0, runtime.SnapshotCount root))

[<Fact>]
let ``Session: 並行読み取りはcommit済みの一貫したsnapshotを見る`` () =
    withDiskSession "session-parallel-read" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        let batchSize = 10
        let batches = 20

        let writer =
            System.Threading.Tasks.Task.Run(fun () ->
                for b in 1..batches do
                    let values =
                        [ 1..batchSize ]
                        |> List.map (fun i -> sprintf "(%d)" ((b - 1) * batchSize + i))
                        |> String.concat ", "

                    ok (session.Execute(sprintf "INSERT INTO t VALUES %s" values)) |> ignore)

        let readers =
            [ 1..4 ]
            |> List.map (fun _ ->
                System.Threading.Tasks.Task.Run(fun () ->
                    for _ in 1..20 do
                        let count = ok (session.Execute "SELECT COUNT(*) FROM t")
                        let n = asInt count.Rows.[0].[0]

                        Assert.True(n % int64 batchSize = 0L, sprintf "commit 途中の batch が見えています: %d 行" n)))

        System.Threading.Tasks.Task.WaitAll(Array.append [| writer |] (List.toArray readers))

        let finalCount = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(int64 (batchSize * batches), asInt finalCount.Rows.[0].[0]))

[<Fact>]
let ``Session: 文の実行が例外で終わってもsnapshot登録は外れる`` () =
    // 例外はSessionの境界でInternalErrorになるが、登録解除はEngineのtry/finallyが担う。
    // 残るとGC境界が固定され、そのrootの版が捨てられなくなる。
    withThrowingSession "session-throw-unregister" (fun host session gate ->
        let runtime = host.Committed.Store.Runtime
        let root = host.Committed.Root

        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1), (2)") |> ignore
        Assert.True((runtime.OldestExcept(root, None)).IsNone)

        gate.Armed <- true
        expectErrorKind ErrorKind.InternalError "例外は InternalError になる" (session.Execute "SELECT * FROM t")

        gate.Armed <- false
        Assert.True((runtime.OldestExcept(root, None)).IsNone)

        // 登録が残っていると以降のDDLも詰まる（ここでは通ることまで見る）。
        ok (session.Execute "CREATE INDEX ix ON t (id)") |> ignore)

[<Fact>]
let ``Session: 空SQLは0行の結果を返す`` () =
    withDiskSession "session-empty" (fun session ->
        let result = ok (session.Execute "")
        Assert.Equal<int>(0, result.RowsAffected)
        Assert.Empty result.Columns
        Assert.Empty result.Rows)

[<Fact>]
let ``SessionOptions: 行数上限を超えるSELECTはCapacityError`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 2L
            MaxResultBytes = System.Int64.MaxValue
        }

    withDiskSessionOptions options "session-row-limit" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1); INSERT INTO t VALUES (2); INSERT INTO t VALUES (3)")
        |> ignore

        expectErrorKind ErrorKind.CapacityError "行数上限を超えたら CapacityError" (session.Execute "SELECT * FROM t")

        // INSERTは行数上限の対象外。
        ok (session.Execute "INSERT INTO t VALUES (4)") |> ignore)

[<Fact>]
let ``SessionOptions: 複数SELECTは累積で上限を判定する`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 3L
            MaxResultBytes = System.Int64.MaxValue
        }

    withDiskSessionOptions options "session-cumulative-limit" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1); INSERT INTO t VALUES (2); INSERT INTO t VALUES (3)")
        |> ignore

        // 合計3行までは成功する。
        let rows = ok (session.Execute "SELECT * FROM t LIMIT 1; SELECT * FROM t LIMIT 2")
        Assert.Equal<int>(3, rows.RowsAffected)

        // 2文目で累積上限を超える。
        expectErrorKind
            ErrorKind.CapacityError
            "累積上限を超えたら CapacityError"
            (session.Execute "SELECT * FROM t; SELECT * FROM t"))

[<Fact>]
let ``SessionOptions: 0行上限でも0行のSELECTは成功する`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 0L
            MaxResultBytes = 0L
        }

    withDiskSessionOptions options "session-zero-limit" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        let empty = ok (session.Execute "SELECT * FROM t")
        Assert.Empty empty.Rows
        expectErrorKind ErrorKind.CapacityError "1行でも上限超過" (session.Execute "SELECT 1"))

[<Fact>]
let ``SessionOptions: Decorrelate = falseでもEXISTS・スカラー集約・INが正しい結果を返す`` () =
    let options =
        { SessionOptions.Default with
            Decorrelate = false
        }

    withDiskSessionOptions options "session-decorrelate-off" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1,1),(2,1),(3,NULL)") |> ignore

        let count sql =
            let result = ok (session.Execute sql)
            asInt result.Rows.[0].[0]

        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k)"
        )

        Assert.Equal<int64>(
            1L,
            count "SELECT COUNT(*) FROM t AS o WHERE NOT EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k)"
        )

        // セミ/アンチ結合へ書き換える形（複数等値・非等値）でも結果が変わらない
        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k AND x.id = o.id)"
        )

        Assert.Equal<int64>(
            1L,
            count "SELECT COUNT(*) FROM t AS o WHERE NOT EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k AND x.id = o.id)"
        )

        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k >= o.k)"
        )
        // スカラー集約と正のINもdecorrelationの有無で結果が変わらない。
        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE (SELECT MAX(x.k) FROM t AS x WHERE x.k = o.k) >= 1"
        )

        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE o.k IN (SELECT x.k FROM t AS x WHERE x.id <= o.id)"
        ))


[<Fact>]
let ``SessionOptions: -1は無制限、-2以下は開くときにCapacityError`` () =
    let dir = newDir "session-invalid-options"

    try
        // -1は「無制限」。開けて、上限を超える行数でも返る。
        let unlimited =
            { SessionOptions.Default with
                MaxResultRows = -1L
                MaxResultBytes = -1L
            }

        match Session.OpenWith(dir, unlimited) with
        | Error e -> Assert.Fail $"無制限の上限で開けませんでした: {e.Message}"
        | Ok session ->
            use session = session
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1); INSERT INTO t VALUES (2); INSERT INTO t VALUES (3)")
            |> ignore

            let rows = ok (session.Execute "SELECT * FROM t")
            Assert.Equal<int>(3, rows.Rows.Length)

        // -2は不正。
        let invalid =
            { SessionOptions.Default with
                MaxResultRows = -2L
            }

        expectErrorKind ErrorKind.CapacityError "-2 の行数上限はエラー" (Session.OpenWith(dir, invalid))
    finally
        System.IO.Directory.Delete(dir, true)

[<Fact>]
let ``RowReader: 単一SELECTを1行ずつ読める`` () =
    withDiskSession "session-reader-basic" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 'a'), (2, 'b'), (3, 'c')")
        |> ignore

        match ok (session.TryOpenReader "SELECT id, v FROM t ORDER BY id") with
        | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            Assert.Equal<string array>([| "id"; "v" |], reader.Columns)

            let rows = drainReader reader
            Assert.Equal<int>(3, rows.Length)
            Assert.Equal<int64>(1L, asInt rows.[0].[0])
            Assert.Equal("a", asText rows.[0].[1])
            Assert.Equal<int64>(3L, asInt rows.[2].[0])

            // 終端後は再度読んでもNone。
            match ok (reader.TryRead()) with
            | None -> ()
            | Some _ -> Assert.Fail "終端後の TryRead が行を返しました")

[<Fact>]
let ``RowReader: 対象外のSQLはOk Noneを返す`` () =
    withDiskSession "session-reader-none" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        let empty = ok (session.TryOpenReader "")
        Assert.True(Option.isNone empty)

        let multiple = ok (session.TryOpenReader "SELECT 1; SELECT 2")
        Assert.True(Option.isNone multiple)

        let write = ok (session.TryOpenReader "INSERT INTO t VALUES (1)")
        Assert.True(Option.isNone write)
        expectErrorKind ErrorKind.SyntaxError "構文エラーは返す" (session.TryOpenReader "SELECT")

        ok (session.Begin())
        let inTransaction = ok (session.TryOpenReader "SELECT 1")
        Assert.True(Option.isNone inTransaction)
        ok (session.Rollback()))

[<Fact>]
let ``RowReader: SessionOptionsの結果上限を適用しない`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 1L
            MaxResultBytes = 1L
        }

    withDiskSessionOptions options "session-reader-no-limit" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1), (2), (3)") |> ignore

        match ok (session.TryOpenReader "SELECT id FROM t ORDER BY id") with
        | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            let rows = drainReader reader
            Assert.Equal<int>(3, rows.Length)

        // 通常のExecuteには上限が効く。
        expectErrorKind ErrorKind.CapacityError "Execute には上限が効く" (session.Execute "SELECT id FROM t"))

[<Fact>]
let ``RowReader: SessionOptionsのスピル先と作業上限を使う`` () =
    withDir "session-reader-spill" (fun dir ->
        let spillDir = System.IO.Path.Combine(dir, "spill")
        System.IO.Directory.CreateDirectory spillDir |> ignore

        let options =
            { SessionOptions.Default with
                WorkMemBytes = 1L
                SortBufferBytes = 1L
                SpillDirectory = Some spillDir
            }

        let session = ok (Session.OpenWith(dir, options))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1,10),(2,20),(3,10),(4,30),(5,20)")
            |> ignore

            match ok (session.TryOpenReader "SELECT DISTINCT v FROM t ORDER BY v") with
            | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
            | Some reader ->
                // 演算子の構築時に退避が起きるので、指定したディレクトリに一時ファイルができる。
                Assert.NotEmpty(System.IO.Directory.GetFiles spillDir)
                use reader = reader
                let rows = drainReader reader
                Assert.Equal<int>(3, rows.Length)

            // 読み切ると一時ファイルは消える。
            Assert.Empty(System.IO.Directory.GetFiles spillDir)
        finally
            session.Close() |> ignore)

[<Fact>]
let ``RowReader: LIMITで早期終了しても一時ファイルが残らない`` () =
    withDir "session-reader-early-exit" (fun dir ->
        let spillDir = System.IO.Path.Combine(dir, "spill")
        System.IO.Directory.CreateDirectory spillDir |> ignore

        let options =
            { SessionOptions.Default with
                WorkMemBytes = 1L
                SortBufferBytes = 1L
                SpillDirectory = Some spillDir
            }

        let session = ok (Session.OpenWith(dir, options))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1,10),(2,20),(3,10),(4,30),(5,20)")
            |> ignore

            match ok (session.TryOpenReader "SELECT DISTINCT v FROM t ORDER BY v LIMIT 1") with
            | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
            | Some reader ->
                use reader = reader

                match ok (reader.TryRead()) with
                | Some _ -> ()
                | None -> Assert.Fail "先頭行が返りませんでした"

            // DisposeでScanScopeが閉じられ、退避ファイルも消える。
            Assert.Empty(System.IO.Directory.GetFiles spillDir)
        finally
            session.Close() |> ignore)

[<Fact>]
let ``Session: INサブクエリは作業メモリを超えても正しい結果を返す`` () =
    withDir "session-in-spill" (fun dir ->
        let spillDir = System.IO.Path.Combine(dir, "spill")
        System.IO.Directory.CreateDirectory spillDir |> ignore

        let options =
            { SessionOptions.Default with
                WorkMemBytes = 1L
                SortBufferBytes = 1L
                SpillDirectory = Some spillDir
            }

        let session = ok (Session.OpenWith(dir, options))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1,10),(2,20),(3,30),(4,40),(5,50)")
            |> ignore

            ok (session.Execute "CREATE TABLE s (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO s VALUES (1,20),(2,40),(3,NULL)") |> ignore

            // IN: NULLを含む集合で見つからない値はUNKNOWN（行にならない）。
            let rows =
                ok (session.Execute "SELECT id FROM t WHERE v IN (SELECT v FROM s) ORDER BY id")

            Assert.Equal<int>(2, rows.Rows.Length)
            Assert.Equal<int64>(2L, asInt rows.Rows.[0].[0])
            Assert.Equal<int64>(4L, asInt rows.Rows.[1].[0])

            // 相関INも同じ結果になる。
            let correlated =
                ok (
                    session.Execute
                        "SELECT a.id FROM t AS a WHERE a.v IN (SELECT b.v FROM s AS b WHERE b.v > a.v - 1) ORDER BY a.id"
                )

            Assert.Equal<int>(2, correlated.Rows.Length)

            // クエリ終了時に退避ファイルは消える。
            Assert.Empty(System.IO.Directory.GetFiles spillDir)
        finally
            session.Close() |> ignore)

[<Fact>]
let ``RowReader: 読み取り中にcommitしても開始時snapshotを見る`` () =
    withDiskSession "session-reader-snapshot" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1), (2)") |> ignore

        match ok (session.TryOpenReader "SELECT id FROM t ORDER BY id") with
        | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader

            match ok (reader.TryRead()) with
            | Some row -> Assert.Equal<int64>(1L, asInt row.[0])
            | None -> Assert.Fail "1行目が読めませんでした"

            ok (session.Execute "INSERT INTO t VALUES (3)") |> ignore

            let rest = drainReader reader
            Assert.Equal<int>(1, rest.Length)
            Assert.Equal<int64>(2L, asInt rest.[0].[0])

        // 読み終わった後はnew snapshotで3が見える。
        let after = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(3L, asInt after.Rows.[0].[0]))

[<Fact>]
let ``RowReader: DisposeするとCloseが待たずに完了できる`` () =
    withDir "session-reader-close" (fun dir ->
        let session = ok (Session.OpenWith dir)
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1), (2)") |> ignore

        match ok (session.TryOpenReader "SELECT id FROM t ORDER BY id") with
        | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
        | Some reader ->
            let closing = startDedicated (fun () -> session.Close())
            System.Threading.Thread.Sleep 200
            Assert.False(closing.IsCompleted, "Close が開いている RowReader を待っていません")

            (reader :> System.IDisposable).Dispose()
            Assert.True(closing.Wait 10000, "RowReader の Dispose 後に Close が完了しません")
            expectErrorKind ErrorKind.InternalError "Dispose 後の TryRead" (reader.TryRead()))

[<Fact>]
let ``Session: パラメータ付きでINSERT / SELECT / UPDATE / DELETEできる`` () =
    withDiskSession "session-params-dml" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT, score REAL)")
        |> ignore

        let inserted =
            ok (
                session.Execute(
                    "INSERT INTO t VALUES (?, ?, ?), (?, ?, ?)",
                    [|
                        SqlValue.Int 1L
                        SqlValue.Text "alice"
                        SqlValue.Real 1.5
                        SqlValue.Int 2L
                        SqlValue.Text "bob"
                        SqlValue.Null
                    |]
                )
            )

        Assert.Equal<int>(2, inserted.RowsAffected)

        let selected =
            ok (session.Execute("SELECT id, name FROM t WHERE score = ?", [| SqlValue.Real 1.5 |]))

        Assert.Equal<int>(1, selected.Rows.Length)
        Assert.Equal<int64>(1L, asInt selected.Rows.[0].[0])
        Assert.Equal("alice", asText selected.Rows.[0].[1])

        let updated =
            ok (session.Execute("UPDATE t SET name = ? WHERE id = ?", [| SqlValue.Text "bobby"; SqlValue.Int 2L |]))

        Assert.Equal<int>(1, updated.RowsAffected)

        let deleted =
            ok (session.Execute("DELETE FROM t WHERE id = ?", [| SqlValue.Int 1L |]))

        Assert.Equal<int>(1, deleted.RowsAffected)
        Assert.Equal(1L, scalar session "SELECT COUNT(*) FROM t"))

[<Fact>]
let ``Session: パラメータはLIKE / LIMIT / OFFSET / NULLにも使える`` () =
    withDiskSession "session-params-expr" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 'alice'), (2, 'bob'), (3, 'carol')")
        |> ignore

        let result =
            ok (
                session.Execute(
                    "SELECT id FROM t WHERE name LIKE ? ORDER BY id LIMIT ? OFFSET ?",
                    [| SqlValue.Text "a%"; SqlValue.Int 1L; SqlValue.Int 0L |]
                )
            )

        Assert.Equal<int>(1, result.Rows.Length)
        Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])

        let isNull = ok (session.Execute("SELECT ? IS NULL", [| SqlValue.Null |]))
        Assert.Equal(SqlValue.Bool true, isNull.Rows.[0].[0]))

[<Fact>]
let ``Session: パラメータの型を保って入出力できる`` () =
    withDiskSession "session-params-types" (fun session ->
        ok (
            session.Execute
                "CREATE TABLE t (id INTEGER PRIMARY KEY, d DATE, ts TIMESTAMP, dec DECIMAL, u UUID, b BLOB, flag BOOLEAN)"
        )
        |> ignore

        let date = System.DateOnly(2024, 1, 2)
        let timestamp = System.DateTimeOffset(2024, 1, 2, 3, 4, 5, System.TimeSpan.Zero)
        let uuid = System.Guid.NewGuid()

        ok (
            session.Execute(
                "INSERT INTO t VALUES (?, ?, ?, ?, ?, ?, ?)",
                [|
                    SqlValue.Int 1L
                    SqlValue.Date date
                    SqlValue.Timestamp timestamp
                    SqlValue.Decimal 12.34m
                    SqlValue.Uuid uuid
                    SqlValue.Blob [| 1uy; 2uy; 3uy |]
                    SqlValue.Bool true
                |]
            )
        )
        |> ignore

        let row = (ok (session.Execute "SELECT d, ts, dec, u, b, flag FROM t")).Rows.[0]
        Assert.Equal(SqlValue.Date date, row.[0])
        Assert.Equal(SqlValue.Timestamp timestamp, row.[1])
        Assert.Equal(SqlValue.Decimal 12.34m, row.[2])
        Assert.Equal(SqlValue.Uuid uuid, row.[3])
        Assert.Equal(SqlValue.Blob [| 1uy; 2uy; 3uy |], row.[4])
        Assert.Equal(SqlValue.Bool true, row.[5]))

[<Fact>]
let ``RowReader: パラメータ付きSELECTをストリーミングできる`` () =
    withDiskSession "session-reader-params" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 'a'), (2, 'b'), (3, 'a')")
        |> ignore

        match ok (session.TryOpenReader("SELECT id FROM t WHERE v = ? ORDER BY id", [| SqlValue.Text "a" |])) with
        | None -> Assert.Fail "パラメータ付き SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            let rows = drainReader reader
            Assert.Equal<int>(2, rows.Length)
            Assert.Equal<int64>(1L, asInt rows.[0].[0])
            Assert.Equal<int64>(3L, asInt rows.[1].[0]))

[<Fact>]
let ``Session: パラメータの個数不一致・UnloadedはTypeError`` () =
    withDiskSession "session-params-errors" (fun session ->
        expectErrorKind ErrorKind.TypeError "パラメータ不足" (session.Execute("SELECT ?", [||]))
        expectErrorKind ErrorKind.TypeError "パラメータ過剰" (session.Execute("SELECT 1", [| SqlValue.Int 1L |]))
        expectErrorKind ErrorKind.TypeError "RowReader でも不足" (session.TryOpenReader("SELECT ?", [||]))
        expectErrorKind ErrorKind.TypeError "Unloaded" (session.Execute("SELECT ?", [| SqlValue.Unloaded |]))
        expectErrorKind ErrorKind.TypeError "TEXT の null" (session.Execute("SELECT ?", [| SqlValue.Text null |]))
        expectErrorKind ErrorKind.TypeError "BLOB の null" (session.Execute("SELECT ?", [| SqlValue.Blob null |]))

        expectErrorKind
            ErrorKind.TypeError
            "parameters が null"
            (session.Execute("SELECT 1", Unchecked.defaultof<SqlValue array>)))

[<Fact>]
let ``RowReader: パラメータのBLOBを後から書き換えても結果は変わらない`` () =
    withDiskSession "session-reader-param-copy" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, b BLOB)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1, X'01'), (2, X'02')") |> ignore

        let key = [| 1uy |]

        match ok (session.TryOpenReader("SELECT id FROM t WHERE b = ? ORDER BY id", [| SqlValue.Blob key |])) with
        | None -> Assert.Fail "パラメータ付き SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            // 読み始める前に呼び出し側の配列を書き換える。
            key.[0] <- 2uy
            let rows = drainReader reader
            Assert.Equal<int>(1, rows.Length)
            Assert.Equal<int64>(1L, asInt rows.[0].[0]))

[<Fact>]
let ``Session: パラメータは複数文バッチでも通し番号`` () =
    withDiskSession "session-params-batch" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

        let result =
            ok (
                session.Execute("BEGIN; INSERT INTO t VALUES (?, ?); COMMIT", [| SqlValue.Int 1L; SqlValue.Text "a" |])
            )

        Assert.Equal<int>(1, result.RowsAffected)
        Assert.False session.InTransaction
        Assert.Equal(1L, scalar session "SELECT COUNT(*) FROM t"))

[<Fact>]
let ``Session: パラメータでも主キー検索の計画になる`` () =
    withDiskSession "session-params-plan" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore

        let plan =
            ok (session.Execute("EXPLAIN SELECT * FROM t WHERE id = ?", [| SqlValue.Int 2L |]))

        let text = plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"
        Assert.Contains("PkLookup(2)", text))

[<Fact>]
let ``Session: 自動ANALYZEは走査中のBEGINを上書きしない`` () =
    // 自動ANALYZEはSession.writeGateの外で走る。ANALYZE開始時に捕捉した接続状態を
    // 書き戻すと、走査中に始まったBEGINがActive=Noneで上書きされる。
    let gates = EngineGates()
    let root = "mem:" + System.Guid.NewGuid().ToString "N"
    let store = openStoreWith "" (GatedEngine(gates, memoryEngine ()) :> IStorageEngine)

    let options =
        { SessionOptions.Default with
            AutoAnalyzeMinChanges = 1L
        }

    let session = ok (Session.OpenWithStore(root, options, store))

    try
        ok (session.Execute "CREATE TABLE race (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO race VALUES (1,1),(2,2),(3,3)") |> ignore
        ok (session.Execute "ANALYZE") |> ignore

        // ANALYZEのテーブル走査だけを止める（カタログの読み込みは通す）。
        let tablePrefix = Keyspace.prefix "t:race"
        gates.BlockScans()
        gates.ScanFilter <- fun startKey -> KeyBuilder.startsWithPrefix startKey tablePrefix

        let writer =
            startDedicated (fun () -> session.Execute "INSERT INTO race VALUES (4,4)")

        try
            Assert.True(gates.ScanEntered.Wait 5000, "自動ANALYZEの走査が始まりません")
            ok (session.Begin())
            Assert.True(session.InTransaction, "BEGIN が効いていません")
        finally
            gates.ResumeScans()

        Assert.True(writer.Wait 10000, "INSERT が完了しません")
        ok writer.Result |> ignore
        Assert.True(session.InTransaction, "自動ANALYZE が走査中の BEGIN を上書きしました")
        ok (session.Rollback())
    finally
        gates.ResumeScans()
        session.Close() |> ignore

[<Fact>]
let ``Session: 自動ANALYZEの失敗は文の結果を変えない`` () =
    // 自動ANALYZEはbest effort。progressコールバックの例外でCOMMIT済みの文を
    // エラーにしてはいけない（executeStatementsがInternalErrorへ変換してしまう）。
    let mutable armed = false
    let mutable calls = 0

    let options =
        { SessionOptions.Default with
            AutoAnalyzeMinChanges = 1L
            OnAnalyzeProgress =
                Some(fun _ ->
                    calls <- calls + 1

                    if armed then
                        failwith "progress boom")
        }

    withDiskSessionOptions options "session-auto-analyze-best-effort" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        ok (session.Execute "ANALYZE t") |> ignore
        Assert.True(calls > 0, "ANALYZEの進捗が呼ばれていません")

        armed <- true

        let inserted = ok (session.Execute "INSERT INTO t VALUES (2, 20)")
        Assert.Equal<int>(1, inserted.RowsAffected)
        Assert.Equal(2L, scalar session "SELECT COUNT(*) FROM t"))

[<Fact>]
let ``Session: APIのCommitでも自動ANALYZEが走る`` () =
    let options =
        { SessionOptions.Default with
            AutoAnalyzeMinChanges = 1L
        }

    withDiskSessionOptions options "session-auto-analyze-api-commit" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        ok (session.Execute "ANALYZE t") |> ignore
        ok (session.Begin())
        ok (session.Execute "INSERT INTO t VALUES (2, 20)") |> ignore
        ok (session.Commit())

        let plan =
            ok (session.Execute "EXPLAIN SELECT * FROM t")
            |> fun r -> r.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        Assert.DoesNotContain("Stats stale", plan))

[<Fact>]
let ``Session: 並行commitをCloseして再オープンしても読める`` () =
    withDir "session-group-commit" (fun dir ->
        let session = ok (Session.OpenWith dir)

        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        let tasks =
            [|
                for i in 1..16 do
                    System.Threading.Tasks.Task.Run(fun () ->
                        session.Execute(sprintf "INSERT INTO t VALUES (%d, %d)" i i))
            |]

        System.Threading.Tasks.Task.WaitAll(tasks |> Array.map (fun t -> t :> System.Threading.Tasks.Task))
        tasks |> Array.iter (fun t -> ok t.Result |> ignore)
        ok (session.Close())

        let reopened = ok (Session.OpenWith dir)

        try
            let selected = ok (reopened.Execute "SELECT id FROM t ORDER BY id")
            Assert.Equal<int>(16, selected.Rows.Length)
        finally
            reopened.Close() |> ignore)

[<Fact>]
let ``SessionOptions: 不正な上限値と設定を拒否する`` () =
    Assert.Equal(5000L, SessionOptions.Default.DdlWaitTimeoutMs)
    ok (SessionOptions.validate SessionOptions.Default)

    ok (
        SessionOptions.validate
            { SessionOptions.Default with
                MaxResultRows = -1L
                MaxResultBytes = -1L
                WorkMemBytes = -1L
                SortBufferBytes = -1L
                AutoAnalyzeMinChanges = 0L
                MaxSnapshotAge = -1L
                MaxAutoRetries = 0
                DdlWaitTimeoutMs = -1L
                CommitBatchDelayMicros = 0
                BlockCacheBytes = 0L
                CompactionIntervalMs = 0
                CompactionMaxBackoffMs = 0
                CompactionBytesPerSecond = 0L
                L0SlowdownThreshold = 0
                L0StopThreshold = 0
            }
    )

    let cases =
        [
            { SessionOptions.Default with
                MaxResultRows = -2L
            },
            ErrorKind.CapacityError,
            "MaxResultRows"
            { SessionOptions.Default with
                MaxResultBytes = -2L
            },
            ErrorKind.CapacityError,
            "MaxResultBytes"
            { SessionOptions.Default with
                WorkMemBytes = -2L
            },
            ErrorKind.CapacityError,
            "WorkMemBytes"
            { SessionOptions.Default with
                SortBufferBytes = -2L
            },
            ErrorKind.CapacityError,
            "SortBufferBytes"
            { SessionOptions.Default with
                AutoAnalyzeMinChanges = -1L
            },
            ErrorKind.CapacityError,
            "AutoAnalyzeMinChanges"
            { SessionOptions.Default with
                MaxSnapshotAge = -2L
            },
            ErrorKind.CapacityError,
            "MaxSnapshotAge"
            { SessionOptions.Default with
                MaxAutoRetries = -1
            },
            ErrorKind.CapacityError,
            "MaxAutoRetries"
            { SessionOptions.Default with
                DdlWaitTimeoutMs = -2L
            },
            ErrorKind.CapacityError,
            "DdlWaitTimeoutMs"
            { SessionOptions.Default with
                CommitBatchDelayMicros = -1
            },
            ErrorKind.CapacityError,
            "CommitBatchDelayMicros"
            { SessionOptions.Default with
                BlockCacheBytes = -1L
            },
            ErrorKind.CapacityError,
            "BlockCacheBytes"
            { SessionOptions.Default with
                CompactionIntervalMs = -1
            },
            ErrorKind.CapacityError,
            "CompactionIntervalMs"
            { SessionOptions.Default with
                CompactionMaxBackoffMs = -1
            },
            ErrorKind.CapacityError,
            "CompactionMaxBackoffMs"
            { SessionOptions.Default with
                CompactionBytesPerSecond = -1L
            },
            ErrorKind.CapacityError,
            "CompactionBytesPerSecond"
            { SessionOptions.Default with
                L0SlowdownThreshold = -1
            },
            ErrorKind.CapacityError,
            "L0SlowdownThreshold"
            { SessionOptions.Default with
                L0StopThreshold = -1
            },
            ErrorKind.CapacityError,
            "L0StopThreshold"

            { SessionOptions.Default with
                DurabilityProfile = DurabilityProfile.PowerLoss(BclStorageSync.Instance :> IStorageSync)
            },
            ErrorKind.TypeError,
            "DurabilityProfile.PowerLoss"
        ]

    for options, kind, label in cases do
        match SessionOptions.validate options with
        | Ok() -> Assert.Fail(sprintf "%s を拒否しませんでした" label)
        | Error e ->
            Assert.Equal<ErrorKind>(kind, e.Kind)
            Assert.Contains(label, e.Message)

/// GetManyMaskedだけを失敗させ、1件ずつの読み取りへフォールバックするかを検査する。
type private GetManyFailingEngine(calls: int ref, inner: IStorageEngine) =
    interface IStorageEngine with
        member _.NextSeqNo = inner.NextSeqNo
        member _.LastSeqNo = inner.LastSeqNo
        member _.ActiveSnapshot = inner.ActiveSnapshot
        member _.PublishedState = inner.PublishedState
        member _.WalState = inner.WalState
        member _.LastFlushError = inner.LastFlushError
        member _.Diagnostics = inner.Diagnostics
        member _.SyncBackend = inner.SyncBackend
        member _.BackgroundFlushEnabled = inner.BackgroundFlushEnabled
        member _.SyncWal position = inner.SyncWal position
        member _.Verify() = inner.Verify()

        member _.FlushNow allocate =
            inner.FlushNow allocate
            |> Result.map (fun (next, error) -> GetManyFailingEngine(calls, next) :> IStorageEngine, error)

        member _.GetAtMasked key mask visible = inner.GetAtMasked key mask visible

        member _.GetManyMasked _ _ _ =
            calls.Value <- calls.Value + 1
            err (DbError.create ErrorKind.IoError "injected getMany failure")

        member _.ScanAtValues startKey limit visible needsValues =
            inner.ScanAtValues startKey limit visible needsValues

        member _.ScanAtMasked startKey limit mask visible =
            inner.ScanAtMasked startKey limit mask visible

        member _.ScanDescValues startKey endKey limit visible needsValues =
            inner.ScanDescValues startKey endKey limit visible needsValues

        member _.ScanDescMasked startKey endKey limit mask visible =
            inner.ScanDescMasked startKey endKey limit mask visible

        member _.WriteBatch entries =
            inner.WriteBatch entries
            |> Result.map (fun next -> GetManyFailingEngine(calls, next) :> IStorageEngine)

        member _.WriteBatchDeferred entries =
            inner.WriteBatchDeferred entries
            |> Result.map (fun next -> GetManyFailingEngine(calls, next) :> IStorageEngine)

        member _.WithNextSeqNo next =
            GetManyFailingEngine(calls, inner.WithNextSeqNo next) :> IStorageEngine

        member _.WithActiveSnapshot snapshot =
            GetManyFailingEngine(calls, inner.WithActiveSnapshot snapshot) :> IStorageEngine

        member _.WithHostState state =
            GetManyFailingEngine(calls, inner.WithHostState state) :> IStorageEngine

        member _.FlushIfNeeded allocate =
            inner.FlushIfNeeded allocate
            |> Result.map (fun (next, flushed) -> GetManyFailingEngine(calls, next) :> IStorageEngine, flushed)

        member _.FreezeIfNeeded() =
            inner.FreezeIfNeeded()
            |> Result.map (fun (next, batch) -> GetManyFailingEngine(calls, next) :> IStorageEngine, batch)

        member _.MaybeFlush() =
            inner.MaybeFlush()
            |> Result.map (fun (next, error) -> GetManyFailingEngine(calls, next) :> IStorageEngine, error)

        member _.Close() = inner.Close()

[<Fact>]
let ``Session: バッチ索引fetchが失敗したら1行ずつ取り直して続行する`` () =
    let calls = ref 0
    let root = "mem:" + System.Guid.NewGuid().ToString "N"

    let store =
        openStoreWith "" (GetManyFailingEngine(calls, memoryEngine ()) :> IStorageEngine)

    let session = ok (Session.OpenWithStore(root, SessionOptions.Default, store))

    try
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)")
        |> ignore

        ok (session.Execute "CREATE INDEX ix_k ON t (k)") |> ignore

        let values =
            [ for i in 1..80 -> sprintf "(%d, %d, %d)" i (i % 4) i ] |> String.concat ","

        ok (session.Execute("INSERT INTO t VALUES " + values)) |> ignore
        let updated = ok (session.Execute "UPDATE t SET v = v + 100 WHERE k = 1")
        Assert.Equal(20, updated.RowsAffected)
        Assert.True(calls.Value > 0, "バッチ取得が呼ばれていません")
        let result = ok (session.Execute "SELECT COUNT(*) FROM t WHERE v >= 100")
        Assert.Equal<int64>(20L, asInt result.Rows.[0].[0])
    finally
        session.Close() |> ignore

[<Fact>]
let ``Session: バッチ索引fetchは64行を超える候補も処理する`` () =
    withSession "batch-index-fetch-multi" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)")
        |> ignore

        ok (session.Execute "CREATE INDEX ix_k ON t (k)") |> ignore

        let values =
            [ for i in 1..80 -> sprintf "(%d, %d, %d)" i (i % 4) i ] |> String.concat ","

        ok (session.Execute("INSERT INTO t VALUES " + values)) |> ignore
        let updated = ok (session.Execute "UPDATE t SET v = v + 100 WHERE k = 1")
        Assert.Equal(20, updated.RowsAffected)
        let result = ok (session.Execute "SELECT MIN(v), MAX(v) FROM t WHERE k = 1")
        Assert.Equal<int64>(101L, asInt result.Rows.[0].[0])
        Assert.Equal<int64>(177L, asInt result.Rows.[0].[1]))

/// 書き込み失敗とSeqNo高水位を切り替えるフラグ。
type private EngineFault() =
    member val FailWrites = false with get, set
    member val SeqHigh = false with get, set

/// 書き込み失敗やSeqNo上限を注入できるエンジン。
type private FaultedEngine(fault: EngineFault, inner: IStorageEngine) =
    interface IStorageEngine with
        member _.NextSeqNo =
            if fault.SeqHigh then
                System.UInt64.MaxValue
            else
                inner.NextSeqNo

        member _.LastSeqNo =
            if fault.SeqHigh then
                System.UInt64.MaxValue - 1UL
            else
                inner.LastSeqNo

        member _.ActiveSnapshot = inner.ActiveSnapshot
        member _.PublishedState = inner.PublishedState
        member _.WalState = inner.WalState
        member _.LastFlushError = inner.LastFlushError
        member _.Diagnostics = inner.Diagnostics
        member _.SyncBackend = inner.SyncBackend
        member _.BackgroundFlushEnabled = inner.BackgroundFlushEnabled
        member _.SyncWal position = inner.SyncWal position
        member _.Verify() = inner.Verify()

        member _.FlushNow allocate =
            inner.FlushNow allocate
            |> Result.map (fun (next, error) -> FaultedEngine(fault, next) :> IStorageEngine, error)

        member _.GetAtMasked key mask visible = inner.GetAtMasked key mask visible
        member _.GetManyMasked keys mask visible = inner.GetManyMasked keys mask visible

        member _.ScanAtValues startKey limit visible needsValues =
            inner.ScanAtValues startKey limit visible needsValues

        member _.ScanAtMasked startKey limit mask visible =
            inner.ScanAtMasked startKey limit mask visible

        member _.ScanDescValues startKey endKey limit visible needsValues =
            inner.ScanDescValues startKey endKey limit visible needsValues

        member _.ScanDescMasked startKey endKey limit mask visible =
            inner.ScanDescMasked startKey endKey limit mask visible

        member _.WriteBatch entries =
            if fault.FailWrites then
                err (DbError.io (System.IO.IOException "injected write failure"))
            else
                inner.WriteBatch entries
                |> Result.map (fun next -> FaultedEngine(fault, next) :> IStorageEngine)

        member _.WriteBatchDeferred entries =
            if fault.FailWrites then
                err (DbError.io (System.IO.IOException "injected write failure"))
            else
                inner.WriteBatchDeferred entries
                |> Result.map (fun next -> FaultedEngine(fault, next) :> IStorageEngine)

        member _.WithNextSeqNo next =
            FaultedEngine(fault, inner.WithNextSeqNo next) :> IStorageEngine

        member _.WithActiveSnapshot snapshot =
            FaultedEngine(fault, inner.WithActiveSnapshot snapshot) :> IStorageEngine

        member _.WithHostState state =
            FaultedEngine(fault, inner.WithHostState state) :> IStorageEngine

        member _.FlushIfNeeded allocate =
            inner.FlushIfNeeded allocate
            |> Result.map (fun (next, flushed) -> FaultedEngine(fault, next) :> IStorageEngine, flushed)

        member _.FreezeIfNeeded() = inner.FreezeIfNeeded()

        member _.MaybeFlush() =
            inner.MaybeFlush()
            |> Result.map (fun (next, error) -> FaultedEngine(fault, next) :> IStorageEngine, error)

        member _.Close() = inner.Close()

/// 障害注入エンジンの上にSessionを組み立てる。
let private withFaultedSession (_tag: string) (f: Session -> EngineFault -> unit) =
    let fault = EngineFault()
    let root = "mem:" + System.Guid.NewGuid().ToString "N"

    let store =
        openStoreWith "" (FaultedEngine(fault, memoryEngine ()) :> IStorageEngine)

    let session = ok (Session.OpenWithStore(root, SessionOptions.Default, store))

    try
        f session fault
    finally
        session.Close() |> ignore

[<Fact>]
let ``Session: autocommit DMLのcommitがI/Oエラーならrollbackしてエラーを返す`` () =
    withFaultedSession "autocommit-commit-error" (fun session fault ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        fault.FailWrites <- true
        expectErrorKind ErrorKind.IoError "commitのI/Oエラー" (session.Execute "UPDATE t SET v = 20 WHERE id = 1")
        Assert.False session.InTransaction
        fault.FailWrites <- false
        Assert.Equal(10L, scalar session "SELECT v FROM t WHERE id = 1")
        // 障害解消後は通常どおり更新できる。
        ok (session.Execute "UPDATE t SET v = 20 WHERE id = 1") |> ignore
        Assert.Equal(20L, scalar session "SELECT v FROM t WHERE id = 1"))

[<Fact>]
let ``Session: autocommit DMLのcommitがCapacityErrorなら再試行せずrollbackする`` () =
    withFaultedSession "autocommit-commit-capacity" (fun session fault ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        fault.SeqHigh <- true
        expectErrorKind ErrorKind.CapacityError "SeqNo枯渇のcommit" (session.Execute "UPDATE t SET v = 20 WHERE id = 1")
        Assert.False session.InTransaction
        fault.SeqHigh <- false
        Assert.Equal(10L, scalar session "SELECT v FROM t WHERE id = 1")
        ok (session.Execute "UPDATE t SET v = 20 WHERE id = 1") |> ignore
        Assert.Equal(20L, scalar session "SELECT v FROM t WHERE id = 1"))

[<Fact>]
let ``Session: ALTER TABLE ADD COLUMNは走査中のキャンセルでCancelledになり行を変えない`` () =
    withGatedSession "alter-cancel-mid-scan" (fun session gates ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
        gates.BlockScans()
        use cts = new System.Threading.CancellationTokenSource()

        let alter =
            startDedicated (fun () -> session.Execute("ALTER TABLE t ADD COLUMN c INTEGER", cts.Token))

        Assert.True(gates.ScanEntered.Wait 5000, "ALTERの走査が始まりません")
        cts.Cancel()
        gates.ResumeScans()
        Assert.True(alter.Wait 10000, "ALTERが終わりません")

        match alter.Result with
        | Error e -> Assert.Equal<ErrorKind>(ErrorKind.Cancelled, e.Kind)
        | Ok _ -> Assert.Fail "キャンセルされずにALTER TABLEが完了しました"

        // 行もスキーマも変わらない。
        Assert.Equal(2, (ok (session.Execute "DESCRIBE t")).Rows.Length)
        Assert.Equal(2L, scalar session "SELECT COUNT(*) FROM t"))

[<Fact>]
let ``Session: ALTER COLUMN SET NOT NULLは走査中のキャンセルでCancelledになる`` () =
    withGatedSession "alter-set-not-null-cancel" (fun session gates ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
        gates.BlockScans()
        use cts = new System.Threading.CancellationTokenSource()

        let alter =
            startDedicated (fun () -> session.Execute("ALTER TABLE t ALTER COLUMN v SET NOT NULL", cts.Token))

        Assert.True(gates.ScanEntered.Wait 5000, "SET NOT NULLの走査が始まりません")
        cts.Cancel()
        gates.ResumeScans()
        Assert.True(alter.Wait 10000, "SET NOT NULLが終わりません")

        match alter.Result with
        | Error e -> Assert.Equal<ErrorKind>(ErrorKind.Cancelled, e.Kind)
        | Ok _ -> Assert.Fail "キャンセルされずにSET NOT NULLが完了しました"

        Assert.Equal(2, (ok (session.Execute "DESCRIBE t")).Rows.Length))

[<Fact>]
let ``Session: ALTER TABLEのcommitがCapacityErrorならALTER用の説明を返す`` () =
    withFaultedSession "alter-capacity-explain" (fun session fault ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        fault.SeqHigh <- true

        match session.Execute "ALTER TABLE t ADD COLUMN c INTEGER" with
        | Error e ->
            Assert.Equal<ErrorKind>(ErrorKind.CapacityError, e.Kind)

            Assert.True(e.Message.Contains "ALTER TABLEは全行を1つのtransactionで書き換えます", e.Message)
        | Ok _ -> Assert.Fail "CapacityErrorにならずにALTER TABLEが完了しました"

        Assert.False session.InTransaction
        fault.SeqHigh <- false
        // 失敗したALTERはスキーマを変えていない。
        Assert.Equal(2, (ok (session.Execute "DESCRIBE t")).Rows.Length)
        // 障害解消後は同じALTERを再実行できる。
        ok (session.Execute "ALTER TABLE t ADD COLUMN c INTEGER") |> ignore
        Assert.Equal(3, (ok (session.Execute "DESCRIBE t")).Rows.Length))
