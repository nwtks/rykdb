// ===========================================================================
// SessionPool.fs（共有DBの複数接続）
// ===========================================================================

module RykDb.SessionPoolTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 走査と書き込みを任意のタイミングで止めるためのゲート。
/// 並行性テストで「読み取りが書き込み中に進む」ことを決定的に確かめる。
type private EngineGates() =
    let scanGate = new System.Threading.ManualResetEventSlim true
    let writeGate = new System.Threading.ManualResetEventSlim true

    member val ScanEntered = new System.Threading.ManualResetEventSlim false
    member val WriteEntered = new System.Threading.ManualResetEventSlim false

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
            gates.ScanEntered.Set()
            gates.WaitScan()
            inner.ScanAtValues startKey limit visible needsValues

        member _.ScanAtMasked startKey limit mask visible =
            gates.ScanEntered.Set()
            gates.WaitScan()
            inner.ScanAtMasked startKey limit mask visible

        member _.ScanDescValues startKey endKey limit visible needsValues =
            gates.ScanEntered.Set()
            gates.WaitScan()
            inner.ScanDescValues startKey endKey limit visible needsValues

        member _.ScanDescMasked startKey endKey limit mask visible =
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

let private withPool (tag: string) (f: SessionPool -> unit) =
    withDir tag (fun dir ->
        let pool = ok (SessionPool.OpenWith dir)

        try
            f pool
        finally
            pool.Close() |> ignore)

[<Fact>]
let ``SessionPool: 接続ごとにtransactionが独立している`` () =
    withPool "pool-isolation" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Begin()) |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore
            // Aの未commitはBから見えない。A自身には見える（read-your-writes）。
            Assert.Equal(0L, scalar b "SELECT COUNT(*) FROM t")
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            ok (a.Commit()) |> ignore
            Assert.Equal(1L, scalar b "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 明示transactionは開始時のsnapshotを見る`` () =
    withPool "pool-repeatable" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore
            ok (a.Begin()) |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            // Aのtransaction中にBがcommitしても、Aは開始時のsnapshotを見る。
            ok (b.Execute "INSERT INTO t VALUES (2)") |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            ok (a.Rollback()) |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 別接続の書き込みは既存transactionに見えない`` () =
    withPool "pool-mvcc" (fun pool ->
        let reader = ok (pool.CreateSession())
        seedLibrary reader |> ignore

        // 読み取り専用transactionを開く（`Active` だけ立てる）。
        ok (reader.Begin())
        Assert.True reader.InTransaction

        // 別の接続から書き込む。
        let writer = ok (pool.CreateSession())
        ok (writer.Execute "INSERT INTO people VALUES (5, 'erin', 41)") |> ignore
        // readerはcommitしていないので、新しい行は見えない。
        let before = ok (reader.Execute "SELECT COUNT(*) FROM people")
        Assert.Equal<int64>(4L, asInt before.Rows.[0].[0])

        // 書き込んだ側からは見える。
        let after = ok (writer.Execute "SELECT COUNT(*) FROM people")
        Assert.Equal<int64>(5L, asInt after.Rows.[0].[0])

        ok (reader.Close())
        ok (writer.Close()))

[<Fact>]
let ``SessionPool: 接続間でwrite-write競合を検出する`` () =
    withPool "pool-conflict" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            ok (a.Begin()) |> ignore
            ok (b.Begin()) |> ignore
            ok (a.Execute "UPDATE t SET v = 11 WHERE id = 1") |> ignore
            ok (b.Execute "UPDATE t SET v = 12 WHERE id = 1") |> ignore
            ok (a.Commit()) |> ignore
            expectErrorKind ErrorKind.ConflictError "後から commit した側" (b.Commit())
            // 競合したCOMMITはtransactionを自動的にrollbackする
            Assert.False b.InTransaction
            Assert.Equal(11L, scalar a "SELECT v FROM t WHERE id = 1")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 競合したCOMMITはtransactionを自動的にrollbackする`` () =
    withPool "pool-conflict-auto-rollback" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            ok (a.Begin()) |> ignore
            ok (b.Begin()) |> ignore
            ok (a.Execute "UPDATE t SET v = 11 WHERE id = 1") |> ignore
            ok (b.Execute "UPDATE t SET v = 12 WHERE id = 1") |> ignore
            ok (a.Commit()) |> ignore
            expectErrorKind ErrorKind.ConflictError "後から commit した側" (b.Commit())
            // 失敗したCOMMITはtransactionを捨て、接続はtransaction外へ戻る。
            Assert.False b.InTransaction
            expectErrorKind ErrorKind.InternalError "自動 rollback 後の COMMIT" (b.Commit())
            // 後始末のROLLBACKは何もしない（成功）。
            ok (b.Rollback()) |> ignore

            // 新しいtransactionで最初からやり直せる。
            ok (b.Begin()) |> ignore
            ok (b.Execute "UPDATE t SET v = 12 WHERE id = 1") |> ignore
            ok (b.Commit()) |> ignore
            Assert.Equal(12L, scalar a "SELECT v FROM t WHERE id = 1")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: SQLのCOMMIT競合でもtransactionが閉じる`` () =
    withPool "pool-conflict-sql" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            ok (a.Execute "BEGIN") |> ignore
            ok (b.Execute "BEGIN") |> ignore
            ok (a.Execute "UPDATE t SET v = 11 WHERE id = 1") |> ignore
            ok (b.Execute "UPDATE t SET v = 12 WHERE id = 1") |> ignore
            ok (a.Execute "COMMIT") |> ignore
            expectErrorKind ErrorKind.ConflictError "SQL の後から COMMIT" (b.Execute "COMMIT")
            Assert.False b.InTransaction
            expectErrorKind ErrorKind.InternalError "自動 rollback 後の SQL COMMIT" (b.Execute "COMMIT")
            // 後始末のROLLBACKは何もしない（成功）。
            ok (b.Execute "ROLLBACK") |> ignore

            // BEGINからやり直せる。
            ok (b.Execute "BEGIN") |> ignore
            ok (b.Execute "UPDATE t SET v = 12 WHERE id = 1") |> ignore
            ok (b.Execute "COMMIT") |> ignore
            Assert.Equal(12L, scalar a "SELECT v FROM t WHERE id = 1")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 接続間でUNIQUEの同時INSERTを検出する`` () =
    withPool "pool-unique-insert" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)")
            |> ignore

            ok (a.Begin()) |> ignore
            ok (b.Begin()) |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 'x@example.com')") |> ignore
            ok (b.Execute "INSERT INTO t VALUES (2, 'x@example.com')") |> ignore
            ok (a.Commit()) |> ignore
            expectErrorKind ErrorKind.ConflictError "後から commit した UNIQUE INSERT" (b.Commit())
            Assert.False b.InTransaction
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            expectErrorKind
                ErrorKind.ConstraintViolation
                "commit 後の再実行は UNIQUE 違反になる"
                (b.Execute "INSERT INTO t VALUES (2, 'x@example.com')")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 接続間でUNIQUEの同時UPDATEを検出する`` () =
    withPool "pool-unique-update" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)")
            |> ignore

            ok (a.Execute "INSERT INTO t VALUES (1, 'a'), (2, 'b')") |> ignore
            ok (a.Begin()) |> ignore
            ok (b.Begin()) |> ignore
            ok (a.Execute "UPDATE t SET email = 'c' WHERE id = 1") |> ignore
            ok (b.Execute "UPDATE t SET email = 'c' WHERE id = 2") |> ignore
            ok (a.Commit()) |> ignore
            expectErrorKind ErrorKind.ConflictError "後から commit した UNIQUE UPDATE" (b.Commit())
            Assert.False b.InTransaction
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t WHERE email = 'c'")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: txn内で消したUNIQUE値は競合しない`` () =
    withPool "pool-unique-released" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)")
            |> ignore

            ok (a.Begin()) |> ignore
            ok (b.Begin()) |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 'x')") |> ignore
            ok (a.Execute "UPDATE t SET email = 'y' WHERE id = 1") |> ignore
            ok (b.Execute "INSERT INTO t VALUES (2, 'x')") |> ignore
            ok (b.Commit()) |> ignore
            ok (a.Commit()) |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t WHERE email = 'x'")
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t WHERE email = 'y'")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: UNIQUEのNULLは接続間でも重複できる`` () =
    withPool "pool-unique-null" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)")
            |> ignore

            ok (a.Begin()) |> ignore
            ok (b.Begin()) |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, NULL)") |> ignore
            ok (b.Execute "INSERT INTO t VALUES (2, NULL)") |> ignore
            ok (a.Commit()) |> ignore
            ok (b.Commit()) |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: rollbackしたUNIQUEの予約は残らない`` () =
    withPool "pool-unique-rollback" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)")
            |> ignore

            ok (a.Begin()) |> ignore
            ok (b.Begin()) |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 'x@example.com')") |> ignore
            ok (b.Execute "INSERT INTO t VALUES (2, 'x@example.com')") |> ignore
            ok (a.Rollback()) |> ignore
            ok (b.Commit()) |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 長いtransaction中でも他接続はcommitできる`` () =
    withPool "pool-concurrent" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Begin()) |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore

            // Aがtransactionを開いたままでも、Bの暗黙transactionは通る。
            ok (b.Execute "INSERT INTO t VALUES (2)") |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            ok (a.Commit()) |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 同じ表の別行を更新する2つのtransactionは両方commitできる`` () =
    withPool "pool-stats-advisory" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
            // 統計があるとCOMMIT時に統計の鮮度もtransactionに積まれる。
            // 統計を競合検査から外していないと、同じ表の別行を更新する2つが偽の競合になる。
            ok (a.Execute "ANALYZE t") |> ignore

            ok (a.Begin()) |> ignore
            ok (a.Execute "UPDATE t SET v = 11 WHERE id = 1") |> ignore
            ok (b.Begin()) |> ignore
            ok (b.Execute "UPDATE t SET v = 22 WHERE id = 2") |> ignore
            ok (a.Commit()) |> ignore
            ok (b.Commit()) |> ignore

            Assert.Equal(11L, scalar a "SELECT v FROM t WHERE id = 1")
            Assert.Equal(22L, scalar a "SELECT v FROM t WHERE id = 2")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 読み取り専用transactionはrepeatable readを保ち、DDLを止めない`` () =
    withPool "pool-read-only" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore
            ok (a.Begin true) |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            // 読み取り専用transactionは書き込みもDDLも拒否しない（DDLの可否判定で数えない）。
            ok (b.Execute "INSERT INTO t VALUES (2)") |> ignore
            ok (b.Execute "CREATE INDEX ix ON t (id)") |> ignore
            // 開始時のsnapshotを見る。
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")
            ok (a.Commit()) |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 接続を閉じるとそのtransactionだけrollbackされる`` () =
    withDir "pool-close-rollback" (fun dir ->
        let pool = ok (SessionPool.OpenWith dir)
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (a.Begin()) |> ignore
        ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore

        ok (b.Begin()) |> ignore
        ok (b.Execute "INSERT INTO t VALUES (2)") |> ignore

        // Aだけ閉じる。Aの行はrollbackされ、Bのtransactionは残る。
        ok (a.Close())
        ok (b.Execute "INSERT INTO t VALUES (3)") |> ignore
        ok (b.Commit()) |> ignore
        Assert.Equal(2L, scalar b "SELECT COUNT(*) FROM t")
        ok (b.Close())
        ok (pool.Close())

        // 再オープンしてもAの行は残っていない。
        let reopened = ok (Session.OpenWith dir)

        try
            Assert.Equal(2L, scalar reopened "SELECT COUNT(*) FROM t")
        finally
            reopened.Close() |> ignore)

[<Fact>]
let ``SessionPool: transaction中のDDLは他接続でConflictError`` () =
    withDir "pool-ddl" (fun dir ->
        let options =
            { SessionOptions.Default with
                DdlWaitTimeoutMs = 0L
            }

        let pool = ok (SessionPool.OpenWith(dir, options))
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Begin()) |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore
            expectErrorKind ErrorKind.ConflictError "DDL は ConflictError" (b.Execute "CREATE INDEX ix ON t (id)")
            ok (a.Commit()) |> ignore
            ok (b.Execute "CREATE INDEX ix ON t (id)") |> ignore
        finally
            a.Close() |> ignore
            b.Close() |> ignore
            pool.Close() |> ignore)

[<Fact>]
let ``SessionPool: RowReaderを開いている間も他接続のDDLは成功する`` () =
    withPool "pool-ddl-reader" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore

            match ok (a.TryOpenReader "SELECT id FROM t") with
            | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
            | Some reader ->
                use reader = reader
                // 読み取り中のsnapshot登録は文の種別なのでDDLを拒否しない
                // （種別を分ける前はConflictErrorになった）。
                ok (b.Execute "CREATE TABLE u (id INTEGER PRIMARY KEY)") |> ignore
                ok (b.Execute "INSERT INTO u VALUES (10)") |> ignore

                // 読み取りは開いた時点のsnapshotを保つ。
                let rows = drainReader reader
                Assert.Equal<int>(1, rows.Length)
                Assert.Equal<int64>(1L, asInt rows.[0].[0])

            // 読み取りを閉じた後もDDLは通常どおり。
            ok (b.Execute "CREATE INDEX ix_u ON u (id)") |> ignore
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: DDLの結果は他接続の次の文から見える`` () =
    withPool "pool-ddl-visible" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            // Bは開いたままでも、次の文では新しいカタログを見る。
            ok (b.Execute "INSERT INTO t VALUES (1)") |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 閉じた後の操作はエラーになる`` () =
    withDir "pool-closed" (fun dir ->
        let pool = ok (SessionPool.OpenWith dir)
        let session = ok (pool.CreateSession())
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (pool.Close())
        expectErrorKind ErrorKind.InternalError "Close 後の Execute" (session.Execute "SELECT 1")
        expectErrorKind ErrorKind.InternalError "閉じた pool の CreateSession" (pool.CreateSession())
        session.Close() |> ignore)

[<Fact>]
let ``SessionPool: CreateSessionのキャンセルトークンはセッション既定になる`` () =
    withPool "pool-cancel-token" (fun pool ->
        use cts = new System.Threading.CancellationTokenSource()
        let session = ok (pool.CreateSession(cancel = cts.Token))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            let values = [ for i in 1..5000 -> sprintf "(%d, %d)" i i ] |> String.concat ","

            ok (session.Execute(sprintf "INSERT INTO t VALUES %s" values)) |> ignore

            cts.Cancel()

            match session.Execute "SELECT COUNT(*) FROM t" with
            | Ok r -> Assert.Fail(sprintf "キャンセルされずに完了しました: %A" r.Rows)
            | Error e -> Assert.Equal(ErrorKind.Cancelled, e.Kind)
        finally
            session.Close() |> ignore)

[<Fact>]
let ``SessionPool: 親DELETEが先にcommitしたら子INSERTのcommitは外部キー競合になる`` () =
    withPool "pool-fk-delete-first" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE parent (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (a.Execute "CREATE TABLE child (id INTEGER PRIMARY KEY, p INTEGER REFERENCES parent(id))")
            |> ignore

            ok (a.Execute "INSERT INTO parent VALUES (1, 10)") |> ignore

            ok (a.Execute "BEGIN") |> ignore
            ok (a.Execute "INSERT INTO child VALUES (1, 1)") |> ignore

            ok (b.Execute "BEGIN") |> ignore
            ok (b.Execute "DELETE FROM parent WHERE id = 1") |> ignore
            ok (b.Execute "COMMIT") |> ignore

            expectErrorKind ErrorKind.ConflictError "子INSERTのCOMMIT" (a.Execute "COMMIT")

            Assert.Equal(0L, scalar a "SELECT COUNT(*) FROM child")
            Assert.Equal(0L, scalar a "SELECT COUNT(*) FROM parent")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 子INSERTが先にcommitしたら親DELETEのcommitは外部キー競合になる`` () =
    withPool "pool-fk-insert-first" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE parent (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (a.Execute "CREATE TABLE child (id INTEGER PRIMARY KEY, p INTEGER REFERENCES parent(id))")
            |> ignore

            ok (a.Execute "INSERT INTO parent VALUES (1, 10)") |> ignore

            ok (a.Execute "BEGIN") |> ignore
            ok (a.Execute "INSERT INTO child VALUES (1, 1)") |> ignore

            ok (b.Execute "BEGIN") |> ignore
            ok (b.Execute "DELETE FROM parent WHERE id = 1") |> ignore

            ok (a.Execute "COMMIT") |> ignore
            expectErrorKind ErrorKind.ConflictError "親DELETEのCOMMIT" (b.Execute "COMMIT")

            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM child")
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM parent")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 外部キーの読み取り依存は親キー単位で判定する`` () =
    withPool "pool-fk-key-precision" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE parent (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (a.Execute "CREATE TABLE child (id INTEGER PRIMARY KEY, p INTEGER REFERENCES parent(id))")
            |> ignore

            ok (a.Execute "INSERT INTO parent VALUES (1, 10), (2, 20)") |> ignore

            ok (a.Execute "BEGIN") |> ignore
            ok (a.Execute "INSERT INTO child VALUES (1, 1)") |> ignore

            // 子が読んだのは親キー1だけ。親キー2への書き込みは競合しない。
            ok (b.Execute "BEGIN") |> ignore
            ok (b.Execute "UPDATE parent SET v = 99 WHERE id = 2") |> ignore
            ok (b.Execute "COMMIT") |> ignore

            ok (a.Execute "COMMIT") |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM child")
            Assert.Equal(99L, scalar a "SELECT v FROM parent WHERE id = 2")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: Diagnosticsはactive transactionのsnapshot ageを返す`` () =
    withPool "pool-diagnostics" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "BEGIN") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            ok (b.Execute "INSERT INTO t VALUES (2, 20)") |> ignore

            let d = a.Diagnostics()
            Assert.Equal(1, d.ActiveWriteTransactions)
            Assert.True(d.SnapshotAge >= 1UL)
            Assert.True(d.LastCommittedKeys >= 1)
            Assert.True(d.LastWriteKeyspaces >= 1)

            ok (a.Execute "COMMIT") |> ignore
            let d2 = a.Diagnostics()
            Assert.Equal(0, d2.ActiveWriteTransactions)
            Assert.Equal(0UL, d2.SnapshotAge)
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: SERIALIZABLEはwrite skewを拒否する`` () =
    withPool "pool-serializable-skew" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore

            ok (a.Execute "BEGIN ISOLATION LEVEL SERIALIZABLE") |> ignore
            Assert.Equal(10L, scalar a "SELECT v FROM t WHERE id = 1")

            ok (b.Execute "BEGIN ISOLATION LEVEL SERIALIZABLE") |> ignore
            Assert.Equal(20L, scalar b "SELECT v FROM t WHERE id = 2")

            ok (a.Execute "UPDATE t SET v = 999 WHERE id = 2") |> ignore
            ok (b.Execute "UPDATE t SET v = 111 WHERE id = 1") |> ignore

            ok (a.Execute "COMMIT") |> ignore
            expectErrorKind ErrorKind.ConflictError "write skewのCOMMIT" (b.Execute "COMMIT")

            // bは自動rollback済み。aの更新だけが残る。
            Assert.Equal(10L, scalar a "SELECT v FROM t WHERE id = 1")
            Assert.Equal(999L, scalar a "SELECT v FROM t WHERE id = 2")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: SERIALIZABLEは範囲読みへの並行挿入を競合にする`` () =
    withPool "pool-serializable-phantom" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore

            ok (a.Execute "BEGIN ISOLATION LEVEL SERIALIZABLE") |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")

            ok (b.Execute "INSERT INTO t VALUES (3, 30)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (4, 40)") |> ignore
            expectErrorKind ErrorKind.ConflictError "範囲読み後のCOMMIT" (a.Execute "COMMIT")

            Assert.Equal(3L, scalar a "SELECT COUNT(*) FROM t")
            Assert.Equal(0L, scalar a "SELECT COUNT(*) FROM t WHERE id = 4")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: SERIALIZABLEの点読みは無関係なキーへの書き込みと競合しない`` () =
    withPool "pool-serializable-point-precision" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t1 (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "CREATE TABLE t2 (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t1 VALUES (1, 10), (2, 20)") |> ignore

            ok (a.Execute "BEGIN ISOLATION LEVEL SERIALIZABLE") |> ignore
            Assert.Equal(10L, scalar a "SELECT v FROM t1 WHERE id = 1")

            // aが読んだのは t1 のキー1だけ。キー2への書き込みは競合しない。
            ok (b.Execute "UPDATE t1 SET v = 99 WHERE id = 2") |> ignore
            ok (a.Execute "INSERT INTO t2 VALUES (1, 1)") |> ignore
            ok (a.Execute "COMMIT") |> ignore

            Assert.Equal(99L, scalar a "SELECT v FROM t1 WHERE id = 2")
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t2")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: SERIALIZABLEは範囲読みの範囲外への並行挿入と競合しない`` () =
    withPool "pool-serializable-range-precision" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (10, 1), (20, 1)") |> ignore
            ok (a.Execute "BEGIN ISOLATION LEVEL SERIALIZABLE") |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t WHERE id BETWEEN 10 AND 20")

            // 範囲外への書き込みは競合しない。
            ok (b.Execute "INSERT INTO t VALUES (25, 1)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (30, 1)") |> ignore
            ok (a.Execute "COMMIT") |> ignore

            // 範囲内への書き込みは競合になる。
            ok (a.Execute "BEGIN ISOLATION LEVEL SERIALIZABLE") |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t WHERE id BETWEEN 10 AND 20")

            ok (b.Execute "INSERT INTO t VALUES (15, 1)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (31, 1)") |> ignore
            expectErrorKind ErrorKind.ConflictError "範囲内への並行挿入と競合しません" (a.Execute "COMMIT")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 外部キーの子索引参照は対象の外部キー値だけを競合にする`` () =
    withPool "pool-fk-range-precision" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE p (id INTEGER PRIMARY KEY)") |> ignore

            ok (a.Execute "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p(id))")
            |> ignore

            ok (a.Execute "CREATE INDEX ix_c_pid ON c (pid)") |> ignore
            ok (a.Execute "INSERT INTO p VALUES (1), (2)") |> ignore
            ok (a.Execute "BEGIN") |> ignore
            ok (a.Execute "DELETE FROM p WHERE id = 1") |> ignore

            // 削除する親キー1ではなく、別の親キー2を参照する子の挿入は競合しない。
            ok (b.Execute "INSERT INTO c VALUES (10, 2)") |> ignore
            ok (a.Execute "COMMIT") |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM p")
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM c")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: SAVEPOINTはROLLBACK TOで行を戻す`` () =
    withPool "pool-savepoint" (fun pool ->
        let a = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "BEGIN") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            ok (a.Execute "SAVEPOINT s1") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (2, 20)") |> ignore
            ok (a.Execute "ROLLBACK TO s1") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (3, 30)") |> ignore
            ok (a.Execute "COMMIT") |> ignore

            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")
            Assert.Equal(0L, scalar a "SELECT COUNT(*) FROM t WHERE id = 2")
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t WHERE id = 3")
        finally
            a.Close() |> ignore)

[<Fact>]
let ``SessionPool: SAVEPOINTはtransactionの外ではエラーになる`` () =
    withPool "pool-savepoint-outside" (fun pool ->
        let a = ok (pool.CreateSession())

        try
            expectErrorKind ErrorKind.SyntaxError "transaction外のSAVEPOINT" (a.Execute "SAVEPOINT s1")
            expectErrorKind ErrorKind.SyntaxError "transaction外のROLLBACK TO" (a.Execute "ROLLBACK TO s1")
            expectErrorKind ErrorKind.SyntaxError "transaction外のRELEASE" (a.Execute "RELEASE s1")
        finally
            a.Close() |> ignore)

[<Fact>]
let ``SessionPool: snapshot ageの上限を超えたtransactionはCapacityErrorになる`` () =
    withDir "pool-snapshot-age" (fun dir ->
        let options =
            { SessionOptions.Default with
                MaxSnapshotAge = 0L
            }

        let pool = ok (SessionPool.OpenWith(dir, options))
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "BEGIN") |> ignore
            ok (b.Execute "INSERT INTO t VALUES (1, 10)") |> ignore

            expectErrorKind ErrorKind.CapacityError "古いsnapshotのSELECT" (a.Execute "SELECT COUNT(*) FROM t")

            // ROLLBACKはsnapshot ageの検査を通さない。
            ok (a.Execute "ROLLBACK") |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore
            pool.Close() |> ignore)

[<Fact>]
let ``Session: WithTransactionは競合したtransactionを再試行する`` () =
    withPool "pool-with-transaction" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 0)") |> ignore

            let mutable attempts = 0

            let result =
                a.WithTransaction(
                    IsolationLevel.Snapshot,
                    2,
                    fun () ->
                        attempts <- attempts + 1

                        if attempts = 1 then
                            // 最初の試行だけ、aのsnapshot取得後にbが同じ行をcommitする。
                            ok (b.Execute "UPDATE t SET v = v + 1 WHERE id = 1") |> ignore

                        a.Execute "UPDATE t SET v = v + 1 WHERE id = 1" |> Result.map ignore
                )

            ok result
            Assert.Equal(2, attempts)
            Assert.Equal(2L, scalar a "SELECT v FROM t WHERE id = 1")
            Assert.False(a.InTransaction)
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: DDLはDdlWaitTimeoutMsまで書き込みtransactionを待つ`` () =
    withDir "pool-ddl-wait" (fun dir ->
        let options =
            { SessionOptions.Default with
                DdlWaitTimeoutMs = 2000L
            }

        let pool = ok (SessionPool.OpenWith(dir, options))
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())
        let c = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Execute "BEGIN") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore

            let ddl = startDedicated (fun () -> b.Execute "CREATE INDEX ix ON t (id)")

            let mutable waited = 0

            while not (b.Diagnostics().DdlPending) && waited < 200 do
                System.Threading.Thread.Sleep 10
                waited <- waited + 10

            Assert.True(b.Diagnostics().DdlPending, "DDLが待機を始めません")

            // 待機中は新しい書き込みtransactionを拒否する。
            expectErrorKind ErrorKind.ConflictError "DDL待機中のBEGIN" (c.Execute "BEGIN")
            // 読み取り専用transactionは拒否しない。
            ok (c.Execute "BEGIN READ ONLY") |> ignore
            ok (c.Execute "ROLLBACK") |> ignore

            ok (a.Execute "COMMIT") |> ignore
            Assert.True(ddl.Wait 5000, "DDLが完了しません")

            match ddl.Result with
            | Ok _ -> ()
            | Error e -> Assert.Fail(sprintf "DDLが失敗しました: %s" (DbError.toDisplayString e))

            Assert.False(b.Diagnostics().DdlPending)
            Assert.Equal(1L, b.Diagnostics().DdlWaitCount)
        finally
            a.Close() |> ignore
            b.Close() |> ignore
            c.Close() |> ignore
            pool.Close() |> ignore)

[<Fact>]
let ``SessionPool: DDLの待機がタイムアウトするとConflictErrorになる`` () =
    withDir "pool-ddl-timeout" (fun dir ->
        let options =
            { SessionOptions.Default with
                DdlWaitTimeoutMs = 50L
            }

        let pool = ok (SessionPool.OpenWith(dir, options))
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Execute "BEGIN") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore

            expectErrorKind ErrorKind.ConflictError "DDLの待機タイムアウト" (b.Execute "CREATE INDEX ix ON t (id)")

            ok (a.Execute "COMMIT") |> ignore
            ok (b.Execute "CREATE INDEX ix ON t (id)") |> ignore
        finally
            a.Close() |> ignore
            b.Close() |> ignore
            pool.Close() |> ignore)

[<Fact>]
let ``SessionPool: autocommit DMLの実行は他の接続の書き込みを止めない`` () =
    withGatedHost "pool-dml-during-scan" (fun _host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (first.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
        gates.BlockScans()

        let updater = startDedicated (fun () -> first.Execute "UPDATE t SET v = v + 10")
        Assert.True(gates.ScanEntered.Wait 5000, "UPDATEの走査が始まりません")

        // UPDATEが走査で止まっている間でも、他接続のautocommit INSERTは完了する。
        let inserted = ok (second.Execute "INSERT INTO t VALUES (3, 30)")
        Assert.Equal(1, inserted.RowsAffected)

        gates.ResumeScans()
        Assert.True(updater.Wait 10000, "UPDATEが完了しません")

        match updater.Result with
        | Ok _ -> ()
        | Error e -> Assert.Fail(sprintf "UPDATEが失敗しました: %s" (DbError.toDisplayString e))

        Assert.Equal(20L, scalar first "SELECT v FROM t WHERE id = 1")
        Assert.Equal(30L, scalar first "SELECT v FROM t WHERE id = 2")
        Assert.Equal(30L, scalar first "SELECT v FROM t WHERE id = 3")
        Assert.Equal(3L, scalar first "SELECT COUNT(*) FROM t"))

[<Fact>]
let ``SessionPool: DurabilityModeとCommitBatchDelayを指定して開ける`` () =
    withDir "pool-durability-options" (fun dir ->
        let options =
            { SessionOptions.Default with
                DurabilityMode = DurabilityMode.Off
                CommitBatchDelayMicros = 100
            }

        let pool = ok (SessionPool.OpenWith(dir, options))
        let a = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            pool.Close() |> ignore)

[<Fact>]
let ``SessionPool: autocommit DMLの競合は文全体を再試行する`` () =
    withGatedHost "pool-autocommit-retry" (fun _host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (first.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
        gates.BlockScans()

        let updater = startDedicated (fun () -> first.Execute "UPDATE t SET v = v + 1")
        Assert.True(gates.ScanEntered.Wait 5000, "UPDATEの走査が始まりません")

        // PK引きは走査ゲートを通らないので、1行目だけ先に確定できる。
        let updated2 = ok (second.Execute "UPDATE t SET v = v + 10 WHERE id = 1")
        Assert.Equal(1, updated2.RowsAffected)

        gates.ResumeScans()
        Assert.True(updater.Wait 10000, "UPDATEが完了しません")

        match updater.Result with
        | Ok _ -> ()
        | Error e -> Assert.Fail(sprintf "UPDATEが失敗しました: %s" (DbError.toDisplayString e))

        Assert.Equal(21L, scalar first "SELECT v FROM t WHERE id = 1")
        Assert.Equal(21L, scalar first "SELECT v FROM t WHERE id = 2"))

[<Fact>]
let ``Session: WithTransactionはbodyのConflictErrorだけを再試行する`` () =
    withPool "pool-with-transaction-body-error" (fun pool ->
        let a = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            let mutable attempts = 0

            let result =
                a.WithTransaction(
                    IsolationLevel.Snapshot,
                    3,
                    fun () ->
                        attempts <- attempts + 1

                        if attempts = 1 then
                            Error(DbError.create ErrorKind.ConflictError "injected conflict")
                        else
                            a.Execute "INSERT INTO t VALUES (1)" |> Result.map ignore
                )

            ok result
            Assert.Equal(2, attempts)
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")
            Assert.False(a.InTransaction)
            let mutable attempts2 = 0

            let failed =
                a.WithTransaction(
                    IsolationLevel.Snapshot,
                    3,
                    fun () ->
                        attempts2 <- attempts2 + 1
                        Error(DbError.create ErrorKind.CapacityError "injected")
                )

            expectErrorKind ErrorKind.CapacityError "非競合エラーで再試行しました" failed
            Assert.Equal(1, attempts2)
            Assert.False(a.InTransaction)
        finally
            a.Close() |> ignore)

[<Fact>]
let ``SessionPool: DDL待機中のautocommit DMLはConflictErrorで再試行し上限で返る`` () =
    withDir "pool-autocommit-ddl-conflict" (fun dir ->
        let options =
            { SessionOptions.Default with
                DdlWaitTimeoutMs = 2000L
                MaxAutoRetries = 3
            }

        let pool = ok (SessionPool.OpenWith(dir, options))
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())
        let c = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            ok (a.Execute "BEGIN") |> ignore
            ok (a.Execute "UPDATE t SET v = 11 WHERE id = 1") |> ignore

            let ddl = startDedicated (fun () -> b.Execute "CREATE INDEX ix ON t (v)")
            let mutable waited = 0

            while not (b.Diagnostics().DdlPending) && waited < 200 do
                System.Threading.Thread.Sleep 10
                waited <- waited + 10

            Assert.True(b.Diagnostics().DdlPending, "DDLが待機を開始しません")

            // BeginImplicitがConflictErrorを返すのでMaxAutoRetries回再試行して返る。
            expectErrorKind ErrorKind.ConflictError "DDL待機中のautocommit DML" (c.Execute "INSERT INTO t VALUES (2, 20)")

            ok (a.Execute "COMMIT") |> ignore
            Assert.True(ddl.Wait 5000, "DDLが完了しません")

            match ddl.Result with
            | Ok _ -> ()
            | Error e -> Assert.Fail(sprintf "DDLが失敗しました: %s" (DbError.toDisplayString e))

            Assert.False(b.Diagnostics().DdlPending)
            // DDL完了後は再試行先のDMLが成功する。
            ok (c.Execute "INSERT INTO t VALUES (2, 20)") |> ignore
            Assert.Equal(2L, scalar c "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore
            c.Close() |> ignore
            pool.Close() |> ignore)
