// ===========================================================================
// SessionPool.fs（共有 DB の複数接続）
// ===========================================================================

// ===========================================================================
// Session.fs のテスト: 公開 API のカプセル化
//
// ハンドルを返さないこと、Close 後の呼び出し、複数文の途中エラー、
// 同一 Session の並行呼び出しを検証する。
// ===========================================================================

module RykDb.SessionPoolTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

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

/// 内側のエンジンに委譲しつつ、ScanAt / WriteBatch だけゲートで止める。
type private GatedEngine(gates: EngineGates, inner: IStorageEngine) =
    interface IStorageEngine with
        member _.NextSeqNo = inner.NextSeqNo
        member _.ActiveSnapshot = inner.ActiveSnapshot
        member _.PublishedState = inner.PublishedState
        member _.WalState = inner.WalState
        member _.LastFlushError = inner.LastFlushError
        member _.GetAtMasked key mask visible = inner.GetAtMasked key mask visible

        member _.ScanAtValues startKey limit visible needsValues =
            gates.ScanEntered.Set()
            gates.WaitScan()
            inner.ScanAtValues startKey limit visible needsValues

        member _.ScanAtMasked startKey limit mask visible =
            gates.ScanEntered.Set()
            gates.WaitScan()
            inner.ScanAtMasked startKey limit mask visible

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

        member _.MaybeFlush() =
            inner.MaybeFlush()
            |> Result.map (fun (next, error) -> GatedEngine(gates, next) :> IStorageEngine, error)

        member _.Close() = inner.Close()

/// ゲート付きメモリエンジンの上に Session を組み立ててテストする。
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

/// 1つの host を共有する 2接続を、ゲート付きメモリエンジンの上に組み立てる。
let private withGatedHost (_tag: string) (f: DatabaseHost -> Session -> Session -> EngineGates -> unit) =
    let gates = EngineGates()
    let root = "mem:" + System.Guid.NewGuid().ToString "N"
    let store = openStoreWith "" (GatedEngine(gates, memoryEngine ()) :> IStorageEngine)
    let host = ok (DatabaseHost.OpenWithStore(root, store))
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

/// 例外を投げるかどうかのフラグ（書き込みで差し替わる engine を跨いで共有する）。
type private ThrowingGate() =
    member val Armed = false with get, set

/// 有効化すると読み取りで例外を投げるエンジン（例外経路の登録解除用）。
type private ThrowingEngine(gate: ThrowingGate, inner: IStorageEngine) =
    interface IStorageEngine with
        member _.NextSeqNo = inner.NextSeqNo
        member _.ActiveSnapshot = inner.ActiveSnapshot
        member _.PublishedState = inner.PublishedState
        member _.WalState = inner.WalState
        member _.LastFlushError = inner.LastFlushError

        member _.GetAtMasked key mask visible =
            if gate.Armed then
                failwith "test: engine read failure"

            inner.GetAtMasked key mask visible

        member _.ScanAtValues startKey limit visible needsValues =
            if gate.Armed then
                failwith "test: engine read failure"

            inner.ScanAtValues startKey limit visible needsValues

        member _.ScanAtMasked startKey limit mask visible =
            if gate.Armed then
                failwith "test: engine read failure"

            inner.ScanAtMasked startKey limit mask visible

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

        member _.MaybeFlush() =
            inner.MaybeFlush()
            |> Result.map (fun (next, error) -> ThrowingEngine(gate, next) :> IStorageEngine, error)

        member _.Close() = inner.Close()

/// 例外を投げられるエンジンの上に host / session を組み立てる。
let private withThrowingSession (_tag: string) (f: DatabaseHost -> Session -> ThrowingGate -> unit) =
    let gate = ThrowingGate()
    let root = "mem:" + System.Guid.NewGuid().ToString "N"

    let store =
        openStoreWith "" (ThrowingEngine(gate, memoryEngine ()) :> IStorageEngine)

    let host = ok (DatabaseHost.OpenWithStore(root, store))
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
let ``SessionPool: 接続ごとに transaction が独立している`` () =
    withPool "pool-isolation" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Begin()) |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore
            // A の未 commit は B から見えない。A 自身には見える（read-your-writes）。
            Assert.Equal(0L, scalar b "SELECT COUNT(*) FROM t")
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            ok (a.Commit()) |> ignore
            Assert.Equal(1L, scalar b "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 明示 transaction は開始時の snapshot を見る`` () =
    withPool "pool-repeatable" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore
            ok (a.Begin()) |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            // A の transaction 中に B が commit しても、A は開始時の snapshot を見る。
            ok (b.Execute "INSERT INTO t VALUES (2)") |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            ok (a.Rollback()) |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 接続間で write-write 競合を検出する`` () =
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
            // 競合した COMMIT は transaction を自動的に rollback する
            Assert.False b.InTransaction
            Assert.Equal(11L, scalar a "SELECT v FROM t WHERE id = 1")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 競合した COMMIT は transaction を自動的に rollback する`` () =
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
            // 失敗した COMMIT は transaction を捨て、接続は transaction 外へ戻る。
            Assert.False b.InTransaction
            expectErrorKind ErrorKind.InternalError "自動 rollback 後の COMMIT" (b.Commit())
            // 後始末の ROLLBACK は何もしない（成功）。
            ok (b.Rollback()) |> ignore

            // 新しい transaction で最初からやり直せる。
            ok (b.Begin()) |> ignore
            ok (b.Execute "UPDATE t SET v = 12 WHERE id = 1") |> ignore
            ok (b.Commit()) |> ignore
            Assert.Equal(12L, scalar a "SELECT v FROM t WHERE id = 1")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: SQL の COMMIT 競合でも transaction が閉じる`` () =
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
            // 後始末の ROLLBACK は何もしない（成功）。
            ok (b.Execute "ROLLBACK") |> ignore

            // BEGIN からやり直せる。
            ok (b.Execute "BEGIN") |> ignore
            ok (b.Execute "UPDATE t SET v = 12 WHERE id = 1") |> ignore
            ok (b.Execute "COMMIT") |> ignore
            Assert.Equal(12L, scalar a "SELECT v FROM t WHERE id = 1")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 接続間で UNIQUE の同時 INSERT を検出する`` () =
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
let ``SessionPool: 接続間で UNIQUE の同時 UPDATE を検出する`` () =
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
let ``SessionPool: txn 内で消した UNIQUE 値は競合しない`` () =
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
let ``SessionPool: UNIQUE の NULL は接続間でも重複できる`` () =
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
let ``SessionPool: rollback した UNIQUE の予約は残らない`` () =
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
let ``SessionPool: 長い transaction 中でも他接続は commit できる`` () =
    withPool "pool-concurrent" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Begin()) |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore

            // A が transaction を開いたままでも、B の暗黙 transaction は通る。
            ok (b.Execute "INSERT INTO t VALUES (2)") |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            ok (a.Commit()) |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 同じ表の別行を更新する 2 つの transaction は両方 commit できる`` () =
    withPool "pool-stats-advisory" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
            // 統計があると COMMIT 時に統計の鮮度も transaction に積まれる。
            // 統計を競合検査から外していないと、同じ表の別行を更新する 2 つが偽の競合になる。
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
let ``SessionPool: 読み取り専用 transaction は repeatable read を保ち、DDL を止めない`` () =
    withPool "pool-read-only" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore
            ok (a.Begin(true)) |> ignore
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")

            // 読み取り専用 transaction は書き込みも DDL も拒否しない（DDL の可否判定で数えない）。
            ok (b.Execute "INSERT INTO t VALUES (2)") |> ignore
            ok (b.Execute "CREATE INDEX ix ON t (id)") |> ignore
            // 開始時の snapshot を見る。
            Assert.Equal(1L, scalar a "SELECT COUNT(*) FROM t")
            ok (a.Commit()) |> ignore
            Assert.Equal(2L, scalar a "SELECT COUNT(*) FROM t")
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: 読み取り専用 transaction の COMMIT は他の接続の書き込みを待たない`` () =
    withGatedHost "pool-read-only-commit" (fun _host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (first.Begin(true)) |> ignore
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
let ``SessionPool: 接続を閉じるとその transaction だけ rollback される`` () =
    withDir "pool-close-rollback" (fun dir ->
        let pool = ok (SessionPool.OpenWith dir)
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (a.Begin()) |> ignore
        ok (a.Execute "INSERT INTO t VALUES (1)") |> ignore

        ok (b.Begin()) |> ignore
        ok (b.Execute "INSERT INTO t VALUES (2)") |> ignore

        // A だけ閉じる。A の行は rollback され、B の transaction は残る。
        ok (a.Close())
        ok (b.Execute "INSERT INTO t VALUES (3)") |> ignore
        ok (b.Commit()) |> ignore
        Assert.Equal(2L, scalar b "SELECT COUNT(*) FROM t")
        ok (b.Close())
        ok (pool.Close())

        // 再オープンしても A の行は残っていない。
        let reopened = ok (Session.OpenWith dir)

        try
            Assert.Equal(2L, scalar reopened "SELECT COUNT(*) FROM t")
        finally
            reopened.Close() |> ignore)

[<Fact>]
let ``SessionPool: transaction 中の DDL は他接続で ConflictError`` () =
    withPool "pool-ddl" (fun pool ->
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
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: RowReader を開いている間も他接続の DDL は成功する`` () =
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
                // 読み取り中の snapshot 登録は文の種別なので DDL を拒否しない
                // （種別を分ける前は ConflictError になった）。
                ok (b.Execute "CREATE TABLE u (id INTEGER PRIMARY KEY)") |> ignore
                ok (b.Execute "INSERT INTO u VALUES (10)") |> ignore

                // 読み取りは開いた時点の snapshot を保つ。
                let rows = drainReader reader
                Assert.Equal<int>(1, rows.Length)
                Assert.Equal<int64>(1L, asInt rows.[0].[0])

            // 読み取りを閉じた後も DDL は通常どおり。
            ok (b.Execute "CREATE INDEX ix_u ON u (id)") |> ignore
        finally
            a.Close() |> ignore
            b.Close() |> ignore)

[<Fact>]
let ``SessionPool: DDL の結果は他接続の次の文から見える`` () =
    withPool "pool-ddl-visible" (fun pool ->
        let a = ok (pool.CreateSession())
        let b = ok (pool.CreateSession())

        try
            ok (a.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            // B は開いたままでも、次の文では新しいカタログを見る。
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
