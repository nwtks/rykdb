// ===========================================================================
// DatabaseHost.fsのテスト: グループコミット（CommitDurability）と
// 共有committed state（snapshot登録・解除）
// ===========================================================================

module RykDb.DatabaseHostTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 走査と書き込みを任意のタイミングで止めるためのゲート。
/// 並行性テストで「読み取りが書き込み中に進む」ことを決定的に確かめる。
type private EngineGates() =
    let scanGate = new System.Threading.ManualResetEventSlim true
    let writeGate = new System.Threading.ManualResetEventSlim true
    let writeEntryCounts = System.Collections.Generic.List<int>()

    member val ScanEntered = new System.Threading.ManualResetEventSlim false
    member val WriteEntered = new System.Threading.ManualResetEventSlim false
    member _.WriteEntryCounts = writeEntryCounts
    member _.RecordWriteEntryCount(count: int) = writeEntryCounts.Add count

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
            gates.RecordWriteEntryCount entries.Length

            inner.WriteBatch entries
            |> Result.map (fun next -> GatedEngine(gates, next) :> IStorageEngine)

        member _.WriteBatchDeferred entries =
            gates.WriteEntered.Set()
            gates.WaitWrite()
            gates.RecordWriteEntryCount entries.Length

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

/// ブロックして待つ処理は専用スレッドで動かす。
let private startDedicated (f: unit -> 'T) =
    System.Threading.Tasks.Task.Factory.StartNew(f, System.Threading.Tasks.TaskCreationOptions.LongRunning)

/// 条件が満たされるまで待つ（満たされなければテストを失敗させる）。
let private waitFor (label: string) (predicate: unit -> bool) =
    let deadline = System.DateTime.UtcNow.AddSeconds 10.0

    let rec loop () =
        if predicate () then
            ()
        elif System.DateTime.UtcNow > deadline then
            Assert.Fail label
        else
            System.Threading.Thread.Sleep 1
            loop ()

    loop ()

/// transactionを開始してSessionを捨てる（呼び出し側は戻り値しか持たない）。
/// `NoInlining` はDebugビルドのローカルがメソッド末尾まで生き残るのを避けるため。
/// 戻り値は「開始直後は確かに登録されていた」こと。
[<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
let private abandonTransaction (host: DatabaseHost) =
    let session = Session.Create(host, SessionOptions.Default, false)
    ok (session.Begin())
    // sessionはここを抜けると到達不能になる（RegistrationLeaseのfinalizerが登録を外せる）。
    (host.Committed.Store.Runtime.OldestExcept(host.Committed.Root, None)).IsSome

/// finalizerを確実に走らせる。
let private collectGarbage () =
    System.GC.Collect()
    System.GC.WaitForPendingFinalizers()
    System.GC.Collect()

let private openWith (root: string) (commitDurability: CommitDurability option) =
    DatabaseHost.openWithOptions root commitDurability StorageEngineOpenOptions.Default

/// background compactionを有効にしたディスクのhostを一時ディレクトリで開く。
let private withBackgroundHost (tag: string) (f: DatabaseHost -> unit) =
    withDir tag (fun dir ->
        let host =
            ok (
                DatabaseHost.openWithBackgroundWithOptions
                    dir
                    None
                    DurabilityMode.Full
                    0
                    StorageEngineOpenOptions.Default
            )

        try
            f host
        finally
            host.Close() |> ignore)

/// WAL位置を持つメモリエンジンの共有状態。
type private WalSyncingState() =
    member val Writes = 0 with get, set
    member val Syncs = ResizeArray<WalState>()

/// WAL位置を書き込みごとに進め、SyncWalの呼び出しを記録するメモリエンジン。
type private WalSyncingEngine(state: WalSyncingState, walSize: int64, inner: IStorageEngine) =
    interface IStorageEngine with
        member _.NextSeqNo = inner.NextSeqNo
        member _.LastSeqNo = inner.LastSeqNo
        member _.ActiveSnapshot = inner.ActiveSnapshot
        member _.PublishedState = inner.PublishedState
        member _.WalState = Some { FileNumber = 1L; Size = walSize }
        member _.LastFlushError = inner.LastFlushError
        member _.Diagnostics = inner.Diagnostics
        member _.SyncBackend = inner.SyncBackend
        member _.BackgroundFlushEnabled = inner.BackgroundFlushEnabled

        member _.SyncWal position =
            state.Syncs.Add position
            ret ()

        member _.Verify() = inner.Verify()

        member _.FlushNow allocate =
            inner.FlushNow allocate
            |> Result.map (fun (next, error) -> WalSyncingEngine(state, walSize, next) :> IStorageEngine, error)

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
            inner.WriteBatch entries
            |> Result.map (fun next ->
                state.Writes <- state.Writes + 1
                WalSyncingEngine(state, walSize + 1L, next) :> IStorageEngine)

        member _.WriteBatchDeferred entries =
            inner.WriteBatchDeferred entries
            |> Result.map (fun next ->
                state.Writes <- state.Writes + 1
                WalSyncingEngine(state, walSize + 1L, next) :> IStorageEngine)

        member _.WithNextSeqNo next =
            WalSyncingEngine(state, walSize, inner.WithNextSeqNo next) :> IStorageEngine

        member _.WithActiveSnapshot snapshot =
            WalSyncingEngine(state, walSize, inner.WithActiveSnapshot snapshot) :> IStorageEngine

        member _.WithHostState hostState =
            WalSyncingEngine(state, walSize, inner.WithHostState hostState) :> IStorageEngine

        member _.FlushIfNeeded allocate =
            inner.FlushIfNeeded allocate
            |> Result.map (fun (next, flushed) -> WalSyncingEngine(state, walSize, next) :> IStorageEngine, flushed)

        member _.FreezeIfNeeded() = inner.FreezeIfNeeded()

        member _.MaybeFlush() =
            inner.MaybeFlush()
            |> Result.map (fun (next, error) -> WalSyncingEngine(state, walSize, next) :> IStorageEngine, error)

        member _.Close() = inner.Close()

[<Fact>]
let ``DatabaseHost: 同時commitのWAL位置をwriteGateの内側で登録しfsyncをまとめる`` () =
    withDir "group-commit" (fun root ->
        let syncs = ResizeArray<WalState>()
        let syncGate = obj ()
        let firstSyncEntered = new System.Threading.ManualResetEventSlim false
        let releaseFirst = new System.Threading.ManualResetEventSlim false
        let mutable blockFirst = false

        let durable =
            CommitDurability(fun target ->
                let count =
                    lock syncGate (fun () ->
                        syncs.Add target
                        syncs.Count)

                if blockFirst && count = 1 then
                    firstSyncEntered.Set()
                    releaseFirst.Wait()

                ret ())

        let host = ok (openWith root (Some durable))

        let execute sql =
            host.ExecuteNonTransaction TxnState.None ResultLimits.Unlimited (parseOneOk sql)

        try
            ok (execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            lock syncGate (fun () -> syncs.Clear())
            blockFirst <- true

            let t1 =
                System.Threading.Tasks.Task.Run(fun () -> execute "INSERT INTO t VALUES (1, 1)")

            Assert.True(firstSyncEntered.Wait 10000, "最初の commit が fsync に入らない")

            let p1 =
                match durable.Pending with
                | Some p -> p
                | None -> failwith "最初の commit の WAL 位置が登録されていない"

            let t2 =
                System.Threading.Tasks.Task.Run(fun () -> execute "INSERT INTO t VALUES (2, 2)")

            waitFor "2番目の commit の WAL 位置が登録されない" (fun () ->
                match durable.Pending with
                | Some p -> (p.FileNumber, p.Size) > (p1.FileNumber, p1.Size)
                | None -> false)

            let p2 = durable.Pending.Value

            let t3 =
                System.Threading.Tasks.Task.Run(fun () -> execute "INSERT INTO t VALUES (3, 3)")

            waitFor "3番目の commit の WAL 位置が登録されない" (fun () ->
                match durable.Pending with
                | Some p -> (p.FileNumber, p.Size) > (p2.FileNumber, p2.Size)
                | None -> false)

            let p3 = durable.Pending.Value
            releaseFirst.Set()

            System.Threading.Tasks.Task.WaitAll
                [|
                    t1 :> System.Threading.Tasks.Task
                    t2 :> System.Threading.Tasks.Task
                    t3 :> System.Threading.Tasks.Task
                |]

            ok t1.Result |> ignore
            ok t2.Result |> ignore
            ok t3.Result |> ignore
            Assert.Equal(2, syncs.Count)

            let last = syncs.[syncs.Count - 1]
            Assert.True((last.FileNumber, last.Size) >= (p3.FileNumber, p3.Size), "最後の fsync が 3番目の WAL 位置まで届いていない")
        finally
            releaseFirst.Set()
            ok (host.Close()) |> ignore)

[<Fact>]
let ``DatabaseHost: fsync失敗のCOMMITは適用済みをCommittedUnsyncedで返す`` () =
    withDir "commit-unsynced" (fun root ->
        let mutable failSync = false

        let durable =
            CommitDurability(fun _ ->
                if failSync then
                    err (DbError.io (System.IO.IOException "fsync failed"))
                else
                    ret ())

        let host = ok (openWith root (Some durable))

        let execute local sql =
            host.ExecuteNonTransaction local ResultLimits.Unlimited (parseOneOk sql)

        try
            ok (execute TxnState.None "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            let local = ok (host.Begin(TxnState.None, false, IsolationLevel.Snapshot))
            let local2, _ = ok (execute local "INSERT INTO t VALUES (1, 10)")
            failSync <- true

            // 修正前: commitは適用済みなのに結果が捨てられ、生のfsyncエラーだけが返った。
            match host.Commit local2 with
            | Ok(CommitOutcome.CommittedUnsynced(next, e), _) ->
                Assert.Equal<ErrorKind>(ErrorKind.IoError, e.Kind)
                Assert.True(e.Message.Contains "適用されました", sprintf "メッセージが適用済みを伝えない: %s" e.Message)
                Assert.False(TxnState.inTransaction next)
            | other -> Assert.Fail(sprintf "CommittedUnsynced が返るはず: %A" other)

            // commitは適用済み: managerからtransactionは消え、読み取りに見える。
            Assert.True host.Committed.Manager.Active.IsEmpty
            let _, found = ok (execute TxnState.None "SELECT id FROM t WHERE v = 10")
            Assert.Equal<int>(1, found.Rows.Length)
            Assert.True host.DurabilityFailure.IsSome
        finally
            host.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: fsync失敗後もBEGINとROLLBACKは成功する`` () =
    withDir "begin-after-fsync-fail" (fun root ->
        let mutable failSync = false

        let durable =
            CommitDurability(fun _ ->
                if failSync then
                    err (DbError.io (System.IO.IOException "fsync failed"))
                else
                    ret ())

        let host = ok (openWith root (Some durable))

        let execute sql =
            host.ExecuteNonTransaction TxnState.None ResultLimits.Unlimited (parseOneOk sql)

        try
            ok (execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
            failSync <- true
            // 暗黙commitは適用済みだが、永続化に失敗するのでError。
            expectError "fsync 失敗後の書き込み" (execute "INSERT INTO t VALUES (1, 10)")
            Assert.True host.DurabilityFailure.IsSome

            // BEGIN / ROLLBACKはWALを書かないので成功する
            // （修正前はfsync待ちで失敗し、managerにghost transactionが残った）。
            let local = ok (host.Begin(TxnState.None, false, IsolationLevel.Snapshot))
            Assert.True(TxnState.inTransaction local)
            ok (host.Rollback local) |> ignore
            Assert.True host.Committed.Manager.Active.IsEmpty
        finally
            host.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: fsync失敗のCOMMITはtransactionを閉じてからエラーを返す`` () =
    withDir "session-commit-unsynced" (fun root ->
        let mutable failSync = false

        let durable =
            CommitDurability(fun _ ->
                if failSync then
                    err (DbError.io (System.IO.IOException "fsync failed"))
                else
                    ret ())

        let host = ok (openWith root (Some durable))
        let session = Session.Create(host, SessionOptions.Default, true)

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Begin()) |> ignore
            ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            failSync <- true

            match session.Commit() with
            | Error e -> Assert.Equal<ErrorKind>(ErrorKind.IoError, e.Kind)
            | Ok() -> Assert.Fail "fsync 失敗なのに COMMIT が成功した"

            // 修正前: 接続ローカルが更新されず「transaction中」のままhostと分断した。
            Assert.False session.InTransaction
            Assert.True host.DurabilityFailure.IsSome
        finally
            session.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: fsync失敗後でもSQLのROLLBACKはtransactionを閉じる`` () =
    withDir "session-rollback-after-fsync-fail" (fun root ->
        let mutable failSync = false

        let durable =
            CommitDurability(fun _ ->
                if failSync then
                    err (DbError.io (System.IO.IOException "fsync failed"))
                else
                    ret ())

        let host = ok (openWith root (Some durable))
        let session = Session.Create(host, SessionOptions.Default, true)

        let execute local sql =
            host.ExecuteNonTransaction local ResultLimits.Unlimited (parseOneOk sql)

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Begin()) |> ignore
            ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore

            // 別の書き込みでfsyncを失敗させ、hostを「永続化失敗」の状態にする。
            failSync <- true
            expectError "fsync 失敗後の書き込み" (execute TxnState.None "INSERT INTO t VALUES (2, 20)")
            Assert.True host.DurabilityFailure.IsSome

            // 修正前: SQLのROLLBACKもdurabilityゲートで拒否され、transactionを閉じられなかった。
            ok (session.Execute "ROLLBACK") |> ignore
            Assert.False session.InTransaction
            Assert.True host.Committed.Manager.Active.IsEmpty

            // ROLLBACK以外は従来どおり同じエラーで失敗する。
            expectError "fsync 失敗後の BEGIN" (session.Execute "BEGIN")
            expectError "fsync 失敗後の SELECT" (session.Execute "SELECT 1")
        finally
            session.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: DDLの書き込みはdeferredだけを使う`` () =
    let writes = ResizeArray<string>()
    let durable = CommitDurability(fun _ -> ret ())
    let root = "mem:" + System.Guid.NewGuid().ToString "N"
    let store = openStoreWith "" (recordingEngine writes)
    let host = ok (DatabaseHost.openWithStore root store (Some durable))
    let session = Session.Create(host, SessionOptions.Default, true)

    try
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        // 修正前: Catalog.saveがWriteBatch（fsync）で書き、hostが同じWAL位置をもう一度fsyncした。
        Assert.Equal<string list>([ "deferred" ], List.ofSeq writes)

        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        Assert.Equal<string list>([ "deferred"; "deferred" ], List.ofSeq writes)
    finally
        session.Close() |> ignore

[<Fact>]
let ``DatabaseHost: 上限を超えたtransactionのCOMMITも自動でrollbackする`` () =
    let root = "mem:" + System.Guid.NewGuid().ToString "N"
    let store = openStoreWith "" (memoryEngine ())

    let manager, txn =
        ok (TransactionManager.beginTxnCheckedWithLimit (Some 1L) (TransactionManager.create ()))

    let txn = Transaction.put "t:x" [| 1uy |] [| SqlValue.Int 1L |] txn

    let host =
        DatabaseHost(
            root,
            {
                Root = root
                Store = store
                Catalog = Catalog.Empty
                Manager = manager
                DeferDurability = true
            },
            commitDurability = CommitDurability(fun _ -> ret ())
        )

    try
        let local: TxnState =
            {
                CatalogAtBegin = Catalog.Empty
                Active = Some txn
                Pending = None
                Lease = None
                StatsDeltas = Map.empty
                ReadOnly = false
            }

        // 上限は減らないので、何度COMMITしても成功しない。競合と同じくabortする。
        match host.Commit local with
        | Ok(CommitOutcome.RolledBack(_, e), _) -> Assert.Equal(ErrorKind.CapacityError, e.Kind)
        | Ok(CommitOutcome.Committed _, _) -> Assert.Fail "上限超過なのに commit できた"
        | Ok(CommitOutcome.CommittedUnsynced _, _) -> Assert.Fail "上限超過なのに commit できた"
        | Error e -> Assert.Fail(sprintf "COMMIT が Error を返した: %A" e.Kind)

        Assert.True host.Committed.Manager.Active.IsEmpty
    finally
        RowStore.close store |> ignore

[<Fact>]
let ``DatabaseHost: active transactionはsnapshot registryに登録され、commit / rollback / Closeで外れる`` () =
    withDbHost "reg-lifecycle" (fun host session ->
        let runtime = host.Committed.Store.Runtime
        let root = host.Committed.Root
        Assert.True((runtime.OldestExcept(root, None)).IsNone)

        // 明示transaction: Beginで登録、Commitで解除
        ok (session.Begin())
        Assert.True((runtime.OldestExcept(root, None)).IsSome)
        ok (session.Commit())
        Assert.True((runtime.OldestExcept(root, None)).IsNone)

        // Rollbackでも解除
        ok (session.Begin())
        Assert.True((runtime.OldestExcept(root, None)).IsSome)
        ok (session.Rollback())
        Assert.True((runtime.OldestExcept(root, None)).IsNone)

        // SQLのBEGIN / COMMIT経由でも同じ
        ok (session.Execute "BEGIN") |> ignore
        Assert.True((runtime.OldestExcept(root, None)).IsSome)
        ok (session.Execute "COMMIT") |> ignore
        Assert.True((runtime.OldestExcept(root, None)).IsNone)

        // 暗黙transactionはExecuteの中で登録・解除が完結する
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        Assert.True((runtime.OldestExcept(root, None)).IsNone)

        // Closeでも解除される（閉じた接続のsnapshotは誰も読めない）
        ok (session.Begin())
        Assert.True((runtime.OldestExcept(root, None)).IsSome)
        ok (session.Close())
        Assert.True((runtime.OldestExcept(root, None)).IsNone))

[<Fact>]
let ``DatabaseHost: AcquireReadSnapshotWithはバッチのsnapshotをGC境界に固定する`` () =
    // 文ごとの登録は文の実行中しか無いため、文と文の間の境界はバッチのleaseが担う。
    withDbHost "reg-read-batch" (fun host session ->
        let runtime = host.Committed.Store.Runtime
        let root = host.Committed.Root
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        let readState, _registration, readLease = ok (host.AcquireReadSnapshotWith())

        try
            let batchSnapshot = readState.Manager.LastCommitSeqNo
            Assert.Equal<Option<uint64>>(Some batchSnapshot, runtime.OldestExcept(root, None))
            // 読み取りはDDLを拒否しない（種別はStatement）。
            Assert.False(runtime.TransactionExists(root, None))
        finally
            readLease.Dispose()

        Assert.True((runtime.OldestExcept(root, None)).IsNone))

[<Fact>]
let ``DatabaseHost: 読み取りsnapshotはVersion pinより前にGC境界へ登録される`` () =
    withDbHost "host-snapshot-preregister" (fun host session ->
        let runtime = host.Committed.Store.Runtime
        let root = host.Committed.Root
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore
        let mutable registeredDuringPin = false

        let hook () =
            registeredDuringPin <-
                match runtime.OldestExcept(root, None) with
                | Some _ -> true
                | None -> false

        let _, _registration, lease = ok (host.AcquireReadSnapshotWith(beforePin = hook))
        Assert.True registeredDuringPin
        Assert.Equal<Option<uint64>>(Some(host.Committed.Manager.LastCommitSeqNo), runtime.OldestExcept(root, None))

        lease.Dispose()
        Assert.True((runtime.OldestExcept(root, None)).IsNone))

[<Fact>]
let ``DatabaseHost: 読み取りsnapshotはcapture後のcommitを検出して取り直す`` () =
    withBackgroundHost "host-snapshot-retry" (fun host ->
        let first = Session.Create(host, SessionOptions.Default, false)
        let second = Session.Create(host, SessionOptions.Default, false)

        try
            ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (first.Execute "INSERT INTO t VALUES (1)") |> ignore
            let before = host.Committed.Manager.LastCommitSeqNo
            let entered = new System.Threading.ManualResetEventSlim false
            let release = new System.Threading.ManualResetEventSlim false
            let mutable hookOnce = true

            let hook () =
                if hookOnce then
                    hookOnce <- false
                    entered.Set()
                    release.Wait()

            let acquiring =
                System.Threading.Tasks.Task.Factory.StartNew(
                    (fun () -> host.AcquireReadSnapshotWith(beforePin = hook)),
                    System.Threading.Tasks.TaskCreationOptions.LongRunning
                )

            try
                Assert.True(entered.Wait 5000, "snapshot の捕捉前に止まりません")
                ok (second.Execute "INSERT INTO t VALUES (2)") |> ignore
                Assert.True(host.Committed.Manager.LastCommitSeqNo > before, "commit が進んでいません")
            finally
                release.Set()

            Assert.True(acquiring.Wait 10000, "snapshot の取得が完了しません")

            match acquiring.Result with
            | Error e -> Assert.Fail(sprintf "snapshot を取得できません: %s" (DbError.toDisplayString e))
            | Ok(readState, _registration, lease) ->
                use _ = lease
                Assert.Equal<uint64>(host.Committed.Manager.LastCommitSeqNo, readState.Manager.LastCommitSeqNo)

                let published = readState.Store.Engine.PublishedState

                Assert.True(
                    published.ActiveSnapshot = 0UL
                    || readState.Manager.LastCommitSeqNo = System.UInt64.MaxValue
                    || published.ActiveSnapshot <= readState.Manager.LastCommitSeqNo + 1UL,
                    sprintf
                        "pin した Version の GC 境界が snapshot より進んでいます（ActiveSnapshot=%d, snapshot=%d）"
                        published.ActiveSnapshot
                        readState.Manager.LastCommitSeqNo
                )
        finally
            first.Close() |> ignore
            second.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: 読み取りsnapshotはGC境界が下がっても捕捉後のcommitを取り直す`` () =
    // 捕捉 C → commit C+1 → 境界 C+2 の compaction → C+1 の登録 → commit C+2（境界 C+1）
    // の順でも、C の版が既にGC済みなら取り直さなければならない。
    withDir "host-snapshot-retry-lowered" (fun dir ->
        let engineOptions =
            { StorageEngineOpenOptions.Default with
                MemLimitBytes = Some 1
                Compaction =
                    { CompactionOptions.Defaults with
                        L0CompactionTrigger = 1
                    }
            }

        let options =
            { RowStoreOptions.Background with
                EngineOptions = engineOptions
            }

        let store = ok (RowStore.openStoreWithOptions options dir)
        let host = ok (DatabaseHost.openWithStore dir store None)
        let writer = Session.Create(host, SessionOptions.Default, false)
        let holder = Session.Create(host, SessionOptions.Default, false)

        try
            ok (writer.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (writer.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            let captured = host.Committed.Manager.LastCommitSeqNo
            let mutable first = true

            let hook () =
                if first then
                    first <- false

                    // C+1: v=11。GC境界は C+2 まで進む。
                    ok (writer.Execute "UPDATE t SET v = 11 WHERE id = 1") |> ignore

                    // 境界 C+2 の compaction で v=10（C の版）を落とす。
                    for _ in 1..8 do
                        host.Committed.Store.Host.Value.RunCycleOnce()

                    // C+1 の登録で以後の commit の境界を C+1 に下げる。
                    ok (holder.Begin()) |> ignore

                    // C+2 を commit。published ActiveSnapshot は min(C+3, C+1) = C+1。
                    ok (writer.Execute "UPDATE t SET v = 12 WHERE id = 1") |> ignore

            let readState, registration, lease = ok (host.AcquireReadSnapshotWith(hook))

            let stmt = ok (Parser.parseStatements "SELECT v FROM t WHERE id = 1") |> List.head

            let state =
                { ExecState.ofCommitted readState with
                    Registration = Some registration
                }

            let _, result =
                ok (Engine.executeStatementWithLimits ResultLimits.Unlimited stmt state)

            lease.Dispose()
            ok (holder.Rollback()) |> ignore

            // 捕捉後の commit が公開されているので取り直し、最新の v=12 が見える。
            Assert.True(
                readState.Manager.LastCommitSeqNo > captured,
                sprintf "snapshot が取り直されていません（captured=%d, returned=%d）" captured readState.Manager.LastCommitSeqNo
            )

            Assert.Equal(1, result.Rows.Length)
            Assert.Equal<int64>(12L, asInt result.Rows.[0].[0])
        finally
            writer.Close() |> ignore
            holder.Close() |> ignore
            host.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: 閉じた後の読み取り専用COMMITはエラーになりtransactionを閉じる`` () =
    withDbHost "closed-readonly-commit" (fun host session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Begin(true)) |> ignore
        ok (host.Close()) |> ignore

        expectErrorKind ErrorKind.InternalError "Close後の読み取り専用COMMITが成功しました" (session.Commit())
        Assert.False(session.InTransaction, "COMMIT後もtransaction中です"))

[<Fact>]
let ``DatabaseHost: 閉じた後の読み取り専用ROLLBACKはエラーになりtransactionを閉じる`` () =
    withDbHost "closed-readonly-rollback" (fun host session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Begin(true)) |> ignore
        ok (host.Close()) |> ignore

        expectErrorKind ErrorKind.InternalError "Close後の読み取り専用ROLLBACKが成功しました" (session.Rollback())
        Assert.False(session.InTransaction, "ROLLBACK後もtransaction中です"))

[<Fact>]
let ``DatabaseHost: 閉じた後の読み取り専用SQL ROLLBACKも接続ローカルを閉じる`` () =
    withDbHost "closed-readonly-sql-rollback" (fun host session ->
        ok (session.Execute "BEGIN READ ONLY") |> ignore
        ok (host.Close()) |> ignore

        expectErrorKind ErrorKind.InternalError "Close後のSQL ROLLBACKが成功しました" (session.Execute "ROLLBACK")
        Assert.False(session.InTransaction, "SQL ROLLBACK後もtransaction中です"))

[<Fact>]
let ``DatabaseHost: 放棄されたtransactionは読み取りでもmanagerから回収される`` () =
    withDbHost "reg-abandon-read" (fun host session ->
        Assert.True(abandonTransaction host)
        Assert.Equal(1, host.Committed.Manager.Active.Count)

        collectGarbage ()
        // 書き込みが無くても、読み取りの snapshot 取得で回収される。
        ok (session.Execute "SELECT 1") |> ignore
        Assert.True host.Committed.Manager.Active.IsEmpty)

[<Fact>]
let ``DatabaseHost: 閉じたホストのSession.Closeでもtransactionの登録が外れる`` () =
    withDbHost "host-close-release" (fun host session ->
        let runtime = host.Committed.Store.Runtime
        let root = host.Committed.Root

        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Begin())
        Assert.Equal(1, runtime.SnapshotCount root)

        ok (host.Close())
        Assert.True(session.InTransaction, "host.Close で接続ローカルは閉じない前提が崩れています")
        ok (session.Close())
        Assert.Equal(0, runtime.SnapshotCount root))

[<Fact>]
let ``DatabaseHost: fsync失敗後でもRecoverDurabilityで書き込みを再開できる`` () =
    withDir "durability-recover" (fun root ->
        let mutable failSync = false

        let durable =
            CommitDurability(fun _ ->
                if failSync then
                    err (DbError.io (System.IO.IOException "fsync failed"))
                else
                    ret ())

        let host = ok (openWith root (Some durable))

        let execute local sql =
            host.ExecuteNonTransaction local ResultLimits.Unlimited (parseOneOk sql)

        try
            ok (execute TxnState.None "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            failSync <- true
            expectError "fsync失敗の書き込み" (execute TxnState.None "INSERT INTO t VALUES (1, 10)")
            Assert.True host.DurabilityFailure.IsSome

            // 失敗後はWALが変わらないので、同じ位置をfsyncし直せば回復できる。
            failSync <- false
            ok (host.RecoverDurability())
            Assert.True host.DurabilityFailure.IsNone

            ok (execute TxnState.None "INSERT INTO t VALUES (2, 20)") |> ignore
            let _, found = ok (execute TxnState.None "SELECT id FROM t WHERE v = 20")
            Assert.Equal<int>(1, found.Rows.Length)
        finally
            host.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: DDLの可否は文を跨ぐ明示transactionの登録だけで決まる`` () =
    withDbHost "reg-ddl-kind" (fun host _session ->
        let runtime = host.Committed.Store.Runtime
        let root = host.Committed.Root
        Assert.False(runtime.TransactionExists(root, None))

        // 文の実行中だけの登録（読み取り・暗黙transaction）はGC境界には効くが、DDLは拒否しない。
        let statement = runtime.Register(root, 0UL, ActiveRegistrationKind.Statement)
        Assert.True((runtime.OldestExcept(root, None)).IsSome)
        Assert.False(runtime.TransactionExists(root, None))
        runtime.Unregister statement

        // 明示transactionの登録はDDLを拒否する（自分の登録は除外できる）。
        let txn = runtime.Register(root, 0UL, ActiveRegistrationKind.Transaction)
        Assert.True(runtime.TransactionExists(root, None))
        Assert.False(runtime.TransactionExists(root, Some txn))
        runtime.Unregister txn
        Assert.False(runtime.TransactionExists(root, None)))

[<Fact>]
let ``DatabaseHost: 読み取り専用transactionはActiveにもDDL判定にも入らない`` () =
    withDbHost "reg-read-only" (fun host session ->
        let runtime = host.Committed.Store.Runtime
        let root = host.Committed.Root
        ok (session.Begin(true))
        // GC境界には効くが、DDLの可否判定とmanagerのActiveには入らない。
        Assert.True((runtime.OldestExcept(root, None)).IsSome)
        Assert.False(runtime.TransactionExists(root, None))
        Assert.True host.Committed.Manager.Active.IsEmpty

        ok (session.Commit())
        Assert.True((runtime.OldestExcept(root, None)).IsNone)
        Assert.True host.Committed.Manager.Active.IsEmpty

        // 書き込み可能なBEGINは従来どおりDDLを拒否する。
        ok (session.Begin())
        Assert.True(runtime.TransactionExists(root, None))
        Assert.False host.Committed.Manager.Active.IsEmpty
        ok (session.Rollback())
        Assert.True host.Committed.Manager.Active.IsEmpty)

[<Fact>]
let ``DatabaseHost: commitせずに捨てたtransactionもGCされれば登録が外れる`` () =
    withDbHost "reg-abandon" (fun host session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        Assert.True(abandonTransaction host)

        collectGarbage ()
        // 最後のSessionが消えたので登録が外れる（修正前はここに残り続けた）。
        Assert.True((host.Committed.Store.Runtime.OldestExcept(host.Committed.Root, None)).IsNone)

        // 登録が残っているとConflictErrorになるDDLが通る。
        ok (session.Execute "CREATE INDEX ix_v ON t (v)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        let _, found = ok (execSql session "SELECT id FROM t WHERE v = 10")
        Assert.Equal<int>(1, found.Rows.Length))

[<Fact>]
let ``DatabaseHost: 放棄されたtransactionは次の書き込みでmanagerから回収される`` () =
    withDbHost "reg-abandon-reclaim" (fun host session ->
        Assert.True(abandonTransaction host)
        // BEGINはmanagerのActiveへ載る（snapshot registryとは別）
        Assert.Equal(1, host.Committed.Manager.Active.Count)

        collectGarbage ()
        // finalizerはsnapshot登録を外すが、managerのActiveは次の書き込みまで残る。
        Assert.True((host.Committed.Store.Runtime.OldestExcept(host.Committed.Root, None)).IsNone)
        Assert.Equal(1, host.Committed.Manager.Active.Count)

        // 次の書き込み（暗黙transaction）が回収し、放棄されたtransactionはcommitできない。
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        Assert.True host.Committed.Manager.Active.IsEmpty
        Assert.Equal<int>(0, host.Committed.Manager.LastCommitted.Count)

        // 回収済みなので通常の書き込み・読み取りが続く。
        ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
        let _, found = ok (execSql session "SELECT id FROM t WHERE v = 10")
        Assert.Equal<int>(1, found.Rows.Length))

[<Fact>]
let ``DatabaseHost: 生きているtransactionはGCされても登録が残る`` () =
    withDbHost "reg-live-gc" (fun host session ->
        ok (session.Begin())
        // sessionはこのあとRollbackで使うのでGCされない（finalizerは走らない）。
        collectGarbage ()
        Assert.True((host.Committed.Store.Runtime.OldestExcept(host.Committed.Root, None)).IsSome)

        ok (session.Rollback())
        Assert.True((host.Committed.Store.Runtime.OldestExcept(host.Committed.Root, None)).IsNone))

[<Fact>]
let ``DatabaseHost: Disposeでもtransactionの登録が外れる`` () =
    withDbHost "reg-dispose" (fun host session ->
        let runtime = host.Committed.Store.Runtime
        let root = host.Committed.Root
        ok (session.Begin())
        Assert.True((runtime.OldestExcept(root, None)).IsSome)

        (session :> System.IDisposable).Dispose()
        Assert.True((runtime.OldestExcept(root, None)).IsNone))

[<Fact>]
let ``DatabaseHost: DDLのカタログ保存後もManagerの採番は保存済みSeqNoの後ろになる`` () =
    withDbHost "ddl-seq" (fun host session ->
        // テーブル + 暗黙UNIQUE索引でカタログに2エントリ書く。
        let session = exec session "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT UNIQUE)"
        let committed = host.Committed
        let lastSeq = RowStore.lastSeqNo committed.Store
        // カタログはTransactionを介さず採番するが、Managerは保存済みSeqNoに追随する
        // （追随しないと次のcommitがカタログと同じSeqNoを再利用する）。
        Assert.True(lastSeq > 0UL)
        Assert.Equal<uint64>(lastSeq, committed.Manager.LastCommitSeqNo)
        Assert.Equal<uint64>(lastSeq + 1UL, committed.Manager.NextSeqNo)

        // データを書いてもSeqNoは単調に増え、Managerと一致し続ける。
        let session = exec session "INSERT INTO t VALUES (1, 'a')"
        let committed = host.Committed
        let lastSeq2 = RowStore.lastSeqNo committed.Store
        Assert.True(lastSeq2 > lastSeq)
        Assert.Equal<uint64>(lastSeq2, committed.Manager.LastCommitSeqNo)
        Assert.Equal<uint64>(lastSeq2 + 1UL, committed.Manager.NextSeqNo)

        // 続けてDDLしても同じ関係が保たれる。
        let _ = exec session "CREATE TABLE u (id INTEGER PRIMARY KEY)"
        let committed = host.Committed
        let lastSeq3 = RowStore.lastSeqNo committed.Store
        Assert.Equal<uint64>(lastSeq3, committed.Manager.LastCommitSeqNo)
        Assert.Equal<uint64>(lastSeq3 + 1UL, committed.Manager.NextSeqNo))

[<Fact>]
let ``DatabaseHost: background compactionのinstall後も書き込み文が削除済みファイルを踏まない`` () =
    withDir "host-bg-install" (fun dir ->
        let releaseCompaction = new System.Threading.ManualResetEventSlim false

        let store =
            ok (
                RowStore.openStoreWithOptions
                    { RowStoreOptions.Background with
                        EngineOptions =
                            { StorageEngineOpenOptions.Default with
                                MemLimitBytes = Some 1
                            }
                        CoordinatorStorageFactory =
                            Some(fun engine ->
                                CoordinatorStorage.disk
                                    engine
                                    (Some(fun _ -> releaseCompaction.Wait 30000 |> ignore))
                                    None)
                    }
                    dir
            )

        let host = ok (DatabaseHost.openWithStore dir store None)
        let session = Session.Create(host, SessionOptions.Default, true)

        try
            let mutable session = exec session "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"

            for i in 1..4 do
                session <- exec session (sprintf "INSERT INTO t VALUES (%d, 'v%d')" i i)

            let coordinator = expectSome "store.Host" store.Host

            let fileNumbers (version: Version) =
                Version.allFiles version |> List.map _.FileNumber |> Set.ofList

            // 最後のcommit時点のVersionと、compactionがinstallしたVersionの差を待つ。
            let committedNumbers =
                fileNumbers host.Committed.Store.Engine.PublishedState.Version

            releaseCompaction.Set()

            waitFor "compaction が install されません" (fun () ->
                let removed =
                    Set.difference committedNumbers (fileNumbers coordinator.Current.Version)

                not (Set.isEmpty removed))

            // 旧ファイルは遅延削除のため残っている（クラッシュ時のロールバックに使う）。
            // それでも確定状態のstoreが古いVersionを指したままだとUPDATEが失敗するので、
            // 書き込み文が最新Versionへ載せ替えられていることを検査する。
            let removed =
                Set.difference committedNumbers (fileNumbers coordinator.Current.Version)

            removed
            |> Set.iter (fun n -> Assert.True(System.IO.File.Exists(FileMetaData.path dir n)))

            // 修正前は確定状態のstoreが最後のcommit時点のVersionを指したまま
            // compactionが旧ファイルを削除していたため、UPDATEの走査がIoErrorになった。
            let _, result = ok (execSql session "UPDATE t SET v = 'x'")
            Assert.Equal(4, result.RowsAffected)
        finally
            releaseCompaction.Set()
            session.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: compactionのMANIFEST適用中でも背景flushのcommitは待たない`` () =
    withDir "host-commit-install-gate" (fun dir ->
        let manifestEntered = new System.Threading.ManualResetEventSlim false
        let releaseManifest = new System.Threading.ManualResetEventSlim false
        let armed = new System.Threading.ManualResetEventSlim false

        let store =
            ok (
                RowStore.openStoreWithOptions
                    { RowStoreOptions.Background with
                        EngineOptions =
                            { StorageEngineOpenOptions.Default with
                                MemLimitBytes = Some 1
                                BackgroundFlush = true
                                CompactionIntervalMs = 0
                                Compaction =
                                    { CompactionOptions.Defaults with
                                        L0CompactionTrigger = 1
                                    }
                            }
                        CoordinatorStorageFactory =
                            Some(fun engine ->
                                CoordinatorStorage.disk
                                    engine
                                    None
                                    (Some(fun edit ->
                                        if not (List.isEmpty edit.DeletedFiles) && armed.IsSet then
                                            manifestEntered.Set()
                                            releaseManifest.Wait 30000 |> ignore

                                        None)))
                    }
                    dir
            )

        let host = ok (DatabaseHost.openWithStore dir store None)
        let session = Session.Create(host, SessionOptions.Default, true)
        let coordinator = expectSome "store.Host" store.Host

        let waitIdle () =
            Assert.True(
                System.Threading.SpinWait.SpinUntil((fun () -> coordinator.IsIdle), 10000),
                "workerがidleになりません"
            )

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            waitIdle ()

            armed.Set()
            ok (session.Execute "INSERT INTO t VALUES (2, 20)") |> ignore
            Assert.True(manifestEntered.Wait 10000, "compactionのMANIFEST適用が始まりません")

            // compactionのMANIFEST適用がinstallGateを保持したまま止まっていても、
            // 背景flushのcommitはCAS公開だけなので完了しなければならない。
            let inserted =
                startDedicated (fun () -> session.Execute "INSERT INTO t VALUES (3, 30)")

            let completed =
                try
                    inserted.Wait 2000
                finally
                    releaseManifest.Set()

            Assert.True(completed, "commitがcompactionのMANIFEST適用を待っています")
            Assert.True(inserted.Wait 10000, "commitが完了しません")
            ok inserted.Result |> ignore
            waitIdle ()

            let selected = ok (session.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(3L, asInt selected.Rows.[0].[0])
        finally
            releaseManifest.Set()
            session.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: BEGINは走査ゲートを待たずに確定カタログを使う`` () =
    withGatedHost "host-begin-catalog" (fun _host first second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (first.Execute "INSERT INTO t VALUES (1)") |> ignore
        gates.BlockScans()
        let begun = startDedicated (fun () -> second.Begin())

        let completed =
            try
                begun.Wait 2000
            finally
                gates.ResumeScans()

        Assert.True(completed, "BEGINがストアのカタログ走査を待っています")
        Assert.True(begun.Wait 10000, "BEGINが完了しません")
        ok begun.Result
        let selected = ok (second.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt selected.Rows.[0].[0])
        ok (second.Rollback()) |> ignore)

[<Fact>]
let ``DatabaseHost: 待機中のcommitは1回のWALバッチにまとめて適用される`` () =
    withGatedHost "host-group-commit" (fun host first second gates ->
        let third = Session.Create(host, SessionOptions.Default, false)
        let fourth = Session.Create(host, SessionOptions.Default, false)
        let sessions = [| first; second; third; fourth |]

        try
            ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            for i, session in Array.indexed sessions do
                ok (session.Begin()) |> ignore

                ok (session.Execute(sprintf "INSERT INTO t VALUES (%d, %d)" (i + 1) i))
                |> ignore

            gates.WriteEntryCounts.Clear()
            gates.BlockWrites()

            let commits =
                sessions
                |> Array.map (fun session -> startDedicated (fun () -> session.Commit()))

            Assert.True(gates.WriteEntered.Wait 5000, "commit書き込みが始まりません")
            gates.ResumeWrites()

            Assert.True(
                System.Threading.Tasks.Task.WaitAll(
                    commits |> Array.map (fun t -> t :> System.Threading.Tasks.Task),
                    10000
                ),
                "commitが完了しません"
            )

            for task in commits do
                ok task.Result |> ignore

            Assert.Equal<int64>(4L, scalar first "SELECT COUNT(*) FROM t")

            Assert.True(
                gates.WriteEntryCounts |> Seq.exists (fun count -> count >= 2),
                sprintf "commitが1つのWALバッチにまとまっていません: %A" (Seq.toList gates.WriteEntryCounts)
            )

            let diagnostics = first.Diagnostics()
            Assert.True(diagnostics.CommitBatches >= 1L)
            Assert.True(diagnostics.MaxCommitBatchSize >= 2L)
        finally
            gates.ResumeWrites()
            third.Close() |> ignore
            fourth.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: 診断カウンタはcommitと競合を数える`` () =
    withDbHost "host-diagnostics-counters" (fun host session ->
        let other = Session.Create(host, SessionOptions.Default, false)

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            Assert.Equal(1L, host.CommitCount)
            Assert.Equal(0L, host.CommitConflictCount)
            ok (session.Begin()) |> ignore
            ok (other.Begin()) |> ignore
            ok (session.Execute "UPDATE t SET v = 11 WHERE id = 1") |> ignore
            ok (other.Execute "UPDATE t SET v = 12 WHERE id = 1") |> ignore
            ok (session.Commit()) |> ignore
            expectErrorKind ErrorKind.ConflictError "競合commitがConflictErrorになりません" (other.Commit())
            Assert.Equal(2L, host.CommitCount)
            Assert.Equal(1L, host.CommitConflictCount)
        finally
            other.Close() |> ignore)

[<Fact>]
let ``DatabaseHost: 型は公開されていない`` () =
    let hostType = typeof<Session>.Assembly.GetType "RykDb.Core.DatabaseHost"
    Assert.NotNull hostType
    Assert.False hostType.IsPublic

[<Fact>]
let ``DatabaseHost: 既定のdurabilityはIStorageEngine.SyncWalを使う`` () =
    let state = WalSyncingState()

    let store =
        openStoreWith "" (WalSyncingEngine(state, 0L, memoryEngine ()) :> IStorageEngine)

    let host = ok (DatabaseHost.openWithStore "" store None)

    let execute sql =
        host.ExecuteNonTransaction TxnState.None ResultLimits.Unlimited (parseOneOk sql)

    try
        ok (execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore
        state.Syncs.Clear()
        ok (execute "INSERT INTO t VALUES (1, 1)") |> ignore
        Assert.True(state.Writes > 0, "WalSyncingEngine が書き込みに使われていません")
        Assert.NotEmpty state.Syncs

        let position = state.Syncs.[state.Syncs.Count - 1]
        Assert.Equal<FileNumber>(1L, position.FileNumber)
        Assert.True(position.Size > 0L, "SyncWal に渡された WAL 位置が進んでいません")
    finally
        host.Close() |> ignore

[<Fact>]
let ``DatabaseHost: Closeは他接続の読み取りが終わるまで待つ`` () =
    withGatedHost "session-host-close-drain" (fun host first _second gates ->
        ok (first.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (first.Execute "INSERT INTO t VALUES (1)") |> ignore
        gates.BlockScans()

        let reader = startDedicated (fun () -> first.Execute "SELECT COUNT(*) FROM t")
        Assert.True(gates.ScanEntered.Wait 5000, "読み取りが始まりません")

        // 接続のSession.Closeではなくhostを閉じても、他接続の読み取りを待つ。
        let closing = startDedicated (fun () -> host.Close())
        System.Threading.Thread.Sleep 200
        Assert.False(closing.IsCompleted, "host の Close が他接続の読み取りを待っていません")

        gates.ResumeScans()
        Assert.True(reader.Wait 10000, "読み取りが完了しません")
        Assert.True(closing.Wait 10000, "Close が完了しません")

        match reader.Result with
        | Ok selected -> Assert.Equal<int64>(1L, asInt selected.Rows.[0].[0])
        | Error e -> Assert.Fail(sprintf "読み取りが失敗しました: %s" (DbError.toDisplayString e))

        match closing.Result with
        | Ok() -> ()
        | Error e -> Assert.Fail(sprintf "Close が失敗しました: %s" (DbError.toDisplayString e)))

[<Fact>]
let ``DatabaseHost: 捕捉が連続して古ければ待ってhookなしで捕捉する`` () =
    withBackgroundHost "host-snapshot-retry-limit" (fun host ->
        let writer = Session.Create(host, SessionOptions.Default, false)

        try
            ok (writer.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (writer.Execute "INSERT INTO t VALUES (0, 0)") |> ignore
            let mutable hooks = 0

            let hook () =
                hooks <- hooks + 1

                ok (writer.Execute(sprintf "INSERT INTO t VALUES (%d, %d)" hooks hooks))
                |> ignore

            let readState, _registration, lease = ok (host.AcquireReadSnapshotWith(hook))
            lease.Dispose()

            // 上限（8回）を超えたら公開状態の変化を待ち、hookなしで再捕捉する。
            Assert.Equal(9, hooks)
            Assert.Equal(9L, host.SnapshotRetryCount)
            Assert.Equal<uint64>(host.Committed.Manager.LastCommitSeqNo, readState.Manager.LastCommitSeqNo)
        finally
            writer.Close() |> ignore)

[<Fact>]
let ``Session: fsync失敗のautocommit DMLはCommittedUnsyncedをエラーにしRecoverDurabilityで回復する`` () =
    withDir "session-autocommit-unsynced" (fun root ->
        let mutable failSync = false

        let durable =
            CommitDurability(fun _ ->
                if failSync then
                    err (DbError.io (System.IO.IOException "fsync failed"))
                else
                    ret ())

        let host = ok (openWith root (Some durable))
        let session = Session.Create(host, SessionOptions.Default, true)

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            failSync <- true

            match session.Execute "INSERT INTO t VALUES (1, 10)" with
            | Error e ->
                Assert.Equal<ErrorKind>(ErrorKind.IoError, e.Kind)
                Assert.True(e.Message.Contains "適用されました", e.Message)
            | Ok _ -> Assert.Fail "fsync失敗なのにautocommit DMLが成功しました"

            // commitは適用済みなのでtransactionは閉じている。
            Assert.False session.InTransaction
            Assert.True host.DurabilityFailure.IsSome
            // fsync失敗中は後続の文も拒否される。
            expectError "fsync失敗中のSELECT" (session.Execute "SELECT COUNT(*) FROM t")

            failSync <- false
            ok (session.RecoverDurability()) |> ignore
            Assert.True host.DurabilityFailure.IsNone
            // commitは適用済みなので1行見える。
            Assert.Equal(1L, scalar session "SELECT COUNT(*) FROM t")
            ok (session.Execute "INSERT INTO t VALUES (2, 20)") |> ignore
            Assert.Equal(2L, scalar session "SELECT COUNT(*) FROM t")

            // Close後のRecoverDurabilityはエラーになる。
            let closed = Session.Create(host, SessionOptions.Default, false)
            ok (closed.Close()) |> ignore
            expectError "Close後のRecoverDurability" (closed.RecoverDurability())
        finally
            session.Close() |> ignore)
