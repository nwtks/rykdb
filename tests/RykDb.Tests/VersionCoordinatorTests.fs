// ===========================================================================
// VersionCoordinatorTests — VersionCoordinator / background compactionの縦切りテスト。
// ===========================================================================

module RykDb.VersionCoordinatorTests

open System.Diagnostics
open System.Threading
open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private openBackgroundWith dir options =
    ok (RowStoreOpen.openStoreWithOptions options dir)

let private engineOptions (memLimit: int option) (compaction: CompactionOptions) (deferDeletes: bool) =
    { StorageEngineOpenOptions.Default with
        MemLimitBytes = memLimit
        Compaction = compaction
        DeferDeletes = deferDeletes
    }

let private backgroundOptions memLimit compaction deferDeletes =
    { RowStoreOptions.Background with
        EngineOptions = engineOptions (Some memLimit) compaction deferDeletes
    }

let private openBackground dir memLimit scanHook =
    openBackgroundWith
        dir
        { backgroundOptions memLimit CompactionOptions.Defaults true with
            CoordinatorStorageFactory = Some(fun engine -> CoordinatorStorage.disk engine scanHook None)
        }

let private forceL1Compaction =
    let limits = Array.copy CompactionOptions.Defaults.MaxLevelBytes
    limits.[1] <- 0L

    { CompactionOptions.Defaults with
        MaxLevelBytes = limits
    }

let private waitIdle (host: VersionCoordinator) =
    Assert.True(SpinWait.SpinUntil((fun () -> host.IsIdle), 10000), "worker が idle になりません")

let private writeWithSeq (store: RowStore) (seqNo: SeqNo) (i: int) =
    ok (
        RowStoreWrite.writeBatchesWithCommitSeqWith
            0UL
            false
            0UL
            [ ("t", [| Entry.put (intKey i) seqNo (intRow i) |]) ]
            store
    )

let private writeOne (store: RowStore) (i: int) = writeWithSeq store (uint64 i) i

let private refresh (store: RowStore) =
    match store.Host with
    | None -> store
    | Some host ->
        let state = host.Current

        { store with
            Engine = store.Engine.WithHostState state
        }

/// CoordinatorStorageのfake。ディスクI/OをせずにVersionCoordinatorを動かす。
type private FakeCoordinatorStorage =
    {
        mutable CompactResult: Result<CompactionResult, DbError>
        mutable ManifestResult: ManifestApplyResult
        mutable OpenResult: Result<Version * ManifestNumber, DbError>
        ApplyCalls: ResizeArray<VersionEdit>
        DeletedOutputs: ResizeArray<FileNumber>
        DeletedFiles: ResizeArray<FileNumber>
        mutable DeleteSucceeds: bool
        mutable ForceJobAvailable: bool
    }

let private emptyCompactionResult =
    {
        Added = []
        Removed = []
        DroppedVersions = 0
        DroppedTombstones = 0
    }

let private fakeStorageState () =
    {
        CompactResult = Ok emptyCompactionResult
        ManifestResult = ManifestApplyResult.Applied(Version.Empty, 1L<manifestNo>)
        OpenResult = Ok(Version.Empty, 1L<manifestNo>)
        ApplyCalls = ResizeArray()
        DeletedOutputs = ResizeArray()
        DeletedFiles = ResizeArray()
        DeleteSucceeds = true
        ForceJobAvailable = false
    }

let private fakeStorage (state: FakeCoordinatorStorage) : CoordinatorStorage =
    {
        ApplyManifest =
            fun _ version edit ->
                state.ApplyCalls.Add edit

                match state.ManifestResult with
                | ManifestApplyResult.Applied(_, manifestNumber) ->
                    ManifestApplyResult.Applied(VersionEdit.apply version edit, manifestNumber)
                | result -> result
        OpenManifest = fun () -> state.OpenResult
        Compact = fun _ _ _ _ -> state.CompactResult
        CompactReserved = fun _ _ _ _ _ _ _ -> state.CompactResult
        CompactForce = fun _ _ _ _ _ _ _ -> state.CompactResult
        HasForceJob = fun _ _ -> state.ForceJobAvailable
        DeleteOutputs = fun files -> files |> List.iter (fun f -> state.DeletedOutputs.Add f.FileNumber)
        DeleteFile =
            fun fileNumber ->
                if state.DeleteSucceeds then
                    state.DeletedFiles.Add fileNumber
                    true
                else
                    false
    }

let private coordinatorWith (files: FileMetaData list) (storage: CoordinatorStorage) =
    let version = files |> List.fold (fun v f -> Version.addFile f v) Version.Empty

    new VersionCoordinator(PublishedState.initial version 1L<manifestNo>, (fun () -> None), storage)

let private coordinatorWithFrozen (batches: FrozenMemtable list) (storage: CoordinatorStorage) (ops: FrozenFlushOps) =
    let initial =
        { PublishedState.initial Version.Empty 1L<manifestNo> with
            Frozen = batches
        }

    new VersionCoordinator(initial, (fun () -> None), storage, frozenFlush = ops)

let private coordinatorWithSchedule (version: Version) (storage: CoordinatorStorage) (schedule: CoordinatorSchedule) =
    new VersionCoordinator(
        PublishedState.initial version 1L<manifestNo>,
        (fun () -> None),
        storage,
        schedule = schedule
    )

[<Fact>]
let ``background compaction: flush後にL0がbackgroundでcompactionされる`` () =
    withDir "bg-compact" (fun dir ->
        let store = openBackground dir 1 None

        try
            let host = expectSome "store.Host" store.Host
            let mutable current = store

            for i in 1..4 do
                current <- writeOne current i

            waitIdle host
            let state = host.Current
            Assert.True((Version.filesAt 0 state.Version).Length < 4)
            Assert.True((Version.filesAt 1 state.Version).Length > 0)

            let refreshed = refresh current
            Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey 1) [||] None refreshed)).IsSome)
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``background compaction: compaction中でも次のwriteが返る`` () =
    withDir "bg-nonblocking" (fun dir ->
        let started = new ManualResetEventSlim false
        let release = new ManualResetEventSlim false

        let store =
            openBackground
                dir
                1
                (Some(fun _ ->
                    started.Set()
                    release.Wait 10000 |> ignore))

        let mutable current = store

        try
            for i in 1..4 do
                current <- writeOne current i

            Assert.True(started.Wait 5000, "compaction が開始されません")

            let stopwatch = Stopwatch.StartNew()
            current <- writeOne current 5
            stopwatch.Stop()
            Assert.True(stopwatch.ElapsedMilliseconds < 1000, "commit が compaction を待っています")
        finally
            release.Set()
            RowStoreOpen.close current |> ignore)

[<Fact>]
let ``background compaction: pin中にretireされた入力があってもlease解放で壊れない`` () =
    withDir "bg-refcount" (fun dir ->
        let store = openBackgroundWith dir (backgroundOptions 1 forceL1Compaction false)
        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host

            for i in 1..4 do
                current <- writeOne current i

            waitIdle host
            let state, lease = host.AcquireCall()
            let pinned = Version.allFiles state.Version |> List.map _.FileNumber
            Assert.NotEmpty pinned

            // 同じキー域を再書き込みして、pinnedファイルをcompactionの入力にする。
            for i in 1..4 do
                current <- writeWithSeq current (uint64 (100 + i)) i

            waitIdle host

            // compactionで実際にVersionから外れたファイルだけを対象にする。
            let stillReferenced =
                Version.allFiles host.Current.Version |> List.map _.FileNumber |> Set.ofList

            let retired = pinned |> List.filter (fun n -> not (Set.contains n stillReferenced))
            Assert.NotEmpty retired

            // 実際の削除は CoordinatorStorage の責務。
            // refcountによる遅延削除は
            // `VersionCoordinator: pin中の入力はleaseを解放するまで削除しない（ストレージ非依存）` で検証する。
            lease.Dispose()

            // lease解放後もVersionと読み取りは壊れない。
            ok (validateVersion host.Current.Version) |> ignore

            let refreshed = refresh current

            for i in 1..4 do
                Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``background compaction: 途中で捨てた走査があってもcompactionを継続できる`` () =
    withDir "bg-scan-partial-dispose" (fun dir ->
        let store = openBackgroundWith dir (backgroundOptions 1 forceL1Compaction false)
        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host

            for i in 1..4 do
                current <- writeOne current i

            waitIdle host

            // compaction後のVersion（scanがpinする対象）を取る。
            let latest = refresh current

            let pinned =
                Version.allFiles latest.Engine.PublishedState.Version |> List.map _.FileNumber

            Assert.NotEmpty pinned

            // 1件だけ読んで残りの走査を捨てる（DROP後始末と同じ形）。
            let scan = ok (RowStoreScan.scanKeys "t" [||] 0 latest)

            let rest =
                match SstScan.nextStep scan with
                | SstStepEntries(_, _, _, rest) -> rest
                | _ -> failwith "走査が空です"

            SstScan.dispose rest

            // 同じキー域を再書き込みしてpinnedファイルをcompactionの入力にする。
            for i in 1..4 do
                current <- writeWithSeq current (uint64 (100 + i)) i

            waitIdle host

            let stillReferenced =
                Version.allFiles host.Current.Version |> List.map _.FileNumber |> Set.ofList

            let retired = pinned |> List.filter (fun n -> not (Set.contains n stillReferenced))
            Assert.NotEmpty retired

            // 実際の削除は CoordinatorStorage の責務。
            // 部分走査のlease解放は、解放後に読み取りとcompactionが継続できることで確認する。
            let refreshed = refresh current

            for i in 1..4 do
                Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``background compaction: MANIFESTの結果が不明でも再読で未反映を判定する`` () =
    withDir "bg-manifest-unknown" (fun dir ->
        // installは常にUnknownを返し、MANIFESTには何も書かない。
        let hook (_: VersionEdit) =
            Some(ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected"))

        let store =
            openBackgroundWith
                dir
                { backgroundOptions 1 forceL1Compaction true with
                    CoordinatorStorageFactory = Some(fun engine -> CoordinatorStorage.disk engine None (Some hook))
                }

        let mutable current = store

        try
            for i in 1..4 do
                current <- writeOne current i

            let host = expectSome "store.Host" store.Host
            waitIdle host

            Assert.True(
                host.LastCompactionError.IsSome,
                sprintf
                    "gen=%d files=%A"
                    host.Current.Generation
                    (Version.allFiles host.Current.Version |> List.map _.FileNumber)
            )

            // 出力の削除は CoordinatorStorage の責務。
            // `VersionCoordinator: 未適用のUnknownは出力を削除する（ストレージ非依存）` で検証する。
        finally
            RowStoreOpen.close current |> ignore

        // 再オープンでき、行も読める。
        // ここは同期モードで開き、background compactionの削除と読み取りを競合させない。
        let reopened = ok (RowStoreOpen.openStore dir)
        let refreshed = refresh reopened

        for i in 1..4 do
            Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)

        ok (RowStoreOpen.close reopened) |> ignore)

[<Fact>]
let ``background compaction: 古いstoreからのpoint lookupも削除済みファイルを踏まない`` () =
    withDir "bg-stale-store-lookup" (fun dir ->
        let store = openBackgroundWith dir (backgroundOptions 1 forceL1Compaction false)
        let mutable current = store

        try
            for i in 1..4 do
                current <- writeOne current i

            let host = expectSome "store.Host" store.Host
            waitIdle host

            // currentは最後のcommit時点のstoreで、compaction後のVersionを知らない。
            // 古いVersionをpinすると削除済みの入力SSTableを開いてしまう。
            for i in 1..4 do
                Assert.True(
                    (ok (RowStoreScan.getAtMasked "t" (intKey i) [| true |] None current)).IsSome,
                    sprintf "key %d が読み取れませんでした" i
                )
        finally
            RowStoreOpen.close current |> ignore)

[<Fact>]
let ``background compaction: 走査はread leaseより長くVersionをpinする`` () =
    withDir "bg-scan-pin" (fun dir ->
        let store = openBackground dir 1 None

        try
            let mutable current = store

            for i in 1..4 do
                current <- writeOne current i

            let host = expectSome "store.Host" store.Host
            waitIdle host

            // 現在のVersionを取得し、走査だけがpinを持つ状態にする。
            let snapStore, lease = RowStoreScan.acquireSnapshot current
            let scan = ok (RowStoreScan.scan "t" [||] 0 snapStore)
            lease.Dispose()

            // 同じキーを新しいSeqNoで書き、compactionの入力をretiredにする。
            for i in 1..4 do
                current <- writeWithSeq current (uint64 (100 + i)) i

            waitIdle host

            // 走査がVersionをpinしているので、retiredになってもファイルは残り、
            // 最後まで読める。
            let rows = ok (SstScan.toArray scan)
            Assert.Equal(4, rows.Length)
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``background compaction: install後に再オープンしても行が残る`` () =
    withDir "bg-reopen" (fun dir ->
        let store = openBackground dir 1 None

        try
            let mutable current = store

            for i in 1..4 do
                current <- writeOne current i

            waitIdle (expectSome "store.Host" store.Host)
            RowStoreOpen.close current |> ok |> ignore

            let reopened = ok (RowStoreOpen.openStore dir)
            let refreshed = refresh reopened

            for i in 1..4 do
                Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)

            ok (RowStoreOpen.close reopened) |> ignore
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``background compaction: closeは進行中のcompactionを停止して再オープンできる`` () =
    withDir "bg-close" (fun dir ->
        let started = new ManualResetEventSlim false
        let release = new ManualResetEventSlim false

        let store =
            openBackground
                dir
                1
                (Some(fun _ ->
                    started.Set()
                    release.Wait 10000 |> ignore))

        let mutable current = store

        try
            for i in 1..4 do
                current <- writeOne current i

            Assert.True(started.Wait 5000, "compaction が開始されません")
            let closing = System.Threading.Tasks.Task.Run(fun () -> RowStoreOpen.close current)
            release.Set()
            Assert.True(closing.Wait 10000, "close が完了しません")

            // 停止したcompactionの入力ハンドル解放は CompactionTests / StorageEngineTests で検証する。
            let reopened = ok (RowStoreOpen.openStore dir)
            Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey 1) [||] None reopened)).IsSome)
            ok (RowStoreOpen.close reopened) |> ignore
        finally
            release.Set()
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``background compaction: 開始後に古いsnapshotが現れたら境界を下げてやり直す`` () =
    withDir "bg-gc-boundary" (fun dir ->
        let started = new ManualResetEventSlim false
        let release = new ManualResetEventSlim false
        let calls = ref 0

        let hook _ =
            if Interlocked.Increment calls = 1 then
                started.Set()
                release.Wait 10000 |> ignore

        let store =
            openBackgroundWith
                dir
                { backgroundOptions 1 forceL1Compaction true with
                    CoordinatorStorageFactory = Some(fun engine -> CoordinatorStorage.disk engine (Some hook) None)
                }

        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host

            // GC境界6で書き込む（ActiveSnapshot = 6）。
            for i in 1..4 do
                current <-
                    ok (
                        RowStoreWrite.writeBatchesWithCommitSeqWith
                            0UL
                            false
                            6UL
                            [ ("t", [| Entry.put (intKey i) (uint64 i) (intRow i) |]) ]
                            current
                    )

            let diag () =
                let st = host.Current

                sprintf
                    "compaction が開始されません (pending=%d threads=%d L0=%d L1=%d gen=%d err=%A)"
                    System.Threading.ThreadPool.PendingWorkItemCount
                    System.Threading.ThreadPool.ThreadCount
                    (Version.filesAt 0 st.Version).Length
                    (Version.filesAt 1 st.Version).Length
                    st.Generation
                    st.LastCompactionError

            Assert.True(started.Wait 5000, diag ())

            // compactionの開始後に、より古いsnapshot（2）のtransactionが現れる。
            let registration =
                store.Runtime.Register(dir, 2UL, ActiveRegistrationKind.Transaction)

            release.Set()
            waitIdle host
            // 開始時の境界6で作った出力は破棄され、境界2でやり直してinstallされる。
            Assert.Equal(2UL, host.Current.ActiveSnapshot)
            Assert.True((Version.filesAt 0 host.Current.Version).Length < 4)

            let refreshed = refresh current

            for i in 1..4 do
                Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)

            store.Runtime.Unregister registration
        finally
            release.Set()
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``background compaction: Closeしなくてもinstall済みの行は再オープンで残る`` () =
    withDir "bg-crash" (fun dir ->
        let store = openBackgroundWith dir (backgroundOptions 1 forceL1Compaction true)
        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host

            for i in 1..10 do
                current <- writeOne current i

            waitIdle host
            // Closeせずに開き直す（クラッシュ相当）。
            let reopened = ok (RowStoreOpen.openStoreTakingOver dir)

            for i in 1..10 do
                Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey i) [||] None reopened)).IsSome)

            ok (RowStoreOpen.close reopened) |> ignore
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``background compaction: flushとinstallが競合してもファイル番号が重複しない`` () =
    withDir "bg-filenumber" (fun dir ->
        let store = openBackgroundWith dir (backgroundOptions 1 forceL1Compaction true)
        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host

            for i in 1..60 do
                current <- writeOne current i

            waitIdle host
            let state = host.Current
            let files = Version.allFiles state.Version
            Assert.Equal(files.Length, (files |> List.map _.FileNumber |> List.distinct).Length)

            // ファイルの実在は、最後の RowStoreScan.getAtMasked で確認する。
            let refreshed = refresh current

            for i in 1..60 do
                Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``background compaction: DBを開いた時点で未compactionのL0を解消する`` () =
    withDir "bg-open-trigger" (fun dir ->
        // L0の閾値を上げた同期モードで、L0に4本残したまま閉じる。
        let quiet =
            { CompactionOptions.Defaults with
                L0CompactionTrigger = System.Int32.MaxValue
                MaxLevelBytes = Array.create Levels.Count System.Int64.MaxValue
            }

        let store =
            RowStoreOpen.openStoreWithOptions
                { RowStoreOptions.Default with
                    EngineOptions = engineOptions (Some 1) quiet true
                }
                dir
            |> ok

        let mutable current = store

        try
            for i in 1..4 do
                current <- writeOne current i

            Assert.Equal(4, (Version.filesAt 0 current.Engine.PublishedState.Version).Length)
            ok (RowStoreOpen.close current) |> ignore
        with _ ->
            RowStoreOpen.close current |> ignore

        // 既定の設定でbackgroundモードで開き直すと、オープン時のシグナルでL0が畳まれる。
        let reopened =
            { RowStoreOptions.Background with
                EngineOptions = engineOptions (Some 1) CompactionOptions.Defaults true
            }
            |> fun options -> RowStoreOpen.openStoreWithOptions options dir
            |> ok

        try
            let host = expectSome "reopened.Host" reopened.Host
            waitIdle host
            Assert.True((Version.filesAt 0 host.Current.Version).Length < 4)
            Assert.True((Version.filesAt 1 host.Current.Version).Length > 0)
        finally
            RowStoreOpen.close reopened |> ignore)

[<Fact>]
let ``background compaction: 書き込み・読み取り・snapshot pinを並行に回しても壊れない`` () =
    withDir "bg-stress" (fun dir ->
        let store = openBackground dir 1 None
        let writes = 120
        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host
            use stop = new CancellationTokenSource()

            // pinした時点のVersionだけを読む。
            // 読み取り中にcompactionがファイルを消さないことはrefcountが担保する。
            let readLoop (seed: int) =
                let rnd = System.Random seed

                let rec loop () =
                    if not stop.IsCancellationRequested then
                        let state, lease = host.AcquireCall()

                        try
                            let view =
                                { store with
                                    Engine = store.Engine.WithHostState state
                                }

                            let key = rnd.Next(1, writes + 1)

                            match RowStoreScan.getAtMasked "t" (intKey key) [| true |] None view |> ok with
                            // まだ書かれていないキーはNoneでよい（書き込みと競合する）
                            | Some row -> Assert.Equal<SqlValue>(SqlValue.Int(int64 key), row.[0])
                            | None -> ()

                            if rnd.Next 4 = 0 then
                                Thread.Sleep(rnd.Next(1, 3))
                        finally
                            lease.Dispose()

                        loop ()

                loop ()

            // leaseを長めに握り、retire / sweepを揺らす。
            let pinLoop (seed: int) =
                let rnd = System.Random seed

                let rec loop () =
                    if not stop.IsCancellationRequested then
                        let _, lease = host.AcquireCall()
                        Thread.Sleep(rnd.Next(1, 4))
                        lease.Dispose()
                        loop ()

                loop ()

            let readers =
                [| for i in 1..3 -> System.Threading.Tasks.Task.Run(fun () -> readLoop i) |]

            let pins =
                [|
                    for i in 1..2 -> System.Threading.Tasks.Task.Run(fun () -> pinLoop (100 + i))
                |]

            try
                for i in 1..writes do
                    current <- writeOne current i

                    if i % 20 = 0 then
                        Thread.Sleep 2
            finally
                stop.Cancel()

            Assert.True(System.Threading.Tasks.Task.WaitAll(Array.append readers pins, 15000), "並行タスクが停止しません")

            waitIdle host

            let state = host.Current
            ok (validateVersion state.Version) |> ignore

            match state.LastCompactionError with
            | Some e -> Assert.Fail(sprintf "background compaction が失敗しました: %s" (DbError.toDisplayString e))
            | None -> ()

            // 最後の状態からは全キーが読める（欠落・重複・古い値が無い）。
            let refreshed = refresh current

            for i in 1..writes do
                match RowStoreScan.getAtMasked "t" (intKey i) [| true |] None refreshed |> ok with
                | Some row -> Assert.Equal<SqlValue>(SqlValue.Int(int64 i), row.[0])
                | None -> Assert.Fail(sprintf "キー %d が読めません" i)
        finally
            RowStoreOpen.close current |> ignore)

[<Fact>]
let ``background compaction: ランダムな操作列でもVersionとrefcountの不変条件を保つ`` () =
    withDir "bg-model" (fun dir ->
        let store = openBackground dir 1 None
        let operations = 200
        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host
            let rnd = System.Random 20261117
            let mutable written = 0
            let mutable lastGeneration = -1L
            let mutable lastFileNumber = 0L
            let leases = ResizeArray<int * System.IDisposable * RowStore>()

            let checkVersion (state: PublishedState) =
                ok (validateVersion state.Version) |> ignore

                Assert.True(
                    state.Generation >= lastGeneration,
                    sprintf "Generation が戻りました: %d -> %d" lastGeneration state.Generation
                )

                lastGeneration <- state.Generation

                Assert.True(
                    state.Version.NextFileNumber >= lastFileNumber,
                    sprintf "NextFileNumber が戻りました: %d -> %d" lastFileNumber state.Version.NextFileNumber
                )

                lastFileNumber <- state.Version.NextFileNumber

                match state.LastCompactionError with
                | Some e -> Assert.Fail(sprintf "compaction が失敗: %s" (DbError.toDisplayString e))
                | None -> ()

            // 現在のVersionをpinしてから検査する（検査中にretireされない）。
            let pinnedCheck () =
                let state, lease = host.AcquireCall()
                use _ = lease
                checkVersion state

            let expireLeases () =
                let next = ResizeArray<int * System.IDisposable * RowStore>()

                for remaining, lease, view in leases do
                    if remaining <= 1 then
                        lease.Dispose()
                    else
                        next.Add((remaining - 1, lease, view))

                leases.Clear()
                leases.AddRange next

            let readAt (requireHit: bool) (view: RowStore) =
                if written > 0 then
                    let key = rnd.Next(1, written + 1)

                    match RowStoreScan.getAtMasked "t" (intKey key) [| true |] None view |> ok with
                    | Some row -> Assert.Equal<SqlValue>(SqlValue.Int(int64 key), row.[0])
                    | None -> Assert.False(requireHit, sprintf "キー %d が pin 済みの state から読めません" key)

            try
                for step in 1..operations do
                    expireLeases ()

                    match rnd.Next 100 with
                    | n when n < 55 ->
                        written <- written + 1
                        current <- writeOne current written
                    | n when n < 80 ->
                        // 保持中のleaseがあれば、その古いstateから読む（Noneもあり得る）。
                        if leases.Count > 0 then
                            let _, _, view = leases.[rnd.Next(leases.Count)]
                            readAt false view
                        else
                            let state, lease = host.AcquireCall()
                            use _ = lease

                            readAt
                                true
                                { store with
                                    Engine = store.Engine.WithHostState state
                                }
                    | n when n < 92 ->
                        // leaseを数操作ぶん保持してretire / sweepを揺らす。
                        let state, lease = host.AcquireCall()

                        leases.Add(
                            (rnd.Next(1, 6),
                             lease,
                             { store with
                                 Engine = store.Engine.WithHostState state
                             })
                        )
                    | _ -> Thread.Sleep(rnd.Next(0, 2))

                    if step % 25 = 0 then
                        pinnedCheck ()
            finally
                for _, lease, _ in leases do
                    lease.Dispose()

                leases.Clear()

            waitIdle host
            pinnedCheck ()

            // 最終状態からは全キーが読める（欠落・torn writeが無い）。
            let refreshed = refresh current

            for i in 1..written do
                match RowStoreScan.getAtMasked "t" (intKey i) [| true |] None refreshed |> ok with
                | Some row -> Assert.Equal<SqlValue>(SqlValue.Int(int64 i), row.[0])
                | None -> Assert.Fail(sprintf "キー %d が読めません" i)
        finally
            RowStoreOpen.close current |> ignore)

[<Fact>]
let ``RowStoreScan.scanAtRawMasked: 正常終了でScanScopeの登録が外れる`` () =
    withDir "bg-scan-scope" (fun dir ->
        let store = openBackground dir 1 None

        try
            let mutable current = store

            for i in 1..4 do
                current <- writeOne current i

            let host = expectSome "store.Host" store.Host
            waitIdle host

            let snapStore, lease = RowStoreScan.acquireSnapshot current
            let scope = ScanScope()

            let scan =
                ok (RowStoreScan.scanAtRawMasked "t" [||] 0 [||] None (Some scope) snapStore)

            let rows = ok (SstScan.toArray scan)
            Assert.NotEmpty rows
            Assert.Equal(0, scope.ActiveCount)
            lease.Dispose()
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``VersionCoordinator: compaction結果をMANIFESTへ反映してVersionを公開する（ストレージ非依存）`` () =
    let removed = fmd 1L 0 1 1
    let added = fmd 10L 1 1 2
    let state = fakeStorageState ()

    state.CompactResult <-
        Ok
            { emptyCompactionResult with
                Added = [ added ]
                Removed = [ removed ]
            }

    state.ManifestResult <- ManifestApplyResult.Applied(Version.Empty, 2L<manifestNo>)

    let host = coordinatorWith [ removed ] (fakeStorage state)
    host.RunCycleOnce()
    Assert.Equal(1, state.ApplyCalls.Count)
    Assert.Equal<FileNumber list>([ added.FileNumber ], state.ApplyCalls.[0].AddedFiles |> List.map _.FileNumber)
    Assert.Equal<FileNumber list>([ removed.FileNumber ], state.ApplyCalls.[0].DeletedFiles |> List.map _.FileNumber)

    let files =
        Version.allFiles host.Current.Version |> List.map _.FileNumber |> Set.ofList

    Assert.True(Set.contains added.FileNumber files, "追加したファイルが公開されていません")
    Assert.False(Set.contains removed.FileNumber files, "削除したファイルがまだ公開されています")
    Assert.Equal<ManifestNumber>(2L<manifestNo>, host.Current.ManifestNumber)
    Assert.Empty state.DeletedOutputs
    Assert.Equal<FileNumber list>([ removed.FileNumber ], state.DeletedFiles |> Seq.toList)

[<Fact>]
let ``VersionCoordinator: pin中の入力はleaseを解放するまで削除しない（ストレージ非依存）`` () =
    let removed = fmd 1L 0 1 1
    let state = fakeStorageState ()

    state.CompactResult <-
        Ok
            { emptyCompactionResult with
                Removed = [ removed ]
            }

    state.ManifestResult <- ManifestApplyResult.Applied(Version.Empty, 2L<manifestNo>)

    let host = coordinatorWith [ removed ] (fakeStorage state)
    let _, lease = host.AcquireCall()
    host.RunCycleOnce()
    Assert.Empty state.DeletedFiles

    lease.Dispose()
    Assert.Equal<FileNumber list>([ removed.FileNumber ], state.DeletedFiles |> Seq.toList)

[<Fact>]
let ``VersionCoordinator: NotAppliedなら出力を削除してエラーを残す（ストレージ非依存）`` () =
    let added = fmd 10L 1 1 2
    let state = fakeStorageState ()

    state.CompactResult <-
        Ok
            { emptyCompactionResult with
                Added = [ added ]
            }

    state.ManifestResult <- ManifestApplyResult.NotApplied(DbError.create ErrorKind.IoError "injected")

    let host = coordinatorWith [] (fakeStorage state)
    host.RunCycleOnce()
    Assert.Equal<FileNumber list>([ added.FileNumber ], state.DeletedOutputs |> Seq.toList)
    Assert.True(host.LastCompactionError.IsSome, "NotApplied が診断に残っていません")
    Assert.Empty state.DeletedFiles

[<Fact>]
let ``VersionCoordinator: UnknownはOpenManifestの結果で適用済みを判定する（ストレージ非依存）`` () =
    let removed = fmd 1L 0 1 1
    let added = fmd 10L 1 1 2
    let initial = Version.addFile removed Version.Empty

    let expected =
        VersionEdit.apply
            initial
            {
                AddedFiles = [ added ]
                DeletedFiles = [ removed ]
            }

    let state = fakeStorageState ()

    state.CompactResult <-
        Ok
            { emptyCompactionResult with
                Added = [ added ]
                Removed = [ removed ]
            }

    state.ManifestResult <- ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected")
    state.OpenResult <- Ok(expected, 3L<manifestNo>)
    let host = coordinatorWith [ removed ] (fakeStorage state)
    host.RunCycleOnce()
    Assert.True(host.LastCompactionError.IsNone, "適用済みの Unknown がエラーとして残っています")
    Assert.Equal<ManifestNumber>(3L<manifestNo>, host.Current.ManifestNumber)
    Assert.Empty state.DeletedOutputs
    Assert.Equal<FileNumber list>([ removed.FileNumber ], state.DeletedFiles |> Seq.toList)

[<Fact>]
let ``VersionCoordinator: 未適用のUnknownは出力を削除する（ストレージ非依存）`` () =
    let removed = fmd 1L 0 1 1
    let added = fmd 10L 1 1 2
    let state = fakeStorageState ()

    state.CompactResult <-
        Ok
            { emptyCompactionResult with
                Added = [ added ]
                Removed = [ removed ]
            }

    state.ManifestResult <- ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected")
    state.OpenResult <- Ok(Version.Empty, 3L<manifestNo>)
    let host = coordinatorWith [ removed ] (fakeStorage state)
    host.RunCycleOnce()
    Assert.True(host.LastCompactionError.IsSome, "未適用の Unknown が診断に残っていません")
    Assert.Equal<ManifestNumber>(3L<manifestNo>, host.Current.ManifestNumber)
    Assert.Equal<FileNumber list>([ added.FileNumber ], state.DeletedOutputs |> Seq.toList)
    Assert.Empty state.DeletedFiles

[<Fact>]
let ``VersionCoordinator: compactionの失敗はMANIFESTへ書かない（ストレージ非依存）`` () =
    let removed = fmd 1L 0 1 1
    let state = fakeStorageState ()
    state.CompactResult <- Error(DbError.create ErrorKind.IoError "compact-failed")

    let host = coordinatorWith [ removed ] (fakeStorage state)
    host.RunCycleOnce()
    Assert.True(host.LastCompactionError.IsSome, "compaction の失敗が診断に残っていません")
    Assert.Empty state.ApplyCalls
    Assert.Empty state.DeletedFiles

[<Fact>]
let ``VersionCoordinator: DeleteFileの失敗はretiredとして残し、次のsweepで再試行する（ストレージ非依存）`` () =
    let removed = fmd 1L 0 1 1
    let state = fakeStorageState ()

    state.CompactResult <-
        Ok
            { emptyCompactionResult with
                Removed = [ removed ]
            }

    state.ManifestResult <- ManifestApplyResult.Applied(Version.Empty, 2L<manifestNo>)
    state.DeleteSucceeds <- false

    let host = coordinatorWith [ removed ] (fakeStorage state)
    host.RunCycleOnce()
    Assert.Empty state.DeletedFiles

    let files =
        Version.allFiles host.Current.Version |> List.map _.FileNumber |> Set.ofList

    Assert.False(Set.contains removed.FileNumber files, "削除したファイルがVersionに残っています")

    state.DeleteSucceeds <- true
    state.CompactResult <- Ok emptyCompactionResult
    host.RunCycleOnce()
    Assert.Equal<FileNumber list>([ removed.FileNumber ], state.DeletedFiles |> Seq.toList)

[<Fact>]
let ``VersionCoordinator: Unknownで適用済みなら現在VersionのReadInfoを保持する（ストレージ非依存）`` () =
    let removed = fmd 1L 0 1 1
    let added = fmd 10L 1 1 2
    let initial = Version.addFile removed Version.Empty

    let readInfo =
        {
            Path = "sentinel.sst"
            FormatVersion = 6
            Cache = None
            Index = [||]
            MinKey = added.Smallest
            MaxKey = added.Largest
            Bloom = None
            EntryCount = added.EntryCount
            MaxSeqNo = added.MaxSeqNo
        }

    let addedWithInfo = { added with ReadInfo = Some readInfo }

    let reopened =
        VersionEdit.apply
            initial
            {
                AddedFiles = [ added ]
                DeletedFiles = [ removed ]
            }

    let state = fakeStorageState ()

    state.CompactResult <-
        Ok
            { emptyCompactionResult with
                Added = [ addedWithInfo ]
                Removed = [ removed ]
            }

    state.ManifestResult <- ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected")
    state.OpenResult <- Ok(reopened, 4L<manifestNo>)
    let host = coordinatorWith [ removed ] (fakeStorage state)
    host.RunCycleOnce()

    let published =
        Version.allFiles host.Current.Version
        |> List.find (fun f -> f.FileNumber = added.FileNumber)

    Assert.True(published.ReadInfo.IsSome, "再オープン結果ではなく、現在VersionのReadInfoを使うべきです")
    Assert.Equal<ManifestNumber>(4L<manifestNo>, host.Current.ManifestNumber)

[<Fact>]
let ``VersionCoordinator: AcquireCallはinstallGateを待たない（ストレージ非依存）`` () =
    let state = fakeStorageState ()
    let host = coordinatorWith [ fmd 1L 0 1 1 ] (fakeStorage state)
    use held = new ManualResetEventSlim false
    use release = new ManualResetEventSlim false

    let holder =
        System.Threading.Tasks.Task.Factory.StartNew(
            (fun () ->
                host.WithInstallGate(fun () ->
                    held.Set()
                    release.Wait 10000 |> ignore)),
            System.Threading.CancellationToken.None,
            System.Threading.Tasks.TaskCreationOptions.LongRunning,
            System.Threading.Tasks.TaskScheduler.Default
        )

    try
        Assert.True(held.Wait 5000, "installGate を取得できません")

        let acquired =
            System.Threading.Tasks.Task.Run(fun () ->
                let _, lease = host.AcquireCall()
                lease.Dispose()
                true)

        Assert.True(acquired.Wait 5000, "AcquireCall が installGate を待っています")
    finally
        release.Set()

    Assert.True(holder.Wait 5000)

[<Fact>]
let ``VersionCoordinator: 診断情報と再試行要求を公開する（ストレージ非依存）`` () =
    let state = fakeStorageState ()
    let host = coordinatorWith [] (fakeStorage state)

    try
        host.Start()
        host.Signal()
        waitIdle host
        Assert.True host.LastCompactionError.IsNone
        host.Signal()
        waitIdle host
        Assert.True host.LastCompactionError.IsNone
    finally
        host.Shutdown()

[<Fact>]
let ``VersionCoordinator: Pendingが残った状態でもShutdownが完了する（ストレージ非依存）`` () =
    let state = fakeStorageState ()
    let host = coordinatorWith [] (fakeStorage state)

    try
        host.Start()
        host.Signal()
        waitIdle host

        // workerがsignalを消費した直後にPendingだけが残った状態を再現する。
        // ShutdownがPendingを見て起床を省略すると、worker joinが永久に待つ。
        host.MarkPendingWithoutSignal()
        let closing = System.Threading.Tasks.Task.Run(fun () -> host.Shutdown())
        Assert.True(closing.Wait 10000, "Pending が残っていると Shutdown が完了しません")
    finally
        host.Shutdown()

[<Fact>]
let ``VersionCoordinator: 凍結memtableをSSTableへ反映して公開する（ストレージ非依存）`` () =
    let batch = { Id = 1L; Mem = Memtable.Empty }
    let meta = fmd 10L 0 1 2
    let state = fakeStorageState ()
    state.ManifestResult <- ManifestApplyResult.Applied(Version.Empty, 2L<manifestNo>)
    let ops = { WriteFrozen = fun _ _ -> ret meta }
    let host = coordinatorWithFrozen [ batch ] (fakeStorage state) ops
    host.RunCycleOnce()
    Assert.Empty host.Current.Frozen
    Assert.Equal<FileNumber list>([ meta.FileNumber ], Version.allFiles host.Current.Version |> List.map _.FileNumber)
    Assert.True host.LastCompactionError.IsNone
    Assert.Equal(1, state.ApplyCalls.Count)
    Assert.Empty state.DeletedOutputs

[<Fact>]
let ``VersionCoordinator: 凍結memtableの書き出し失敗は診断に残して保持する（ストレージ非依存）`` () =
    let batch = { Id = 1L; Mem = Memtable.Empty }
    let state = fakeStorageState ()

    let ops =
        {
            WriteFrozen = fun _ _ -> Error(DbError.create ErrorKind.IoError "write-failed")
        }

    let host = coordinatorWithFrozen [ batch ] (fakeStorage state) ops
    host.RunCycleOnce()
    Assert.True host.LastCompactionError.IsSome
    Assert.Equal(1, host.Current.Frozen.Length)
    Assert.Empty state.ApplyCalls

[<Fact>]
let ``VersionCoordinator: 凍結memtableのNotAppliedは出力を削除して保持する（ストレージ非依存）`` () =
    let batch = { Id = 1L; Mem = Memtable.Empty }
    let meta = fmd 10L 0 1 2
    let state = fakeStorageState ()
    state.ManifestResult <- ManifestApplyResult.NotApplied(DbError.create ErrorKind.IoError "injected")
    let ops = { WriteFrozen = fun _ _ -> ret meta }
    let host = coordinatorWithFrozen [ batch ] (fakeStorage state) ops
    host.RunCycleOnce()
    Assert.Equal<FileNumber list>([ meta.FileNumber ], state.DeletedOutputs |> Seq.toList)
    Assert.True host.LastCompactionError.IsSome
    Assert.Equal(1, host.Current.Frozen.Length)

[<Fact>]
let ``VersionCoordinator: 凍結memtableのUnknownはOpenManifestが含めば公開済みと判定する（ストレージ非依存）`` () =
    let batch = { Id = 1L; Mem = Memtable.Empty }
    let meta = fmd 10L 0 1 2
    let state = fakeStorageState ()
    state.ManifestResult <- ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected")
    state.OpenResult <- Ok(Version.addFile meta Version.Empty, 3L<manifestNo>)
    let ops = { WriteFrozen = fun _ _ -> ret meta }
    let host = coordinatorWithFrozen [ batch ] (fakeStorage state) ops
    host.RunCycleOnce()
    Assert.Empty host.Current.Frozen
    Assert.True host.LastCompactionError.IsNone
    Assert.Equal<ManifestNumber>(3L<manifestNo>, host.Current.ManifestNumber)
    Assert.Empty state.DeletedOutputs

[<Fact>]
let ``VersionCoordinator: 凍結memtableのUnknownが未適用ならエラーを残す（ストレージ非依存）`` () =
    let batch = { Id = 1L; Mem = Memtable.Empty }
    let meta = fmd 10L 0 1 2
    let state = fakeStorageState ()
    state.ManifestResult <- ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected")
    state.OpenResult <- Ok(Version.Empty, 3L<manifestNo>)
    let ops = { WriteFrozen = fun _ _ -> ret meta }
    let host = coordinatorWithFrozen [ batch ] (fakeStorage state) ops
    host.RunCycleOnce()
    Assert.True host.LastCompactionError.IsSome
    Assert.Equal(1, host.Current.Frozen.Length)

[<Fact>]
let ``VersionCoordinator: 先に公開解除された凍結memtableの出力は削除する（ストレージ非依存）`` () =
    let batch = { Id = 1L; Mem = Memtable.Empty }
    let meta = fmd 10L 0 1 2
    let state = fakeStorageState ()
    let mutable hostRef: VersionCoordinator option = None

    let ops =
        {
            WriteFrozen =
                fun _ _ ->
                    hostRef.Value.Publish(fun s -> { s with Frozen = [] }) |> ignore
                    ret meta
        }

    let host = coordinatorWithFrozen [ batch ] (fakeStorage state) ops
    hostRef <- Some host
    host.RunCycleOnce()
    Assert.Empty state.ApplyCalls
    Assert.Equal<FileNumber list>([ meta.FileNumber ], state.DeletedOutputs |> Seq.toList)
    Assert.Empty host.Current.Frozen
    Assert.True host.LastCompactionError.IsNone

[<Fact>]
let ``RowStore: BackgroundFlushで凍結したmemtableをflushNowが書き出す`` () =
    withDir "bg-frozen-flushnow" (fun dir ->
        let options =
            { RowStoreOptions.Background with
                EngineOptions =
                    { StorageEngineOpenOptions.Default with
                        MemLimitBytes = Some 1
                        BackgroundFlush = true
                    }
            }

        let store = ok (RowStoreOpen.openStoreWithBackgroundOptions options dir)

        try
            let host = expectSome "store.Host" store.Host

            let store1 =
                ok (
                    RowStoreWrite.writeBatchesWithCommitSeqWith
                        0UL
                        false
                        0UL
                        [ ("t", [| Entry.put (intKey 1) 1UL (intRow 1) |]) ]
                        store
                )

            let store2 =
                ok (
                    RowStoreWrite.writeBatchesWithCommitSeqWith
                        0UL
                        false
                        0UL
                        [ ("t", [| Entry.put (intKey 2) 2UL (intRow 2) |]) ]
                        store1
                )

            Assert.Equal(2, host.Current.Frozen.Length)
            Assert.Equal(0, (Version.filesAt 0 host.Current.Version).Length)

            let flushed, error = ok (RowStoreWrite.flushNow store2)
            Assert.True(error.IsNone, sprintf "flushNowがエラー: %A" error)
            Assert.Empty host.Current.Frozen
            Assert.Equal(2, (Version.filesAt 0 host.Current.Version).Length)

            let refreshed =
                { flushed with
                    Engine = flushed.Engine.WithHostState host.Current
                }

            Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey 1) [||] None refreshed)).IsSome)
            Assert.True((ok (RowStoreScan.getAtMasked "t" (intKey 2) [||] None refreshed)).IsSome)
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``VersionCoordinator: compaction失敗は周期的にbackoffして再試行する`` () =
    let mutable attempts = 0

    let storage: CoordinatorStorage =
        {
            ApplyManifest = fun _ _ _ -> ManifestApplyResult.NotApplied(DbError.create ErrorKind.IoError "unused")
            OpenManifest = fun () -> Ok(Version.Empty, 1L<manifestNo>)
            Compact = fun _ _ _ _ -> Ok emptyCompactionResult
            CompactReserved =
                fun _ _ _ _ _ _ _ ->
                    attempts <- attempts + 1

                    if attempts = 1 then
                        Error(DbError.create ErrorKind.IoError "compact-failed")
                    else
                        Ok emptyCompactionResult
            CompactForce = fun _ _ _ _ _ _ _ -> Ok emptyCompactionResult
            HasForceJob = fun _ _ -> false
            DeleteOutputs = fun _ -> ()
            DeleteFile = fun _ -> true
        }

    let schedule =
        { CoordinatorSchedule.Default with
            WakeIntervalMs = 20
            MaxBackoffMs = 80
        }

    let host = coordinatorWithSchedule Version.Empty storage schedule

    try
        host.Start()
        host.Signal()
        Assert.True(System.Threading.SpinWait.SpinUntil((fun () -> attempts >= 2), 10000), "backoff後に再試行されません")

        Assert.True(
            System.Threading.SpinWait.SpinUntil((fun () -> host.LastCompactionError.IsNone), 5000),
            "再試行後もエラーが残っています"
        )
    finally
        host.Shutdown()

[<Fact>]
let ``VersionCoordinator: L0StopThresholdを超えると書き込みをCapacityErrorで拒否する（ストレージ非依存）`` () =
    let state = fakeStorageState ()
    let version = Version.addFile (fmd 1L 0 1 1) Version.Empty

    let schedule =
        { CoordinatorSchedule.Default with
            L0StopThreshold = 1
        }

    let host = coordinatorWithSchedule version (fakeStorage state) schedule
    expectErrorKind ErrorKind.CapacityError "L0上限を拒否しません" (host.CheckWritePressure())

[<Fact>]
let ``VersionCoordinator: L0SlowdownThresholdではしきい値を下回るまで待つ（ストレージ非依存）`` () =
    let state = fakeStorageState ()
    let version = Version.addFile (fmd 1L 0 1 1) Version.Empty

    let schedule =
        { CoordinatorSchedule.Default with
            L0SlowdownThreshold = 1
        }

    let host = coordinatorWithSchedule version (fakeStorage state) schedule
    let waiting = System.Threading.Tasks.Task.Run(fun () -> host.CheckWritePressure())
    Assert.False(waiting.Wait 50, "L0 slowdownが待機していません")
    host.Publish(fun s -> { s with Version = Version.Empty }) |> ignore
    Assert.True(waiting.Wait 5000, "L0 slow downが解消しません")
    ok waiting.Result

[<Fact>]
let ``VersionCoordinator: WaitForWritePressureはslowdownだけ待ち、stopしきい値では待たない（ストレージ非依存）`` () =
    let version = Version.addFile (fmd 1L 0 1 1) Version.Empty

    let slowdownHost =
        coordinatorWithSchedule
            version
            (fakeStorage (fakeStorageState ()))
            { CoordinatorSchedule.Default with
                L0SlowdownThreshold = 1
            }

    let waiting =
        System.Threading.Tasks.Task.Run(fun () -> slowdownHost.WaitForWritePressure())

    Assert.False(waiting.Wait 50, "L0 slowdownが待機していません")
    slowdownHost.Publish(fun s -> { s with Version = Version.Empty }) |> ignore
    Assert.True(waiting.Wait 5000, "L0 slow downが解消しません")
    ok waiting.Result

    let stopHost =
        coordinatorWithSchedule
            version
            (fakeStorage (fakeStorageState ()))
            { CoordinatorSchedule.Default with
                L0StopThreshold = 1
            }

    ok (stopHost.WaitForWritePressure())
    expectErrorKind ErrorKind.CapacityError "stopしきい値で拒否しません" (stopHost.CheckWritePressureNonBlocking())

[<Fact>]
let ``VersionCoordinator: 凍結memtableが上限なら書き込みをCapacityErrorで拒否する（ストレージ非依存）`` () =
    let batch = { Id = 1L; Mem = Memtable.Empty }

    let initial =
        { PublishedState.initial Version.Empty 1L<manifestNo> with
            Frozen = [ batch ]
        }

    let host =
        new VersionCoordinator(
            initial,
            (fun () -> None),
            fakeStorage (fakeStorageState ()),
            schedule =
                { CoordinatorSchedule.Default with
                    MaxFrozenCount = 1
                }
        )

    expectErrorKind ErrorKind.CapacityError "凍結数の上限を拒否しません" (host.CheckWritePressure())
    expectErrorKind ErrorKind.CapacityError "凍結数の上限を拒否しません" (host.CheckWritePressureNonBlocking())

[<Fact>]
let ``VersionCoordinator: WaitForWritePressureは凍結memtableが減るまで待つ（ストレージ非依存）`` () =
    let batch = { Id = 1L; Mem = Memtable.Empty }

    let initial =
        { PublishedState.initial Version.Empty 1L<manifestNo> with
            Frozen = [ batch ]
        }

    let host =
        new VersionCoordinator(
            initial,
            (fun () -> None),
            fakeStorage (fakeStorageState ()),
            schedule =
                { CoordinatorSchedule.Default with
                    MaxFrozenCount = 1
                }
        )

    let waiting = System.Threading.Tasks.Task.Run(fun () -> host.WaitForWritePressure())
    Assert.False(waiting.Wait 50, "凍結memtableのbackpressureが待機していません")

    host.Publish(fun s -> { s with Frozen = [] }) |> ignore
    Assert.True(waiting.Wait 5000, "凍結memtableのbackpressureが解消しません")
    ok waiting.Result

[<Fact>]
let ``VersionCoordinator: CompactionWorkers=2は独立入力を並列にcompactionする（ストレージ非依存）`` () =
    let f1 = fmd 10L 0 1 2
    let f2 = fmd 11L 0 3 4
    let version = Version.addFile f1 (Version.addFile f2 Version.Empty)

    // 2つのworkerが同時にCompactReservedへ入ることをバリアで確認する。
    let both = new System.Threading.CountdownEvent(2)
    let mutable concurrent = 0

    let storage: CoordinatorStorage =
        {
            ApplyManifest =
                fun _ version edit -> ManifestApplyResult.Applied(VersionEdit.apply version edit, 1L<manifestNo>)
            OpenManifest = fun () -> Ok(version, 1L<manifestNo>)
            Compact = fun _ _ _ _ -> Ok emptyCompactionResult
            CompactForce = fun _ _ _ _ _ _ _ -> Ok emptyCompactionResult
            HasForceJob = fun _ _ -> false
            CompactReserved =
                fun v _ _ _ isReserved tryReserve _ ->
                    match v.Files.[0] |> Array.tryFind (fun f -> not (isReserved f.FileNumber)) with
                    | None -> Ok emptyCompactionResult
                    | Some f ->
                        if tryReserve [ f ] then
                            both.Signal() |> ignore

                            if both.Wait 2000 then
                                System.Threading.Interlocked.Exchange(&concurrent, 1) |> ignore

                            Ok
                                {
                                    Added =
                                        [
                                            { f with
                                                FileNumber = 100L + f.FileNumber
                                                Level = 1
                                            }
                                        ]
                                    Removed = [ f ]
                                    DroppedVersions = 0
                                    DroppedTombstones = 0
                                }
                        else
                            Ok emptyCompactionResult
            DeleteOutputs = fun _ -> ()
            DeleteFile = fun _ -> true
        }

    let schedule =
        { CoordinatorSchedule.Default with
            WakeIntervalMs = 20
            CompactionWorkers = 2
        }

    let host = coordinatorWithSchedule version storage schedule

    try
        host.Start()
        host.Signal()
        Assert.True(SpinWait.SpinUntil((fun () -> concurrent = 1), 10000), "2つのcompactionが並列に実行されません")
        Assert.True(SpinWait.SpinUntil((fun () -> host.IsIdle), 10000), "workerがidleになりません")
        let v = host.Current.Version
        Assert.Equal(0, v.Files.[0].Length)
        Assert.Equal(2, v.Files.[1].Length)
    finally
        host.Shutdown()

[<Fact>]
let ``VersionCoordinator: VACUUMはinstallできなければエラーを返す（ストレージ非依存）`` () =
    let removed = fmd 1L 6 1 1
    let added = fmd 10L 6 1 2
    let state = fakeStorageState ()
    state.ForceJobAvailable <- true

    state.CompactResult <-
        Ok
            { emptyCompactionResult with
                Added = [ added ]
                Removed = [ removed ]
            }

    state.ManifestResult <- ManifestApplyResult.NotApplied(DbError.create ErrorKind.IoError "injected")
    let host = coordinatorWith [ removed ] (fakeStorage state)

    match host.Vacuum() with
    | Error e -> Assert.Equal(ErrorKind.IoError, e.Kind)
    | Ok() -> Assert.Fail "VACUUMはinstall失敗をエラーにするはず"

    Assert.True host.LastCompactionError.IsSome

[<Fact>]
let ``VersionCoordinator: background flushとcompactionを観測へ記録する（ストレージ非依存）`` () =
    let flushEntries = ResizeArray<LogEntry>()
    let batch = { Id = 1L; Mem = Memtable.Empty }
    let meta = fmd 10L 0 1 2
    let flushState = fakeStorageState ()
    flushState.ManifestResult <- ManifestApplyResult.Applied(Version.Empty, 2L<manifestNo>)
    let ops = { WriteFrozen = fun _ _ -> ret meta }
    let published = PublishedState.initial Version.Empty 1L<manifestNo>

    let flushHost =
        new VersionCoordinator(
            { published with Frozen = [ batch ] },
            (fun () -> None),
            fakeStorage flushState,
            frozenFlush = ops,
            observability =
                {
                    OnLog = Some(fun e -> flushEntries.Add e)
                }
        )

    flushHost.RunCycleOnce()
    Assert.Contains(flushEntries, fun e -> e.Operation = "flush" && e.Level = "info")

    let compactionEntries = ResizeArray<LogEntry>()
    let removed = fmd 1L 0 1 1
    let added = fmd 10L 1 1 2
    let state = fakeStorageState ()

    state.CompactResult <-
        Ok
            { emptyCompactionResult with
                Added = [ added ]
                Removed = [ removed ]
            }

    state.ManifestResult <- ManifestApplyResult.Applied(Version.Empty, 2L<manifestNo>)
    let version = Version.addFile removed Version.Empty

    let compactionHost =
        new VersionCoordinator(
            PublishedState.initial version 1L<manifestNo>,
            (fun () -> None),
            fakeStorage state,
            observability =
                {
                    OnLog = Some(fun e -> compactionEntries.Add e)
                }
        )

    compactionHost.RunCycleOnce()
    Assert.Contains(compactionEntries, fun e -> e.Operation = "compaction" && e.Level = "info")
