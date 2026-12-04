// ===========================================================================
// VersionCoordinatorTests — VersionCoordinator / background compactionの縦切りテスト。
// ===========================================================================

module RykDb.VersionCoordinatorTests

open System.Diagnostics
open System.IO
open System.Threading
open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private openBackgroundWith dir options =
    ok (RowStore.openStoreWithOptions options dir)

let private openBackground dir memLimit scanHook =
    openBackgroundWith
        dir
        { RowStoreOptions.Background with
            MemLimitBytes = Some memLimit
            ScanHook = scanHook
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
    ok (RowStore.writeBatches [ ("t", [| Entry.put (intKey i) seqNo (intRow i) |]) ] store)

let private writeOne (store: RowStore) (i: int) = writeWithSeq store (uint64 i) i

let private refresh (store: RowStore) =
    match store.Host with
    | None -> store
    | Some host ->
        let state = host.Current

        { store with
            Engine = store.Engine.WithHostState state
        }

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
            Assert.True((ok (RowStore.getAtMasked "t" (intKey 1) [||] None refreshed)).IsSome)
        finally
            RowStore.close store |> ignore)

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
            RowStore.close current |> ignore)

[<Fact>]
let ``background compaction: 読み取り中のファイルは削除されず、lease解放後に削除される`` () =
    withDir "bg-refcount" (fun dir ->
        let store =
            openBackgroundWith
                dir
                { RowStoreOptions.Background with
                    MemLimitBytes = Some 1
                    Compaction = Some forceL1Compaction
                    DeferDeletes = false
                }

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

            retired
            |> List.iter (fun n -> Assert.True(File.Exists(FileMetaData.path dir n)))

            lease.Dispose()

            retired
            |> List.iter (fun n -> Assert.False(File.Exists(FileMetaData.path dir n)))
        finally
            RowStore.close store |> ignore)

[<Fact>]
let ``background compaction: 途中で捨てた走査のVersion pinも解放される`` () =
    withDir "bg-scan-partial-dispose" (fun dir ->
        let store =
            openBackgroundWith
                dir
                { RowStoreOptions.Background with
                    MemLimitBytes = Some 1
                    Compaction = Some forceL1Compaction
                    DeferDeletes = false
                }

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
            let scan = ok (RowStore.scanKeys "t" [||] 0 latest)

            let rest =
                match SstScan.next scan with
                | Ok(Some(_, rest)) -> rest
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

            retired
            |> List.iter (fun n -> Assert.False(File.Exists(FileMetaData.path dir n), sprintf "%d の pin が残っています" n))
        finally
            RowStore.close store |> ignore)

[<Fact>]
let ``background compaction: AcquireCallはinstallGateを待たない`` () =
    withDir "bg-acquire-no-gate" (fun dir ->
        let store = openBackground dir 1 None

        try
            let host = expectSome "store.Host" store.Host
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
        finally
            RowStore.close store |> ignore)

[<Fact>]
let ``background compaction: 診断情報と再試行要求を公開する`` () =
    withDir "bg-diagnostics" (fun dir ->
        let store = openBackground dir 1 None

        try
            let host = expectSome "store.Host" store.Host
            waitIdle host
            Assert.True host.LastCompactionError.IsNone
            host.Signal()
            waitIdle host
            Assert.True host.LastCompactionError.IsNone
        finally
            RowStore.close store |> ignore)

[<Fact>]
let ``RowStore.scanAtRawMasked: 正常終了でScanScopeの登録が外れる`` () =
    withDir "bg-scan-scope" (fun dir ->
        let store = openBackground dir 1 None

        try
            let mutable current = store

            for i in 1..4 do
                current <- writeOne current i

            let host = expectSome "store.Host" store.Host
            waitIdle host

            let snapStore, lease = RowStore.acquireSnapshot current
            let scope = ScanScope()
            let scan = ok (RowStore.scanAtRawMasked "t" [||] 0 [||] None (Some scope) snapStore)
            let rows = ok (SstScan.toArray scan)
            Assert.NotEmpty rows
            Assert.Equal(0, scope.ActiveCount)
            lease.Dispose()
        finally
            RowStore.close store |> ignore)

[<Fact>]
let ``background compaction: MANIFESTの結果が不明でも再読で未反映を判定して出力を消す`` () =
    withDir "bg-manifest-unknown" (fun dir ->
        // installは常にUnknownを返し、MANIFESTには何も書かない。
        let hook (_: VersionEdit) =
            Some(ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected"))

        let store =
            openBackgroundWith
                dir
                { RowStoreOptions.Background with
                    MemLimitBytes = Some 1
                    Compaction = Some forceL1Compaction
                    ManifestApplyHook = Some hook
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

            // MANIFESTを読み直して未反映と判定したので、compaction出力は残らない。
            let referenced =
                Version.allFiles host.Current.Version |> List.map _.FileNumber |> Set.ofList

            let unreferenced =
                System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension)
                |> Array.map (System.IO.Path.GetFileNameWithoutExtension >> int64)
                |> Array.filter (fun n -> not (Set.contains n referenced))

            Assert.Empty unreferenced
        finally
            RowStore.close current |> ignore

        // 再オープンでき、行も読める。出力は消えているので .orphansにも残らない。
        // ここは同期モードで開き、背景compactionの削除と読み取りを競合させない。
        let reopened = ok (RowStore.openStore dir)
        let refreshed = refresh reopened

        for i in 1..4 do
            Assert.True((ok (RowStore.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)

        let orphans = System.IO.Path.Combine(dir, ".orphans")

        let orphanCount =
            if System.IO.Directory.Exists orphans then
                System.IO.Directory.GetFiles(orphans, "*" + FileMetaData.SstExtension).Length
            else
                0

        Assert.Equal(0, orphanCount)
        ok (RowStore.close reopened) |> ignore)

[<Fact>]
let ``background compaction: 再読でCURRENTが切り替わったらManifestNumberも追随する`` () =
    withDir "bg-manifest-unknown-rollback" (fun dir ->
        // Unknownを返す前にMANIFESTの末尾を書きかけにする。
        // 再読は末尾を切り捨てて新しいMANIFESTへスナップショットし、CURRENTを切り替える。
        let mutable torn = false

        let hook (_: VersionEdit) =
            if not torn then
                torn <- true

                match System.IO.Directory.GetFiles(dir, "MANIFEST-*") with
                | [||] -> ()
                | manifests -> System.IO.File.AppendAllText(Array.sort manifests |> Array.last, "!!!")

            Some(ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected-torn"))

        let store =
            openBackgroundWith
                dir
                { RowStoreOptions.Background with
                    MemLimitBytes = Some 1
                    Compaction = Some forceL1Compaction
                    ManifestApplyHook = Some hook
                }

        let mutable current = store

        try
            for i in 1..4 do
                current <- writeOne current i

            let host = expectSome "store.Host" store.Host
            waitIdle host

            let expected =
                match Manifest.openOrCreate dir with
                | Ok(_, manifestNumber) -> manifestNumber
                | Error e -> failwithf "MANIFEST を開けません: %s" (DbError.toDisplayString e)

            // 古い番号のままだと、以後のflushがCURRENTの指さないMANIFESTへ追記する。
            Assert.Equal<ManifestNumber>(expected, host.Current.ManifestNumber)

            let refreshed = refresh current

            for i in 1..4 do
                Assert.True((ok (RowStore.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)
        finally
            RowStore.close current |> ignore)

[<Fact>]
let ``background compaction: MANIFEST反映済みのUnknownでもReadInfoを失わない`` () =
    withDir "bg-manifest-unknown-applied" (fun dir ->
        // MANIFESTには実際に反映するが、結果はUnknownを返す。
        let hook (edit: VersionEdit) =
            match Manifest.openOrCreate dir with
            | Ok(version, manifestNumber) -> Manifest.logAndApplyWithOutcome dir manifestNumber version edit |> ignore
            | Error _ -> ()

            Some(ManifestApplyResult.Unknown(DbError.create ErrorKind.IoError "injected-after-apply"))

        let store =
            openBackgroundWith
                dir
                { RowStoreOptions.Background with
                    MemLimitBytes = Some 1
                    Compaction = Some forceL1Compaction
                    ManifestApplyHook = Some hook
                }

        let mutable current = store

        try
            for i in 1..4 do
                current <- writeOne current i

            let host = expectSome "store.Host" store.Host
            waitIdle host

            let files = Version.allFiles host.Current.Version

            Assert.True(
                not (List.isEmpty files) && files |> List.forall (fun f -> f.ReadInfo.IsSome),
                sprintf "ReadInfo を失ったファイル: %A" (files |> List.map (fun f -> f.FileNumber, f.ReadInfo.IsSome))
            )

            let refreshed = refresh current

            for i in 1..4 do
                Assert.True((ok (RowStore.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)
        finally
            RowStore.close current |> ignore)

[<Fact>]
let ``background compaction: 古いstoreからのpoint lookupも削除済みファイルを踏まない`` () =
    withDir "bg-stale-store-lookup" (fun dir ->
        let store =
            openBackgroundWith
                dir
                { RowStoreOptions.Background with
                    MemLimitBytes = Some 1
                    Compaction = Some forceL1Compaction
                    DeferDeletes = false
                }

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
                    (ok (RowStore.getAtMasked "t" (intKey i) [| true |] None current)).IsSome,
                    sprintf "key %d が読み取れませんでした" i
                )
        finally
            RowStore.close current |> ignore)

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
            let snapStore, lease = RowStore.acquireSnapshot current
            let scan = ok (RowStore.scan "t" [||] 0 snapStore)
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
            RowStore.close store |> ignore)

[<Fact>]
let ``background compaction: install後に再オープンしても行が残る`` () =
    withDir "bg-reopen" (fun dir ->
        let store = openBackground dir 1 None

        try
            let mutable current = store

            for i in 1..4 do
                current <- writeOne current i

            waitIdle (expectSome "store.Host" store.Host)
            RowStore.close current |> ok |> ignore

            let reopened = ok (RowStore.openStore dir)
            let refreshed = refresh reopened

            for i in 1..4 do
                Assert.True((ok (RowStore.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)

            ok (RowStore.close reopened) |> ignore
        finally
            RowStore.close store |> ignore)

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
            let closing = System.Threading.Tasks.Task.Run(fun () -> RowStore.close current)
            release.Set()
            Assert.True(closing.Wait 10000, "close が完了しません")

            // 停止したcompactionが入力のハンドルを残していない
            // （Linuxは開いたままでも再オープンできるため、この検査が無いとWindowsだけで露見する）。
            for path in Directory.GetFiles(dir, "*.sst") do
                use _ = new FileStream(path, FileMode.Open, FileAccess.ReadWrite, FileShare.None)
                ()

            let reopened = ok (RowStore.openStore dir)
            Assert.True((ok (RowStore.getAtMasked "t" (intKey 1) [||] None reopened)).IsSome)
            ok (RowStore.close reopened) |> ignore
        finally
            release.Set()
            RowStore.close store |> ignore)

[<Fact>]
let ``background compaction: Pendingが残った状態でもcloseが完了する`` () =
    withDir "bg-close-pending" (fun dir ->
        let store = openBackground dir 1 None
        let host = expectSome "store.Host" store.Host
        waitIdle host

        // workerがsignalを消費した直後にPendingだけが残った状態を再現する。
        // closeがPendingを見て起床を省略すると、worker joinが永久に待つ。
        host.MarkPendingWithoutSignal()

        let closing =
            System.Threading.Tasks.Task.Run(fun () -> RowStore.close store |> ignore)

        Assert.True(closing.Wait 10000, "Pending が残っていると close が完了しません"))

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
                { RowStoreOptions.Background with
                    MemLimitBytes = Some 1
                    Compaction = Some forceL1Compaction
                    ScanHook = Some hook
                }

        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host

            // GC境界6で書き込む（ActiveSnapshot = 6）。
            for i in 1..4 do
                current <-
                    ok (
                        RowStore.writeBatchesWithSnapshot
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
                Assert.True((ok (RowStore.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)

            store.Runtime.Unregister registration
        finally
            release.Set()
            RowStore.close store |> ignore)

[<Fact>]
let ``background compaction: Closeしなくてもinstall済みの行は再オープンで残る`` () =
    withDir "bg-crash" (fun dir ->
        let store =
            openBackgroundWith
                dir
                { RowStoreOptions.Background with
                    MemLimitBytes = Some 1
                    Compaction = Some forceL1Compaction
                }

        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host

            for i in 1..10 do
                current <- writeOne current i

            waitIdle host
            // Closeせずに開き直す（クラッシュ相当）。
            let reopened = ok (RowStore.openStoreTakingOver dir)

            for i in 1..10 do
                Assert.True((ok (RowStore.getAtMasked "t" (intKey i) [||] None reopened)).IsSome)

            ok (RowStore.close reopened) |> ignore
        finally
            RowStore.close store |> ignore)

[<Fact>]
let ``background compaction: flushとinstallが競合してもファイル番号が重複しない`` () =
    withDir "bg-filenumber" (fun dir ->
        let store =
            openBackgroundWith
                dir
                { RowStoreOptions.Background with
                    MemLimitBytes = Some 1
                    Compaction = Some forceL1Compaction
                }

        let mutable current = store

        try
            let host = expectSome "store.Host" store.Host

            for i in 1..60 do
                current <- writeOne current i

            waitIdle host
            let state = host.Current
            let files = Version.allFiles state.Version
            Assert.Equal(files.Length, (files |> List.map _.FileNumber |> List.distinct).Length)

            files
            |> List.iter (fun f -> Assert.True(File.Exists(FileMetaData.path dir f.FileNumber)))

            let refreshed = refresh current

            for i in 1..60 do
                Assert.True((ok (RowStore.getAtMasked "t" (intKey i) [||] None refreshed)).IsSome)
        finally
            RowStore.close store |> ignore)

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
            RowStore.openStoreWithOptions
                { RowStoreOptions.Default with
                    MemLimitBytes = Some 1
                    Compaction = Some quiet
                }
                dir
            |> ok

        let mutable current = store

        try
            for i in 1..4 do
                current <- writeOne current i

            Assert.Equal(4, (Version.filesAt 0 current.Engine.PublishedState.Version).Length)
            ok (RowStore.close current) |> ignore
        with _ ->
            RowStore.close current |> ignore

        // 既定の設定でbackgroundモードで開き直すと、オープン時のシグナルでL0が畳まれる。
        let reopened =
            { RowStoreOptions.Background with
                MemLimitBytes = Some 1
            }
            |> fun options -> RowStore.openStoreWithOptions options dir
            |> ok

        try
            let host = expectSome "reopened.Host" reopened.Host
            waitIdle host
            Assert.True((Version.filesAt 0 host.Current.Version).Length < 4)
            Assert.True((Version.filesAt 1 host.Current.Version).Length > 0)
        finally
            RowStore.close reopened |> ignore)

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

                            match RowStore.getAtMasked "t" (intKey key) [| true |] None view |> ok with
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

            for file in Version.allFiles state.Version do
                Assert.True(
                    System.IO.File.Exists(FileMetaData.path dir file.FileNumber),
                    sprintf "Version が参照するファイルがありません: %d" file.FileNumber
                )

            // 最後の状態からは全キーが読める（欠落・重複・古い値が無い）。
            let refreshed = refresh current

            for i in 1..writes do
                match RowStore.getAtMasked "t" (intKey i) [| true |] None refreshed |> ok with
                | Some row -> Assert.Equal<SqlValue>(SqlValue.Int(int64 i), row.[0])
                | None -> Assert.Fail(sprintf "キー %d が読めません" i)
        finally
            RowStore.close current |> ignore)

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

                for file in Version.allFiles state.Version do
                    Assert.True(
                        System.IO.File.Exists(FileMetaData.path dir file.FileNumber),
                        sprintf "Version が参照するファイルがありません: %d" file.FileNumber
                    )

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

                    match RowStore.getAtMasked "t" (intKey key) [| true |] None view |> ok with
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
                match RowStore.getAtMasked "t" (intKey i) [| true |] None refreshed |> ok with
                | Some row -> Assert.Equal<SqlValue>(SqlValue.Int(int64 i), row.[0])
                | None -> Assert.Fail(sprintf "キー %d が読めません" i)
        finally
            RowStore.close current |> ignore)
