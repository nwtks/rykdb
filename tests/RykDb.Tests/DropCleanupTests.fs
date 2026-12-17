module RykDb.DropCleanupTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 走査だけ失敗させるエンジン（後始末失敗の注入用）。
type private FailingScanEngine(inner: IStorageEngine) =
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
            |> Result.map (fun (next, error) -> FailingScanEngine(next) :> IStorageEngine, error)

        member _.GetAtMasked key mask visible = inner.GetAtMasked key mask visible
        member _.GetManyMasked keys mask visible = inner.GetManyMasked keys mask visible

        member _.ScanAtValues _startKey _limit _visible _needsValues =
            err (DbError.create ErrorKind.IoError "injected scan failure")

        member _.ScanAtMasked _startKey _limit _mask _visible =
            err (DbError.create ErrorKind.IoError "injected scan failure")

        member _.ScanDescValues _startKey _endKey _limit _visible _needsValues =
            err (DbError.create ErrorKind.IoError "injected scan failure")

        member _.ScanDescMasked _startKey _endKey _limit _mask _visible =
            err (DbError.create ErrorKind.IoError "injected scan failure")

        member _.WriteBatch entries =
            inner.WriteBatch entries
            |> Result.map (fun next -> FailingScanEngine(next) :> IStorageEngine)

        member _.WriteBatchDeferred entries =
            inner.WriteBatchDeferred entries
            |> Result.map (fun next -> FailingScanEngine(next) :> IStorageEngine)

        member _.WithNextSeqNo next =
            FailingScanEngine(inner.WithNextSeqNo next) :> IStorageEngine

        member _.WithActiveSnapshot snapshot =
            FailingScanEngine(inner.WithActiveSnapshot snapshot) :> IStorageEngine

        member _.WithHostState state =
            FailingScanEngine(inner.WithHostState state) :> IStorageEngine

        member _.FlushIfNeeded allocate =
            inner.FlushIfNeeded allocate
            |> Result.map (fun (next, flushed) -> FailingScanEngine(next) :> IStorageEngine, flushed)

        member _.FreezeIfNeeded() = inner.FreezeIfNeeded()

        member _.MaybeFlush() =
            inner.MaybeFlush()
            |> Result.map (fun (next, error) -> FailingScanEngine(next) :> IStorageEngine, error)

        member _.Close() = inner.Close()

[<Fact>]
let ``DropCleanup: removeは完了したspaceだけを外す`` () =
    withDir "drop-cleanup-remove" (fun dir ->
        ok (DropCleanup.add dir [ "t:a"; "i:b"; "t:c" ])
        ok (DropCleanup.remove dir [ "i:b" ])
        Assert.Equal<string list>([ "t:a"; "t:c" ], ok (DropCleanup.pending dir))
        // 存在しないspaceを指定しても他の対象を巻き込まない。
        ok (DropCleanup.remove dir [ "t:nope" ])
        Assert.Equal<string list>([ "t:a"; "t:c" ], ok (DropCleanup.pending dir))
        // 残りを外すとジャーナル自体が消える。
        ok (DropCleanup.remove dir [ "t:a"; "t:c" ])
        Assert.Empty(ok (DropCleanup.pending dir)))

[<Fact>]
let ``DropCleanupRecovery: 後始末に失敗してもジャーナルを残して続行する`` () =
    withDir "drop-cleanup-fail" (fun dir ->
        let store = ok (RowStore.openStore dir)
        let catalog = ok (Catalog.load store)
        ok (DropCleanup.add store.Root [ "t:gone" ])

        let failing =
            { store with
                Engine = FailingScanEngine store.Engine
            }

        let recovered =
            match DropCleanupRecovery.recover failing (TransactionManager.create ()) catalog with
            | Ok ready -> ready
            | Error e -> failwithf "後始末の失敗で recover が Error になりました: %s" (DbError.toDisplayString e)

        // openを止めず、ジャーナルは次のopenのために残す。
        Assert.Equal<string list>([ "t:gone" ], ok (DropCleanup.pending dir))
        Assert.Equal<string>(store.Root, (fst recovered).Root)
        ok (RowStore.close store) |> ignore)

[<Fact>]
let ``DropCleanupRecovery: カタログに現れたspaceは掃除せずジャーナルから外す`` () =
    withDir "drop-cleanup-settled" (fun dir ->
        let store = ok (RowStore.openStore dir)

        let defn =
            {
                Name = "kept"
                Columns = [ pkCol "id" DataType.Integer ]
                PrimaryKeyColumns = [ "id" ]
                ForeignKeys = []
                StorageName = None
                Checks = []
            }

        let catalog = Catalog.addTable defn (ok (Catalog.load store))
        // CREATE INDEXがカタログ保存後に取り消し損ねたジャーナルを模す。
        ok (DropCleanup.add store.Root [ "t:kept" ])

        let recovered =
            DropCleanupRecovery.recover store (TransactionManager.create ()) catalog |> ok

        // カタログにあるので掃除せず、ジャーナルからだけ外す。
        Assert.Empty(ok (DropCleanup.pending dir))
        Assert.Equal<string>(store.Root, (fst recovered).Root)
        ok (RowStore.close store) |> ignore)
