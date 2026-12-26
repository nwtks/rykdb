module RykDb.RowStoreTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// テスト用のテーブルスキーマ（idが主キー、emailにUNIQUE索引）。
let private usersSchema =
    TableSchema.ofCreateTable
        {
            Name = "users"
            IfNotExists = false
            Columns =
                [
                    {
                        Name = "id"
                        DataType = DataType.Integer
                        TypeArguments = []
                        Constraint =
                            { ColumnConstraint.Empty with
                                PrimaryKey = true
                            }
                    }
                    {
                        Name = "email"
                        DataType = DataType.Text
                        TypeArguments = []
                        Constraint = ColumnConstraint.Empty
                    }
                    {
                        Name = "age"
                        DataType = DataType.Integer
                        TypeArguments = []
                        Constraint = ColumnConstraint.Empty
                    }
                ]
            Constraints = []
        }
    |> ok

let private withIndex (schema: TableSchema) (index: IndexSchema) =
    let indexes =
        schema.Indexes
        |> List.filter (fun i -> i.Name <> index.Name)
        |> fun l -> l @ [ index ]

    { schema with Indexes = indexes }

let private usersWithEmailIndex =
    withIndex
        usersSchema
        {
            Name = "users_email"
            Storage = Keyspace.index "users_email"
            Columns = [ "email" ]
            Unique = true
        }

let private rowOf (id: int) (email: string) (age: int) =
    [| SqlValue.Int(int64 id); SqlValue.Text email; SqlValue.Int(int64 age) |]

/// transactionのバッファをDBに流し込む。
let private commitInto (store: RowStore) (nextSeq: uint64) (txn: Transaction) =
    let batches = Transaction.toEntries nextSeq txn |> fst
    RowStoreWrite.writeBatchesWithCommitSeqWith 0UL false 0UL batches store |> ok

/// 1行をtransactionに積む（まだDBには入らない）。
let private insertRow (store: RowStore) (txn: Transaction) (schema: TableSchema) (row: Row) =
    InsertConflict.insertWithConflict
        schema
        None
        None
        [ rowExprs row ]
        (ExecContext.create store None |> ExecContext.withTransaction txn)
    |> Result.map fst

/// Closeの呼び出しを記録するだけのengine（RowStoreOpen.closeのテスト用）。
type private CloseTrackingEngine(name: string, fail: bool, closed: ResizeArray<string>) =
    interface IStorageEngine with
        member _.NextSeqNo = 0UL
        member _.LastSeqNo = 0UL
        member _.ActiveSnapshot = 0UL

        member _.PublishedState =
            {
                Version = Version.Empty
                ManifestNumber = 0L<manifestNo>
                ActiveSnapshot = 0UL
                LastCommitSeqNo = 0UL
                LastCompactionError = None
                LastCompactionSucceededTicks = 0L
                Frozen = []
                Generation = 0L
            }

        member _.WalState = None
        member _.LastFlushError = None

        member _.Diagnostics =
            {
                MemtableBytes = 0L
                MemtableLimitBytes = 0L
                WalFileCount = 0
                WalBytes = 0L
                OrphanFileCount = 0
                CacheHits = 0L
                CacheMisses = 0L
                CacheEvictions = 0L
                CacheBytes = 0L
                CacheCapacityBytes = 0L
            }

        member _.SyncBackend = BclStorageSync.Instance :> IStorageSync
        member _.BackgroundFlushEnabled = false
        member _.SyncWal _ = ret ()

        member _.Verify() =
            ret
                {
                    FilesChecked = 0
                    BlocksChecked = 0
                    EntriesChecked = 0L
                }

        member this.FlushNow _ = ret (this :> IStorageEngine, None)
        member _.GetAtMasked _ _ _ = ret None
        member _.GetManyMasked keys _ _ = ret (Array.create keys.Length None)
        member _.ScanAtValues _ _ _ _ = ret SstScan.Empty
        member _.ScanAtMasked _ _ _ _ = ret SstScan.Empty
        member _.ScanDescValues _ _ _ _ _ = ret SstScan.Empty
        member _.ScanDescMasked _ _ _ _ _ = ret SstScan.Empty
        member this.WriteBatch _ = ret (this :> IStorageEngine)
        member this.WriteBatchDeferred _ = ret (this :> IStorageEngine)
        member this.WithNextSeqNo _ = this :> IStorageEngine
        member this.WithActiveSnapshot _ = this :> IStorageEngine
        member this.WithHostState _ = this :> IStorageEngine
        member this.FlushIfNeeded _ = ret (this :> IStorageEngine, false)
        member this.FreezeIfNeeded() = ret (this :> IStorageEngine, None)

        member _.Close() =
            closed.Add name

            if fail then
                err (DbError.internalError "close failed")
            else
                ret ()

[<Fact>]
let ``RowStore: keyspaceは1本のLSMの接頭辞で分離される`` () =
    withDir "rs7" (fun dir ->
        let store = RowStoreOpen.openStore dir |> ok
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let row = rowOf 1 "a@x.com" 1
        let txn = insertRow store txn usersWithEmailIndex row |> ok
        let store = commitInto store 1UL txn
        // keyspaceごとのディレクトリは作られない。
        Assert.Empty(System.IO.Directory.GetDirectories dir)

        let tableRows =
            ok (RowStoreScan.scan (Keyspace.table "users") [||] 0 store)
            |> SstScan.toArray
            |> ok

        let indexRows =
            ok (RowStoreScan.scan (Keyspace.index "users_email") [||] 0 store)
            |> SstScan.toArray
            |> ok

        Assert.Single tableRows |> ignore
        Assert.Single indexRows |> ignore
        Assert.Equal<byte array>(intKey 1, SstEntry.key tableRows.[0])

        ok (RowStoreOpen.close store))

[<Fact>]
let ``RowStoreScan.scanKeys: 値を復号せずキーだけ返す`` () =
    withDir "rs-scan-keys" (fun dir ->
        let store = RowStoreOpen.openStore dir |> ok
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let row = rowOf 1 "a@x.com" 1
        let txn = insertRow store txn usersWithEmailIndex row |> ok
        let store = commitInto store 1UL txn

        let rows =
            ok (RowStoreScan.scanKeys (Keyspace.table "users") [||] 0 store)
            |> SstScan.toArray
            |> ok

        Assert.Single rows |> ignore
        Assert.Equal<byte array>(intKey 1, SstEntry.key rows.[0])

        match SstEntry.value rows.[0] with
        | ValueSome values -> Assert.Empty values
        | ValueNone -> failwith "scanKeys が tombstone を返しました"

        ok (RowStoreOpen.close store))

[<Fact>]
let ``RowStore: formatマーカーがプロセス間ロックを兼ねる`` () =
    withDir "rs-format-lock" (fun dir ->
        let formatPath = System.IO.Path.Combine(dir, ".rykdb.format")

        let canLockExternally () =
            try
                use fs =
                    new System.IO.FileStream(
                        formatPath,
                        System.IO.FileMode.Open,
                        System.IO.FileAccess.ReadWrite,
                        System.IO.FileShare.None
                    )

                true
            with :? System.IO.IOException ->
                false

        let store = ok (RowStoreOpen.openStore dir)
        Assert.True(System.IO.File.Exists formatPath)
        Assert.False(System.IO.File.Exists(System.IO.Path.Combine(dir, ".rykdb.lock")))
        Assert.False(canLockExternally ())

        ok (RowStoreOpen.close store)
        Assert.True(canLockExternally ())
        Assert.Equal("rykdb-prefixed-v2", System.IO.File.ReadAllText(formatPath).Trim()))

[<Fact>]
let ``RowStore: v1のformatマーカーは明示エラー`` () =
    withDir "rs-format-v1" (fun dir ->
        let formatPath = System.IO.Path.Combine(dir, ".rykdb.format")
        System.IO.File.WriteAllText(formatPath, "rykdb-prefixed-v1\n")
        expectErrorKind ErrorKind.CorruptionError "v1 の DB を開けてしまった" (RowStoreOpen.openStore dir)
        Assert.Equal("rykdb-prefixed-v1", System.IO.File.ReadAllText(formatPath).Trim()))

[<Fact>]
let ``RowStoreOpen.openStore: ロック失敗時はformatマーカーを書き換えない`` () =
    withDir "rs-format-lock-fail" (fun dir ->
        let formatPath = System.IO.Path.Combine(dir, ".rykdb.format")
        System.IO.File.WriteAllText(formatPath, "keep-me\n")

        do
            use _held =
                new System.IO.FileStream(
                    formatPath,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.ReadWrite,
                    System.IO.FileShare.None
                )

            expectErrorKind ErrorKind.IoError "ロック中の DB を開けてしまった" (RowStoreOpen.openStore dir)

        Assert.Equal("keep-me", System.IO.File.ReadAllText(formatPath).Trim()))

[<Fact>]
let ``RowStoreOpen.openStore: 開く途中で失敗してもロックを解放する`` () =
    withDir "rs-open-fail-lock" (fun dir ->
        // SSTableを1つ作って閉じる（closeがmemtableをflushする）。
        let store = ok (RowStoreOpen.openStore dir)
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let txn = insertRow store txn usersSchema (rowOf 1 "a@example.com" 10) |> ok
        let store = commitInto store 1UL txn
        ok (RowStoreOpen.close store)

        // Footerのmagicを壊す（MANIFESTから復元したファイルはopen時にhydrateする）。
        let sst = System.IO.Directory.GetFiles(dir, "*.sst") |> Array.exactlyOne
        let original = System.IO.File.ReadAllBytes sst
        let broken = Array.copy original
        let magicOffset = broken.Length - SstFormat.FooterSize
        broken.[magicOffset] <- broken.[magicOffset] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(sst, broken)
        expectErrorKind ErrorKind.CorruptionError "壊れた SSTable を開けてしまった" (RowStoreOpen.openStore dir)

        // 失敗時にロックを残していれば、2回目はIoError（同じプロセスで開いている）になる。
        System.IO.File.WriteAllBytes(sst, original)
        let reopened = ok (RowStoreOpen.openStore dir)
        ok (RowStoreOpen.close reopened))

[<Fact>]
let ``RowStore: 前方一致するkeyspace名でもキーが混ざらない`` () =
    withStore "rs-prefix-boundary" (fun store ->
        let spaceA = Keyspace.table "a"
        let spaceB = Keyspace.table "ab"

        let store =
            ok (
                RowStoreWrite.writeBatchesWithCommitSeqWith
                    0UL
                    false
                    0UL
                    [
                        spaceA, [| Entry.put (intKey 1) 1UL (intRow 1) |]
                        spaceB, [| Entry.put (intKey 1) 2UL (intRow 2) |]
                    ]
                    store
            )

        let rowsA = ok (RowStoreScan.scan spaceA [||] 0 store) |> SstScan.toArray |> ok
        let rowsB = ok (RowStoreScan.scan spaceB [||] 0 store) |> SstScan.toArray |> ok
        Assert.Equal(1, rowsA.Length)
        Assert.Equal(1, rowsB.Length)
        Assert.Equal(ValueSome(intRow 1), SstEntry.value rowsA.[0])
        Assert.Equal(ValueSome(intRow 2), SstEntry.value rowsB.[0]))

[<Fact>]
let ``RowStore: 複数keyspaceの書き込みは1回のWALバッチで回復する`` () =
    withDir "rs-atomic-wal" (fun dir ->
        let store = ok (RowStoreOpen.openStore dir)
        let b1 = "t:a", [| Entry.put (intKey 1) 1UL (intRow 1) |]
        let b2 = "t:b", [| Entry.put (intKey 2) 2UL (intRow 2) |]

        ok (RowStoreWrite.writeBatchesWithCommitSeqWith 0UL false 0UL [ b1; b2 ] store)
        |> ignore

        // closeせずに開き直す（WALだけが残ったクラッシュ状態）。
        let reopened = ok (RowStoreOpen.openStoreTakingOver dir)
        Assert.Equal(Some(intRow 1), ok (RowStoreScan.getAtMasked "t:a" (intKey 1) [| true |] None reopened))
        Assert.Equal(Some(intRow 2), ok (RowStoreScan.getAtMasked "t:b" (intKey 2) [| true |] None reopened))

        ok (RowStoreOpen.close reopened)
        ok (RowStoreOpen.close store))

[<Fact>]
let ``RowStoreOpen.close: engineの失敗を返してCloseを呼ぶ`` () =
    let closed = ResizeArray<string>()

    let store =
        {
            Root = ""
            Engine = CloseTrackingEngine("a", true, closed) :> IStorageEngine
            Lock = None
            Host = None
            Runtime = RootRuntime()
        }

    let outcome = RowStoreOpen.close store
    expectError "close は失敗を返す" outcome
    Assert.Contains("a", closed)

[<Fact>]
let ``RowStoreWrite.commitToStoreWith: 別ハンドルのactive snapshotをGC境界に使う`` () =
    withDir "commit-boundary" (fun dir ->
        let store = ok (RowStoreOpen.openStore dir)

        // 既にSeqNo 10までcommit済みのハンドル（SeqNo 11から採番する）。
        let mgr =
            { TransactionManager.create () with
                LastCommitSeqNo = 10UL
                NextSeqNo = 11UL
            }

        let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)
        let txn = Transaction.put "t:a" (intKey 1) (intRow 1) txn

        // 同じDBを開いた別ハンドルがsnapshot 5で読み始めている状態。
        let other = store.Runtime.Register(dir, 5UL, ActiveRegistrationKind.Statement)
        let committed, _ = ok (RowStoreWrite.commitToStoreWith false dir None mgr txn store)
        let engine = ok (RowStoreTypes.ensure committed)
        // 自ハンドルだけなら12（LastCommitSeqNo 11 + 1）だが、別ハンドルの5が下限になる。
        Assert.Equal(5UL, engine.ActiveSnapshot)

        store.Runtime.Unregister other
        RowStoreOpen.close committed |> ok)

[<Fact>]
let ``RowStoreWrite.commitToStoreWith: 自分の登録はGC境界から除外する`` () =
    withDir "commit-boundary-self" (fun dir ->
        let store = ok (RowStoreOpen.openStore dir)

        let mgr =
            { TransactionManager.create () with
                LastCommitSeqNo = 10UL
                NextSeqNo = 11UL
            }

        let mgr, txn = ok (TransactionManager.beginTxnChecked mgr)
        let txn = Transaction.put "t:a" (intKey 1) (intRow 1) txn

        // 自分（これからcommitするtransaction）の登録は除外し、他の登録だけを見る。
        let own =
            store.Runtime.Register(dir, txn.Snapshot.SeqNo, ActiveRegistrationKind.Transaction)

        let committed, _ =
            ok (RowStoreWrite.commitToStoreWith false dir (Some own) mgr txn store)

        let engine = ok (RowStoreTypes.ensure committed)
        Assert.Equal(12UL, engine.ActiveSnapshot)

        store.Runtime.Unregister own
        RowStoreOpen.close committed |> ok)

[<Fact>]
let ``RowStoreScan.clearKeyspaceChunks: チャンクを跨いでも全件を消す`` () =
    withStore "clear-chunks" (fun store ->
        let space = Keyspace.table "t"

        // ClearChunkEntries = 8192。2チャンク目まで進む件数で、
        // lastKeyからの再走査が無限ループしないことを確認する。
        let entries =
            [| for i in 0..8200 -> Entry.put (intKey i) (uint64 (i + 1)) (intRow i) |]

        let store =
            ok (RowStoreWrite.writeBatchesWithCommitSeqWith 0UL false 0UL [ (space, entries) ] store)

        // 既存エントリより大きいSeqNoからtombstoneを採番する（実運用の再オープン相当）。
        let mgr =
            { TransactionManager.create () with
                NextSeqNo = 8202UL
                LastCommitSeqNo = 8201UL
            }

        let mgr, _ = ok (TransactionManager.beginTxnChecked mgr)
        let store, _mgr = ok (RowStoreScan.clearKeyspaceChunks mgr space store)
        let rows = ok (RowStoreScan.scan space [||] 0 store) |> SstScan.toArray |> ok
        Assert.Empty rows)

[<Fact>]
let ``RowStoreScan.clearKeyspaceChunks: チャンクを跨いでも走査のハンドルを残さない`` () =
    withDir "clear-chunks-handles" (fun dir ->
        // memtable上限を1にして、すべてのチャンクをSSTableに落とす。
        let store =
            ok (
                RowStoreOpen.openStoreWithOptions
                    { RowStoreOptions.Default with
                        EngineOptions =
                            { StorageEngineOpenOptions.Default with
                                MemLimitBytes = Some 1
                            }
                    }
                    dir
            )

        try
            let space = Keyspace.table "t"

            let entries =
                [| for i in 0..8200 -> Entry.put (intKey i) (uint64 (i + 1)) (intRow i) |]

            let store =
                ok (RowStoreWrite.writeBatchesWithCommitSeqWith 0UL false 0UL [ (space, entries) ] store)

            let mgr =
                { TransactionManager.create () with
                    NextSeqNo = 8202UL
                    LastCommitSeqNo = 8201UL
                }

            let mgr, _ = ok (TransactionManager.beginTxnChecked mgr)
            let store, _mgr = ok (RowStoreScan.clearKeyspaceChunks mgr space store)

            // 走査のcontinuationが残っていれば、同じSSTableを排他で開けない。
            let files = System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension)
            Assert.NotEmpty files

            for path in files do
                use _ =
                    new System.IO.FileStream(
                        path,
                        System.IO.FileMode.Open,
                        System.IO.FileAccess.ReadWrite,
                        System.IO.FileShare.None
                    )

                ()

            RowStoreOpen.close store |> ignore
        finally
            RowStoreOpen.close store |> ignore)

[<Fact>]
let ``RowStoreWrite.lastSeqNo: 書込み済みのSeqNoを巻き戻さない`` () =
    let check (tag: string) (options: RowStoreOptions) =
        withDir tag (fun dir ->
            let store =
                ok (
                    RowStoreOpen.openStoreWithOptions
                        { options with
                            EngineOptions =
                                { options.EngineOptions with
                                    MemLimitBytes = Some 1
                                }
                        }
                        dir
                )

            let key = ok (KeyBuilder.ofValues [| SqlValue.Int 1L |])
            let entry = Entry.put key 500UL [| SqlValue.Int 7L |]

            let store =
                ok (
                    RowStoreWrite.writeBatchesWithCommitSeqWith
                        0UL
                        false
                        0UL
                        [ (Keyspace.table "t", [| entry |]) ]
                        store
                )

            // engineのNextSeqNoが戻った状態（失敗したDDLでホストが保存しない状態）でも、
            // 書込み済みのSeqNoを下回らない。
            let stale =
                { store with
                    Engine = store.Engine.WithNextSeqNo(1UL)
                }

            Assert.True(RowStoreWrite.lastSeqNo stale >= 500UL, sprintf "lastSeqNo=%d" (RowStoreWrite.lastSeqNo stale))

            // 高水位を共有しない新しいRuntimeにしても、engineが保存済みのSeqNoを返す。
            let staleWithoutHighWater = { stale with Runtime = RootRuntime() }

            Assert.True(
                RowStoreWrite.lastSeqNo staleWithoutHighWater >= 500UL,
                sprintf "lastSeqNo=%d" (RowStoreWrite.lastSeqNo staleWithoutHighWater)
            )

            ok (RowStoreOpen.close store))

    check "last-seq-sync" RowStoreOptions.Default
    check "last-seq-version" RowStoreOptions.Background
