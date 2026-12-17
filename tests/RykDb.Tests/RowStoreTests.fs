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
    RowStore.writeBatchesWithSnapshotWith false 0UL batches store |> ok

/// 1行をtransactionに積む（まだDBには入らない）。
let private insertRow (store: RowStore) (txn: Transaction) (schema: TableSchema) (row: Row) =
    DmlOpsInsert.insertWithConflict
        schema
        None
        None
        [ rowExprs row ]
        (ExecContext.create store None |> ExecContext.withTransaction txn)
    |> Result.map fst

/// Closeの呼び出しを記録するだけのengine（RowStore.closeのテスト用）。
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
        member this.MaybeFlush() = ret (this :> IStorageEngine, None)

        member _.Close() =
            closed.Add name

            if fail then
                err (DbError.internalError "close failed")
            else
                ret ()

[<Fact>]
let ``Keyspace: table / indexの名前`` () =
    Assert.Equal("t:people", Keyspace.table "people")
    Assert.Equal("i:ix_people_age", Keyspace.index "ix_people_age")

[<Fact>]
let ``Keyspace: prefixedKeyは接頭辞を外すと元のキーに戻る`` () =
    let keyspaces =
        [
            "t:a"
            "t:ab"
            "i:x"
            Keyspace.CatalogKeyspace
            // NULを含むkeyspace（エスケープしないのでバイト列にそのまま入る）
            "t:" + string (char 0) + "q"
            // 長さフィールドがvarint 2バイトになる（1バイト前提の検証を防ぐ）
            "t:" + System.String('x', 130)
        ]

    let keys =
        [
            [||]
            [| 0uy |]
            [| 0uy; 0uy |]
            [| 255uy |]
            [| 1uy; 2uy; 3uy |]
            [| 0uy; 255uy; 0uy |]
        ]

    for keyspace in keyspaces do
        let prefix = Keyspace.prefix keyspace

        for key in keys do
            let physical = Keyspace.prefixedKey keyspace key
            Assert.True(KeyBuilder.startsWithPrefix physical prefix, sprintf "%s の物理キーに自分の接頭辞が付いていない" keyspace)
            Assert.Equal<byte array>(key, Array.sub physical prefix.Length (physical.Length - prefix.Length))

    // 別keyspaceの物理キーは自分の接頭辞だけが一致する（キーが混ざらないことの根拠）。
    for a in keyspaces do
        for b in keyspaces do
            if a <> b then
                let physical = Keyspace.prefixedKey b (intKey 1)

                Assert.False(
                    KeyBuilder.startsWithPrefix physical (Keyspace.prefix a),
                    sprintf "%s の物理キーが %s の範囲に入り込む" b a
                )

[<Fact>]
let ``RowStore: compaction失敗後もflush結果を保持し、再起動でcommitを失わない`` () =
    withDir "rowstore-compaction-fail" (fun dir ->
        let engine = ok (StorageEngine.openDatabaseWith None dir)

        let mk (num: int64) (key: int) =
            let entries =
                [| Entry.put (intKey key) (uint64 key) (intRow key) |]
                |> Array.map (fun e -> SstEntry.make e.Key e.SeqNo e.Value)

            writeSstable dir num 0 0.01 entries.Length entries |> ok

        let f1 = mk 10L 1
        let f2 = mk 11L 2
        let f3 = mk 12L 3

        // f2を開けるが壊れたファイルにする（データブロックのチェックサム不一致）
        let path = FileMetaData.path dir 11L
        let data = System.IO.File.ReadAllBytes path
        data.[0] <- data.[0] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(path, data)

        let version =
            Version.Empty |> Version.addFile f1 |> Version.addFile f2 |> Version.addFile f3

        let engine =
            { engine with
                Version = { version with NextFileNumber = 100L }
                MemLimitBytes = 1
            }

        let store = openStoreWith dir (DiskStorageEngine engine :> IStorageEngine)

        // 1回目のwriteでflush + compactionが走り、compactionはf2で失敗する。
        let store =
            ok (
                RowStore.writeBatchesWithSnapshotWith
                    false
                    0UL
                    [ ("t", [| Entry.put (intKey 5) 5UL (intRow 5) |]) ]
                    store
            )

        // 2回目のwriteはflush済みの新しいWALに載る。
        ok (RowStore.writeBatchesWithSnapshotWith false 0UL [ ("t", [| Entry.put (intKey 6) 6UL (intRow 6) |]) ] store)
        |> ignore

        // クラッシュ相当: 同じディレクトリを開き直す。
        let reopened = ok (StorageEngine.openDatabaseWith None dir)
        let key5 = Keyspace.prefixedKey "t" (intKey 5)
        let key6 = Keyspace.prefixedKey "t" (intKey 6)
        Assert.True((ok (StorageEngine.getAtMasked key5 [||] None reopened)).IsSome)
        Assert.True((ok (StorageEngine.getAtMasked key6 [||] None reopened)).IsSome))

[<Fact>]
let ``RowStore: compaction失敗で中断した走査は入力SSTableのハンドルを残さない`` () =
    withDir "rowstore-compaction-handles" (fun dir ->
        let engine = ok (StorageEngine.openDatabaseWith None dir)

        let mk (num: int64) (key: int) =
            let entries =
                [| Entry.put (intKey key) (uint64 key) (intRow key) |]
                |> Array.map (fun e -> SstEntry.make e.Key e.SeqNo e.Value)

            writeSstable dir num 0 0.01 entries.Length entries |> ok

        let f1 = mk 10L 1
        let f2 = mk 11L 2
        let f3 = mk 12L 3

        // f2を開けるが壊れたファイルにする（データブロックのチェックサム不一致）。
        let path = FileMetaData.path dir 11L
        let data = System.IO.File.ReadAllBytes path
        data.[0] <- data.[0] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(path, data)

        let version =
            Version.Empty |> Version.addFile f1 |> Version.addFile f2 |> Version.addFile f3

        let engine =
            { engine with
                Version = { version with NextFileNumber = 100L }
                MemLimitBytes = 1
            }

        let store = openStoreWith dir (DiskStorageEngine engine :> IStorageEngine)
        // flush後のcompactionはf2で失敗し、他の入力の走査は途中で捨てられる。
        ok (RowStore.writeBatchesWithSnapshotWith false 0UL [ ("t", [| Entry.put (intKey 5) 5UL (intRow 5) |]) ] store)
        |> ignore

        // 捨てた走査がハンドルを残していると共有違反になる。
        // Linuxは開いたままでも削除・renameできるため、この検査が無いとWindowsだけで露見する。
        for num in [ 10L; 11L; 12L ] do
            use _ =
                new System.IO.FileStream(
                    FileMetaData.path dir num,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.ReadWrite,
                    System.IO.FileShare.None
                )

            ()

        RowStore.close store |> ignore)

[<Fact>]
let ``RowStore: keyspaceは1本のLSMの接頭辞で分離される`` () =
    withDir "rs7" (fun dir ->
        let store = RowStore.openStore dir |> ok
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let row = rowOf 1 "a@x.com" 1
        let txn = insertRow store txn usersWithEmailIndex row |> ok
        let store = commitInto store 1UL txn
        // keyspaceごとのディレクトリは作られない。
        Assert.Empty(System.IO.Directory.GetDirectories dir)

        let tableRows =
            ok (RowStore.scan (Keyspace.table "users") [||] 0 store)
            |> SstScan.toArray
            |> ok

        let indexRows =
            ok (RowStore.scan (Keyspace.index "users_email") [||] 0 store)
            |> SstScan.toArray
            |> ok

        Assert.Single tableRows |> ignore
        Assert.Single indexRows |> ignore
        Assert.Equal<byte array>(intKey 1, SstEntry.key tableRows.[0])

        ok (RowStore.close store))

[<Fact>]
let ``RowStore.scanKeys: 値を復号せずキーだけ返す`` () =
    withDir "rs-scan-keys" (fun dir ->
        let store = RowStore.openStore dir |> ok
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let row = rowOf 1 "a@x.com" 1
        let txn = insertRow store txn usersWithEmailIndex row |> ok
        let store = commitInto store 1UL txn

        let rows =
            ok (RowStore.scanKeys (Keyspace.table "users") [||] 0 store)
            |> SstScan.toArray
            |> ok

        Assert.Single rows |> ignore
        Assert.Equal<byte array>(intKey 1, SstEntry.key rows.[0])

        match SstEntry.value rows.[0] with
        | Some values -> Assert.Empty values
        | None -> failwith "scanKeys が tombstone を返しました"

        ok (RowStore.close store))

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

        let store = ok (RowStore.openStore dir)
        Assert.True(System.IO.File.Exists formatPath)
        Assert.False(System.IO.File.Exists(System.IO.Path.Combine(dir, ".rykdb.lock")))
        Assert.False(canLockExternally ())

        ok (RowStore.close store)
        Assert.True(canLockExternally ())
        Assert.Equal("rykdb-prefixed-v2", System.IO.File.ReadAllText(formatPath).Trim()))

[<Fact>]
let ``RowStore: v1のformatマーカーは明示エラー`` () =
    withDir "rs-format-v1" (fun dir ->
        let formatPath = System.IO.Path.Combine(dir, ".rykdb.format")
        System.IO.File.WriteAllText(formatPath, "rykdb-prefixed-v1\n")
        expectErrorKind ErrorKind.CorruptionError "v1 の DB を開けてしまった" (RowStore.openStore dir)
        Assert.Equal("rykdb-prefixed-v1", System.IO.File.ReadAllText(formatPath).Trim()))

[<Fact>]
let ``RowStore.openStore: ロック失敗時はformatマーカーを書き換えない`` () =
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

            expectErrorKind ErrorKind.IoError "ロック中の DB を開けてしまった" (RowStore.openStore dir)

        Assert.Equal("keep-me", System.IO.File.ReadAllText(formatPath).Trim()))

[<Fact>]
let ``RowStore.openStore: 開く途中で失敗してもロックを解放する`` () =
    withDir "rs-open-fail-lock" (fun dir ->
        // SSTableを1つ作って閉じる（closeがmemtableをflushする）。
        let store = ok (RowStore.openStore dir)
        let mgr = TransactionManager.create ()
        let _, txn = ok (TransactionManager.beginTxnChecked mgr)
        let txn = insertRow store txn usersSchema (rowOf 1 "a@example.com" 10) |> ok
        let store = commitInto store 1UL txn
        ok (RowStore.close store)

        // Footerのmagicを壊す（MANIFESTから復元したファイルはopen時にhydrateする）。
        let sst = System.IO.Directory.GetFiles(dir, "*.sst") |> Array.exactlyOne
        let original = System.IO.File.ReadAllBytes sst
        let broken = Array.copy original
        let magicOffset = broken.Length - SstableFooter.FooterSize
        broken.[magicOffset] <- broken.[magicOffset] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(sst, broken)
        expectErrorKind ErrorKind.CorruptionError "壊れた SSTable を開けてしまった" (RowStore.openStore dir)

        // 失敗時にロックを残していれば、2回目はIoError（同じプロセスで開いている）になる。
        System.IO.File.WriteAllBytes(sst, original)
        let reopened = ok (RowStore.openStore dir)
        ok (RowStore.close reopened))

[<Fact>]
let ``RowStore: 前方一致するkeyspace名でもキーが混ざらない`` () =
    withStore "rs-prefix-boundary" (fun store ->
        let spaceA = Keyspace.table "a"
        let spaceB = Keyspace.table "ab"

        let store =
            ok (
                RowStore.writeBatchesWithSnapshotWith
                    false
                    0UL
                    [
                        spaceA, [| Entry.put (intKey 1) 1UL (intRow 1) |]
                        spaceB, [| Entry.put (intKey 1) 2UL (intRow 2) |]
                    ]
                    store
            )

        let rowsA = ok (RowStore.scan spaceA [||] 0 store) |> SstScan.toArray |> ok
        let rowsB = ok (RowStore.scan spaceB [||] 0 store) |> SstScan.toArray |> ok
        Assert.Equal(1, rowsA.Length)
        Assert.Equal(1, rowsB.Length)
        Assert.Equal(Some(intRow 1), SstEntry.value rowsA.[0])
        Assert.Equal(Some(intRow 2), SstEntry.value rowsB.[0]))

[<Fact>]
let ``RowStore: 複数keyspaceの書き込みは1回のWALバッチで回復する`` () =
    withDir "rs-atomic-wal" (fun dir ->
        let store = ok (RowStore.openStore dir)
        let b1 = "t:a", [| Entry.put (intKey 1) 1UL (intRow 1) |]
        let b2 = "t:b", [| Entry.put (intKey 2) 2UL (intRow 2) |]
        ok (RowStore.writeBatchesWithSnapshotWith false 0UL [ b1; b2 ] store) |> ignore

        // closeせずに開き直す（WALだけが残ったクラッシュ状態）。
        let reopened = ok (RowStore.openStoreTakingOver dir)
        Assert.Equal(Some(intRow 1), ok (RowStore.getAtMasked "t:a" (intKey 1) [| true |] None reopened))
        Assert.Equal(Some(intRow 2), ok (RowStore.getAtMasked "t:b" (intKey 2) [| true |] None reopened))

        ok (RowStore.close reopened)
        ok (RowStore.close store))

[<Fact>]
let ``RowStore.close: engineの失敗を返してCloseを呼ぶ`` () =
    let closed = ResizeArray<string>()

    let store =
        {
            Root = ""
            Engine = CloseTrackingEngine("a", true, closed) :> IStorageEngine
            Lock = None
            Host = None
            Runtime = RootRuntime()
        }

    let outcome = RowStore.close store
    expectError "close は失敗を返す" outcome
    Assert.Contains("a", closed)

[<Fact>]
let ``RowStore.commitToStoreWith: 別ハンドルのactive snapshotをGC境界に使う`` () =
    withDir "commit-boundary" (fun dir ->
        let store = ok (RowStore.openStore dir)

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
        let committed, _ = ok (RowStore.commitToStoreWith false dir None mgr txn store)
        let engine = ok (RowStore.ensure committed)
        // 自ハンドルだけなら12（LastCommitSeqNo 11 + 1）だが、別ハンドルの5が下限になる。
        Assert.Equal(5UL, engine.ActiveSnapshot)

        store.Runtime.Unregister other
        RowStore.close committed |> ok)

[<Fact>]
let ``RowStore.commitToStoreWith: 自分の登録はGC境界から除外する`` () =
    withDir "commit-boundary-self" (fun dir ->
        let store = ok (RowStore.openStore dir)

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
            ok (RowStore.commitToStoreWith false dir (Some own) mgr txn store)

        let engine = ok (RowStore.ensure committed)
        Assert.Equal(12UL, engine.ActiveSnapshot)

        store.Runtime.Unregister own
        RowStore.close committed |> ok)

[<Fact>]
let ``RowStore.clearKeyspaceChunks: チャンクを跨いでも全件を消す`` () =
    withStore "clear-chunks" (fun store ->
        let space = Keyspace.table "t"

        // ClearChunkEntries = 8192。2チャンク目まで進む件数で、
        // lastKeyからの再走査が無限ループしないことを確認する。
        let entries =
            [| for i in 0..8200 -> Entry.put (intKey i) (uint64 (i + 1)) (intRow i) |]

        let store =
            ok (RowStore.writeBatchesWithSnapshotWith false 0UL [ (space, entries) ] store)

        // 既存エントリより大きいSeqNoからtombstoneを採番する（実運用の再オープン相当）。
        let mgr =
            { TransactionManager.create () with
                NextSeqNo = 8202UL
                LastCommitSeqNo = 8201UL
            }

        let mgr, _ = ok (TransactionManager.beginTxnChecked mgr)
        let store, _mgr = ok (RowStore.clearKeyspaceChunks mgr space store)
        let rows = ok (RowStore.scan space [||] 0 store) |> SstScan.toArray |> ok
        Assert.Empty rows)

[<Fact>]
let ``RowStore.clearKeyspaceChunks: チャンクを跨いでも走査のハンドルを残さない`` () =
    withDir "clear-chunks-handles" (fun dir ->
        // memtable上限を1にして、すべてのチャンクをSSTableに落とす。
        let store =
            ok (
                RowStore.openStoreWithOptions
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
                ok (RowStore.writeBatchesWithSnapshotWith false 0UL [ (space, entries) ] store)

            let mgr =
                { TransactionManager.create () with
                    NextSeqNo = 8202UL
                    LastCommitSeqNo = 8201UL
                }

            let mgr, _ = ok (TransactionManager.beginTxnChecked mgr)
            let store, _mgr = ok (RowStore.clearKeyspaceChunks mgr space store)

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

            RowStore.close store |> ignore
        finally
            RowStore.close store |> ignore)

[<Fact>]
let ``RowStore.lastSeqNo: 書込み済みのSeqNoを巻き戻さない`` () =
    let check (tag: string) (options: RowStoreOptions) =
        withDir tag (fun dir ->
            let store =
                ok (
                    RowStore.openStoreWithOptions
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
                ok (RowStore.writeBatchesWithSnapshotWith false 0UL [ (Keyspace.table "t", [| entry |]) ] store)

            // engineのNextSeqNoが戻った状態（失敗したDDLでホストが保存しない状態）でも、
            // 書込み済みのSeqNoを下回らない。
            let stale =
                { store with
                    Engine = store.Engine.WithNextSeqNo(1UL)
                }

            Assert.True(RowStore.lastSeqNo stale >= 500UL, sprintf "lastSeqNo=%d" (RowStore.lastSeqNo stale))

            // 高水位を共有しない新しいRuntimeにしても、engineが保存済みのSeqNoを返す。
            let staleWithoutHighWater = { stale with Runtime = RootRuntime() }

            Assert.True(
                RowStore.lastSeqNo staleWithoutHighWater >= 500UL,
                sprintf "lastSeqNo=%d" (RowStore.lastSeqNo staleWithoutHighWater)
            )

            ok (RowStore.close store))

    check "last-seq-sync" RowStoreOptions.Default
    check "last-seq-version" RowStoreOptions.Background
