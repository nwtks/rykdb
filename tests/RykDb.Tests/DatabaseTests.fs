// ===========================================================================
// DB全体の通し経路テスト: トランザクション機構・永続性・内部機構
//
// 公開APIの `Session`（と `SessionPool`）を使い、内部機構
// （MVCC / WAL / プロセスロック / 索引のbackfill・後始末）を検証する。
// `DatabaseHost` の共有状態（snapshot登録・グループコミット）は
// DatabaseHostTests.fsにある。SQLの構文・意味論はSqlReferenceTests.fsにある。
// ===========================================================================

module RykDb.DatabaseTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 同期compactionでディスクのDBを開く（テスト用）。
let private openDiskSession (root: string) =
    ok (Session.OpenWithSync(root, SessionOptions.Default))

/// ライブラリAPIでDBを仕込む（E2Eで共通）。
let private seedLibrary (db: Session) =
    db
    |> fun d -> exec d "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT NOT NULL, age INTEGER)"
    |> fun d -> exec d "INSERT INTO people VALUES (1, 'alice', 30), (2, 'bob', 25), (3, 'carol', 35), (4, 'dave', 25)"
    |> fun d -> exec d "CREATE TABLE orders (oid INTEGER PRIMARY KEY, person_id INTEGER, amount INTEGER)"
    |> fun d -> exec d "INSERT INTO orders VALUES (1, 1, 100), (2, 1, 200), (3, 2, 50), (4, 3, 70), (5, 3, 20)"
    |> fun d -> exec d "CREATE INDEX idx_people_name ON people (name)"
    |> fun d -> exec d "CREATE INDEX idx_orders_pid ON orders (person_id)"

/// 任意のタイミングで書き込みだけ失敗させるエンジン（カタログ保存の失敗注入用）。
type private FailingWriteEngine(armed: bool ref, inner: IStorageEngine) =
    interface IStorageEngine with
        member _.NextSeqNo = inner.NextSeqNo
        member _.LastSeqNo = inner.LastSeqNo
        member _.ActiveSnapshot = inner.ActiveSnapshot
        member _.PublishedState = inner.PublishedState
        member _.WalState = inner.WalState
        member _.SyncWal position = inner.SyncWal position
        member _.LastFlushError = inner.LastFlushError
        member _.GetAtMasked key mask visible = inner.GetAtMasked key mask visible

        member _.ScanAtValues startKey limit visible needsValues =
            inner.ScanAtValues startKey limit visible needsValues

        member _.ScanAtMasked startKey limit mask visible =
            inner.ScanAtMasked startKey limit mask visible

        member _.WriteBatch entries =
            if armed.Value then
                err (DbError.create ErrorKind.IoError "injected write failure")
            else
                inner.WriteBatch entries
                |> Result.map (fun next -> FailingWriteEngine(armed, next) :> IStorageEngine)

        member _.WriteBatchDeferred entries =
            if armed.Value then
                err (DbError.create ErrorKind.IoError "injected write failure")
            else
                inner.WriteBatchDeferred entries
                |> Result.map (fun next -> FailingWriteEngine(armed, next) :> IStorageEngine)

        member _.WithNextSeqNo next =
            FailingWriteEngine(armed, inner.WithNextSeqNo next) :> IStorageEngine

        member _.WithActiveSnapshot snapshot =
            FailingWriteEngine(armed, inner.WithActiveSnapshot snapshot) :> IStorageEngine

        member _.WithHostState state =
            FailingWriteEngine(armed, inner.WithHostState state) :> IStorageEngine

        member _.FlushIfNeeded allocate =
            inner.FlushIfNeeded allocate
            |> Result.map (fun (next, flushed) -> FailingWriteEngine(armed, next) :> IStorageEngine, flushed)

        member _.MaybeFlush() =
            inner.MaybeFlush()
            |> Result.map (fun (next, error) -> FailingWriteEngine(armed, next) :> IStorageEngine, error)

        member _.Close() = inner.Close()

/// 既に開いているハンドルを「クラッシュで失った」ことにして開き直す。
/// 未commitのtransaction / WAL再生の検証に使う。
let private openWithTakingOver (root: string) =
    result {
        let! store = RowStore.openStoreTakingOver root
        return! Session.OpenWithStore(root, SessionOptions.Default, store)
    }

/// 最新SSTableの先頭バイトを壊し、mtimeを進める。
/// `openDatabase` はMaxSeqNoの復元でデータブロックを読まないため、open後に呼ぶ。
let private corruptNewestTableSstable (dir: string) =
    let newest =
        System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension)
        |> Array.maxBy (fun path -> System.Int64.Parse(System.IO.Path.GetFileNameWithoutExtension path))

    let bytes = System.IO.File.ReadAllBytes newest
    bytes.[0] <- bytes.[0] ^^^ 0xFFuy
    System.IO.File.WriteAllBytes(newest, bytes)
    System.IO.File.SetLastWriteTimeUtc(newest, System.DateTime.UtcNow.AddSeconds 1.0)

[<Fact>]
let ``Session: 値を使わない射影・集約は空の行でも件数を返す`` () =
    withSession "empty-row-pruning" (fun db0 ->
        let db =
            db0
            |> fun d -> exec d "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)"
            |> fun d -> exec d "INSERT INTO t VALUES (1, 10, 'x'), (2, 20, 'y')"

        let _, count = ok (execSql db "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(2L, asInt count.Rows.[0].[0])

        let _, constants = ok (execSql db "SELECT 1 FROM t")
        Assert.Equal<int>(2, constants.Rows.Length)
        Assert.Equal<int64>(1L, asInt constants.Rows.[0].[0])

        // 述語が定数なら列を読まない。
        let _, filtered = ok (execSql db "SELECT COUNT(*) FROM t WHERE 1 = 1")
        Assert.Equal<int64>(2L, asInt filtered.Rows.[0].[0])

        let _, distinct = ok (execSql db "SELECT DISTINCT 1 FROM t")
        Assert.Equal<int>(1, distinct.Rows.Length)

        let _, ordered = ok (execSql db "SELECT 1 FROM t ORDER BY 1")
        Assert.Equal<int>(2, ordered.Rows.Length)

        let _, grouped = ok (execSql db "SELECT COUNT(*) FROM t GROUP BY 1")
        Assert.Equal<int>(1, grouped.Rows.Length)
        Assert.Equal<int64>(2L, asInt grouped.Rows.[0].[0])

        // 派生テーブルでは内側の射影が列を評価するため、外側が値を不要でも
        // 内側の必要列を空にしてはいけない。
        let _, derivedAll = ok (execSql db "SELECT COUNT(*) FROM (SELECT * FROM t) AS x")
        Assert.Equal<int64>(2L, asInt derivedAll.Rows.[0].[0])

        let _, derivedA = ok (execSql db "SELECT COUNT(*) FROM (SELECT a FROM t) AS x")
        Assert.Equal<int64>(2L, asInt derivedA.Rows.[0].[0])

        // 部分列の復号: 選択していないbは読まない。
        let dbIx = exec db "CREATE INDEX idx_t_a ON t (a)"
        let _, selected = ok (execSql dbIx "SELECT a FROM t ORDER BY id")
        Assert.Equal<int64 array>([| 10L; 20L |], selected.Rows |> Array.map (fun r -> asInt r.[0]))

        // 索引スキャンでも必要な列だけ復号する。
        let _, byA = ok (execSql dbIx "SELECT b FROM t WHERE a = 20")
        Assert.Equal<string>("y", asText byA.Rows.[0].[0])

        // SELECT * は全列を要求する。
        let _, star = ok (execSql dbIx "SELECT * FROM t WHERE id = 1")
        Assert.Equal<string>("x", asText star.Rows.[0].[2])

        // transaction overlayは主キーを必要とするため、空マスクでも主キーを足す。
        ok (dbIx.Begin())
        let tx, _ = ok (execSql dbIx "UPDATE t SET b = 'z' WHERE id = 1")
        let _, countTx = ok (execSql tx "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(2L, asInt countTx.Rows.[0].[0])

        let _, bTx = ok (execSql tx "SELECT b FROM t WHERE id = 1")
        Assert.Equal<string>("z", asText bTx.Rows.[0].[0])
        ok (tx.Rollback()) |> ignore)

[<Fact>]
let ``Session: BEGIN/COMMITでまとめて反映される`` () =
    withSession "tx1" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        ok (db1.Begin())
        Assert.True db1.InTransaction

        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1, 1)")
        let db3, _ = ok (execSql db2 "INSERT INTO t VALUES (2, 2)")
        ok (db3.Commit())
        Assert.False db3.InTransaction

        let _db4, res = ok (execSql db3 "SELECT id FROM t")
        Assert.Equal<int>(2, res.Rows.Length))

[<Fact>]
let ``Session: commitしてないtransactionは残らない`` () =
    withDir "crash2" (fun dir ->
        let db = seedLibrary (openDiskSession dir)

        // 明示transactionを開いてwriteしてから捨てる。
        ok (db.Begin())
        let tx2 = exec db "INSERT INTO people VALUES (99, 'ghost', 1)"
        Assert.True tx2.InTransaction

        // `Close` しないので、幽霊行はWALにしか無い。
        // クラッシュでハンドルを失った状況を模すため、二重オープンする。
        let reopened = ok (openWithTakingOver dir)
        let count = query reopened "SELECT COUNT(*) FROM people"
        Assert.Equal<int64>(4L, asInt count.Rows.[0].[0])

        ok (reopened.Close()))

[<Fact>]
let ``SessionPool: 別接続の書き込みは既存transactionに見えない`` () =
    withDir "mvcc" (fun dir ->
        let pool = ok (SessionPool.OpenWith dir)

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
        ok (writer.Close())
        ok (pool.Close()))

[<Fact>]
let ``Session: ROLLBACKで元に戻る`` () =
    withSession "tx2" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1, 1)")

        ok (db2.Begin())
        let db3, _ = ok (execSql db2 "INSERT INTO t VALUES (2, 2)")
        ok (db3.Rollback())
        Assert.False db3.InTransaction

        let _db4, res = ok (execSql db3 "SELECT id FROM t")
        Assert.Equal<int>(1, res.Rows.Length))

[<Fact>]
let ``Session: 二重Beginと空のCommit / Rollback`` () =
    withSession "tx3" (fun db0 ->
        // 二重Beginは進行中のtransactionを維持する
        ok (db0.Begin())
        ok (db0.Begin())
        Assert.True db0.InTransaction

        // DMLなしのCommitはActiveのtransactionをそのまま流す
        ok (db0.Commit())
        Assert.False db0.InTransaction

        // transactionが無い状態のCommitはエラー
        expectError "transaction が無い Commit はエラー" (db0.Commit())
        // transactionが無い状態のRollbackは何もしない（後始末を失敗させない）
        ok (db0.Rollback()) |> ignore
        Assert.False db0.InTransaction)

[<Fact>]
let ``Session: transaction中の文エラーはそのまま返る`` () =
    withSession "tx4" (fun db0 ->
        ok (db0.Begin())
        expectError "BEGIN 中の存在しないテーブル" (execSql db0 "SELECT * FROM nope"))

[<Fact>]
let ``Session: 明示transaction中のDDLはエラーになる`` () =
    withSession "tx-ddl" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        ok (db1.Begin())
        // DDLは自動commitされてROLLBACKで戻らないので、明示的に拒否する
        expectError "BEGIN 中の CREATE TABLE" (execSql db1 "CREATE TABLE u (id INTEGER PRIMARY KEY)")
        expectError "BEGIN 中の CREATE INDEX" (execSql db1 "CREATE INDEX ix ON t (v)")
        expectError "BEGIN 中の DROP TABLE" (execSql db1 "DROP TABLE t")

        // transactionを閉じればDDLできる
        ok (db1.Commit())
        let db2 = exec db1 "CREATE TABLE u (id INTEGER PRIMARY KEY)"
        Assert.Contains("u", ok (db2.TableNames())))

[<Fact>]
let ``Session: 明示transaction内の書き込みがSELECTに見える`` () =
    withSession "tx6" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        ok (db1.Begin())
        let tx1, _ = ok (execSql db1 "INSERT INTO t VALUES (1, 10)")

        let tx2, added = ok (execSql tx1 "SELECT id, v FROM t")
        Assert.Equal<int>(1, added.Rows.Length)
        Assert.Equal<int64>(1L, asInt added.Rows.[0].[0])
        Assert.Equal<int64>(10L, asInt added.Rows.[0].[1])

        let tx3, _ = ok (execSql tx2 "UPDATE t SET v = 20 WHERE id = 1")
        let tx4, updated = ok (execSql tx3 "SELECT v FROM t")
        Assert.Equal<int64>(20L, asInt updated.Rows.[0].[0])

        let tx5, _ = ok (execSql tx4 "DELETE FROM t WHERE id = 1")
        let tx6, deleted = ok (execSql tx5 "SELECT id FROM t")
        Assert.Equal<int>(0, deleted.Rows.Length)

        ok (tx6.Commit())
        let _, after = ok (execSql tx6 "SELECT id FROM t")
        Assert.Equal<int>(0, after.Rows.Length))

[<Fact>]
let ``Session: 既存行があるtransaction内のINSERTはSELECTに全行見える`` () =
    withSession "tx-overlay-insert" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1, 10), (3, 30), (5, 50)")

        ok (db2.Begin())
        let tx1, _ = ok (execSql db2 "INSERT INTO t VALUES (0, 0), (2, 20), (4, 40)")
        let tx2, rows = ok (execSql tx1 "SELECT id, v FROM t ORDER BY id")
        Assert.Equal<int64 array>([| 0L; 1L; 2L; 3L; 4L; 5L |], rows.Rows |> Array.map (fun r -> asInt r.[0]))

        ok (tx2.Commit())
        let _, after = ok (execSql tx2 "SELECT id FROM t ORDER BY id")
        Assert.Equal<int64 array>([| 0L; 1L; 2L; 3L; 4L; 5L |], after.Rows |> Array.map (fun r -> asInt r.[0])))

[<Fact>]
let ``Session: 既存行があるtransaction内の複数UPDATEが正しい`` () =
    withSession "tx-overlay-update" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1, 10), (2, 20), (3, 30)")

        ok (db2.Begin())
        let tx1, _ = ok (execSql db2 "UPDATE t SET v = 100 WHERE id = 1")
        let tx2, _ = ok (execSql tx1 "UPDATE t SET v = 300 WHERE id = 3")

        let tx3, rows = ok (execSql tx2 "SELECT id, v FROM t ORDER BY id")
        Assert.Equal<int>(3, rows.Rows.Length)
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[0])
        Assert.Equal<int64>(100L, asInt rows.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt rows.Rows.[1].[0])
        Assert.Equal<int64>(20L, asInt rows.Rows.[1].[1])
        Assert.Equal<int64>(3L, asInt rows.Rows.[2].[0])
        Assert.Equal<int64>(300L, asInt rows.Rows.[2].[1])

        ok (tx3.Commit())
        let _, after = ok (execSql tx3 "SELECT id, v FROM t ORDER BY id")
        Assert.Equal<int64>(100L, asInt after.Rows.[0].[1])
        Assert.Equal<int64>(20L, asInt after.Rows.[1].[1])
        Assert.Equal<int64>(300L, asInt after.Rows.[2].[1]))

[<Fact>]
let ``Session: 既存行があるtransaction内の索引検索が書き込みを見る`` () =
    withSession "tx-overlay-index" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_t_v ON t (v)"
        let db3, _ = ok (execSql db2 "INSERT INTO t VALUES (1, 10), (2, 20), (3, 30)")

        ok (db3.Begin())
        let tx1, _ = ok (execSql db3 "INSERT INTO t VALUES (4, 40)")
        let tx2, added = ok (execSql tx1 "SELECT id FROM t WHERE v = 40")
        Assert.Equal<int>(1, added.Rows.Length)
        Assert.Equal<int64>(4L, asInt added.Rows.[0].[0])

        let tx3, _ = ok (execSql tx2 "DELETE FROM t WHERE id = 2")
        let tx4, deleted = ok (execSql tx3 "SELECT id FROM t WHERE v = 20")
        Assert.Equal<int>(0, deleted.Rows.Length)

        let tx5, _ = ok (execSql tx4 "UPDATE t SET v = 35 WHERE id = 3")
        let tx6, oldKey = ok (execSql tx5 "SELECT id FROM t WHERE v = 30")
        Assert.Equal<int>(0, oldKey.Rows.Length)

        let _, newKey = ok (execSql tx6 "SELECT id FROM t WHERE v = 35")
        Assert.Equal<int>(1, newKey.Rows.Length))

[<Fact>]
let ``Session: 明示transaction内の索引検索が書き込みを見る`` () =
    withSession "tx7" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_t_v ON t (v)"
        ok (db2.Begin())
        let tx1, _ = ok (execSql db2 "INSERT INTO t VALUES (1, 7)")
        let tx2, found = ok (execSql tx1 "SELECT id FROM t WHERE v = 7")
        Assert.Equal<int>(1, found.Rows.Length)

        let tx3, _ = ok (execSql tx2 "UPDATE t SET v = 8 WHERE id = 1")
        let tx4, oldKey = ok (execSql tx3 "SELECT id FROM t WHERE v = 7")
        Assert.Equal<int>(0, oldKey.Rows.Length)

        let _, newKey = ok (execSql tx4 "SELECT id FROM t WHERE v = 8")
        Assert.Equal<int>(1, newKey.Rows.Length))

[<Fact>]
let ``Session: LIMIT 1は後続の壊れたSSTableを開かない`` () =
    withDir "limit-pushdown" (fun dir ->
        // 2回に分けてCloseし、テーブルtのSSTableを2個作る。
        let db0 = openDiskSession dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1), (2)"
        ok (db2.Close())

        let db3 = openDiskSession dir
        let db4 = exec db3 "INSERT INTO t VALUES (3), (4)"
        ok (db4.Close())

        // openDatabaseはMaxSeqNoの復元で全SSTableを読むため、open後に壊す。
        let db5 = openDiskSession dir
        corruptNewestTableSstable dir

        // LIMIT 1は先頭1行だけなので、キー3以降の壊れたSSTableを開かない。
        let _, one = ok (execSql db5 "SELECT id FROM t LIMIT 1")
        Assert.Equal<int>(1, one.Rows.Length)
        Assert.Equal<int64>(1L, asInt one.Rows.[0].[0])

        // 全行が必要なら壊れたSSTableを開くのでCorruptionError。
        expectErrorKind ErrorKind.CorruptionError "LIMIT 10 は壊れた SSTable を開く" (execSql db5 "SELECT id FROM t LIMIT 10")

        ok (db5.Close()))

[<Fact>]
let ``Session: 主キー順のORDER BYはSortを作らずLIMITがストレージへ降りる`` () =
    withDir "orderby-pk-pushdown" (fun dir ->
        let db0 = openDiskSession dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1), (2)"
        ok (db2.Close())

        let db3 = openDiskSession dir
        let db4 = exec db3 "INSERT INTO t VALUES (3), (4)"
        ok (db4.Close())

        let db5 = openDiskSession dir
        corruptNewestTableSstable dir

        // 主キー昇順のORDER BYはSortノードを作らないので、
        // LIMITの件数ヒントが走査まで届き、壊れたSSTableを開かない。
        let _, one = ok (execSql db5 "SELECT id FROM t ORDER BY id LIMIT 1")
        Assert.Equal<int64>(1L, asInt one.Rows.[0].[0])

        // 別名越しのORDER BYも列参照に解決されるので同じ。
        let _, aliased = ok (execSql db5 "SELECT id AS k FROM t ORDER BY k LIMIT 1")
        Assert.Equal<int64>(1L, asInt aliased.Rows.[0].[0])

        // 降順はSortが必要で、ソートは全入力を読むためCorruptionError。
        expectErrorKind
            ErrorKind.CorruptionError
            "ORDER BY id DESC は全件を読む"
            (execSql db5 "SELECT id FROM t ORDER BY id DESC LIMIT 1")

        ok (db5.Close()))

[<Fact>]
let ``Session: UNIQUE索引のbackfillは重複値を拒否する`` () =
    withSession "ddl-unique-backfill" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 7), (2, 7)"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "重複値を含む UNIQUE 索引"
            (execSql db2 "CREATE UNIQUE INDEX ix_a ON t (a)")

        // 失敗したbackfill後も同じ名前で作成でき、索引keyspaceが不完全なまま公開されていないことを確認する。
        let db3 = exec db2 "CREATE INDEX ix_a ON t (a)"
        let _, found = ok (execSql db3 "SELECT id FROM t WHERE a = 7")
        Assert.Equal<int>(2, found.Rows.Length))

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

[<Fact>]
let ``Session: 失敗したUNIQUE backfillの後でも索引は古いエントリを復活させない`` () =
    let check (tag: string) (options: RowStoreOptions) =
        withDir tag (fun dir ->
            // 各チャンクがすぐflushされるようmemtableを極小にする。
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

            let session = ok (Session.OpenWithStore(dir, SessionOptions.Default, store))
            let session = exec session "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"

            // 8192行を超えて複数チャンクにし、先頭の2行を重複させる。
            let session =
                [ 1..8 ]
                |> List.fold
                    (fun s block ->
                        let start' = (block - 1) * 1000 + 1
                        let stop' = block * 1000

                        let values =
                            [ start'..stop' ]
                            |> List.map (fun i -> sprintf "(%d, %d)" i (if i <= 2 then 1 else i))
                            |> String.concat ","

                        exec s (sprintf "INSERT INTO t VALUES %s" values))
                    session

            expectErrorKind
                ErrorKind.ConstraintViolation
                "重複値を含む UNIQUE 索引"
                (execSql session "CREATE UNIQUE INDEX ix_a ON t (a)")

            // 失敗したbackfillのエントリ/後始末を残したまま削除する。
            let session = exec session "DELETE FROM t WHERE id = 1"

            // 同じ名前で作り直す。被覆列だけの検索はfetchせず索引キーから行を作る。
            let session = exec session "CREATE INDEX ix_a ON t (a)"

            let ids s =
                let _, rows = ok (execSql s "SELECT id FROM t WHERE a = 1")
                rows.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.sort |> List.ofArray

            Assert.Equal<int64 list>([ 2L ], ids session)
            ok (session.Close())

            let session = ok (Session.OpenWithSync(dir, SessionOptions.Default))
            Assert.Equal<int64 list>([ 2L ], ids session)
            ok (session.Close()))

    check "ddl-failed-backfill-sync" RowStoreOptions.Default
    check "ddl-failed-backfill-bg" RowStoreOptions.Background

[<Fact>]
let ``Session: 大量行でCREATE INDEX・UNIQUE INDEX・DROP TABLEが正しく通る`` () =
    withSession "ddl-index-chunks" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"

        let db2 =
            [ 1..3 ]
            |> List.fold
                (fun db block ->
                    let start = (block - 1) * 1000 + 1
                    let end' = block * 1000

                    let values =
                        [ start..end' ]
                        |> List.map (fun i -> sprintf "(%d, %d)" i (i % 10))
                        |> String.concat ","

                    exec db (sprintf "INSERT INTO t VALUES %s" values))
                db1

        let db3 = exec db2 "CREATE INDEX ix_a ON t (a)"
        let _, count = ok (execSql db3 "SELECT COUNT(*) FROM t WHERE a = 7")
        Assert.Equal<int64>(300L, asInt count.Rows.[0].[0])

        // UNIQUE検査も全件Setを保持せず、索引走査で行う。
        let db4 = exec db3 "CREATE UNIQUE INDEX ix_id ON t (id)"
        let _, found = ok (execSql db4 "SELECT COUNT(*) FROM t WHERE id = 1000")
        Assert.Equal<int64>(1L, asInt found.Rows.[0].[0])

        // 同様に負荷の高いDROP TABLEもチャンクで後始末できる。
        let db5 = exec db4 "DROP TABLE t"
        let db6 = exec db5 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let _, after = ok (execSql db6 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(0L, asInt after.Rows.[0].[0]))

[<Fact>]
let ``Session: CREATE INDEXは残った索引エントリを消してからbackfillする`` () =
    withDir "create-index-stale" (fun dir ->
        // 前回の失敗などで索引keyspaceにだけ残った行を用意する。
        let staleKey =
            KeyBuilder.ofIndexAndPrimary [| SqlValue.Int 999L |] [| SqlValue.Int 999L |]
            |> ok

        let staleValue: Row = Array.empty
        let store = ok (RowStore.openStore dir)

        let store =
            ok (
                RowStore.writeBatchesWithSnapshotWith
                    false
                    0UL
                    [ (Keyspace.index "ix_a", [| Entry.put staleKey 1UL staleValue |]) ]
                    store
            )

        ok (RowStore.close store)

        let db0 = openDiskSession dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_a ON t (a)"
        let _, rows = ok (execSql db2 "SELECT id FROM t WHERE a = 999")
        Assert.Empty rows.Rows
        ok (db2.Close()))

[<Fact>]
let ``Session: カタログ保存前に落ちたCREATE INDEXの孤児をopen時に回収する`` () =
    withDir "create-index-journal-orphan" (fun dir ->
        // カタログ保存前にcrashしたCREATE INDEXの索引エントリとジャーナルを用意する。
        let staleKey =
            KeyBuilder.ofIndexAndPrimary [| SqlValue.Int 999L |] [| SqlValue.Int 999L |]
            |> ok

        let store = ok (RowStore.openStore dir)

        let store =
            ok (
                RowStore.writeBatchesWithSnapshotWith
                    false
                    0UL
                    [ (Keyspace.index "ix_a", [| Entry.put staleKey 1UL Array.empty |]) ]
                    store
            )

        ok (DropCleanup.add store.Root [ Keyspace.index "ix_a" ])
        ok (RowStore.close store)

        let db0 = openDiskSession dir
        // openでジャーナルが片付けられている。
        Assert.Empty(ok (DropCleanup.pending dir))

        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_a ON t (a)"
        let _, rows = ok (execSql db2 "SELECT id FROM t WHERE a = 999")
        Assert.Empty rows.Rows
        ok (db2.Close()))

[<Fact>]
let ``Session: UNIQUE索引のbackfillは複数のNULLを許す`` () =
    withSession "unique-null-backfill" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, NULL), (2, NULL)"
        let db3 = exec db2 "CREATE UNIQUE INDEX ix_a ON t (a)"
        let _, count = ok (execSql db3 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(2L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``Session: DROP TABLE後の同名再作成で旧データが復活しない`` () =
    withSession "drop-table-recreate" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1, 'old'), (2, 'old')")
        let db3 = exec db2 "DROP TABLE t"
        let db4 = exec db3 "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT)"
        let _, res = ok (execSql db4 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(0L, asInt res.Rows.[0].[0]))

[<Fact>]
let ``Session: 索引ごとDROP TABLEしても旧索引エントリが復活しない`` () =
    withSession "drop-table-index" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1,10),(2,20)")
        let db3 = exec db2 "CREATE INDEX ix_g ON t (g)"
        let db4 = exec db3 "DROP TABLE t"
        let db5 = exec db4 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db6 = exec db5 "CREATE INDEX ix_g ON t (g)"
        let _, res = ok (execSql db6 "SELECT id FROM t WHERE g = 10")
        Assert.Equal<int>(0, res.Rows.Length))

[<Fact>]
let ``Session: DROP TABLEは索引keyspaceの孤児エントリも消す`` () =
    withDir "drop-table-stale" (fun dir ->
        let db0 = openDiskSession dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10)"
        let db3 = exec db2 "CREATE INDEX ix_g ON t (g)"
        ok (db3.Close())

        // 前回の失敗などで索引keyspaceにだけ残った行を追加する。
        let staleKey =
            KeyBuilder.ofIndexAndPrimary [| SqlValue.Int 999L |] [| SqlValue.Int 999L |]
            |> ok

        let store = ok (RowStore.openStore dir)

        let store =
            ok (
                RowStore.writeBatchesWithSnapshotWith
                    false
                    0UL
                    [ (Keyspace.index "ix_g", [| Entry.put staleKey 1000UL (Array.empty: Row) |]) ]
                    store
            )

        ok (RowStore.close store)

        let db4 = openDiskSession dir
        let db5 = exec db4 "DROP TABLE t"
        ok (db5.Close())

        let store = ok (RowStore.openStore dir)

        let indexRows =
            ok (RowStore.scan (Keyspace.index "ix_g") [||] 0 store) |> SstScan.toArray |> ok

        let tableRows =
            ok (RowStore.scan (Keyspace.table "t") [||] 0 store) |> SstScan.toArray |> ok

        Assert.Empty indexRows
        Assert.Empty tableRows
        ok (RowStore.close store))

[<Fact>]
let ``Session: 中断したDROPの後始末をopen時に再開する`` () =
    withDir "drop-cleanup-recover" (fun dir ->
        let db0 = openDiskSession dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10)"
        let db3 = exec db2 "CREATE INDEX ix_a ON t (a)"
        ok (db3.Close())

        // カタログ削除直後・keyspace後始末前にクラッシュした状態を作る。
        let store = ok (RowStore.openStore dir)
        let previous = ok (Catalog.load store)
        let next = Catalog.removeTable "t" previous
        let store = ok (Catalog.saveWith false store previous next)
        ok (DropCleanup.add store.Root [ Keyspace.table "t"; Keyspace.index "ix_a" ])
        ok (RowStore.close store)

        // open時にジャーナルを検出して後始末を再開する。
        let db4 = openDiskSession dir
        Assert.Empty(ok (db4.TableNames()))
        ok (db4.Close())

        let store = ok (RowStore.openStore dir)

        let tableRows =
            ok (RowStore.scan (Keyspace.table "t") [||] 0 store) |> SstScan.toArray |> ok

        let indexRows =
            ok (RowStore.scan (Keyspace.index "ix_a") [||] 0 store) |> SstScan.toArray |> ok

        Assert.Empty tableRows
        Assert.Empty indexRows
        Assert.Empty(ok (DropCleanup.pending store.Root))
        ok (RowStore.close store))

[<Fact>]
let ``Session: カタログ保存に失敗したDROPは後始末ジャーナルを残す`` () =
    withDir "drop-cleanup-save-fail" (fun dir ->
        let armed = ref false
        let store = ok (RowStore.openStore dir)

        let wrapped =
            { store with
                Engine = FailingWriteEngine(armed, store.Engine)
            }

        let session = ok (Session.OpenWithStore(dir, SessionOptions.Default, wrapped))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            armed.Value <- true
            expectErrorKind ErrorKind.IoError "カタログ保存の失敗" (session.Execute "DROP TABLE t")
            // WALのcommitだけ成立している場合、再起動後のカタログは削除済みで
            // keyspaceの後始末が必要になる。ここでジャーナルを消してはいけない。
            Assert.NotEmpty(ok (DropCleanup.pending dir))
        finally
            armed.Value <- false
            session.Close() |> ignore)

[<Fact>]
let ``Session: 壊れたDROPジャーナルでもopenは続く`` () =
    withDir "drop-cleanup-corrupt" (fun dir ->
        // 復号できない行があっても、後始末対象を特定できないだけなのでopenは止めない。
        System.IO.File.WriteAllText(System.IO.Path.Combine(dir, ".drop-cleanup"), "!!!\n")

        let session = ok (Session.OpenWithSync(dir, SessionOptions.Default))
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Close()) |> ignore)

[<Fact>]
let ``Session: DROP INDEX後の同名再作成で旧索引エントリが復活しない`` () =
    withSession "drop-index-recreate" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1,10),(2,20)")
        let db3 = exec db2 "CREATE INDEX ix_g ON t (g)"
        // 索引を落としてから行を消す（この間は索引tombstoneが書かれない）
        let db4 = exec db3 "DROP INDEX ix_g"
        let db5 = exec db4 "DELETE FROM t WHERE id = 1"
        let db6 = exec db5 "CREATE INDEX ix_g ON t (g)"
        // 旧エントリがkeyspaceに残っていれば、消した行が索引検索で復活する
        let _, gone = ok (execSql db6 "SELECT id FROM t WHERE g = 10")
        Assert.Equal<int>(0, gone.Rows.Length)

        let _, alive = ok (execSql db6 "SELECT id FROM t WHERE g = 20")
        Assert.Equal<int>(1, alive.Rows.Length)
        Assert.Equal<int64>(2L, asInt alive.Rows.[0].[0]))

[<Fact>]
let ``Session: 一連の流れが誤差なく通る`` () =
    withDir "flow" (fun dir ->
        let db0 = openDiskSession dir
        let db = seedLibrary db0

        // 単純な射影
        let all = query db "SELECT id, name, age FROM people ORDER BY id"
        Assert.Equal<string array>([| "id"; "name"; "age" |], all.Columns)
        Assert.Equal<int>(4, all.Rows.Length)
        Assert.Equal<string>("alice", asText all.Rows.[0].[1])
        Assert.Equal<int64>(25L, asInt all.Rows.[1].[2])

        // 集約
        let sum = query db "SELECT COUNT(*), MIN(age), MAX(age), SUM(age) FROM people"
        Assert.Equal<int64>(4L, asInt sum.Rows.[0].[0])
        Assert.Equal<int64>(25L, asInt sum.Rows.[0].[1])
        Assert.Equal<int64>(35L, asInt sum.Rows.[0].[2])

        // GROUP BY（seedのageは30, 25, 35, 25 → 25が2行、30と35が1行）
        let grouped = query db "SELECT age, COUNT(*) FROM people GROUP BY age ORDER BY age"
        Assert.Equal<int>(3, grouped.Rows.Length)
        Assert.Equal<int64>(25L, asInt grouped.Rows.[0].[0])
        Assert.Equal<int64>(2L, asInt grouped.Rows.[0].[1])
        Assert.Equal<int64>(30L, asInt grouped.Rows.[1].[0])
        Assert.Equal<int64>(1L, asInt grouped.Rows.[1].[1])
        Assert.Equal<int64>(35L, asInt grouped.Rows.[2].[0])
        Assert.Equal<int64>(1L, asInt grouped.Rows.[2].[1])

        // JOIN + 集約
        let joined =
            query
                db
                "SELECT people.name, SUM(orders.amount) FROM people JOIN orders ON people.id = orders.person_id GROUP BY people.name ORDER BY people.name"

        Assert.Equal<int>(3, joined.Rows.Length)
        Assert.Equal<string>("alice", asText joined.Rows.[0].[0])
        Assert.Equal<string>("bob", asText joined.Rows.[1].[0])
        Assert.Equal<string>("carol", asText joined.Rows.[2].[0])

        // 索引検索
        let byIndex = query db "SELECT id FROM people WHERE name = 'bob'"
        Assert.Equal<int>(1, byIndex.Rows.Length)
        Assert.Equal<int64>(2L, asInt byIndex.Rows.[0].[0])

        // UPDATE / DELETE
        let db2 = exec db "UPDATE people SET age = 26 WHERE name = 'bob'"
        let updated = query db2 "SELECT age FROM people WHERE name = 'bob'"
        Assert.Equal<int64>(26L, asInt updated.Rows.[0].[0])

        let db3 = exec db2 "DELETE FROM people WHERE name = 'dave'"
        let after = query db3 "SELECT COUNT(*) FROM people"
        Assert.Equal<int64>(3L, asInt after.Rows.[0].[0])

        // 例外は「例外を投げずにResultで返す」
        match execSql db3 "SELECT * FROM nope" with
        | Ok(_, _) -> Assert.Fail("存在しないテーブルで成功してよいはずがない")
        | Error e -> Assert.Contains("nope", DbError.toDisplayString e)

        ok (db3.Close()))

[<Fact>]
let ``末尾再帰: 60段の入れ子JOINが正しい行を返す`` () =
    // planの深さはJOINの数だけ伸びる（サブクエリ未対応なのでJoinが唯一の源泉）。
    // execはdescend（積む側）/ unwind（回す側）で末尾化済みだが、
    // 左へ下ろす「右テーブルを除いたスキーマ」が段をまたいで正しく累積するかは
    // 深さ方向で検証する。
    // 作成はfsync主導なので段数は60に抑える（120段で9秒かかる実測あり）。
    let n = 60

    withSession "deepjoin" (fun db0 ->
        let names = Array.init n (fun i -> sprintf "t%d" i)

        let db1 =
            names
            |> Array.fold
                (fun db name -> exec db (sprintf "CREATE TABLE %s (id INTEGER PRIMARY KEY, v INTEGER)" name))
                db0

        let db2 =
            names
            |> Array.mapi (fun i name -> sprintf "INSERT INTO %s VALUES (1,%d),(2,%d)" name i i)
            |> Array.fold (fun db sql -> exec db sql) db1

        // ONは「1つ前 のテーブル」と結ぶ（左深いチェーンを作る）。
        let onClauses =
            names
            |> Array.skip 1
            |> Array.mapi (fun k name -> sprintf "JOIN %s ON %s.id = %s.id" name names.[k] name)
            |> String.concat " "

        let sql = sprintf "SELECT t0.v, t%d.v FROM t0 %s ORDER BY t0.v" (n - 1) onClauses
        let _, res = ok (execSql db2 sql)
        // id = 1と2の2行が全段で一致する（エラーで0行になっていないこと）。
        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int>(2, res.Columns.Length)
        Assert.Equal<int64>(0L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(int64 (n - 1), asInt res.Rows.[0].[1])
        Assert.Equal<int64>(0L, asInt res.Rows.[1].[0])
        Assert.Equal<int64>(int64 (n - 1), asInt res.Rows.[1].[1]))

[<Fact>]
let ``末尾再帰: 多数の列を持つINSERT / UPDATEが完了する`` () =
    // 値リストの評価（gatherWith）は `evalOne … >>= fun … -> coerce …
    // >>= fun … -> gather …` で列の数だけフレームが積まれていた
    // （→ StackOverflow / exit 134）。`match` で受けて末尾再帰にしてある。
    let cols = 2_000
    let names = Array.init cols (fun i -> sprintf "c%d" i)

    // 主キーは必須（無いとCREATE TABLE自体がエラーになる）。
    let decls =
        names
        |> Array.mapi (fun i c -> sprintf "%s INTEGER%s" c (if i = 0 then " PRIMARY KEY" else ""))
        |> String.concat ", "

    let colList = String.concat ", " names
    let values = Array.init cols string |> String.concat ", "

    withSession "tail-gather" (fun db0 ->
        let db1 = exec db0 (sprintf "CREATE TABLE wide (%s)" decls)
        let db2 = exec db1 (sprintf "INSERT INTO wide (%s) VALUES (%s)" colList values)
        let inserted = query db2 "SELECT * FROM wide"
        Assert.Equal(1, inserted.Rows.Length)
        Assert.Equal(cols, inserted.Columns.Length)

        // UPDATEも同じ経路（SETの数だけgatherが回る）。SETの列数は
        // パーサのassignsにも効くので、こちらも末尾再帰にしてある。
        // 主キー（c0）は書き換えない（主キー更新は既知の別件なので外す）。
        let sets =
            Array.init (cols - 1) (fun i -> sprintf "c%d = %d" (i + 1) (i + 2))
            |> String.concat ", "

        let db3 = exec db2 (sprintf "UPDATE wide SET %s" sets)
        let updated = query db3 (sprintf "SELECT c0, c%d FROM wide" (cols - 1))
        Assert.Equal(1, updated.Rows.Length)
        Assert.Equal<int64>(0L, asInt updated.Rows.[0].[0])
        Assert.Equal<int64>(int64 cols, asInt updated.Rows.[0].[1]))

[<Fact>]
let ``Session: 閉じて開き直すとデータが残る`` () =
    withDir "i-reopen" (fun dir ->
        let db0 = openDiskSession dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2, _ins = ok (execSql db1 "INSERT INTO t VALUES (1, 'kept')")
        ok (db2.Close())

        // 開き直す
        let db3 = openDiskSession dir
        Assert.Equal<string list>([ "t" ], ok (db3.TableNames()))

        let _db4, res = ok (execSql db3 "SELECT v FROM t")
        Assert.Equal<int>(1, res.Rows.Length)

        let cell: SqlValue = res.Rows.[0].[0]
        let actual: string = asText cell
        Assert.Equal<string>("kept", actual)

        ok (db3.Close()))

[<Fact>]
let ``Session: カタログ破損で開くのに失敗してもロックを解放する`` () =
    withDir "catalog-corrupt-lock" (fun dir ->
        let db0 = openDiskSession dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        ok (db1.Close())

        let store = ok (RowStore.openStore dir)

        let store =
            ok (
                RowStore.writeBatchesWithSnapshotWith
                    false
                    0UL
                    [
                        (Keyspace.CatalogKeyspace,
                         [|
                             Entry.put
                                 (System.Text.Encoding.UTF8.GetBytes "table:broken")
                                 1000UL
                                 [| SqlValue.Blob [||] |]
                         |])
                    ]
                    store
            )

        ok (RowStore.close store)

        expectError "壊れたカタログを読めてしまう" (Session.OpenWithSync(dir, SessionOptions.Default))

        // 失敗したopenがロックを残していると、ここでIoErrorになる。
        let store = ok (RowStore.openStore dir)
        ok (RowStore.close store))

[<Fact>]
let ``Session: プロセス再起動を模してDiskから復元できる`` () =
    withDir "reopen" (fun dir ->
        let db = seedLibrary (openDiskSession dir)
        ok (db.Close())

        // 別ハンドルを「別プロセス」として扱う。
        let reopened = openDiskSession dir
        // `TableNames` の並び順は保証されない（keyspaceのディレクトリ順）のでソートする。
        Assert.Equal<string list>([ "orders"; "people" ], ok (reopened.TableNames()) |> List.sort)

        let people = query reopened "SELECT COUNT(*) FROM people"
        Assert.Equal<int64>(4L, asInt people.Rows.[0].[0])

        // 索引が「作られる前」に入った行も引ける（backfillの検証）
        let byIndex = query reopened "SELECT id FROM people WHERE name = 'carol'"
        Assert.Equal<int>(1, byIndex.Rows.Length)
        Assert.Equal<int64>(3L, asInt byIndex.Rows.[0].[0])

        ok (reopened.Close()))

[<Fact>]
let ``Session: Closeしなくてもcommit済みの行は残る`` () =
    withDir "crash" (fun dir ->
        let _db = seedLibrary (openDiskSession dir)
        // Closeを呼ばない（memtableはSSTable未落下、残るのはWAL再生のみ）。
        let reopened = ok (openWithTakingOver dir)

        let count = query reopened "SELECT COUNT(*) FROM people"
        Assert.Equal<int64>(4L, asInt count.Rows.[0].[0])

        ok (reopened.Close()))

[<Fact>]
let ``Session: 別プロセスが開いているDBは開けない`` () =
    withDir "proc-lock" (fun dir ->
        // 別プロセスが `FileShare.None` でロックを押さえている状態（同一プロセスの別fdでも同じ扱い）。
        use _held =
            new System.IO.FileStream(
                System.IO.Path.Combine(dir, ".rykdb.format"),
                System.IO.FileMode.OpenOrCreate,
                System.IO.FileAccess.ReadWrite,
                System.IO.FileShare.None
            )

        expectErrorKind ErrorKind.IoError "別プロセスが開いている DB は開けない" (Session.OpenWithSync(dir, SessionOptions.Default)))

[<Fact>]
let ``Session: 同じrootを二度開くと同じプロセスのエラーになり、Close後は開ける`` () =
    withDir "proc-lock-share" (fun dir ->
        let lockPath = System.IO.Path.Combine(dir, ".rykdb.format")

        let canLockExternally () =
            try
                use _ =
                    new System.IO.FileStream(
                        lockPath,
                        System.IO.FileMode.OpenOrCreate,
                        System.IO.FileAccess.ReadWrite,
                        System.IO.FileShare.None
                    )

                true
            with :? System.IO.IOException ->
                false

        let db1 = openDiskSession dir
        Assert.False(canLockExternally ())
        // 同じrootを二度開くと、memtableが分かれて古い行を読むので拒否する。
        expectErrorKind ErrorKind.IoError "同じ root の二重オープン" (Session.OpenWithSync(dir, SessionOptions.Default))

        // Closeすればロックも外れ、開き直せる。
        ok (db1.Close())
        Assert.True(canLockExternally ())

        let db2 = openDiskSession dir
        ok (db2.Close()))

[<Fact>]
let ``Session: transaction中のSessionをCloseしてもロックが外れる`` () =
    withDir "proc-lock-txn" (fun dir ->
        let session = openDiskSession dir
        ok (session.Begin())
        // 進行中transactionを持つ接続を閉じても、rollbackしてからロックが外れる。
        ok (session.Close())
        openDiskSession dir |> fun next -> ok (next.Close()))

[<Fact>]
let ``Session: 返した行を書き換えてもDBの内容は変わらない`` () =
    withSession "row-alias" (fun db0 ->
        let db = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v BLOB)"
        let db = exec db "INSERT INTO t VALUES (1, X'0102')"
        let result = query db "SELECT id, v FROM t"
        Assert.Equal<int>(1, result.Rows.Length)

        // 返された行配列とBlobのbyte[] を書き換える。
        result.Rows.[0].[0] <- SqlValue.Int 99L

        match result.Rows.[0].[1] with
        | SqlValue.Blob bytes -> bytes.[0] <- 0xFFuy
        | _ -> Assert.Fail "BLOB ではありません"

        let again = query db "SELECT id, v FROM t"
        Assert.Equal<int64>(1L, asInt again.Rows.[0].[0])

        match again.Rows.[0].[1] with
        | SqlValue.Blob bytes -> Assert.Equal<byte>(1uy, bytes.[0])
        | _ -> Assert.Fail "BLOB ではありません")

[<Fact>]
let ``Session: 非被覆索引は本体から列をfetchする`` () =
    withSession "index-fetch" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10, 'x'), (2, 20, 'y')"
        let db3 = exec db2 "CREATE INDEX ix_a ON t (a)"

        // 索引列aで引き、非被覆列bを本体から取る。
        let _, byIndex = ok (execSql db3 "SELECT b FROM t WHERE a = 20")
        Assert.Equal(1, byIndex.Rows.Length)
        Assert.Equal<string>("y", asText byIndex.Rows.[0].[0])

        let _, all = ok (execSql db3 "SELECT * FROM t WHERE a = 10")
        Assert.Equal(3, all.Rows.[0].Length)
        Assert.Equal<int64>(1L, asInt all.Rows.[0].[0])
        Assert.Equal<int64>(10L, asInt all.Rows.[0].[1])
        Assert.Equal<string>("x", asText all.Rows.[0].[2])

        // 値を必要としない集約はfetchしない（件数は索引だけで分かる）。
        let _, count = ok (execSql db3 "SELECT COUNT(*) FROM t WHERE a >= 0")
        Assert.Equal<int64>(2L, asInt count.Rows.[0].[0])

        // ALTERで足した列も索引経由でfetchできる。
        let db4 = exec db3 "ALTER TABLE t ADD COLUMN c INTEGER DEFAULT 7"
        let _, added = ok (execSql db4 "SELECT c, b FROM t WHERE a = 10")
        Assert.Equal<int64>(7L, asInt added.Rows.[0].[0])
        Assert.Equal<string>("x", asText added.Rows.[0].[1]))

[<Fact>]
let ``Session: 索引fetchはtransactionの書き込みを見る`` () =
    withSession "index-fetch-txn" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10, 'x'), (2, 20, 'y')"
        let db3 = exec db2 "CREATE INDEX ix_a ON t (a)"
        let db4 = exec db3 "BEGIN"
        let db5 = exec db4 "INSERT INTO t VALUES (3, 30, 'z')"

        let _, inserted = ok (execSql db5 "SELECT b FROM t WHERE a = 30")
        Assert.Equal<string>("z", asText inserted.Rows.[0].[0])

        let db6 = exec db5 "UPDATE t SET b = 'w' WHERE id = 1"
        let _, updated = ok (execSql db6 "SELECT b FROM t WHERE a = 10")
        Assert.Equal<string>("w", asText updated.Rows.[0].[0])

        let db7 = exec db6 "DELETE FROM t WHERE id = 2"
        let _, deleted = ok (execSql db7 "SELECT b FROM t WHERE a = 20")
        Assert.Empty deleted.Rows

        let db8 = exec db7 "ROLLBACK"
        let _, rolledBack = ok (execSql db8 "SELECT b FROM t WHERE a = 10")
        Assert.Equal<string>("x", asText rolledBack.Rows.[0].[0]))
