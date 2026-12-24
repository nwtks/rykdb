// ===========================================================================
// 運用SQL文（CHECKPOINT / VACUUM / SHOW STATUS）とSessionOptionsの追加項目
// ===========================================================================

module RykDb.OpsSqlTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 行の (name, value) をマップにする（SHOW STATUS用）。
let private statusMap (session: Session) =
    match ok (session.Execute "SHOW STATUS") with
    | result ->
        result.Rows
        |> Array.map (fun row -> asText row.[0], asText row.[1])
        |> Map.ofArray

[<Fact>]
let ``CHECKPOINTは確定済みmemtableをSSTableへflushする`` () =
    withDir "ops-checkpoint" (fun dir ->
        let session = ok (Session.OpenWith(dir, SessionOptions.Default))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
            let before = session.StorageDiagnostics()
            Assert.True(before.MemtableBytes > 0L, "CHECKPOINT前はmemtableにデータがある")
            Assert.Equal(0, before.L0Files)

            ok (session.Execute "CHECKPOINT") |> ignore
            let after = session.StorageDiagnostics()
            Assert.Equal(0L, after.MemtableBytes)
            Assert.True(after.L0Files >= 1, "CHECKPOINT後はL0にSSTableがある")
            Assert.True(session.DiagnosticsSnapshot().LastFlushSucceededAtUtc.IsSome)

            let result = ok (session.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(2L, asInt result.Rows.[0].[0])
        finally
            session.Close() |> ignore)

[<Fact>]
let ``CHECKPOINTはtransaction中はSyntaxErrorになる`` () =
    withDir "ops-checkpoint-txn" (fun dir ->
        let session = ok (Session.OpenWith(dir, SessionOptions.Default))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (session.Execute "BEGIN") |> ignore
            expectErrorKind ErrorKind.SyntaxError "transaction中のCHECKPOINT" (session.Execute "CHECKPOINT")
            ok (session.Execute "ROLLBACK") |> ignore
        finally
            session.Close() |> ignore)

[<Fact>]
let ``VACUUMは全レベルを最下位へ寄せ、削除済みの版を回収する`` () =
    withDir "ops-vacuum" (fun dir ->
        let session = ok (Session.OpenWith(dir, SessionOptions.Default))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1, 0)") |> ignore

            // 複数回に分けて書いてL0ファイルを増やし、同じ行を更新・削除する。
            for i in 1..3 do
                ok (session.Execute(sprintf "UPDATE t SET v = %d WHERE id = 1" i)) |> ignore
                ok (session.Execute "CHECKPOINT") |> ignore

            ok (session.Execute "INSERT INTO t VALUES (2, 100)") |> ignore
            ok (session.Execute "DELETE FROM t WHERE id = 2") |> ignore
            ok (session.Execute "CHECKPOINT") |> ignore
            let before = session.StorageDiagnostics()
            Assert.True(before.L0Files >= 2, "VACUUM前にL0ファイルが複数ある")

            ok (session.Execute "VACUUM") |> ignore
            let after = session.StorageDiagnostics()
            Assert.Equal(0, after.L0Files)
            Assert.Equal(0L, after.MemtableBytes)

            // 最下位レベル（L6）に集約される。
            let bottom = after.LevelFiles.Length - 1
            Assert.True(after.LevelFiles.[0 .. bottom - 1] |> Array.forall ((=) 0))
            Assert.True(after.LevelFiles.[bottom] >= 1, "最下位レベルにファイルがある")

            // 最新の版だけが残る（削除済みの行は戻らない）。
            let result = ok (session.Execute "SELECT id, v FROM t ORDER BY id")
            Assert.Equal<int>(1, result.Rows.Length)
            Assert.Equal<int64>(1L, asInt result.Rows.[0].[0])
            Assert.Equal<int64>(3L, asInt result.Rows.[0].[1])
        finally
            session.Close() |> ignore)

[<Fact>]
let ``VACUUMは最下位レベルの古い版とtombstoneも回収する`` () =
    withDir "ops-vacuum-l6" (fun dir ->
        let pool = ok (SessionPool.OpenWith dir)
        let db = ok (pool.CreateSession())
        let reader = ok (pool.CreateSession())

        try
            ok (db.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

            ok (db.Execute "INSERT INTO t VALUES (1, 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa')")
            |> ignore

            ok (db.Execute "CHECKPOINT") |> ignore
            ok (db.Execute "VACUUM") |> ignore

            // リーダーのsnapshotが古い間に削除すると、最下位レベルに旧値とtombstoneが残る。
            ok (reader.Execute "BEGIN READ ONLY") |> ignore
            ok (db.Execute "DELETE FROM t WHERE id = 1") |> ignore
            ok (db.Execute "CHECKPOINT") |> ignore
            ok (db.Execute "VACUUM") |> ignore
            let before = db.StorageDiagnostics()
            let bottom = before.LevelFiles.Length - 1
            Assert.True(before.LevelFiles.[bottom] >= 1, "最下位レベルにファイルがありません")
            let bytesBefore = before.LevelBytes.[bottom]

            // リーダーが終了した後は、最下位レベルの自己compactionで旧値とtombstoneを回収する。
            ok (reader.Execute "ROLLBACK") |> ignore
            ok (db.Execute "VACUUM") |> ignore
            let after = db.StorageDiagnostics()
            Assert.True(after.LevelBytes.[bottom] < bytesBefore, "最下位レベルの不要な版が回収されていません")
            let count = ok (db.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(0L, asInt count.Rows.[0].[0])
        finally
            db.Close() |> ignore
            reader.Close() |> ignore
            pool.Close() |> ignore)

[<Fact>]
let ``SHOW STATUSは診断値のnameとvalueを返す`` () =
    withDir "ops-show-status" (fun dir ->
        let session = ok (Session.OpenWith(dir, SessionOptions.Default))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
            ok (session.Execute "INSERT INTO t VALUES (1)") |> ignore

            let status = statusMap session
            Assert.True(status.ContainsKey "memtable_bytes")
            Assert.True(status.ContainsKey "level_files")
            Assert.True(status.ContainsKey "last_commit_seq")
            Assert.True(status.ContainsKey "cache_hits")
            Assert.True(int64 status.["last_commit_seq"] >= 1L)

            // transaction中でも読める。
            ok (session.Execute "BEGIN") |> ignore
            let inTxn = statusMap session
            Assert.True(inTxn.ContainsKey "active_write_transactions")
            Assert.Equal("1", inTxn.["active_write_transactions"])
            ok (session.Execute "ROLLBACK") |> ignore
        finally
            session.Close() |> ignore)

[<Fact>]
let ``SessionOptionsのMemLimitBytesはStorageDiagnosticsの上限に反映される`` () =
    withDir "ops-options-memlimit" (fun dir ->
        let options =
            { SessionOptions.Default with
                MemLimitBytes = 1024 * 1024
            }

        let session = ok (Session.OpenWith(dir, options))

        try
            Assert.Equal(1024L * 1024L, session.StorageDiagnostics().MemtableLimitBytes)
        finally
            session.Close() |> ignore)

[<Fact>]
let ``SessionOptionsの不正なMemLimitBytesとMaxLevelBytesはOpenで失敗する`` () =
    withDir "ops-options-invalid" (fun dir ->
        let badMem =
            { SessionOptions.Default with
                MemLimitBytes = 0
            }

        match Session.OpenWith(dir, badMem) with
        | Error e -> Assert.Equal(ErrorKind.CapacityError, e.Kind)
        | Ok session ->
            session.Close() |> ignore
            Assert.Fail "MemLimitBytes=0 は失敗するはず"

        let badLevels =
            { SessionOptions.Default with
                MaxLevelBytes = [| 1L; 2L |]
            }

        match Session.OpenWith(dir, badLevels) with
        | Error e -> Assert.Equal(ErrorKind.CapacityError, e.Kind)
        | Ok session ->
            session.Close() |> ignore
            Assert.Fail "要素数が足りないMaxLevelBytesは失敗するはず")
