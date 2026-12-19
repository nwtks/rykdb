// ===========================================================================
// SessionOptions.fsのテスト（結果上限・検証）
// ===========================================================================

module RykDb.SessionOptionsTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private withDiskSessionOptions options (tag: string) (f: Session -> unit) =
    withDir tag (fun dir ->
        let session = ok (Session.OpenWith(dir, options))

        try
            f session
        finally
            session.Close() |> ignore)

[<Fact>]
let ``SessionOptions: 行数上限を超えるSELECTはCapacityError`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 2L
            MaxResultBytes = System.Int64.MaxValue
        }

    withDiskSessionOptions options "session-row-limit" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1); INSERT INTO t VALUES (2); INSERT INTO t VALUES (3)")
        |> ignore

        expectErrorKind ErrorKind.CapacityError "行数上限を超えたら CapacityError" (session.Execute "SELECT * FROM t")

        // INSERTは行数上限の対象外。
        ok (session.Execute "INSERT INTO t VALUES (4)") |> ignore)

[<Fact>]
let ``SessionOptions: 複数SELECTは累積で上限を判定する`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 3L
            MaxResultBytes = System.Int64.MaxValue
        }

    withDiskSessionOptions options "session-cumulative-limit" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1); INSERT INTO t VALUES (2); INSERT INTO t VALUES (3)")
        |> ignore

        // 合計3行までは成功する。
        let rows = ok (session.Execute "SELECT * FROM t LIMIT 1; SELECT * FROM t LIMIT 2")
        Assert.Equal<int>(3, rows.RowsAffected)

        // 2文目で累積上限を超える。
        expectErrorKind
            ErrorKind.CapacityError
            "累積上限を超えたら CapacityError"
            (session.Execute "SELECT * FROM t; SELECT * FROM t"))

[<Fact>]
let ``SessionOptions: 0行上限でも0行のSELECTは成功する`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 0L
            MaxResultBytes = 0L
        }

    withDiskSessionOptions options "session-zero-limit" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        let empty = ok (session.Execute "SELECT * FROM t")
        Assert.Empty empty.Rows
        expectErrorKind ErrorKind.CapacityError "1行でも上限超過" (session.Execute "SELECT 1"))

[<Fact>]
let ``SessionOptions: Decorrelate = falseでもEXISTS・スカラー集約・INが正しい結果を返す`` () =
    let options =
        { SessionOptions.Default with
            Decorrelate = false
        }

    withDiskSessionOptions options "session-decorrelate-off" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER)")
        |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1,1),(2,1),(3,NULL)") |> ignore

        let count sql =
            let result = ok (session.Execute sql)
            asInt result.Rows.[0].[0]

        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k)"
        )

        Assert.Equal<int64>(
            1L,
            count "SELECT COUNT(*) FROM t AS o WHERE NOT EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k)"
        )

        // セミ/アンチ結合へ書き換える形（複数等値・非等値）でも結果が変わらない
        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k AND x.id = o.id)"
        )

        Assert.Equal<int64>(
            1L,
            count "SELECT COUNT(*) FROM t AS o WHERE NOT EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k AND x.id = o.id)"
        )

        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k >= o.k)"
        )
        // スカラー集約と正のINもdecorrelationの有無で結果が変わらない。
        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE (SELECT MAX(x.k) FROM t AS x WHERE x.k = o.k) >= 1"
        )

        Assert.Equal<int64>(
            2L,
            count "SELECT COUNT(*) FROM t AS o WHERE o.k IN (SELECT x.k FROM t AS x WHERE x.id <= o.id)"
        ))


[<Fact>]
let ``SessionOptions: -1は無制限、-2以下は開くときにCapacityError`` () =
    let dir = newDir "session-invalid-options"

    try
        // -1は「無制限」。開けて、上限を超える行数でも返る。
        let unlimited =
            { SessionOptions.Default with
                MaxResultRows = -1L
                MaxResultBytes = -1L
            }

        match Session.OpenWith(dir, unlimited) with
        | Error e -> Assert.Fail $"無制限の上限で開けませんでした: {e.Message}"
        | Ok session ->
            use session = session
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1); INSERT INTO t VALUES (2); INSERT INTO t VALUES (3)")
            |> ignore

            let rows = ok (session.Execute "SELECT * FROM t")
            Assert.Equal<int>(3, rows.Rows.Length)

        // -2は不正。
        let invalid =
            { SessionOptions.Default with
                MaxResultRows = -2L
            }

        expectErrorKind ErrorKind.CapacityError "-2 の行数上限はエラー" (Session.OpenWith(dir, invalid))
    finally
        System.IO.Directory.Delete(dir, true)

[<Fact>]
let ``SessionOptions: 不正な上限値と設定を拒否する`` () =
    Assert.Equal(5000L, SessionOptions.Default.DdlWaitTimeoutMs)
    ok (SessionOptions.validate SessionOptions.Default)

    ok (
        SessionOptions.validate
            { SessionOptions.Default with
                MaxResultRows = -1L
                MaxResultBytes = -1L
                WorkMemBytes = -1L
                SortBufferBytes = -1L
                AutoAnalyzeMinChanges = 0L
                MaxSnapshotAge = -1L
                MaxAutoRetries = 0
                DdlWaitTimeoutMs = -1L
                CommitBatchDelayMicros = 0
                BlockCacheBytes = 0L
                CompactionIntervalMs = 0
                CompactionMaxBackoffMs = 0
                CompactionBytesPerSecond = 0L
                L0SlowdownThreshold = 0
                L0StopThreshold = 0
            }
    )

    let cases =
        [
            { SessionOptions.Default with
                MaxResultRows = -2L
            },
            ErrorKind.CapacityError,
            "MaxResultRows"
            { SessionOptions.Default with
                MaxResultBytes = -2L
            },
            ErrorKind.CapacityError,
            "MaxResultBytes"
            { SessionOptions.Default with
                WorkMemBytes = -2L
            },
            ErrorKind.CapacityError,
            "WorkMemBytes"
            { SessionOptions.Default with
                SortBufferBytes = -2L
            },
            ErrorKind.CapacityError,
            "SortBufferBytes"
            { SessionOptions.Default with
                AutoAnalyzeMinChanges = -1L
            },
            ErrorKind.CapacityError,
            "AutoAnalyzeMinChanges"
            { SessionOptions.Default with
                MaxSnapshotAge = -2L
            },
            ErrorKind.CapacityError,
            "MaxSnapshotAge"
            { SessionOptions.Default with
                MaxAutoRetries = -1
            },
            ErrorKind.CapacityError,
            "MaxAutoRetries"
            { SessionOptions.Default with
                DdlWaitTimeoutMs = -2L
            },
            ErrorKind.CapacityError,
            "DdlWaitTimeoutMs"
            { SessionOptions.Default with
                CommitBatchDelayMicros = -1
            },
            ErrorKind.CapacityError,
            "CommitBatchDelayMicros"
            { SessionOptions.Default with
                BlockCacheBytes = -1L
            },
            ErrorKind.CapacityError,
            "BlockCacheBytes"
            { SessionOptions.Default with
                CompactionIntervalMs = -1
            },
            ErrorKind.CapacityError,
            "CompactionIntervalMs"
            { SessionOptions.Default with
                CompactionMaxBackoffMs = -1
            },
            ErrorKind.CapacityError,
            "CompactionMaxBackoffMs"
            { SessionOptions.Default with
                CompactionBytesPerSecond = -1L
            },
            ErrorKind.CapacityError,
            "CompactionBytesPerSecond"
            { SessionOptions.Default with
                L0SlowdownThreshold = -1
            },
            ErrorKind.CapacityError,
            "L0SlowdownThreshold"
            { SessionOptions.Default with
                L0StopThreshold = -1
            },
            ErrorKind.CapacityError,
            "L0StopThreshold"

            { SessionOptions.Default with
                DurabilityProfile = DurabilityProfile.PowerLoss(BclStorageSync.Instance :> IStorageSync)
            },
            ErrorKind.TypeError,
            "DurabilityProfile.PowerLoss"
        ]

    for options, kind, label in cases do
        match SessionOptions.validate options with
        | Ok() -> Assert.Fail(sprintf "%s を拒否しませんでした" label)
        | Error e ->
            Assert.Equal<ErrorKind>(kind, e.Kind)
            Assert.Contains(label, e.Message)
