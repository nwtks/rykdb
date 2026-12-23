// ===========================================================================
// DurabilityTests — 実プロセスのkill（SIGKILL / TerminateProcess）に対する耐久性（L3）。
// workerを子プロセスとして起動し、ACKやPHASEを待ってからProcess.Killで止める。
// ===========================================================================

module RykDb.DurabilityTests

open Xunit
open RykDb.TestHelpers
open RykDb.DurabilitySupport

/// ACK行がcount件以上になるまで待ち、ACK済みtxnを返す。
let private readAcks (worker: WorkerProcess) (count: int) =
    let lines =
        worker.ReadUntil((fun received -> (parseAckTxns received).Length >= count), 30000)

    parseAckTxns lines

/// PHASE行が来るまで待ち、受信したACK済みtxnを返す。
let private readUntilPhase (worker: WorkerProcess) (phase: string) =
    let lines = worker.ReadUntil((fun received -> List.contains phase received), 60000)
    parseAckTxns lines

let private soakRounds () =
    match System.Environment.GetEnvironmentVariable "RYKDB_DURABILITY_SOAK" with
    | "1" -> 10
    | _ -> 3

let private verifyAcked (dir: string) (acked: int64 list) (rowsPerTxn: int64) =
    let session = openForVerify dir

    try
        assertCommittedTxns session acked rowsPerTxn
        ok (session.Verify()) |> ignore
    finally
        session.Close() |> ignore

[<Fact>]
let ``Durability: 連続commit中のkill後もACK済みcommitが残る`` () =
    withDir "dur-kill-commit" (fun dir ->
        use worker =
            new WorkerProcess([ "commits"; "--dir"; dir; "--start-txn"; "0"; "--count"; "100000000" ])

        let acked = readAcks worker 5
        worker.Kill()
        Assert.True(acked.Length >= 5, sprintf "ACKを5件読めませんでした: %A" acked)
        verifyAcked dir acked 3L)

[<Fact>]
let ``Durability: autocommitのINSERTもkill後にACK済み行が残る`` () =
    withDir "dur-kill-autocommit" (fun dir ->
        use worker =
            new WorkerProcess(
                [
                    "commits"
                    "--dir"
                    dir
                    "--start-txn"
                    "0"
                    "--count"
                    "100000000"
                    "--autocommit"
                ]
            )

        let acked = readAcks worker 5
        worker.Kill()
        Assert.True(acked.Length >= 5, sprintf "ACKを5件読めませんでした: %A" acked)
        verifyAcked dir acked 1L)

[<Fact>]
let ``Durability: 未COMMITのtransaction行はkill後に見えない`` () =
    withDir "dur-kill-txn" (fun dir ->
        let acked =
            use setup =
                new WorkerProcess([ "commits"; "--dir"; dir; "--start-txn"; "0"; "--count"; "100000000" ])

            let acked = readAcks setup 2
            setup.Kill()
            acked

        let session = openForVerify dir

        try
            assertCommittedTxns session acked 3L
        finally
            session.Close() |> ignore

        use held =
            new WorkerProcess([ "txn-hold"; "--dir"; dir; "--txn"; "900"; "--rows"; "3" ])

        held.ReadUntil((fun lines -> List.contains "IN_TXN 900" lines), 30000) |> ignore
        held.Kill()
        let session = openForVerify dir

        try
            assertCommittedTxns session acked 3L
            assertTxnAbsent session 900L
            ok (session.Verify()) |> ignore
        finally
            session.Close() |> ignore)

[<Fact>]
let ``Durability: Flush中のkillでもACK済み行とDB整合性が保たれる`` () =
    withDir "dur-kill-flush" (fun dir ->
        let rows = 2000

        use worker =
            new WorkerProcess([ "flush-workload"; "--dir"; dir; "--rows"; string rows ])

        let acked = readUntilPhase worker "PHASE flush"
        worker.Kill()
        Assert.True(List.contains 0L acked, sprintf "一括INSERTのACKがありません: %A" acked)
        verifyAcked dir acked (int64 rows)
        // 再オープンしても同じ行が見える。
        verifyAcked dir acked (int64 rows))

[<Fact>]
let ``Durability: CREATE INDEX中のkillは索引を作らないか完全な索引だけ残す`` () =
    withDir "dur-kill-index" (fun dir ->
        let rows = 2000
        use worker = new WorkerProcess([ "ddl-index"; "--dir"; dir; "--rows"; string rows ])
        let acked = readUntilPhase worker "PHASE create-index"
        worker.Kill()
        Assert.True(List.contains 0L acked, sprintf "一括INSERTのACKがありません: %A" acked)
        let session = openForVerify dir

        try
            assertCommittedTxns session acked (int64 rows)
            assertIndexCompleteIfPresent session "ix_v" rows
            ok (session.Verify()) |> ignore
        finally
            session.Close() |> ignore)

[<Fact>]
let ``Durability: ALTER TABLE中のkillは列追加を原子的に反映する`` () =
    withDir "dur-kill-alter" (fun dir ->
        let rows = 2000
        use worker = new WorkerProcess([ "alter"; "--dir"; dir; "--rows"; string rows ])
        let acked = readUntilPhase worker "PHASE alter"
        worker.Kill()
        Assert.True(List.contains 0L acked, sprintf "一括INSERTのACKがありません: %A" acked)
        let session = openForVerify dir

        try
            assertCommittedTxns session acked (int64 rows)
            assertAlterAtomic session rows
            ok (session.Verify()) |> ignore
        finally
            session.Close() |> ignore)

[<Fact>]
let ``Durability: 連続でkillと再オープンを繰り返してもACK済みcommitが失われない`` () =
    withDir "dur-kill-repeat" (fun dir ->
        let rounds = soakRounds ()
        let mutable ackedAll = Set.empty
        let mutable nextStart = 0L

        for _ in 1..rounds do
            use worker =
                new WorkerProcess(
                    [
                        "commits"
                        "--dir"
                        dir
                        "--start-txn"
                        string nextStart
                        "--count"
                        "100000000"
                    ]
                )

            let acked = readAcks worker 2
            worker.Kill()
            ackedAll <- Set.union ackedAll (Set.ofList acked)
            let session = openForVerify dir

            try
                assertCommittedTxns session (Set.toList ackedAll) 3L
                ok (session.Verify()) |> ignore
                nextStart <- (txnCounts session |> Map.keys |> Seq.max) + 1L
            finally
                session.Close() |> ignore

        Assert.True(ackedAll.Count >= rounds * 2, sprintf "ACK済みtxnが足りません: %d件（%dラウンド）" ackedAll.Count rounds))
