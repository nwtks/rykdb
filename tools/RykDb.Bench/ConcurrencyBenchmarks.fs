// ===========================================================================
// 並行性のベンチマーク。
//
// 目的: 読み取りの並行性と、長いtransactionがcommitに与える影響を測る。
//   * ParallelConstantSelect: 4接続 × 25回の `SELECT 1`。
//     parse / plan / snapshot登録・解除の固定費を見る（走査を含まない）。
//   * ParallelSelect: 4接続 × 25回の `SELECT COUNT(*) FROM t`（全走査）。
//   * ReadOnlyTxnSelect: 読み取り専用transactionの中で同じ走査をする。
//   * CommitWithLongReadOnlyTxn: 読み取り専用transactionを開いたまま
//     別接続で100回autocommitする（`LastCommitted` が固定される側）。
//   * CommitWithoutLongTxn: 同上で長いtransactionが無い場合。
//   * CommitWithManyActive: 64個の書き込みtransactionを開いてから全部commitする
//     （`activeSnapshot` の走査コストがactive数に比例する側）。
//   * ParallelCommitsSameTable: 4接続が同じ表へ並行にautocommitする
//     （commitの直列化と競合検査の側）。
//   * ParallelCommitsDisjointTables: 4接続が別々の表へ並行にautocommitする。
//
// 使い方:
//   dotnet run -c Release --project tools/RykDb.Bench -- --class concurrency --quick
// ===========================================================================

namespace RykDb.Bench

open System.IO
open BenchmarkDotNet.Attributes
open RykDb.Core

module private ConcurrencyCheck =
    let ok (r: Result<'a, DbError>) =
        match r with
        | Ok v -> v
        | Error e -> failwith (DbError.toDisplayString e)

/// 並行性のベンチマーク。
[<MemoryDiagnoser>]
type ConcurrencyBenchmarks() =
    let mutable dir = ""
    let mutable pool = Unchecked.defaultof<SessionPool>
    let mutable sessions: Session array = [||]
    let mutable longTxn = Unchecked.defaultof<Session>
    let counter = ref 0

    let exec (s: Session) (sql: string) =
        ConcurrencyCheck.ok (s.Execute sql) |> ignore

    /// 並行性ベンチマークの接続数。
    [<Literal>]
    let SessionCount = 4

    /// 1回の計測で1接続が実行するSELECTの回数。
    [<Literal>]
    let QueriesPerSession = 25

    /// 長いtransactionを開いたまま行うautocommitの回数。
    [<Literal>]
    let CommitsPerInvocation = 100

    /// 同時に開く書き込みtransactionの数。
    [<Literal>]
    let ActiveTransactions = 64

    let nextId () =
        System.Threading.Interlocked.Increment counter

    let runParallel (sql: string) =
        let tasks =
            sessions
            |> Array.map (fun (session: Session) ->
                System.Threading.Tasks.Task.Run(fun () ->
                    let mutable rows = 0L

                    for _ in 1..QueriesPerSession do
                        let result: StatementResult = ConcurrencyCheck.ok (session.Execute sql)
                        rows <- rows + int64 (Array.length result.Rows)

                    rows))

        System.Threading.Tasks.Task.WaitAll(tasks |> Array.map (fun t -> t :> System.Threading.Tasks.Task))
        tasks |> Array.sumBy (fun t -> t.Result)

    /// 接続を順に使って `CommitsPerInvocation` 回のautocommitを行う。
    let runCommits (sessions: Session array) =
        let perSession = CommitsPerInvocation / sessions.Length

        for _ in 1..perSession do
            for session in sessions do
                let id = nextId ()
                exec session (sprintf "INSERT INTO w VALUES (%d, %d)" id id)

    /// 全接続が同時に `QueriesPerSession` 回のautocommit INSERTを行う。
    let runParallelInserts (tableOf: int -> string) =
        let tasks =
            sessions
            |> Array.mapi (fun index (session: Session) ->
                System.Threading.Tasks.Task.Run(fun () ->
                    for _ in 1..QueriesPerSession do
                        let id = nextId ()
                        exec session (sprintf "INSERT INTO %s VALUES (%d, %d)" (tableOf index) id id)))

        System.Threading.Tasks.Task.WaitAll(tasks)
        sessions.Length * QueriesPerSession

    [<GlobalSetup>]
    member _.Setup() =
        dir <-
            Path.Combine(Path.GetTempPath(), sprintf "rykdb-bench-concurrency-%s" (System.Guid.NewGuid().ToString "N"))

        Directory.CreateDirectory dir |> ignore
        pool <- ConcurrencyCheck.ok (SessionPool.OpenWith dir)
        let seeder = ConcurrencyCheck.ok (pool.CreateSession())

        exec seeder "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        exec seeder "CREATE TABLE w (id INTEGER PRIMARY KEY, v INTEGER)"

        for i in 0 .. SessionCount - 1 do
            exec seeder (sprintf "CREATE TABLE w%d (id INTEGER PRIMARY KEY, v INTEGER)" i)

        for start in 0..2000..19_999 do
            exec seeder "BEGIN"
            let stop = min 19_999 (start + 1999)

            let values =
                [ for i in start..stop -> sprintf "(%d, %d)" i (i % 100) ] |> String.concat ", "

            exec seeder (sprintf "INSERT INTO t VALUES %s" values)
            exec seeder "COMMIT"

        seeder.Close() |> ConcurrencyCheck.ok |> ignore
        sessions <- Array.init SessionCount (fun _ -> ConcurrencyCheck.ok (pool.CreateSession()))
        longTxn <- ConcurrencyCheck.ok (pool.CreateSession())

    [<GlobalCleanup>]
    member _.Cleanup() =
        for session in sessions do
            session.Close() |> ignore

        longTxn.Close() |> ignore
        pool.Close() |> ignore

        try
            if Directory.Exists dir then
                Directory.Delete(dir, true)
        with _ ->
            ()

    [<Benchmark>]
    member _.ParallelConstantSelect() = runParallel "SELECT 1"

    [<Benchmark>]
    member _.ParallelSelect() = runParallel "SELECT COUNT(*) FROM t"

    [<Benchmark>]
    member _.ReadOnlyTxnSelect() =
        let tasks =
            sessions
            |> Array.map (fun (session: Session) ->
                System.Threading.Tasks.Task.Run(fun () ->
                    exec session "BEGIN READ ONLY"
                    let mutable rows = 0L

                    for _ in 1..QueriesPerSession do
                        let result: StatementResult =
                            ConcurrencyCheck.ok (session.Execute "SELECT COUNT(*) FROM t")

                        rows <- rows + int64 (Array.length result.Rows)

                    exec session "COMMIT"
                    rows))

        System.Threading.Tasks.Task.WaitAll(tasks |> Array.map (fun t -> t :> System.Threading.Tasks.Task))
        tasks |> Array.sumBy (fun t -> t.Result)

    [<Benchmark>]
    member _.CommitWithoutLongTxn() =
        runCommits sessions
        CommitsPerInvocation

    [<Benchmark>]
    member _.CommitWithLongReadOnlyTxn() =
        exec longTxn "BEGIN READ ONLY"
        runCommits sessions
        exec longTxn "COMMIT"
        CommitsPerInvocation

    [<Benchmark>]
    member _.CommitWithManyActive() =
        let txns =
            Array.init ActiveTransactions (fun _ -> ConcurrencyCheck.ok (pool.CreateSession()))

        try
            for session in txns do
                exec session "BEGIN"
                let id = nextId ()
                exec session (sprintf "INSERT INTO w VALUES (%d, %d)" id id)

            for session in txns do
                exec session "COMMIT"

            ActiveTransactions
        finally
            for session in txns do
                session.Close() |> ignore

    [<Benchmark>]
    member _.ParallelCommitsSameTable() = runParallelInserts (fun _ -> "w")

    [<Benchmark>]
    member _.ParallelCommitsDisjointTables() =
        runParallelInserts (fun index -> sprintf "w%d" index)
