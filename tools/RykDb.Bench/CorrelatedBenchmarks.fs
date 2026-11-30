// ===========================================================================
// 相関サブクエリの decorrelation ベンチマーク。
//
// decorrelation の有無（`SessionOptions.Decorrelate`）を同じデータで比べる。
// シナリオ:
//   * EXISTS の複数等値 + residual（セミ結合のハッシュ経路）
//   * NOT EXISTS（アンチ結合）
//   * スカラー集約（Aggregate + LeftJoin）
//   * 正の相関 IN（セミ結合）
// `Benchmarks.fs` の `QueryBenchmarks` とはデータを共有しない（単独で動く）。
// ===========================================================================

namespace RykDb.Bench

open System.IO
open BenchmarkDotNet.Attributes
open RykDb.Core

module private CheckCorr =
    let ok (r: Result<'a, DbError>) =
        match r with
        | Ok v -> v
        | Error e -> failwith (DbError.toDisplayString e)

module private EnvCorr =
    let newTempDir (label: string) =
        let id = System.Guid.NewGuid().ToString "N"
        let dir = Path.Combine(Path.GetTempPath(), sprintf "rykdb-bench-%s-%s" label id)
        Directory.CreateDirectory dir |> ignore
        dir

    let deleteDir (dir: string) =
        try
            if Directory.Exists dir then
                Directory.Delete(dir, true)
        with _ ->
            ()

/// 相関サブクエリの A/B。
/// 500 行 / 50 種類のキーの `ct (id, v)` を使う。
[<MemoryDiagnoser>]
type CorrelatedBenchmarks() =
    let mutable session = Unchecked.defaultof<Session>
    let mutable offSession = Unchecked.defaultof<Session>
    let mutable root = ""
    let mutable offRoot = ""

    /// 複数等値 + residual の EXISTS（セミ結合のハッシュ経路）。
    let existsMultiKeySql =
        "SELECT COUNT(*) FROM ct AS o WHERE EXISTS (SELECT 1 FROM ct AS x WHERE x.v = o.v AND x.id <> o.id)"

    /// 同じ形の NOT EXISTS（アンチ結合）。
    let notExistsSql =
        "SELECT COUNT(*) FROM ct AS o WHERE NOT EXISTS (SELECT 1 FROM ct AS x WHERE x.v = o.v AND x.id <> o.id)"

    /// スカラー集約（Aggregate + LeftJoin）。
    let scalarMaxSql =
        "SELECT COUNT(*) FROM ct AS o WHERE (SELECT MAX(x.id) FROM ct AS x WHERE x.v = o.v) > 0"

    /// 正の相関 IN（セミ結合）。内側の WHERE にも外側参照を持つ形。
    let inSql =
        "SELECT COUNT(*) FROM ct AS o WHERE o.v IN (SELECT x.v FROM ct AS x WHERE x.id <> o.id)"

    /// 相関 NOT IN（非等値の相関 → 入れ子ループの NULL-aware アンチ結合）。
    let notInNestedSql =
        "SELECT COUNT(*) FROM ck AS o WHERE o.v NOT IN (SELECT x.v FROM ck AS x WHERE x.id <> o.id)"

    /// 相関 NOT IN（等値の相関 → ハッシュの NULL-aware アンチ結合）。
    let notInSql =
        "SELECT COUNT(*) FROM ck AS o WHERE o.v NOT IN (SELECT x.v FROM ck AS x WHERE x.k = o.k)"

    member private _.Exec(sql: string) =
        session.Execute sql |> CheckCorr.ok |> ignore

    member private this.Seed() =
        this.Exec "CREATE TABLE ct (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE ck (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"

        for block in 0..4 do
            let start = block * 100
            let stop = start + 99
            this.Exec "BEGIN"

            let values =
                [ for i in start..stop -> sprintf "(%d, %d)" i (i % 50) ] |> String.concat ", "

            this.Exec(sprintf "INSERT INTO ct VALUES %s" values)

            let ckValues =
                [ for i in start..stop -> sprintf "(%d, %d, %d)" i (i % 50) (i % 50) ]
                |> String.concat ", "

            this.Exec(sprintf "INSERT INTO ck VALUES %s" ckValues)
            this.Exec "COMMIT"

    [<GlobalSetup>]
    member this.Setup() =
        root <- EnvCorr.newTempDir "correlated"
        session <- Session.OpenWithSync(root, SessionOptions.Default) |> CheckCorr.ok
        this.Seed()
        session.Close() |> CheckCorr.ok |> ignore
        session <- Session.OpenWithSync(root, SessionOptions.Default) |> CheckCorr.ok

        offRoot <- EnvCorr.newTempDir "correlated-off"

        offSession <-
            Session.OpenWithSync(
                offRoot,
                { SessionOptions.Default with
                    Decorrelate = false
                }
            )
            |> CheckCorr.ok

        offSession.Execute "CREATE TABLE ct (id INTEGER PRIMARY KEY, v INTEGER)"
        |> CheckCorr.ok
        |> ignore

        offSession.Execute "CREATE TABLE ck (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
        |> CheckCorr.ok
        |> ignore

        for block in 0..4 do
            let start = block * 100
            let stop = start + 99
            offSession.Execute "BEGIN" |> CheckCorr.ok |> ignore

            let values =
                [ for i in start..stop -> sprintf "(%d, %d)" i (i % 50) ] |> String.concat ", "

            offSession.Execute(sprintf "INSERT INTO ct VALUES %s" values)
            |> CheckCorr.ok
            |> ignore

            let ckValues =
                [ for i in start..stop -> sprintf "(%d, %d, %d)" i (i % 50) (i % 50) ]
                |> String.concat ", "

            offSession.Execute(sprintf "INSERT INTO ck VALUES %s" ckValues)
            |> CheckCorr.ok
            |> ignore

            offSession.Execute "COMMIT" |> CheckCorr.ok |> ignore

        // decorrelation の有無で件数が一致することを確かめる。
        let countWith (s: Session) (sql: string) =
            let r = s.Execute sql |> CheckCorr.ok

            match r.Rows with
            | [| [| SqlValue.Int n |] |] -> n
            | _ -> failwithf "COUNT(*) が想定外の形です: %s" sql

        for sql in
            [
                existsMultiKeySql
                notExistsSql
                scalarMaxSql
                inSql
                notInSql
                notInNestedSql
            ] do
            if countWith session sql <> countWith offSession sql then
                failwithf "相関サブクエリの A/B で件数が一致しません: %s" sql

    [<GlobalCleanup>]
    member _.Cleanup() =
        try
            if not (isNull (box session)) then
                session.Close() |> ignore
        with _ ->
            ()

        try
            if not (isNull (box offSession)) then
                offSession.Close() |> ignore
        with _ ->
            ()

        EnvCorr.deleteDir root
        EnvCorr.deleteDir offRoot

    /// EXISTS の複数等値 + residual（セミ結合のハッシュ経路）。
    [<Benchmark>]
    member _.ExistsSemiJoin() =
        session.Execute existsMultiKeySql |> CheckCorr.ok |> ignore

    /// NOT EXISTS（アンチ結合）。
    [<Benchmark>]
    member _.NotExistsAntiJoin() =
        session.Execute notExistsSql |> CheckCorr.ok |> ignore

    /// スカラー集約（Aggregate + LeftJoin）。
    [<Benchmark>]
    member _.ScalarMaxJoin() =
        session.Execute scalarMaxSql |> CheckCorr.ok |> ignore

    /// 正の相関 IN（セミ結合）。
    [<Benchmark>]
    member _.InSemiJoin() =
        session.Execute inSql |> CheckCorr.ok |> ignore

    /// 相関 NOT IN（等値相関 → ハッシュの NULL-aware アンチ結合）。
    [<Benchmark>]
    member _.NotInAntiJoin() =
        session.Execute notInSql |> CheckCorr.ok |> ignore

    /// 相関 NOT IN（非等値相関 → 入れ子ループの NULL-aware アンチ結合）。
    [<Benchmark>]
    member _.NotInNestedAntiJoin() =
        session.Execute notInNestedSql |> CheckCorr.ok |> ignore

    /// 同じ EXISTS を decorrelation なし（Apply）で実行する。
    [<Benchmark>]
    member _.ExistsApply() =
        offSession.Execute existsMultiKeySql |> CheckCorr.ok |> ignore

    /// 同じスカラー集約を decorrelation なし（Apply）で実行する。
    [<Benchmark>]
    member _.ScalarMaxApply() =
        offSession.Execute scalarMaxSql |> CheckCorr.ok |> ignore

    /// 同じ NOT IN を decorrelation なし（Apply）で実行する。
    [<Benchmark>]
    member _.NotInApply() =
        offSession.Execute notInSql |> CheckCorr.ok |> ignore

    /// 同じ非等値 NOT IN を decorrelation なし（Apply）で実行する。
    [<Benchmark>]
    member _.NotInNestedApply() =
        offSession.Execute notInNestedSql |> CheckCorr.ok |> ignore
