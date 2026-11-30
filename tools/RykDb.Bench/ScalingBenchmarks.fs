// ===========================================================================
// 相関サブクエリのスケールベンチマーク。
//
// 外側 1,000 行 × 内側 1,000 / 10,000 行で、
// セミ結合・アンチ結合（NOT IN）・スカラー集約・マーク結合の伸びを見る。
// 内側の相関キーに索引を張る場合 / 張らない場合を `Indexed` で切り替える。
//
// 実行例:
//   dotnet run -c Release --project tools/RykDb.Bench -- --class query --filter "*ScalingBenchmarks*"
// ===========================================================================

namespace RykDb.Bench

open System.IO
open BenchmarkDotNet.Attributes
open RykDb.Core

module private CheckScale =
    let ok (r: Result<'a, DbError>) =
        match r with
        | Ok v -> v
        | Error e -> failwith (DbError.toDisplayString e)

module private EnvScale =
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

/// 相関サブクエリのスケール。
[<MemoryDiagnoser>]
type ScalingBenchmarks() =
    let mutable session = Unchecked.defaultof<Session>
    let mutable root = ""

    /// 内側テーブルの行数。
    [<Params(1_000, 10_000)>]
    member val InnerRows = 0 with get, set

    /// 内側の相関キー（`si.k`）に索引を張るか。
    [<Params(false, true)>]
    member val Indexed = false with get, set

    /// 外側テーブルの行数（固定）。
    member val OuterRows = 1_000 with get, set

    /// EXISTS（等値 + residual のセミ結合）。
    member val ExistsSql =
        "SELECT COUNT(*) FROM st AS o WHERE EXISTS (SELECT 1 FROM si AS x WHERE x.k = o.k AND x.v >= o.v)" with get, set

    /// 正の IN（セミ結合）。
    member val InSql =
        "SELECT COUNT(*) FROM st AS o WHERE o.v IN (SELECT x.v FROM si AS x WHERE x.k = o.k)" with get, set

    /// NOT IN（NULL-aware アンチ結合）。
    member val NotInSql =
        "SELECT COUNT(*) FROM st AS o WHERE o.v + 1 NOT IN (SELECT x.v FROM si AS x WHERE x.k = o.k)" with get, set

    /// スカラー集約（Aggregate + LeftJoin）。
    member val ScalarSql =
        "SELECT COUNT(*) FROM st AS o WHERE (SELECT MAX(x.v) FROM si AS x WHERE x.k = o.k) > 0" with get, set

    /// マーク結合（SELECT 句の IN）。
    member val MarkSql =
        "SELECT COUNT(*) FROM (SELECT o.id, o.v IN (SELECT x.v FROM si AS x WHERE x.k = o.k) AS m FROM st AS o) AS q WHERE m" with get, set

    /// マーク結合（相関が非等値。IN のキーで内側を引く）。
    member val MarkNestedSql =
        "SELECT COUNT(*) FROM (SELECT o.id, o.v IN (SELECT x.v FROM si AS x WHERE x.k <> o.k) AS m FROM st AS o) AS q WHERE m" with get, set

    member private _.Exec(sql: string) =
        session.Execute sql |> CheckScale.ok |> ignore

    member private this.Seed(table: string, rows: int, row: int -> string) =
        let batch = 5_000
        let mutable start = 1

        while start <= rows do
            let stop = min rows (start + batch - 1)
            this.Exec "BEGIN"
            let values = [ for i in start..stop -> row i ] |> String.concat ", "
            this.Exec(sprintf "INSERT INTO %s VALUES %s" table values)
            this.Exec "COMMIT"
            start <- stop + 1

    [<GlobalSetup>]
    member this.Setup() =
        root <- EnvScale.newTempDir "scaling"
        session <- Session.OpenWithSync(root, SessionOptions.Default) |> CheckScale.ok

        this.Exec "CREATE TABLE st (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
        this.Exec "CREATE TABLE si (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"

        // 外側の相関キーは一意（1,000 通り）、内側は同じキーが複数行になるようにする。
        this.Seed("st", this.OuterRows, fun i -> sprintf "(%d, %d, %d)" i (i % 1_000) (i % 64))
        this.Seed("si", this.InnerRows, fun i -> sprintf "(%d, %d, %d)" i (i % 1_000) (i % 64))

        if this.Indexed then
            this.Exec "CREATE INDEX ix_si_k ON si (k)"

        // 統計を入れておく（運用時の状態。結合アルゴリズムの選択が統計に依存する）。
        this.Exec "ANALYZE"

        session.Close() |> CheckScale.ok |> ignore
        session <- Session.OpenWithSync(root, SessionOptions.Default) |> CheckScale.ok

        // どの形も 0 行でないことを確かめる（計画だけが速い状態を避ける）。
        for sql in
            [
                this.ExistsSql
                this.InSql
                this.NotInSql
                this.ScalarSql
                this.MarkSql
                this.MarkNestedSql
            ] do
            let r = session.Execute sql |> CheckScale.ok

            match r.Rows with
            | [| [| SqlValue.Int n |] |] when n > 0L -> ()
            | [| [| SqlValue.Int n |] |] -> failwithf "0 行でした: %s (%d)" sql n
            | other -> failwithf "COUNT(*) が想定外の形です: %A" other

    [<GlobalCleanup>]
    member _.Cleanup() =
        try
            if not (isNull (box session)) then
                session.Close() |> ignore
        with _ ->
            ()

        EnvScale.deleteDir root

    /// EXISTS（等値 + residual のセミ結合）。
    [<Benchmark>]
    member this.ExistsSemiJoin() = this.Exec this.ExistsSql

    /// 正の IN（セミ結合）。
    [<Benchmark>]
    member this.InSemiJoin() = this.Exec this.InSql

    /// NOT IN（NULL-aware アンチ結合）。
    [<Benchmark>]
    member this.NotInAntiJoin() = this.Exec this.NotInSql

    /// スカラー集約（Aggregate + LeftJoin）。
    [<Benchmark>]
    member this.ScalarMaxJoin() = this.Exec this.ScalarSql

    /// マーク結合（SELECT 句の IN）。
    [<Benchmark>]
    member this.InMarkJoin() = this.Exec this.MarkSql

    /// マーク結合（相関が非等値。IN のキーで内側を引く）。
    [<Benchmark>]
    member this.InMarkJoinNested() = this.Exec this.MarkNestedSql
