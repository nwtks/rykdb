// ===========================================================================
// ベンチマークの起動点。
//
// 例:
//   dotnet run -c Release --project tools/RykDb.Bench
//   dotnet run -c Release --project tools/RykDb.Bench -- --class query
//   dotnet run -c Release --project tools/RykDb.Bench -- --quick
//   dotnet run -c Release --project tools/RykDb.Bench -- --dry
//
// 既定はquery / correlated / scaling / compaction / spill / index / eval / opの8クラス。
// storage / concurrencyは`--class`で明示指定したときだけ実行する。
// 結果は`BenchmarkDotNet.Artifacts/`（実行時のカレントディレクトリ）に残る。
// CIではビルドのみで、このプログラムは実行しない。
// ===========================================================================

module RykDb.Bench.Program

open System
open System.IO
open BenchmarkDotNet.Columns
open BenchmarkDotNet.Configs
open BenchmarkDotNet.Diagnosers
open BenchmarkDotNet.Exporters.Json
open BenchmarkDotNet.Jobs
open BenchmarkDotNet.Loggers
open BenchmarkDotNet.Running
open RykDb.Bench

type private Options =
    {
        /// Noneは両方。`query` / `compaction` で絞る。
        Class: string option
        /// `default` / `quick` / `dry`。
        Mode: string
        /// BenchmarkDotNetの `--filter` に渡すパターン（繰り返し指定できる）。
        Filters: string list
    }

let private usage () =
    printfn
        "使い方: dotnet run -c Release --project tools/RykDb.Bench -- [--class query|spill|compaction|index|eval|op|storage|concurrency] [--quick|--dry] [--filter <pattern>]"

    printfn "  --class query       クエリ系のみ"
    printfn "  --class spill       スピル強制（DISTINCT / GROUP BY / JOIN / ORDER BY）のみ"
    printfn "  --class compaction  compaction のみ"
    printfn "  --class index       索引の読み書き・サイズのベンチのみ"
    printfn "  --class eval        式評価器のマイクロベンチのみ"
    printfn "  --class op          Op（pull 演算子）のマイクロベンチのみ"
    printfn "  --class storage     RowStore / エンジンのポイント検索のみ"
    printfn "  --class concurrency 並行読み取りと長い transaction の commit のみ"
    printfn "  --quick             短いジョブ（既定より速いが精度は低い）"
    printfn "  --dry               1回だけ実行して設定を検証する"
    printfn "  --filter <pattern>  シナリオ名で絞る（例: *QueryBenchmarks.PointLookup）"

let private parseArgs (argv: string array) =
    let rec loop i (options: Options) =
        if i >= argv.Length then
            options
        else
            match argv.[i] with
            | "--class" when i + 1 < argv.Length ->
                loop
                    (i + 2)
                    { options with
                        Class = Some argv.[i + 1]
                    }
            | "--quick" -> loop (i + 1) { options with Mode = "quick" }
            | "--dry" -> loop (i + 1) { options with Mode = "dry" }
            | "--filter" when i + 1 < argv.Length ->
                loop
                    (i + 2)
                    { options with
                        Filters = options.Filters @ [ argv.[i + 1] ]
                    }
            | "-h"
            | "--help" ->
                usage ()
                exit 0
            | other ->
                eprintfn "不明な引数です: %s" other
                usage ()
                exit 2

    loop
        0
        {
            Class = None
            Mode = "default"
            Filters = []
        }

/// `--class` の値を検証する（不正なら終了）。
let private validateClass =
    function
    | None
    | Some "query"
    | Some "spill"
    | Some "compaction"
    | Some "index"
    | Some "eval"
    | Some "op"
    | Some "storage"
    | Some "concurrency" -> ()
    | Some other ->
        eprintfn "不明な --class です: %s（query / spill / compaction / index / eval / op / storage / concurrency）" other
        exit 2

/// ベンチのジョブと設定を作る。
let private configOf (mode: string) =
    let job =
        match mode with
        | "quick" -> Job.ShortRun
        | "dry" -> Job.Dry
        | _ -> Job.Default

    ManualConfig
        .CreateEmpty()
        .AddColumnProvider(DefaultColumnProviders.Instance)
        .AddLogger(ConsoleLogger.Default)
        .AddExporter(JsonExporter.Full)
        .AddDiagnoser(MemoryDiagnoser.Default)
        .AddJob(job)
        .WithArtifactsPath(Path.Combine(Environment.CurrentDirectory, "BenchmarkDotNet.Artifacts"))

/// BenchmarkDotNetの `--filter` 引数を作る（値は複数並べられる）。
let private filterArgsOf =
    function
    | [] -> [||]
    | patterns -> Array.append [| "--filter" |] (List.toArray patterns)

/// 選択されたベンチを実行する。
/// storage / concurrencyは明示指定のときだけ実行する（既定の全実行には含めない）。
let private runSelected (options: Options) (config: ManualConfig) (filterArgs: string array) =
    let runDefaultOr c =
        match options.Class with
        | None -> true
        | Some selected -> selected = c

    let runOnly c = options.Class = Some c

    if runDefaultOr "query" then
        BenchmarkRunner.Run<QueryBenchmarks>(config, filterArgs) |> ignore
        BenchmarkRunner.Run<CorrelatedBenchmarks>(config, filterArgs) |> ignore
        BenchmarkRunner.Run<ScalingBenchmarks>(config, filterArgs) |> ignore

    if runDefaultOr "compaction" then
        BenchmarkRunner.Run<CompactionBenchmarks>(config, filterArgs) |> ignore

    if runDefaultOr "spill" then
        BenchmarkRunner.Run<SpillBenchmarks>(config, filterArgs) |> ignore

    if runDefaultOr "index" then
        BenchmarkRunner.Run<IndexBenchmarks>(config, filterArgs) |> ignore

    if runDefaultOr "eval" then
        BenchmarkRunner.Run<EvalBenchmarks>(config, filterArgs) |> ignore

    if runDefaultOr "op" then
        BenchmarkRunner.Run<OpBenchmarks>(config, filterArgs) |> ignore

    if runOnly "storage" then
        BenchmarkRunner.Run<StorageBenchmarks>(config, filterArgs) |> ignore

    if runOnly "concurrency" then
        BenchmarkRunner.Run<ConcurrencyBenchmarks>(config, filterArgs) |> ignore

[<EntryPoint>]
let main argv =
    let options = parseArgs argv
    validateClass options.Class
    let config = configOf options.Mode
    let filterArgs = filterArgsOf options.Filters
    printfn "RykDb benchmarks（CI ではビルドのみ。実行は手元で -c Release）"
    runSelected options config filterArgs
    0
