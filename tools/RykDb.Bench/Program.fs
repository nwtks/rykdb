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
        /// Noneは既定の8クラス。`query` などの分類、または `all` で絞る。
        Class: string option
        /// `default` / `quick` / `dry`。
        Mode: string
        /// 実行するシナリオをまとめて絞る名前（`smoke`）。Noneは絞らない。
        Profile: string option
        /// BenchmarkDotNetの `--filter` に渡すパターン（繰り返し指定できる）。
        Filters: string list
        /// 前後比較のパス（基準、現行）。指定したらベンチは実行しない。
        Compare: (string * string) option
    }

let private usage () =
    printfn
        "使い方: dotnet run -c Release --project tools/RykDb.Bench -- [--class query|spill|compaction|index|eval|op|storage|concurrency|all] [--profile smoke] [--quick|--dry] [--filter <pattern>] [--compare <基準> <現行>]"

    printfn "  --class query       クエリ系のみ"
    printfn "  --class spill       スピル強制（DISTINCT / GROUP BY / JOIN / ORDER BY）のみ"
    printfn "  --class compaction  compaction のみ"
    printfn "  --class index       索引の読み書き・サイズのベンチのみ"
    printfn "  --class eval        式評価器のマイクロベンチのみ"
    printfn "  --class op          Op（pull 演算子）のマイクロベンチのみ"
    printfn "  --class storage     RowStore / エンジンのポイント検索のみ"
    printfn "  --class concurrency 並行読み取りと長い transaction の commit のみ"
    printfn "  --class all         既定の8クラスに storage / concurrency を加えて全部実行する"
    printfn "  --profile smoke     前後比較用の短いシナリオ集（既定ジョブのまま）"
    printfn "  --quick             短いジョブ（既定より速いが精度は低い）"
    printfn "  --dry               1回だけ実行して設定を検証する"
    printfn "  --filter <pattern>  シナリオ名で絞る（例: *QueryBenchmarks.PointLookup）"
    printfn "  --compare <基準> <現行>  既存のレポートJSONを比較して終了する（ベンチは実行しない）"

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
            | "--profile" when i + 1 < argv.Length ->
                loop
                    (i + 2)
                    { options with
                        Profile = Some argv.[i + 1]
                    }
            | "--filter" when i + 1 < argv.Length ->
                loop
                    (i + 2)
                    { options with
                        Filters = options.Filters @ [ argv.[i + 1] ]
                    }
            | "--compare" when i + 2 < argv.Length ->
                loop
                    (i + 3)
                    { options with
                        Compare = Some(argv.[i + 1], argv.[i + 2])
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
            Profile = None
            Filters = []
            Compare = None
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
    | Some "concurrency"
    | Some "all" -> ()
    | Some other ->
        eprintfn
            "不明な --class です: %s（query / spill / compaction / index / eval / op / storage / concurrency / all）"
            other

        exit 2

/// `--profile` の値を検証する（不正なら終了）。
let private validateProfile =
    function
    | None
    | Some "smoke" -> ()
    | Some other ->
        eprintfn "不明な --profile です: %s（smoke）" other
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

/// `--profile smoke` で実行するシナリオ。
/// 既定ジョブのまま絞るので、`--quick` と違って精度を落とさずに前後比較できる。
let private smokeFilters =
    [
        "*QueryBenchmarks.PointLookup"
        "*QueryBenchmarks.PointLookup500"
        "*QueryBenchmarks.PlanPoint"
        "*QueryBenchmarks.CountStar"
        "*QueryBenchmarks.FilterSeqScan"
        "*QueryBenchmarks.SelectLiteral"
        "*QueryBenchmarks.GroupByA"
        "*QueryBenchmarks.Join3Tables"
        "*QueryBenchmarks.MergeJoin2Tables"
        "*QueryBenchmarks.Insert10kRows"
        "*QueryBenchmarks.CorrelatedExistsValueSet"
        "*QueryBenchmarks.CorrelatedExistsApply"
        "*CompactionBenchmarks.CompactL0"
        "*IndexBenchmarks.IndexCoveredLookup"
        "*IndexBenchmarks.IndexCoveredRange"
        "*ScalingBenchmarks.ExistsSemiJoin"
    ]

/// BenchmarkDotNetの `--filter` 引数を作る（値は1つの `--filter` に複数並べられる）。
let private filterArgsOf =
    function
    | [] -> [||]
    | patterns -> Array.append [| "--filter" |] (List.toArray patterns)

/// 選択されたベンチを実行する。
/// storage / concurrencyは明示指定のときだけ実行する（既定の全実行には含めない）。
let private runSelected (options: Options) (config: ManualConfig) (filterArgs: string array) =
    let runDefaultOr c =
        match options.Class with
        | None
        | Some "all" -> true
        | Some selected -> selected = c

    let runOnly c =
        options.Class = Some c || options.Class = Some "all"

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
    validateProfile options.Profile

    match options.Compare with
    | Some(before, after) ->
        if
            options.Class.IsSome
            || options.Profile.IsSome
            || not (List.isEmpty options.Filters)
        then
            eprintfn "--compare は --class / --profile / --filter と同時に指定できません"
            2
        else
            Compare.run before after
    | None ->
        let config = configOf options.Mode

        let filters =
            match options.Profile with
            | Some "smoke" -> smokeFilters @ options.Filters
            | _ -> options.Filters

        let filterArgs = filterArgsOf filters
        printfn "RykDb benchmarks（CI ではビルドのみ。実行は手元で -c Release）"
        runSelected options config filterArgs
        0
