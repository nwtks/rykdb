// ===========================================================================
// Compare — 同じマシンで取得した2つのベンチマーク結果の比較。
//
// 目的: BenchmarkDotNetのフルJSON（`*-report-full.json`）を読み、
// シナリオごとの Mean / Allocated の比を出す。
// ベンチマークの絶対値はマシン依存なので、基準はリポジトリに置かず、
// 利用者が任意の場所へ退避した結果を `--compare` で指定する。
//
// 依存: System.Text.Json（BenchmarkDotNetの `JsonExporter.Full` の出力を読む）
// ===========================================================================

namespace RykDb.Bench

open System
open System.IO
open System.Text.Json

module Compare =
    /// 差がこの比率を超えたら強調する。
    [<Literal>]
    let private Threshold = 1.10

    /// 比較に使うベンチマーク1件の値。
    type private Row =
        {
            Name: string
            MeanNs: float
            AllocBytes: float
        }

    /// レポートJSONのファイル一覧を返す（ディレクトリなら配下の `*-report-full.json`）。
    let private reportFiles (path: string) =
        if File.Exists path then
            [ path ]
        elif Directory.Exists path then
            Directory.EnumerateFiles(path, "*-report-full.json") |> Seq.sort |> Seq.toList
        else
            []

    /// パラメータの表示（JSONでは文字列か、キーと値のオブジェクト）。
    let private parametersText (element: JsonElement) =
        match element.ValueKind with
        | JsonValueKind.String ->
            match element.GetString() with
            | null -> ""
            | text -> text
        | JsonValueKind.Object ->
            element.EnumerateObject()
            |> Seq.map (fun property -> property.Name + "=" + property.Value.ToString())
            |> String.concat ", "
        | _ -> ""

    /// 1ファイル分のベンチマーク値を読む。
    let private readRows (file: string) =
        use document = JsonDocument.Parse(File.ReadAllText file)
        let root = document.RootElement

        let benchmarks =
            match root.TryGetProperty "Benchmarks" with
            | true, value when value.ValueKind = JsonValueKind.Array -> value.EnumerateArray() |> Seq.toList
            | _ -> []

        benchmarks
        |> List.map (fun benchmark ->
            let methodName =
                match benchmark.TryGetProperty "Method" with
                | true, value ->
                    match value.GetString() with
                    | null -> ""
                    | text -> text
                | _ -> ""

            let parameters =
                match benchmark.TryGetProperty "Parameters" with
                | true, value -> parametersText value
                | _ -> ""

            let name =
                if parameters = "" then
                    methodName
                else
                    methodName + " [" + parameters + "]"

            let meanNs =
                match benchmark.TryGetProperty "Statistics" with
                | true, statistics ->
                    match statistics.TryGetProperty "Mean" with
                    | true, mean -> mean.GetDouble()
                    | _ -> nan
                | _ -> nan

            let allocBytes =
                match benchmark.TryGetProperty "Memory" with
                | true, memory ->
                    match memory.TryGetProperty "BytesAllocatedPerOperation" with
                    | true, value -> value.GetDouble()
                    | _ -> 0.0
                | _ -> 0.0

            {
                Name = name
                MeanNs = meanNs
                AllocBytes = allocBytes
            })

    /// パス配下のレポートを名前で引けるようにする。
    let private load (path: string) =
        let files = reportFiles path

        if List.isEmpty files then
            Error(sprintf "レポートが見つかりません: %s" path)
        else
            try
                let rows = files |> List.collect readRows |> List.map (fun row -> row.Name, row)

                Ok(Map.ofList rows)
            with ex ->
                Error(sprintf "レポートを読めません: %s (%s)" path ex.Message)

    /// 時間の表示（ns入力）。
    let private formatTime (ns: float) =
        if Double.IsNaN ns then "-"
        elif ns >= 1e9 then sprintf "%.2f s" (ns / 1e9)
        elif ns >= 1e6 then sprintf "%.2f ms" (ns / 1e6)
        elif ns >= 1e3 then sprintf "%.2f us" (ns / 1e3)
        else sprintf "%.0f ns" ns

    /// 割当バイト数の表示。
    let private formatBytes (bytes: float) =
        if bytes >= 1e6 then sprintf "%.2f MB" (bytes / 1e6)
        elif bytes >= 1e3 then sprintf "%.1f KB" (bytes / 1e3)
        else sprintf "%.0f B" bytes

    /// 比の表示（基準が0以下なら計算しない）。
    let private ratioOf (baseValue: float) (currentValue: float) =
        if baseValue > 0.0 then
            if currentValue > 0.0 then
                sprintf "%.2fx" (currentValue / baseValue)
            else
                "-"
        else
            "-"

    /// 閾値を超えたか（±10%）。
    let private isChanged (baseValue: float) (currentValue: float) =
        baseValue > 0.0
        && currentValue > 0.0
        && (currentValue / baseValue >= Threshold
            || currentValue / baseValue <= 1.0 / Threshold)

    /// 基準と現行を比べて表を出力する。
    let run (before: string) (after: string) =
        match load before, load after with
        | Error message, _
        | _, Error message ->
            eprintfn "比較できません: %s" message
            2
        | Ok beforeRows, Ok afterRows ->
            let names =
                Seq.append (Map.keys beforeRows) (Map.keys afterRows)
                |> Seq.distinct
                |> Seq.sort
                |> Seq.toList

            let nameWidth = names |> List.map String.length |> List.fold max 40

            printfn "ベンチマーク比較（同じマシンで取得した結果どうしで比較する）"
            printfn "  基準: %s" before
            printfn "  現行: %s" after
            printfn "  差が ±10%% を超える行に * を付ける（比は現行 / 基準）"
            printfn ""

            let header =
                [
                    " Benchmark".PadRight(nameWidth + 1)
                    "Mean(base)".PadLeft(10)
                    "Mean(cur)".PadLeft(10)
                    "ratio".PadLeft(6)
                    "Alloc(base)".PadLeft(10)
                    "Alloc(cur)".PadLeft(10)
                    "ratio".PadLeft(6)
                ]
                |> String.concat " "

            printfn "%s" header
            printfn "%s" (String('-', header.Length))

            let mutable changedCount = 0
            let mutable beforeOnly = 0
            let mutable afterOnly = 0

            for name in names do
                let foundBefore = Map.tryFind name beforeRows
                let foundAfter = Map.tryFind name afterRows

                match foundBefore, foundAfter with
                | Some baseline, Some current ->
                    let changed =
                        isChanged baseline.MeanNs current.MeanNs
                        || isChanged baseline.AllocBytes current.AllocBytes

                    if changed then
                        changedCount <- changedCount + 1

                    let mark = if changed then "*" else " "

                    [
                        (mark + name).PadRight(nameWidth + 1)
                        (formatTime baseline.MeanNs).PadLeft(10)
                        (formatTime current.MeanNs).PadLeft(10)
                        (ratioOf baseline.MeanNs current.MeanNs).PadLeft(6)
                        (formatBytes baseline.AllocBytes).PadLeft(10)
                        (formatBytes current.AllocBytes).PadLeft(10)
                        (ratioOf baseline.AllocBytes current.AllocBytes).PadLeft(6)
                    ]
                    |> String.concat " "
                    |> printfn "%s"
                | Some _, None ->
                    beforeOnly <- beforeOnly + 1
                    printfn "%s" ((" " + name).PadRight(nameWidth + 1) + " only in base")
                | None, Some _ ->
                    afterOnly <- afterOnly + 1
                    printfn "%s" ((" " + name).PadRight(nameWidth + 1) + " only in current")
                | None, None -> ()

            printfn ""
            printfn "  閾値超過: %d / %d 件" changedCount names.Length

            if beforeOnly > 0 || afterOnly > 0 then
                printfn "  基準にのみ: %d 件 / 現行にのみ: %d 件" beforeOnly afterOnly

            0
