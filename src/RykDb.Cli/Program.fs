// ===========================================================================
// RykDb CLI — 対話的なSQLシェル。
//   dotnet run --project src/RykDb.Cli -- [-f <SQLファイル>] [--config <JSON>] [DBのディレクトリ]
//
// 対話モード: エラーは表示するだけで終了しない。
// 入力の末尾が `;` ならば即実行、無ければ入力を続ける。
// 設定は `--config` のJSONと `RYKDB_*` 環境変数から読み込む。
// ===========================================================================

open RykDb.Core
open RykDb.Cli

/// SQLファイルを指定するショートオプション。
[<Literal>]
let private FileOption = "-f"

/// SQLファイルを指定するロングオプション。
[<Literal>]
let private FileOptionLong = "--file"

/// 設定ファイルを指定するロングオプション。
[<Literal>]
let private ConfigOption = "--config"

/// コマンドライン引数から `-f` の位置・設定ファイル・DBのルートを取り出す。
let private parseArgs (argv: string array) =
    let mutable fileIndex: int option = None
    let mutable configPath: string option = None
    let mutable positional = ResizeArray<string>()
    let mutable err: string option = None
    let mutable i = 0

    while i < argv.Length && err.IsNone do
        let a = argv.[i]

        if (a = FileOption || a = FileOptionLong) && i + 1 < argv.Length then
            fileIndex <- Some i
            i <- i + 2
        elif a = ConfigOption && i + 1 < argv.Length then
            configPath <- Some argv.[i + 1]
            i <- i + 2
        elif a = FileOption || a = FileOptionLong || a = ConfigOption then
            err <- Some(sprintf "%s には値が必要です" a)
        elif a.StartsWith "-" then
            i <- i + 1
        else
            positional.Add a
            i <- i + 1

    match err with
    | Some e -> Error(DbError.create ErrorKind.SyntaxError e)
    | None ->
        let root =
            if positional.Count > 0 then
                positional.[0]
            else
                System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), "rykdb-data")

        Ok(fileIndex, configPath, root)

/// エントリポイント（引数を解析し、セッションを開いて実行する）。
[<EntryPoint>]
let main argv =
    match parseArgs argv with
    | Ok(fileIndex, configPath, root) ->
        match
            SessionConfig.load SessionOptions.Default configPath (fun name ->
                System.Environment.GetEnvironmentVariable name |> Option.ofObj)
        with
        | Ok options ->
            match Session.OpenWith(root, options) with
            | Ok session ->
                let outcome =
                    runSession System.Console.Out System.Console.Error System.Console.In session root fileIndex argv

                closeSession session

                match outcome with
                | Ok() -> 0
                | Error _ -> 1
            | Error e ->
                printError System.Console.Error e
                1
        | Error e ->
            printError System.Console.Error e
            1
    | Error e ->
        printError System.Console.Error e
        1
