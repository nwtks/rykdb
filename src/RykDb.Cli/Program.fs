// ===========================================================================
// RykDb CLI — 対話的なSQLシェル。
//   dotnet run --project src/RykDb.Cli -- [-f <SQLファイル>] [DBのディレクトリ]
//
// 対話モード: エラーは表示するだけで終了しない。
// 入力の末尾が `;` ならば即実行、無ければ入力を続ける。
// ===========================================================================

open RykDb.Core
open RykDb.Cli

/// SQLファイルを指定するショートオプション。
[<Literal>]
let private FileOption = "-f"

/// SQLファイルを指定するロングオプション。
[<Literal>]
let private FileOptionLong = "--file"

/// コマンドライン引数から `-f` の位置とDBのルートを取り出す。
let private parseArgs (argv: string array) =
    let fileIndex =
        argv |> Array.tryFindIndex (fun a -> a = FileOption || a = FileOptionLong)

    let skipIndex = fileIndex |> Option.map ((+) 1)

    let root =
        argv
        |> Array.mapi (fun i a -> i, a)
        |> Array.choose (fun (i, a) ->
            if skipIndex = Some i then
                None
            elif a = FileOption || a = FileOptionLong || a.StartsWith "-" then
                None
            else
                Some a)
        |> Array.tryHead
        |> Option.defaultValue (System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), "rykdb-data"))

    fileIndex, root

/// エントリポイント（引数を解析し、セッションを開いて実行する）。
[<EntryPoint>]
let main argv =
    let fileIndex, root = parseArgs argv

    match Session.OpenWith root with
    | Error e ->
        printError System.Console.Error e
        1
    | Ok session ->
        let outcome =
            runSession System.Console.Out System.Console.Error System.Console.In session root fileIndex argv

        closeSession session

        match outcome with
        | Ok() -> 0
        | Error _ -> 1
