// ===========================================================================
// RykDb CLI — 対話的な SQL シェル。
//   dotnet run --project src/RykDb.Cli -- [-f <SQL ファイル>] [DB のディレクトリ]
//
// 対話モード: エラーは表示するだけで終了しない。
// 入力の末尾が `;` ならば即実行、無ければ入力を続ける。
// ===========================================================================

open RykDb.Core
open RykDb.Cli

let private coloredLine (color: System.ConsoleColor) (emit: string -> unit) (line: string) =
    System.Console.ForegroundColor <- color
    emit line
    System.Console.ResetColor()

let private printError (e: DbError) =
    coloredLine System.ConsoleColor.Red (fun m -> eprintfn "エラー: %s" m) (DbError.toDisplayString e)

/// `.help` の表示。
let private printHelp () =
    printfn "コマンド:"
    printfn "  .tables             テーブル一覧"
    printfn "  .schema             CREATE TABLE 文の一覧"
    printfn "  .indexes [テーブル] 索引一覧（省略時は全テーブル）"
    printfn "  .begin              transaction を開始"
    printfn "  .commit             現在の transaction を commit"
    printfn "  .rollback           現在の transaction を破棄"
    printfn "  .exit               終了"
    printfn ""
    printfn "それ以外は SQL として実行します(`;` で即実行)。"
    true

/// `.tables` の表示。
let private showTables (session: Session) =
    match session.TableNames() with
    | Error e -> printError e
    | Ok names ->
        if List.isEmpty names then
            printfn "(テーブルはありません)"
        else
            names |> List.iter (fun n -> printfn "  %s" n)

    true

/// `.schema` の表示（全テーブルの `SHOW CREATE TABLE`）。
let private showSchema (session: Session) =
    match session.TableNames() with
    | Error e -> printError e
    | Ok [] -> printfn "(テーブルはありません)"
    | Ok names ->
        names
        |> List.iter (fun name ->
            match session.Execute(sprintf "SHOW CREATE TABLE %s" name) with
            | Ok result ->
                result.Rows
                |> Array.iter (fun row ->
                    match row.[1] with
                    | SqlValue.Text sql -> printfn "%s;" sql
                    | other -> printfn "%A" other)

                printfn ""
            | Error e -> printError e)

    true

/// `.indexes [テーブル]` の表示。
let private showIndexes (session: Session) (table: string option) =
    let showOne name =
        match executeSql System.Console.Out session (sprintf "SHOW INDEXES FROM %s" name) with
        | Ok() -> ()
        | Error e -> printError e

    match table with
    | Some name -> showOne name
    | None ->
        match session.TableNames() with
        | Error e -> printError e
        | Ok names -> names |> List.iter showOne

    true

/// transaction 制御コマンドの結果を表示する。
let private showTransactionResult (message: string) (result: Result<unit, DbError>) =
    match result with
    | Ok() -> printfn "%s" message
    | Error e -> printError e

    true

let private dotCommand (session: Session) (line: string) =
    let parts = line.Split(' ', System.StringSplitOptions.RemoveEmptyEntries)

    match parts with
    | [| ".exit" |]
    | [| ".quit" |] -> false
    | [| ".help" |] -> printHelp ()
    | [| ".tables" |] -> showTables session
    | [| ".schema" |] -> showSchema session
    | [| ".indexes" |] -> showIndexes session None
    | [| ".indexes"; table |] -> showIndexes session (Some table)
    | [| ".begin" |] -> showTransactionResult "(begin しました)" (session.Begin())
    | [| ".commit" |] -> showTransactionResult "(commit しました)" (session.Commit())
    | [| ".rollback" |] -> showTransactionResult "(rollback しました)" (session.Rollback())
    | _ ->
        coloredLine System.ConsoleColor.Yellow (fun m -> printfn "%s" m) "未知のコマンドです(`.help` でコマンド一覧)"
        true

let private banner (root: string) =
    printfn "RykDb REPL"
    printfn "DB: %s" root
    printfn "`.help` でコマンド一覧、`.exit` で終了"
    printfn ""

let private execOne (session: Session) (sql: string) =
    let trimmed = sql.Trim()

    if System.String.IsNullOrWhiteSpace trimmed then
        true
    elif trimmed.StartsWith "." then
        dotCommand session trimmed
    else
        match executeSql System.Console.Out session trimmed with
        | Ok() -> true
        | Error e ->
            printError e
            true

/// 入力行を実行可能な文と未完了の保持文に分ける（末尾が `;` なら全て実行対象）。
let private splitForRun (merged: string) =
    let pieces = piecesOf merged

    if Array.isEmpty pieces then
        [||], [||]
    else
        let complete = merged.EndsWith(";", System.StringComparison.Ordinal)
        let last = pieces.Length - 1

        if complete then
            pieces, [||]
        else
            pieces.[0 .. last - 1], pieces.[last..last]

let private runRepl (session: Session) =
    let mutable running = true
    let mutable buffer = ""

    while running do
        System.Console.Write(
            if System.String.IsNullOrWhiteSpace buffer then
                "db> "
            else
                " -> "
        )

        match System.Console.ReadLine() with
        | null -> running <- false
        | line ->
            let trimmed = line.Trim()

            if System.String.IsNullOrWhiteSpace buffer && trimmed.StartsWith "." then
                running <- execOne session trimmed
            else
                let merged =
                    if System.String.IsNullOrWhiteSpace buffer then
                        line
                    else
                        buffer + " " + line

                let toRun, toKeep = splitForRun merged

                for sql in toRun do
                    if running then
                        running <- execOne session sql

                buffer <- if Array.isEmpty toKeep then "" else toKeep.[0]

let private runFile (session: Session) (path: string) =
    if not (System.IO.File.Exists path) then
        let e = sprintf "ファイル %s がありません" path |> DbError.notFound
        printError e
        Error e
    else
        let sql = System.IO.File.ReadAllText path

        match runScript System.Console.Out session sql with
        | Ok() -> Ok()
        | Error e ->
            printError e
            Error e

/// コマンドライン引数から `-f` の位置と DB のルートを取り出す。
let private parseArgs (argv: string array) =
    let fileIndex = argv |> Array.tryFindIndex (fun a -> a = "-f" || a = "--file")
    let skipIndex = fileIndex |> Option.map ((+) 1)

    let root =
        argv
        |> Array.mapi (fun i a -> i, a)
        |> Array.choose (fun (i, a) ->
            if skipIndex = Some i then None
            elif a = "-f" || a = "--file" || a.StartsWith "-" then None
            else Some a)
        |> Array.tryHead
        |> Option.defaultValue (System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), "rykdb-data"))

    fileIndex, root

/// セッションを開いた後の実行（ファイルモードまたは REPL）。
let private runSession (session: Session) (root: string) (fileIndex: int option) (argv: string array) =
    try
        match fileIndex with
        | Some i when i + 1 >= argv.Length -> Error(DbError.create ErrorKind.SyntaxError "--file にはファイル名が必要です")
        | Some i -> runFile session argv.[i + 1]
        | None ->
            banner root
            runRepl session
            Ok()
    with ex ->
        eprintfn "内部エラー: %s" ex.Message
        Error(DbError.internalError ex.Message)

/// 終了前の後始末（未 commit の transaction を捨ててセッションを閉じる）。
let private closeSession (session: Session) =
    if session.InTransaction then
        session.Rollback() |> ignore

    session.Close() |> ignore

[<EntryPoint>]
let main argv =
    let fileIndex, root = parseArgs argv

    match Session.OpenWith root with
    | Error e ->
        printError e
        1
    | Ok session ->
        let outcome = runSession session root fileIndex argv
        closeSession session

        match outcome with
        | Ok() -> 0
        | Error _ -> 1
