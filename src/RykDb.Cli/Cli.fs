// ===========================================================================
// RykDb CLI — SQL実行と表示の共通部分。
//   REPL / ファイル実行の両方から使い、テストからも直接検証できるようにする。
// ===========================================================================

module RykDb.Cli

open RykDb.Core

/// テーブルが無いときの表示。
[<Literal>]
let private NoTablesMessage = "(テーブルはありません)"

/// 指定した色で1行を表示する。
/// 出力先が標準出力・標準エラー出力のときだけ色を切り替える。
let private coloredLine (color: System.ConsoleColor) (writer: System.IO.TextWriter) (line: string) =
    if
        obj.ReferenceEquals(writer, System.Console.Out)
        || obj.ReferenceEquals(writer, System.Console.Error)
    then
        let previous = System.Console.ForegroundColor

        try
            System.Console.ForegroundColor <- color
            writer.WriteLine line
        finally
            System.Console.ForegroundColor <- previous
    else
        writer.WriteLine line

/// エラーを赤色で指定の出力先へ表示する。
let printError (err: System.IO.TextWriter) (e: DbError) =
    coloredLine System.ConsoleColor.Red err (sprintf "エラー: %s" (DbError.toDisplayString e))

/// `.help` の表示。
let private printHelp (out: System.IO.TextWriter) =
    out.WriteLine "コマンド:"
    out.WriteLine "  .tables             テーブル一覧"
    out.WriteLine "  .schema             CREATE TABLE 文の一覧"
    out.WriteLine "  .indexes [テーブル] 索引一覧（省略時は全テーブル）"
    out.WriteLine "  .stats              ストレージ診断を表示"
    out.WriteLine "  .flush              確定済みmemtableをSSTableへflush"
    out.WriteLine "  .verify             SSTableの全データブロックを検証"
    out.WriteLine "  .backup <dir>       オンラインバックアップを作成"
    out.WriteLine "  .restore <src> <dst> バックアップからリストア（dstは存在しないこと）"
    out.WriteLine "  .begin              transactionを開始"
    out.WriteLine "  .commit             現在のtransactionをcommit"
    out.WriteLine "  .rollback           現在のtransactionを破棄"
    out.WriteLine "  .exit               終了"
    out.WriteLine ""
    out.WriteLine "それ以外はSQLとして実行します(`;` で即実行)。"
    true

/// REPLの開始バナーを表示する。
let private banner (out: System.IO.TextWriter) (root: string) =
    out.WriteLine "RykDb REPL"
    out.WriteLine("DB: " + root)
    out.WriteLine "`.help` でコマンド一覧、`.exit` で終了"
    out.WriteLine ""

/// バッファに溜めた断片を1文として確定し、piecesに追加する。
let private flushPieces (buf: System.Text.StringBuilder) (pieces: ResizeArray<string>) =
    let text = buf.ToString().Trim()

    if not (System.String.IsNullOrWhiteSpace text) then
        pieces.Add text

    buf.Clear() |> ignore

/// 入力を1文字ずつ走査し、引用符とセミコロンで文を切り分ける。
[<TailCall>]
let rec private piecesLoop
    (input: string)
    (buf: System.Text.StringBuilder)
    (pieces: ResizeArray<string>)
    (i: int)
    (inString: bool)
    =
    if i >= input.Length then
        flushPieces buf pieces
        pieces.ToArray()
    else
        let c = input.[i]

        if inString then
            buf.Append c |> ignore

            if c = '\'' then
                if i + 1 < input.Length && input.[i + 1] = '\'' then
                    buf.Append '\'' |> ignore
                    piecesLoop input buf pieces (i + 2) true
                else
                    piecesLoop input buf pieces (i + 1) false
            else
                piecesLoop input buf pieces (i + 1) true
        else
            match c with
            | '\'' ->
                buf.Append c |> ignore
                piecesLoop input buf pieces (i + 1) true
            | ';' ->
                flushPieces buf pieces
                piecesLoop input buf pieces (i + 1) false
            | _ ->
                buf.Append c |> ignore
                piecesLoop input buf pieces (i + 1) false

/// 入力を引用符を考慮して `;` 区切りの文に分ける。
let piecesOf (input: string) =
    let pieces = ResizeArray<string>()
    let buf = System.Text.StringBuilder()
    piecesLoop input buf pieces 0 false

/// スクリプトを文のリストへ変換する。
let private splitStatements = piecesOf >> Array.toList

/// EXPLAINの結果か（単一のTEXT列 `plan`）。
/// 計画行は人間向けのテキストなので、TEXTの引用符を付けずに表示する。
let private isPlanResult (r: StatementResult) =
    r.Columns.Length = 1
    && r.Columns.[0] = "plan"
    && r.Rows
       |> Array.forall (fun row ->
           row.Length = 1
           && match row.[0] with
              | SqlValue.Text _ -> true
              | _ -> false)

/// StatementResultをヘッダ・区切り・行として書き出す（EXPLAINは引用符なし）。
let private writeResult (out: System.IO.TextWriter) (r: StatementResult) =
    if isPlanResult r then
        let header = r.Columns.[0]
        out.WriteLine header
        out.WriteLine(System.String('-', header.Length))

        for row in r.Rows do
            match row.[0] with
            | SqlValue.Text line -> "  " + line |> out.WriteLine
            | other -> "  " + SqlLiteral.toSqlLiteral other |> out.WriteLine
    else
        r.ToDisplayLines() |> List.iter out.WriteLine

/// RowReaderを末尾まで読み、各行を表示して次の読み出しへ進む。
[<TailCall>]
let rec private writeReaderLoop (out: System.IO.TextWriter) (reader: RowReader) =
    match reader.TryRead() with
    | Error e -> Error e
    | Ok None -> Ok()
    | Ok(Some row) ->
        row
        |> _.toArray
        |> Array.map SqlLiteral.toSqlLiteral
        |> String.concat ", "
        |> fun text -> "  " + text |> out.WriteLine

        writeReaderLoop out reader

/// `RowReader` をmaterializeせずに表示する。
/// `StatementResult.ToDisplayLines()` と同じ形式（ヘッダ・区切り・2スペース字下げ）にする。
let private writeReader (out: System.IO.TextWriter) (reader: RowReader) =
    let header = System.String.Join(" | ", reader.Columns)
    out.WriteLine header
    out.WriteLine(System.String('-', header.Length))
    writeReaderLoop out reader

/// 単一のSQLを実行して表示する。
/// SELECTは `TryOpenReader` で逐次表示し、それ以外は通常の `Execute` を使う。
let private executeSql (out: System.IO.TextWriter) (session: Session) (sql: string) =
    let trimmed = sql.Trim()

    match session.TryOpenReader trimmed with
    | Ok(Some reader) ->
        use reader = reader
        writeReader out reader
    | Ok None -> session.Execute trimmed |> Result.map (writeResult out)
    | Error e -> Error e

/// 文を先頭から順に実行し、最初のエラーで停止する。
[<TailCall>]
let rec private runScriptLoop (out: System.IO.TextWriter) (session: Session) =
    function
    | [] -> Ok()
    | stmt :: tail ->
        match executeSql out session stmt with
        | Ok() -> runScriptLoop out session tail
        | Error e -> Error e

/// セミコロン区切りのスクリプトを順に実行する。最初のエラーで停止する。
let runScript (out: System.IO.TextWriter) (session: Session) (sql: string) =
    splitStatements sql |> runScriptLoop out session

/// `.tables` の表示。
let private showTables (out: System.IO.TextWriter) (err: System.IO.TextWriter) (session: Session) =
    match session.TableNames() with
    | Error e -> printError err e
    | Ok names ->
        if List.isEmpty names then
            out.WriteLine NoTablesMessage
        else
            names |> List.iter (fun n -> "  " + n |> out.WriteLine)

    true

/// `.schema` の表示（全テーブルの `SHOW CREATE TABLE`）。
let private showSchema (out: System.IO.TextWriter) (err: System.IO.TextWriter) (session: Session) =
    match session.TableNames() with
    | Error e -> printError err e
    | Ok [] -> out.WriteLine NoTablesMessage
    | Ok names ->
        names
        |> List.iter (fun name ->
            match session.Execute(sprintf "SHOW CREATE TABLE %s" name) with
            | Ok result ->
                result.Rows
                |> Array.iter (fun row ->
                    match row.[1] with
                    | SqlValue.Text sql -> sql + ";" |> out.WriteLine
                    | other -> sprintf "%A" other |> out.WriteLine)

                out.WriteLine ""
            | Error e -> printError err e)

    true

/// `.indexes [テーブル]` の表示。
let private showIndexes
    (out: System.IO.TextWriter)
    (err: System.IO.TextWriter)
    (session: Session)
    (table: string option)
    =
    let showOne name =
        match executeSql out session (sprintf "SHOW INDEXES FROM %s" name) with
        | Ok() -> ()
        | Error e -> printError err e

    match table with
    | Some name -> showOne name
    | None ->
        match session.TableNames() with
        | Error e -> printError err e
        | Ok names -> names |> List.iter showOne

    true

/// `.stats` の表示（診断スナップショット全体）。
let private showStorageDiagnostics (out: System.IO.TextWriter) (session: Session) =
    let snap = session.DiagnosticsSnapshot()
    let d = snap.Storage
    let t = snap.Transaction
    sprintf "captured: %s" (snap.CapturedAtUtc.ToString "o") |> out.WriteLine
    "level files: " + System.String.Join(", ", d.LevelFiles) |> out.WriteLine
    "level bytes: " + System.String.Join(", ", d.LevelBytes) |> out.WriteLine

    sprintf "memtable: %d / %d bytes" d.MemtableBytes d.MemtableLimitBytes
    |> out.WriteLine

    sprintf "frozen: %d files, %d bytes" d.FrozenCount d.FrozenBytes
    |> out.WriteLine

    sprintf "L0 files: %d" d.L0Files |> out.WriteLine
    sprintf "WAL: %d files, %d bytes" d.WalFileCount d.WalBytes |> out.WriteLine
    sprintf "disk: %d bytes" snap.DiskBytes |> out.WriteLine
    sprintf "readers: %d" snap.ActiveReaders |> out.WriteLine

    ("compaction: " + if d.CompactionRunning then "実行中/待機中" else "停止")
    |> out.WriteLine

    sprintf "orphans: %d" d.OrphanFileCount |> out.WriteLine

    sprintf
        "cache: hits=%d misses=%d evictions=%d bytes=%d / %d"
        d.CacheHits
        d.CacheMisses
        d.CacheEvictions
        d.CacheBytes
        d.CacheCapacityBytes
    |> out.WriteLine

    sprintf
        "txn: active=%d snapshotAge=%d lastCommitSeq=%d committedKeys=%d rangeScanned=%d floor=%d gc=%d ddlPending=%b"
        t.ActiveWriteTransactions
        t.SnapshotAge
        t.LastCommitSeqNo
        t.LastCommittedKeys
        t.RangeConflictScannedKeys
        t.ConflictFloor
        t.HistoryGcThreshold
        t.DdlPending
    |> out.WriteLine

    sprintf
        "counters: commits=%d conflicts=%d batches=%d maxBatch=%d snapshotRetries=%d ddlWaits=%d"
        t.CommitCount
        t.CommitConflictCount
        t.CommitBatches
        t.MaxCommitBatchSize
        t.SnapshotRetries
        t.DdlWaitCount
    |> out.WriteLine

    snap.LastFlushSucceededAtUtc
    |> Option.iter (fun at -> sprintf "last flush ok: %s" (at.ToString "o") |> out.WriteLine)

    snap.LastCompactionSucceededAtUtc
    |> Option.iter (fun at -> sprintf "last compaction ok: %s" (at.ToString "o") |> out.WriteLine)

    d.LastFlushError
    |> Option.iter (fun e -> "last flush error: " + DbError.toDisplayString e |> out.WriteLine)

    d.LastCompactionError
    |> Option.iter (fun e -> "last compaction error: " + DbError.toDisplayString e |> out.WriteLine)

    true

/// `.verify` の表示。
let private showVerify (out: System.IO.TextWriter) (err: System.IO.TextWriter) (session: Session) =
    match session.Verify() with
    | Ok report ->
        sprintf
            "検証OK: files=%d blocks=%d entries=%d orphans=%d"
            report.FilesChecked
            report.BlocksChecked
            report.EntriesChecked
            report.OrphanFileCount
        |> out.WriteLine
    | Error e -> printError err e

    true

/// `.backup <dir>` の表示。
let private showBackup (out: System.IO.TextWriter) (err: System.IO.TextWriter) (session: Session) (path: string) =
    match session.BackupTo path with
    | Ok report ->
        sprintf "バックアップOK: files=%d bytes=%d seq=%d" report.FilesCopied report.BytesCopied report.SnapshotSeqNo
        |> out.WriteLine
    | Error e -> printError err e

    true

/// コマンドの結果を表示する。
let private showResult
    (out: System.IO.TextWriter)
    (err: System.IO.TextWriter)
    (message: string)
    (result: Result<unit, DbError>)
    =
    match result with
    | Ok() -> out.WriteLine message
    | Error e -> printError err e

    true

/// ドットコマンドを実行する（false は終了）。
let private dotCommand (out: System.IO.TextWriter) (err: System.IO.TextWriter) (session: Session) (line: string) =
    let parts = line.Split(' ', System.StringSplitOptions.RemoveEmptyEntries)

    match parts with
    | [| ".exit" |]
    | [| ".quit" |] -> false
    | [| ".help" |] -> printHelp out
    | [| ".tables" |] -> showTables out err session
    | [| ".schema" |] -> showSchema out err session
    | [| ".indexes" |] -> showIndexes out err session None
    | [| ".indexes"; table |] -> showIndexes out err session (Some table)
    | [| ".stats" |] -> showStorageDiagnostics out session
    | [| ".flush" |] -> session.Flush() |> showResult out err "(flushしました)"
    | [| ".verify" |] -> showVerify out err session
    | [| ".backup"; path |] -> showBackup out err session path
    | [| ".restore"; backupDir; targetDir |] ->
        Backup.restoreFrom backupDir targetDir |> showResult out err "(restoreしました)"
    | [| ".begin" |] -> session.Begin() |> showResult out err "(beginしました)"
    | [| ".commit" |] -> session.Commit() |> showResult out err "(commitしました)"
    | [| ".rollback" |] -> session.Rollback() |> showResult out err "(rollbackしました)"
    | _ ->
        coloredLine System.ConsoleColor.Yellow out "未知のコマンドです(`.help` でコマンド一覧)"
        true

/// 1行をドットコマンドまたはSQLとして実行する（falseは終了）。
let private execOne (out: System.IO.TextWriter) (err: System.IO.TextWriter) (session: Session) (sql: string) =
    let trimmed = sql.Trim()

    if System.String.IsNullOrWhiteSpace trimmed then
        true
    elif trimmed.StartsWith "." then
        dotCommand out err session trimmed
    else
        match executeSql out session trimmed with
        | Ok() -> true
        | Error e ->
            printError err e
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

/// 対話ループを実行する（入力を溜めて `;` で実行）。
let private runRepl
    (out: System.IO.TextWriter)
    (err: System.IO.TextWriter)
    (input: System.IO.TextReader)
    (session: Session)
    =
    let mutable running = true
    let mutable buffer = ""

    while running do
        if System.String.IsNullOrWhiteSpace buffer then
            "db> "
        else
            " -> "
        |> out.Write

        match input.ReadLine() with
        | null -> running <- false
        | line ->
            let trimmed = line.Trim()

            if System.String.IsNullOrWhiteSpace buffer && trimmed.StartsWith "." then
                running <- execOne out err session trimmed
            else
                let merged =
                    if System.String.IsNullOrWhiteSpace buffer then
                        line
                    else
                        buffer + " " + line

                let toRun, toKeep = splitForRun merged

                for sql in toRun do
                    if running then
                        running <- execOne out err session sql

                buffer <- if Array.isEmpty toKeep then "" else toKeep.[0]

/// SQLファイルを読み込んで順に実行する。
let private runFile (out: System.IO.TextWriter) (err: System.IO.TextWriter) (session: Session) (path: string) =
    if not (System.IO.File.Exists path) then
        let e = sprintf "ファイル%sがありません" path |> DbError.notFound
        printError err e
        Error e
    else
        let sql = System.IO.File.ReadAllText path

        match runScript out session sql with
        | Ok() -> Ok()
        | Error e ->
            printError err e
            Error e

/// セッションを開いた後の実行（ファイルモードまたはREPL）。
let runSession
    (out: System.IO.TextWriter)
    (err: System.IO.TextWriter)
    (input: System.IO.TextReader)
    (session: Session)
    (root: string)
    (fileIndex: int option)
    (argv: string array)
    =
    try
        match fileIndex with
        | Some i when i + 1 >= argv.Length -> Error(DbError.create ErrorKind.SyntaxError "--file にはファイル名が必要です")
        | Some i -> runFile out err session argv.[i + 1]
        | None ->
            banner out root
            runRepl out err input session
            Ok()
    with ex ->
        sprintf "内部エラー: %s" ex.Message |> err.WriteLine
        Error(DbError.internalError ex.Message)

/// 終了前の後始末（未commitのtransactionを捨ててセッションを閉じる）。
let closeSession (session: Session) =
    if session.InTransaction then
        session.Rollback() |> ignore

    session.Close() |> ignore
