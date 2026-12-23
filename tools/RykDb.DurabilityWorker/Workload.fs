// ===========================================================================
// Workload — 耐久性workerの作業モード。
// 親プロセス（耐久性テスト）がstdoutの行プロトコルで同期を取り、killする。
// プロトコル: READY / ACK <txn> / PHASE <name> / IN_TXN <txn> / ERR <message>
// ===========================================================================

module RykDb.DurabilityWorker.Workload

open RykDb.Core

/// プロトコル行を出力してflushする。
let private emit (line: string) =
    System.Console.Out.WriteLine line
    System.Console.Out.Flush()

/// 失敗を報告してプロセスを終了する。
let private fail (message: string) =
    emit ("ERR " + message.Replace('\n', ' '))
    exit 2

/// ResultがErrorならworkerを終了する。
let private unwrap (label: string) (result: Result<'T, DbError>) =
    match result with
    | Ok value -> value
    | Error e -> fail (label + ": " + DbError.toDisplayString e)

/// `--key value` 形式とフラグ（次のトークンが無いか `--` で始まる）を読む。
let private parseOptions (args: string array) =
    let rec go (acc: Map<string, string>) (index: int) =
        if index >= args.Length then
            acc
        else
            let key = args.[index]

            if
                key.StartsWith "--"
                && index + 1 < args.Length
                && not (args.[index + 1].StartsWith "--")
            then
                go (Map.add key args.[index + 1] acc) (index + 2)
            else
                go (Map.add key "" acc) (index + 1)

    go Map.empty 0

let private required (name: string) (options: Map<string, string>) =
    match Map.tryFind name options with
    | Some value -> value
    | None -> fail (sprintf "必須オプションがありません: %s" name)

let private parseInt64 (name: string) (options: Map<string, string>) =
    match System.Int64.TryParse(required name options) with
    | true, value -> value
    | _ -> fail (sprintf "%s が整数ではありません" name)

let private intOrDefault (name: string) (defaultValue: int) (options: Map<string, string>) =
    match Map.tryFind name options with
    | None -> defaultValue
    | Some text ->
        match System.Int32.TryParse text with
        | true, value -> value
        | _ -> fail (sprintf "%s が整数ではありません" name)

let private hasFlag (name: string) (options: Map<string, string>) = Map.containsKey name options

let private openSession (dir: string) =
    match Session.OpenWith dir with
    | Ok session -> session
    | Error e -> fail ("DBを開けません: " + DbError.toDisplayString e)

let private createTable (session: Session) =
    unwrap
        "CREATE TABLE"
        (session.Execute
            "CREATE TABLE IF NOT EXISTS t (id INTEGER PRIMARY KEY, txn INTEGER NOT NULL, v INTEGER NOT NULL)")
    |> ignore

/// 1トランザクションでrows行を挿入する（txn列は0）。
let private bulkInsert (session: Session) (rows: int) =
    unwrap "BEGIN" (session.Begin())

    for i in 0 .. rows - 1 do
        unwrap "INSERT" (session.Execute(sprintf "INSERT INTO t VALUES (%d, 0, %d)" i (i * 7)))
        |> ignore

    unwrap "COMMIT" (session.Commit())

/// 連続してcommitする。親はACKを読んでkillする。
let runCommits (args: string array) =
    let options = parseOptions args
    let dir = required "--dir" options
    let startTxn = parseInt64 "--start-txn" options
    let count = parseInt64 "--count" options
    let autocommit = hasFlag "--autocommit" options
    let rows = intOrDefault "--rows" 3 options |> int64
    let session = openSession dir

    try
        createTable session
        emit "READY"

        for txn in startTxn .. startTxn + count - 1L do
            if autocommit then
                unwrap "INSERT" (session.Execute(sprintf "INSERT INTO t VALUES (%d, %d, %d)" txn txn (txn * 100L)))
                |> ignore
            else
                unwrap "BEGIN" (session.Begin())

                for i in 0L .. rows - 1L do
                    unwrap
                        "INSERT"
                        (session.Execute(
                            sprintf "INSERT INTO t VALUES (%d, %d, %d)" (txn * 10L + i) txn (txn * 100L + i)
                        ))
                    |> ignore

                unwrap "COMMIT" (session.Commit())

            emit (sprintf "ACK %d" txn)

        unwrap "CLOSE" (session.Close())
        emit "DONE"
        0
    with e ->
        fail ("例外: " + e.Message)

/// 明示transactionの途中で止まり、親のkillを待つ。stdinが閉じたらCOMMITせずに終了する。
let runTxnHold (args: string array) =
    let options = parseOptions args
    let dir = required "--dir" options
    let txn = parseInt64 "--txn" options
    let rows = intOrDefault "--rows" 3 options |> int64
    let session = openSession dir

    try
        createTable session
        unwrap "BEGIN" (session.Begin())

        for i in 0L .. rows - 1L do
            unwrap
                "INSERT"
                (session.Execute(sprintf "INSERT INTO t VALUES (%d, %d, %d)" (txn * 10L + i) txn (txn * 100L + i)))
            |> ignore

        emit (sprintf "IN_TXN %d" txn)
        System.Console.In.ReadLine() |> ignore
        3
    with e ->
        fail ("例外: " + e.Message)

/// 一括INSERT後に明示Flushする。親はPHASE flushを読んでkillする。
let runFlushWorkload (args: string array) =
    let options = parseOptions args
    let dir = required "--dir" options
    let rows = intOrDefault "--rows" 2000 options
    let session = openSession dir

    try
        createTable session
        emit "READY"
        bulkInsert session rows
        emit "ACK 0"
        emit "PHASE flush"
        unwrap "FLUSH" (session.Flush())
        emit "ACK flush"
        unwrap "CLOSE" (session.Close())
        emit "DONE"
        0
    with e ->
        fail ("例外: " + e.Message)

/// 一括INSERT後にCREATE INDEXを実行する。親はPHASE create-indexを読んでkillする。
let runDdlIndex (args: string array) =
    let options = parseOptions args
    let dir = required "--dir" options
    let rows = intOrDefault "--rows" 2000 options
    let session = openSession dir

    try
        createTable session
        emit "READY"
        bulkInsert session rows
        emit "ACK 0"
        emit "PHASE create-index"
        unwrap "CREATE INDEX" (session.Execute "CREATE INDEX ix_v ON t (v)") |> ignore
        emit "ACK index"
        unwrap "CLOSE" (session.Close())
        emit "DONE"
        0
    with e ->
        fail ("例外: " + e.Message)

/// 一括INSERT後にALTER TABLE ADD COLUMNを実行する。親はPHASE alterを読んでkillする。
let runAlter (args: string array) =
    let options = parseOptions args
    let dir = required "--dir" options
    let rows = intOrDefault "--rows" 2000 options
    let session = openSession dir

    try
        createTable session
        emit "READY"
        bulkInsert session rows
        emit "ACK 0"
        emit "PHASE alter"

        unwrap "ALTER" (session.Execute "ALTER TABLE t ADD COLUMN note INTEGER DEFAULT 7")
        |> ignore

        emit "ACK alter"
        unwrap "CLOSE" (session.Close())
        emit "DONE"
        0
    with e ->
        fail ("例外: " + e.Message)

/// 復旧のチェックポイントでプロセスを即終了する（CC-10用）。
/// チェックポイント名がprefixで始まったらEnvironment.Exit 86で終わる。
let runRecoverCrash (args: string array) =
    let options = parseOptions args
    let dir = required "--dir" options
    let checkpointPrefix = required "--checkpoint" options

    let hook (name: string) =
        emit ("CHECKPOINT " + name)

        if name.StartsWith(checkpointPrefix, System.StringComparison.Ordinal) then
            System.Environment.Exit 86

    let openOptions =
        { StorageEngineOpenOptions.Default with
            RecoveryHook = Some hook
        }

    match StorageEngine.openDatabaseWithOptions openOptions dir with
    | Ok engine ->
        match StorageEngine.close engine with
        | Ok _ -> 0
        | Error e -> fail ("CLOSE: " + DbError.toDisplayString e)
    | Error e -> fail ("OPEN: " + DbError.toDisplayString e)
