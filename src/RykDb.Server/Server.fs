// ===========================================================================
// RykDb.Server — サーバ本体。
// 1接続 = 1クライアント。接続ごとにTaskとSessionを起動して並行に処理する。
// 各Sessionは独立したtransactionを持ち、
//commitの採番・競合検出・WAL・memtableはSessionPool（DatabaseHost）が全接続で共有する。
// 明示transactionは接続ごとに独立し、切断時はその接続のtransactionだけをrollbackする。
//
// 通信プロトコル（タグ・コマンド・エスケープ）は `RykDb.Protocol` を共有する。
// `.stream <SQL>` は単一SELECTをmaterializeせずにSTREAMで返す。
// 対象外（複数文・非SELECT・transaction中など）は通常のOK / ERRにフォールバックする。
//
// テストや他のホストはserveを直接使える（接続処理は内部のhandleClientが行う）。
// ===========================================================================

module RykDb.Server

open RykDb.Core
open RykDb.Protocol

/// 読み書きのバッファサイズ（バイト）。
[<Literal>]
let private StreamBufferBytes = 1024

/// シャットダウン時に接続処理の完了を待つ時間（ミリ秒）。
[<Literal>]
let private ShutdownWaitMs = 10000

/// 接続数の既定上限（0で無制限）。
[<Literal>]
let DefaultMaxConnections = 0

/// 受信タイムアウト（ミリ秒）。
[<Literal>]
let private ReceiveTimeoutMs = 30000

/// 送信タイムアウト（ミリ秒）。
[<Literal>]
let private SendTimeoutMs = 30000

/// サーバ設定。
type ServerOptions =
    {
        /// 同時接続数の上限（0で無制限）。
        MaxConnections: int
    }

    /// 既定値（無制限）。
    static member Default =
        {
            MaxConnections = DefaultMaxConnections
        }

/// 1行をSQLリテラル列へ変換し、エスケープして応答文字列にする。
let private rowLine =
    Array.map SqlLiteral.toSqlLiteral >> String.concat "," >> escapeLine

/// 応答を1行ずつ書き出す。
/// 結果全体を1本の文字列へ結合しないので、
/// 大結果で「行ごとの文字列 + 結合結果」の2枚分のコピーが要らない。
/// 戻り値は「書き出せたか」（送信失敗で接続を閉じるため）。
let private sendRows (writer: System.IO.StreamWriter) (columns: string array) (rows: Row array) =
    let header = okHeader rows.Length columns

    try
        writer.AutoFlush <- false

        try
            writer.WriteLine header

            if rows.Length > 0 then
                for row in rows do
                    rowLine row |> writer.WriteLine

            writer.Flush()
        finally
            writer.AutoFlush <- true

        true
    with _ ->
        false

/// 1行を書き出してflushする。送信成否を返し、失敗時は接続を閉じる。
let private sendLine (writer: System.IO.StreamWriter) (line: string) =
    try
        writer.WriteLine line
        writer.Flush()
        true
    with _ ->
        false

/// StatementResultをOK応答として送る（列があれば行ごとに書き出す）。
let private sendStatementResult (writer: System.IO.StreamWriter) (result: StatementResult) =
    if Array.isEmpty result.Columns then
        affectedHeader result.RowsAffected |> sendLine writer
    else
        sendRows writer result.Columns result.Rows

/// DbErrorをERR応答として送る（コード付き）。
let private sendError (writer: System.IO.StreamWriter) (e: DbError) =
    errLine e.Code (DbError.toDisplayString e) |> sendLine writer

/// STREAMのデータ行をENDまで送る（末尾再帰）。
[<TailCall>]
let rec private streamRows (writer: System.IO.StreamWriter) (rowReader: RowReader) =
    match rowReader.TryRead() with
    | Ok(Some row) ->
        if sendLine writer (rowLine row.toArray) then
            streamRows writer rowReader
        else
            false
    | Ok None -> sendLine writer EndTag
    | Error e -> sendError writer e

/// `.stream` 要求を処理し、SELECTをmaterializeせずSTREAMで返す。
let private sendStream (writer: System.IO.StreamWriter) (session: Session) (sql: string) =
    match session.TryOpenReader sql with
    | Ok(Some rowReader) ->
        use _ = rowReader
        let header = streamHeader rowReader.Columns

        if not (sendLine writer header) then
            false
        else
            streamRows writer rowReader
    | Ok None ->
        match session.Execute sql with
        | Ok result -> sendStatementResult writer result
        | Error e -> sendError writer e
    | Error e -> sendError writer e

/// `.stats` 応答（診断スナップショットを1行ずつ返す）。
let private sendStats (writer: System.IO.StreamWriter) (session: Session) =
    let snap = session.DiagnosticsSnapshot()
    let d = snap.Storage
    let t = snap.Transaction

    let lines =
        [|
            sprintf "captured=%s" (snap.CapturedAtUtc.ToString("o"))
            sprintf "levelFiles=%s" (System.String.Join(",", d.LevelFiles))
            sprintf "levelBytes=%s" (System.String.Join(",", d.LevelBytes))
            sprintf "memtable=%d/%d" d.MemtableBytes d.MemtableLimitBytes
            sprintf "frozen=%d/%d" d.FrozenCount d.FrozenBytes
            sprintf "l0=%d" d.L0Files
            sprintf "wal=%d/%d" d.WalFileCount d.WalBytes
            sprintf "disk=%d" snap.DiskBytes
            sprintf "readers=%d" snap.ActiveReaders
            sprintf "compactionRunning=%b" d.CompactionRunning
            sprintf "orphans=%d" d.OrphanFileCount
            sprintf "cacheHits=%d" d.CacheHits
            sprintf "cacheMisses=%d" d.CacheMisses
            sprintf "cacheEvictions=%d" d.CacheEvictions
            sprintf "txnActive=%d" t.ActiveWriteTransactions
            sprintf "snapshotAge=%d" t.SnapshotAge
            sprintf "lastCommitSeq=%d" t.LastCommitSeqNo
            sprintf "commits=%d" t.CommitCount
            sprintf "conflicts=%d" t.CommitConflictCount
            sprintf "batches=%d" t.CommitBatches
            sprintf "maxBatch=%d" t.MaxCommitBatchSize
            sprintf "snapshotRetries=%d" t.SnapshotRetries
            sprintf "ddlWaits=%d" t.DdlWaitCount
            sprintf "ddlPending=%b" t.DdlPending
        |]

    sendRows writer [| "stat" |] (lines |> Array.map (fun s -> [| SqlValue.Text s |]))

/// `.verify` 応答。
let private sendVerify (writer: System.IO.StreamWriter) (session: Session) =
    match session.Verify() with
    | Ok report ->
        let lines =
            [|
                sprintf "files=%d" report.FilesChecked
                sprintf "blocks=%d" report.BlocksChecked
                sprintf "entries=%d" report.EntriesChecked
                sprintf "orphans=%d" report.OrphanFileCount
            |]

        sendRows writer [| "verify" |] (lines |> Array.map (fun s -> [| SqlValue.Text s |]))
    | Error e -> sendError writer e

/// 接続台帳（ID -> クライアント）。
type private ConnectionRegistry = System.Collections.Concurrent.ConcurrentDictionary<int, System.Net.Sockets.TcpClient>

/// 接続一覧を返す（ID昇順）。
let private connectionIds (clients: ConnectionRegistry) = clients.Keys |> Seq.sort |> Seq.toArray

/// 指定IDの接続を強制切断する（見つからなければfalse）。
let private disconnectConnection (clients: ConnectionRegistry) (id: int) =
    match clients.TryGetValue id with
    | true, client ->
        try
            client.Close()
        with _ ->
            ()

        true
    | _ -> false

/// 1行のコマンド / SQLを処理する（falseなら接続を終わる）。
let private handleClientLine
    (writer: System.IO.StreamWriter)
    (session: Session)
    (clients: ConnectionRegistry)
    (sql: string)
    =
    if sql.Length = 0 then
        affectedHeader 0 |> sendLine writer
    else
        match sql with
        | ExitCommand ->
            sendLine writer HaltTag |> ignore
            false
        | PingCommand -> okHeader 0 [| "pong" |] |> sendLine writer
        | TablesCommand ->
            match session.TableNames() with
            | Ok names ->
                if List.isEmpty names then
                    affectedHeader 0 |> sendLine writer
                else
                    let rows = names |> List.map (fun n -> [| SqlValue.Text n |]) |> List.toArray
                    sendRows writer [| "tables" |] rows
            | Error e -> sendError writer e
        | StatsCommand -> sendStats writer session
        | VerifyCommand -> sendVerify writer session
        | ConnectionsCommand ->
            let ids = connectionIds clients
            let rows = ids |> Array.map (fun id -> [| SqlValue.Int(int64 id) |])
            sendRows writer [| "id" |] rows
        | StreamCommand -> errLinePlain (sprintf "%sにはSQLが必要です" StreamCommand) |> sendLine writer
        | _ when sql.StartsWith(DisconnectPrefix, System.StringComparison.Ordinal) ->
            let arg = sql.Substring(DisconnectPrefix.Length).Trim()

            match System.Int32.TryParse arg with
            | true, id ->
                if disconnectConnection clients id then
                    affectedHeader 1 |> sendLine writer
                else
                    errLinePlain (sprintf "接続 %d は見つかりません" id) |> sendLine writer
            | _ ->
                errLinePlain (sprintf "%sには接続IDが必要です" (DisconnectPrefix.Trim()))
                |> sendLine writer
        | _ when sql.StartsWith(StreamPrefix, System.StringComparison.Ordinal) ->
            sendStream writer session (sql.Substring(StreamPrefix.Length).Trim())
        | _ ->
            match session.Execute sql with
            | Ok result -> sendStatementResult writer result
            | Error e -> sendError writer e

/// 1接続の入力を読み、コマンド / SQLを順に処理する。
let private handleClientSession
    (onLog: string -> unit)
    (session: Session)
    (clients: ConnectionRegistry)
    (client: System.Net.Sockets.TcpClient)
    =
    use stream = client.GetStream()

    use reader =
        new System.IO.StreamReader(stream, System.Text.Encoding.UTF8, false, StreamBufferBytes, true)

    use writer =
        new System.IO.StreamWriter(stream, System.Text.Encoding.UTF8, StreamBufferBytes, true)

    writer.AutoFlush <- true

    let mutable running = true

    while running do
        let line = reader.ReadLine()

        if isNull line then
            running <- false
        else
            running <- handleClientLine writer session clients (line.Trim())

    if session.InTransaction then
        match session.Rollback() with
        | Ok() -> ()
        | Error e -> sprintf "接続終了時のロールバックに失敗しました: %s" (DbError.toDisplayString e) |> onLog

/// 接続ごとに独立したSessionを発行して処理する。
/// <remarks>
/// Sessionは1接続 = 1論理接続なので、未commitのtransactionは接続ごとに閉じ込められる。
/// 切断時は `Session.Close` がその接続のtransactionをrollbackするので、
/// 他接続のtransactionを巻き戻すことはない。
/// </remarks>
let private handleClient
    (onLog: string -> unit)
    (pool: SessionPool)
    (cancel: System.Threading.CancellationToken)
    (clients: ConnectionRegistry)
    (client: System.Net.Sockets.TcpClient)
    =
    match pool.CreateSession(cancel = cancel) with
    | Ok session ->
        try
            handleClientSession onLog session clients client
        finally
            match session.Close() with
            | Ok() -> ()
            | Error e -> sprintf "接続の後始末に失敗しました: %s" (DbError.toDisplayString e) |> onLog
    | Error e -> sprintf "接続用のSessionを作れません: %s" (DbError.toDisplayString e) |> onLog

/// 1接続の処理と後始末を行い、接続台帳から登録を解除する。
let private handleConnection
    (onLog: string -> unit)
    (pool: SessionPool)
    (cancel: System.Threading.CancellationToken)
    (clients: System.Collections.Concurrent.ConcurrentDictionary<int, System.Net.Sockets.TcpClient>)
    (handlers: System.Collections.Concurrent.ConcurrentDictionary<int, System.Threading.Tasks.Task>)
    (clientId: int)
    (client: System.Net.Sockets.TcpClient)
    =
    try
        handleClient (fun m -> sprintf "[%d] %s" clientId m |> onLog) pool cancel clients client
    with ex ->
        sprintf "[%d] 例外: %s" clientId ex.Message |> onLog

    try
        if client.Client.Connected then
            client.Client.Shutdown System.Net.Sockets.SocketShutdown.Send
    with _ ->
        ()

    client.Close()
    clients.TryRemove clientId |> ignore
    handlers.TryRemove clientId |> ignore
    sprintf "[%d] 切断されました" clientId |> onLog

/// 接続に割り当てる連番（idGateで保護する）。
let mutable private clientId = 0
/// 接続ID採番用のロック。
let private idGate = obj ()

/// 1接続を受け付け、接続ごとのハンドラを起動する。
/// 上限に達したら接続を閉じてログに残す（ハンドラは起動しない）。
let private acceptOne
    (options: ServerOptions)
    (pool: SessionPool)
    (listener: System.Net.Sockets.TcpListener)
    (onLog: string -> unit)
    (cancel: System.Threading.CancellationToken)
    (clients: System.Collections.Concurrent.ConcurrentDictionary<int, System.Net.Sockets.TcpClient>)
    (handlers: System.Collections.Concurrent.ConcurrentDictionary<int, System.Threading.Tasks.Task>)
    =
    let client = listener.AcceptTcpClient()
    client.ReceiveTimeout <- ReceiveTimeoutMs
    client.SendTimeout <- SendTimeoutMs

    if options.MaxConnections > 0 && clients.Count >= options.MaxConnections then
        sprintf "接続上限に達したため切断しました（上限=%d）" options.MaxConnections |> onLog

        try
            client.Close()
        with _ ->
            ()
    else
        let cid =
            lock idGate (fun () ->
                clientId <- clientId + 1
                clientId)

        clients.[cid] <- client
        sprintf "[%d] 接続されました" cid |> onLog

        handlers.[cid] <-
            System.Threading.Tasks.Task.Run(fun () -> handleConnection onLog pool cancel clients handlers cid client)

/// 停止処理（listener・クライアント・ハンドラ・poolの後始末）。
let private shutdown
    (pool: SessionPool)
    (listener: System.Net.Sockets.TcpListener)
    (queryCancel: System.Threading.CancellationTokenSource)
    (clients: System.Collections.Concurrent.ConcurrentDictionary<int, System.Net.Sockets.TcpClient>)
    (handlers: System.Collections.Concurrent.ConcurrentDictionary<int, System.Threading.Tasks.Task>)
    =
    listener.Stop()
    queryCancel.Cancel()

    for client in clients.Values do
        try
            client.Close()
        with _ ->
            ()

    let pending = handlers.Values |> Seq.toArray

    if pending.Length > 0 then
        System.Threading.Tasks.Task.WaitAll(pending, ShutdownWaitMs) |> ignore

    pool.Close() |> ignore

/// 設定付きで接続を受け付け、停止要求まで並行処理する。
let serveWithOptions
    (options: ServerOptions)
    (pool: SessionPool)
    (listener: System.Net.Sockets.TcpListener)
    (stop: System.Threading.CancellationToken)
    (onLog: string -> unit)
    =
    use _ =
        stop.Register(fun _ ->
            try
                listener.Stop()
            with _ ->
                ())

    let clients =
        System.Collections.Concurrent.ConcurrentDictionary<int, System.Net.Sockets.TcpClient>()

    let handlers =
        System.Collections.Concurrent.ConcurrentDictionary<int, System.Threading.Tasks.Task>()

    use queryCancel = new System.Threading.CancellationTokenSource()

    while not stop.IsCancellationRequested do
        try
            acceptOne options pool listener onLog queryCancel.Token clients handlers
        with
        | :? System.ObjectDisposedException -> ()
        | :? System.InvalidOperationException when stop.IsCancellationRequested -> ()
        | :? System.Net.Sockets.SocketException when stop.IsCancellationRequested -> ()
        | :? System.Net.Sockets.SocketException -> ()
        | ex ->
            if not stop.IsCancellationRequested then
                sprintf "接続処理で例外: %s" ex.Message |> onLog

    shutdown pool listener queryCancel clients handlers

/// 接続を受け付け、停止要求まで並行処理する。
let serve
    (pool: SessionPool)
    (listener: System.Net.Sockets.TcpListener)
    (stop: System.Threading.CancellationToken)
    (onLog: string -> unit)
    =
    serveWithOptions ServerOptions.Default pool listener stop onLog
