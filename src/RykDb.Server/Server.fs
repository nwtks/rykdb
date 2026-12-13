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

/// STREAMのデータ行をENDまで送る（末尾再帰）。
[<TailCall>]
let rec private streamRows (writer: System.IO.StreamWriter) (rowReader: RowReader) =
    match rowReader.TryRead() with
    | Error e -> errLine (DbError.toDisplayString e) |> sendLine writer
    | Ok None -> sendLine writer EndTag
    | Ok(Some row) ->
        if sendLine writer (rowLine row.toArray) then
            streamRows writer rowReader
        else
            false

/// `.stream` 要求を処理し、SELECTをmaterializeせずSTREAMで返す。
let private sendStream (writer: System.IO.StreamWriter) (session: Session) (sql: string) =
    match session.TryOpenReader sql with
    | Error e -> errLine (DbError.toDisplayString e) |> sendLine writer
    | Ok None ->
        match session.Execute sql with
        | Error e -> errLine (DbError.toDisplayString e) |> sendLine writer
        | Ok result -> sendStatementResult writer result
    | Ok(Some rowReader) ->
        use _ = rowReader
        let header = streamHeader rowReader.Columns

        if not (sendLine writer header) then
            false
        else
            streamRows writer rowReader

/// 1行のコマンド / SQLを処理する（falseなら接続を終わる）。
let private handleClientLine (writer: System.IO.StreamWriter) (session: Session) (sql: string) =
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
            | Error e -> errLine (DbError.toDisplayString e) |> sendLine writer
            | Ok names ->
                if List.isEmpty names then
                    affectedHeader 0 |> sendLine writer
                else
                    let rows = names |> List.map (fun n -> [| SqlValue.Text n |]) |> List.toArray
                    sendRows writer [| "tables" |] rows
        | StreamCommand -> errLine (sprintf "%sにはSQLが必要です" StreamCommand) |> sendLine writer
        | _ when sql.StartsWith(StreamPrefix, System.StringComparison.Ordinal) ->
            sendStream writer session (sql.Substring(StreamPrefix.Length).Trim())
        | _ ->
            match session.Execute sql with
            | Error e -> errLine (DbError.toDisplayString e) |> sendLine writer
            | Ok result -> sendStatementResult writer result

/// 1接続の入力を読み、コマンド / SQLを順に処理する。
let private handleClientSession (onLog: string -> unit) (session: Session) (client: System.Net.Sockets.TcpClient) =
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
            running <- handleClientLine writer session (line.Trim())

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
    (client: System.Net.Sockets.TcpClient)
    =
    match pool.CreateSession(cancel = cancel) with
    | Error e -> sprintf "接続用のSessionを作れません: %s" (DbError.toDisplayString e) |> onLog
    | Ok session ->
        try
            handleClientSession onLog session client
        finally
            match session.Close() with
            | Ok() -> ()
            | Error e -> sprintf "接続の後始末に失敗しました: %s" (DbError.toDisplayString e) |> onLog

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
        handleClient (fun m -> sprintf "[%d] %s" clientId m |> onLog) pool cancel client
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
let private acceptOne
    (pool: SessionPool)
    (listener: System.Net.Sockets.TcpListener)
    (onLog: string -> unit)
    (cancel: System.Threading.CancellationToken)
    (clients: System.Collections.Concurrent.ConcurrentDictionary<int, System.Net.Sockets.TcpClient>)
    (handlers: System.Collections.Concurrent.ConcurrentDictionary<int, System.Threading.Tasks.Task>)
    =
    let client = listener.AcceptTcpClient()
    client.ReceiveTimeout <- 30000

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

/// 接続を受け付け、停止要求まで並行処理する。
let serve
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
            acceptOne pool listener onLog queryCancel.Token clients handlers
        with
        | :? System.ObjectDisposedException -> ()
        | :? System.InvalidOperationException when stop.IsCancellationRequested -> ()
        | :? System.Net.Sockets.SocketException when stop.IsCancellationRequested -> ()
        | :? System.Net.Sockets.SocketException -> ()
        | ex ->
            if not stop.IsCancellationRequested then
                sprintf "接続処理で例外: %s" ex.Message |> onLog

    shutdown pool listener queryCancel clients handlers
