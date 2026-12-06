// ===========================================================================
// RykDb.Server — プロトコルとサーバ本体。
// 1接続 = 1クライアント。接続ごとにTaskとSessionを起動して並行に処理する。
// 各Sessionは独立したtransactionを持ち、
//commitの採番・競合検出・WAL・memtableはSessionPool（DatabaseHost）が全接続で共有する。
// 明示transactionは接続ごとに独立し、切断時はその接続のtransactionだけをrollbackする。
// 改行区切りの1行テキストを交換し、応答の先頭タグで成否を分ける:
//   OK <行数>\t<列名,...>   成功(続く行がデータ。SELECTは0行でも列名を返す)
//   OK <行数>               DMLなど列を持たない成功
//   STREAM\t<列名,...>      ストリーミングSELECTのヘッダ(続く行がデータ、ENDで終端)
//   END                     STREAMの終端
//   ERR <メッセージ>        失敗
//   HALT接続終了
//
// `.stream <SQL>` は単一SELECTをmaterializeせずにSTREAMで返す。
// 対象外（複数文・非SELECT・transaction中など）は通常のOK / ERRにフォールバックする。
//
// データ行の中のバックスラッシュ・改行・CRは `\\` / `\n` / `\r` にエスケープする
// （TEXTに生の改行が入っていても1応答 = 1行を保つ）。
// クライアント側はRykDb.Clientが元へ戻す。
//
// テストや他のホストはserveを直接使える（接続処理は内部のhandleClientが行う）。
// ===========================================================================

module RykDb.Server

open RykDb.Core

/// OK応答のタグ。
[<Literal>]
let OkTag = "OK"

/// エラー応答のタグ。
[<Literal>]
let ErrTag = "ERR"

/// 接続終了応答のタグ。
[<Literal>]
let HaltTag = "HALT"

/// ストリーミング応答のタグ。
[<Literal>]
let StreamTag = "STREAM"

/// ストリーミング終端のタグ。
[<Literal>]
let EndTag = "END"

/// シャットダウン時に接続処理の完了を待つ時間（ミリ秒）。
[<Literal>]
let private ShutdownWaitMs = 10000

/// 応答の1データ行をプロトコルに載せられる形にする。
/// バックスラッシュ・改行・CRをエスケープする（クライアント側で元へ戻す）。
let private escapeLine (s: string) =
    let sb = System.Text.StringBuilder s.Length

    s
    |> String.iter (function
        | '\\' -> sb.Append "\\\\" |> ignore
        | '\n' -> sb.Append "\\n" |> ignore
        | '\r' -> sb.Append "\\r" |> ignore
        | c -> sb.Append c |> ignore)

    sb.ToString()

/// 列名をプロトコル用にURLエンコードして連結する。
let private encodedColumns (columns: string array) =
    columns |> Array.map System.Uri.EscapeDataString |> String.concat ","

/// 列名がある場合だけタブ + 列名を付ける（既存のOKヘッダーと同じ形）。
let private columnsSuffix (columns: string array) =
    if columns.Length = 0 then
        ""
    else
        "\t" + encodedColumns columns

/// 1行をSQLリテラル列へ変換し、エスケープして応答文字列にする。
let private rowLine =
    Array.map SqlLiteral.toSqlLiteral >> String.concat "," >> escapeLine

/// 応答を1行ずつ書き出す。
/// 結果全体を1本の文字列へ結合しないので、
/// 大結果で「行ごとの文字列 + 結合結果」の2枚分のコピーが要らない。
/// 戻り値は「書き出せたか」（送信失敗で接続を閉じるため）。
let private sendRows (writer: System.IO.StreamWriter) (columns: string array) (rows: SqlValue array array) =
    let header = sprintf "%s %d%s" OkTag rows.Length (columnsSuffix columns)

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
        sprintf "%s %d" OkTag result.RowsAffected |> sendLine writer
    else
        sendRows writer result.Columns result.Rows

/// STREAMのデータ行をENDまで送る（末尾再帰）。
[<TailCall>]
let rec private streamRows (writer: System.IO.StreamWriter) (rowReader: RowReader) =
    match rowReader.TryRead() with
    | Error e -> sprintf "%s %s" ErrTag (DbError.toDisplayString e) |> sendLine writer
    | Ok None -> sendLine writer EndTag
    | Ok(Some row) ->
        if sendLine writer (rowLine row.toArray) then
            streamRows writer rowReader
        else
            false

/// `.stream` 要求を処理し、SELECTをmaterializeせずSTREAMで返す。
let private sendStream (writer: System.IO.StreamWriter) (session: Session) (sql: string) =
    match session.TryOpenReader sql with
    | Error e -> sprintf "%s %s" ErrTag (DbError.toDisplayString e) |> sendLine writer
    | Ok None ->
        match session.Execute sql with
        | Error e -> sprintf "%s %s" ErrTag (DbError.toDisplayString e) |> sendLine writer
        | Ok result -> sendStatementResult writer result
    | Ok(Some rowReader) ->
        use _ = rowReader
        let header = sprintf "%s%s" StreamTag (columnsSuffix rowReader.Columns)

        if not (sendLine writer header) then
            false
        else
            streamRows writer rowReader

/// 1行のコマンド / SQLを処理する（falseなら接続を終わる）。
let private handleClientLine (writer: System.IO.StreamWriter) (session: Session) (sql: string) =
    if sql.Length = 0 then
        sprintf "%s 0" OkTag |> sendLine writer
    else
        match sql with
        | ".exit"
        | ".quit" ->
            sendLine writer HaltTag |> ignore
            false
        | ".ping" -> sprintf "%s 0\tpong" OkTag |> sendLine writer
        | ".tables" ->
            match session.TableNames() with
            | Error e -> sprintf "%s %s" ErrTag (DbError.toDisplayString e) |> sendLine writer
            | Ok names ->
                if List.isEmpty names then
                    sendLine writer (sprintf "%s 0" OkTag)
                else
                    let rows = names |> List.map (fun n -> [| SqlValue.Text n |]) |> List.toArray
                    sendRows writer [| "tables" |] rows
        | ".stream" -> sprintf "%s .streamにはSQLが必要です" ErrTag |> sendLine writer
        | _ when sql.StartsWith(".stream ", System.StringComparison.Ordinal) ->
            sendStream writer session (sql.Substring(".stream ".Length).Trim())
        | _ ->
            match session.Execute sql with
            | Error e -> sprintf "%s %s" ErrTag (DbError.toDisplayString e) |> sendLine writer
            | Ok result -> sendStatementResult writer result

/// 1接続の入力を読み、コマンド / SQLを順に処理する。
let private handleClientSession (onLog: string -> unit) (session: Session) (client: System.Net.Sockets.TcpClient) =
    use stream = client.GetStream()

    use reader =
        new System.IO.StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)

    use writer =
        new System.IO.StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)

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
let private handleClient (onLog: string -> unit) (pool: SessionPool) (client: System.Net.Sockets.TcpClient) =
    match pool.CreateSession() with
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
    (clients: System.Collections.Concurrent.ConcurrentDictionary<int, System.Net.Sockets.TcpClient>)
    (handlers: System.Collections.Concurrent.ConcurrentDictionary<int, System.Threading.Tasks.Task>)
    (clientId: int)
    (client: System.Net.Sockets.TcpClient)
    =
    try
        handleClient (fun m -> sprintf "[%d] %s" clientId m |> onLog) pool client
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
    handlers.[cid] <- System.Threading.Tasks.Task.Run(fun () -> handleConnection onLog pool clients handlers cid client)

/// 停止処理（listener・クライアント・ハンドラ・poolの後始末）。
let private shutdown
    (pool: SessionPool)
    (listener: System.Net.Sockets.TcpListener)
    (clients: System.Collections.Concurrent.ConcurrentDictionary<int, System.Net.Sockets.TcpClient>)
    (handlers: System.Collections.Concurrent.ConcurrentDictionary<int, System.Threading.Tasks.Task>)
    =
    listener.Stop()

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

    while not stop.IsCancellationRequested do
        try
            acceptOne pool listener onLog clients handlers
        with
        | :? System.ObjectDisposedException -> ()
        | :? System.InvalidOperationException when stop.IsCancellationRequested -> ()
        | :? System.Net.Sockets.SocketException when stop.IsCancellationRequested -> ()
        | :? System.Net.Sockets.SocketException -> ()
        | ex ->
            if not stop.IsCancellationRequested then
                sprintf "接続処理で例外: %s" ex.Message |> onLog

    shutdown pool listener clients handlers
