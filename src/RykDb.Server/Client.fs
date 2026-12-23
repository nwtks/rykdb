// ===========================================================================
// RykDb.Client — サーバ参照用のTCPクライアント
//
// RykDbClientは1行ずつ問い合わせ、応答をタグ(OK / STREAM / ERR / HALT)で受け取る。
// テストではCLIと同じ経路でサーバを叩ける。
// ===========================================================================

module RykDb.Client

open RykDb.Core
open RykDb.Protocol

/// 読み書きのバッファサイズ（バイト）。
[<Literal>]
let private StreamBufferBytes = 1024

/// 応答が途中で切れたときのメッセージ。
[<Literal>]
let private TruncatedMessage = "サーバ応答が途中で切断されました"

/// OKヘッダーを解析できなかったときのメッセージ。
[<Literal>]
let private InvalidResponseHeaderFormat = "不正なサーバ応答ヘッダー: %s"

/// 応答ヘッダーが想定外だったときのメッセージ。
[<Literal>]
let private InvalidResponseFormat = "不正なサーバ応答: %s"

/// サーバの応答。
type Reply =
    /// 通常のOK応答をmaterializeしたもの。
    | Rows of columns: string list * rows: string list
    /// 列を持たないOK応答（DML / DDL）の影響行数。
    | Affected of rowsAffected: int
    /// STREAM / `.stream` の応答。行はコールバックで受け取り、ここには件数だけ残す。
    | Streamed of columns: string list * rows: int
    | Failure of string
    /// コード付きERR（`DbError.Code` と復元した `Kind` を保持する）。
    | FailureWithCode of code: string * kind: ErrorKind * message: string
    | Halt

/// ERR行をReplyへ変換する（コードがあれば `FailureWithCode`、無ければ `Failure`）。
let private failureOfErrLine (line: string) =
    let code, message = parseErrLine line

    if System.String.IsNullOrEmpty code then
        Failure message
    else
        FailureWithCode(code, DbError.kindOfCode code, message)

/// STREAM応答の行をonRowへ渡しながらENDまで読む（末尾再帰）。
[<TailCall>]
let rec private readStreamRows
    (tryReadLine: unit -> string option)
    (columns: string list)
    (onRow: string -> unit)
    (count: int)
    =
    match tryReadLine () with
    | Some line when line = EndTag -> Streamed(columns, count)
    | Some line when line.StartsWith(ErrTag, System.StringComparison.Ordinal) -> failureOfErrLine line
    | Some line ->
        onRow (unescapeLine line)
        readStreamRows tryReadLine columns onRow (count + 1)
    | None -> Failure TruncatedMessage

/// 通常OKにフォールバックした場合の行をonRowへ渡しながら読む（末尾再帰）。
[<TailCall>]
let rec private readFallbackRows
    (tryReadLine: unit -> string option)
    (columns: string list)
    (onRow: string -> unit)
    (count: int)
    (remaining: int)
    =
    if remaining = 0 then
        Streamed(columns, count)
    else
        match tryReadLine () with
        | Some line ->
            onRow (unescapeLine line)
            readFallbackRows tryReadLine columns onRow count (remaining - 1)
        | None -> Failure TruncatedMessage

/// TCP経由のSQLクライアント。
type RykDbClient(host: string, port: int) =
    let client = new System.Net.Sockets.TcpClient(host, port)
    let stream = client.GetStream()

    let reader =
        new System.IO.StreamReader(stream, System.Text.Encoding.UTF8, false, StreamBufferBytes, true)

    let writer =
        new System.IO.StreamWriter(stream, System.Text.Encoding.UTF8, StreamBufferBytes, true)

    do writer.AutoFlush <- true

    /// 1行を読み、切断・例外ならNoneを返す。
    let tryReadLine () =
        try
            let line = reader.ReadLine()
            if isNull line then None else Some line
        with
        | :? System.IO.IOException -> None
        | :? System.Net.Sockets.SocketException -> None
        | :? System.ObjectDisposedException -> None

    /// 通常OKのデータ行を件数分だけ読み、Rowsを返す。
    [<TailCall>]
    let rec readRows (columns: string list) (remaining: int) (acc: string list) =
        if remaining = 0 then
            Rows(columns, List.rev acc)
        else
            match tryReadLine () with
            | Some row -> readRows columns (remaining - 1) (unescapeLine row :: acc)
            | None -> Failure TruncatedMessage

    /// STREAMのデータ行をENDまで読み、Rowsを返す。
    [<TailCall>]
    let rec readStream (columns: string list) (acc: string list) =
        match tryReadLine () with
        | Some line when line = EndTag -> Rows(columns, List.rev acc)
        | Some line when line.StartsWith(ErrTag, System.StringComparison.Ordinal) -> failureOfErrLine line
        | Some line -> readStream columns (unescapeLine line :: acc)
        | None -> Failure TruncatedMessage

    /// 1行を送信し、応答タグをReplyに変換する。
    member _.Send(line: string) =
        writer.WriteLine line
        writer.Flush()

        match tryReadLine () with
        | Some h when h.StartsWith HaltTag -> Halt
        | Some h when h.StartsWith ErrTag -> failureOfErrLine h
        | Some h when
            h = StreamTag
            || h.StartsWith(StreamTag + ColumnSeparator, System.StringComparison.Ordinal)
            ->
            readStream (columnsOfHeader h) []
        | Some h when h.StartsWith(OkPrefix, System.StringComparison.Ordinal) ->
            match parseOkHeader h with
            | Some([], affected) -> Affected affected
            | Some(columns, count) -> readRows columns count []
            | None -> Failure(sprintf InvalidResponseHeaderFormat h)
        | Some h -> Failure(sprintf InvalidResponseFormat h)
        | None -> Halt

    /// 単一SELECTを `.stream` で要求し、行ごとに `onRow` へ渡す。
    /// サーバが通常のOKにフォールバックした場合も、その行を `onRow` に渡す。
    /// 行の蓄積はしないため、大きな結果でもクライアント側のメモリは行数に比例しない。
    member _.SendStream(sql: string, onRow: string -> unit) =
        let request =
            if
                sql = StreamCommand
                || sql.StartsWith(StreamPrefix, System.StringComparison.Ordinal)
            then
                sql
            else
                StreamPrefix + sql

        writer.WriteLine request
        writer.Flush()

        match tryReadLine () with
        | Some h when h.StartsWith HaltTag -> Halt
        | Some h when h.StartsWith ErrTag -> failureOfErrLine h
        | Some h when
            h = StreamTag
            || h.StartsWith(StreamTag + ColumnSeparator, System.StringComparison.Ordinal)
            ->
            let columns = columnsOfHeader h
            readStreamRows tryReadLine columns onRow 0
        | Some h when h.StartsWith(OkPrefix, System.StringComparison.Ordinal) ->
            match parseOkHeader h with
            | None -> Failure(sprintf InvalidResponseHeaderFormat h)
            | Some([], affected) -> Affected affected
            | Some(columns, count) -> readFallbackRows tryReadLine columns onRow count count
        | Some h -> Failure(sprintf InvalidResponseFormat h)
        | None -> Halt

    /// 接続を閉じ、関連リソースを解放する。
    member this.Close() =
        try
            this.Send ExitCommand |> ignore
        with _ ->
            ()

        writer.Dispose()
        reader.Dispose()
        stream.Dispose()
        client.Dispose()

    interface System.IDisposable with
        member this.Dispose() = this.Close()
