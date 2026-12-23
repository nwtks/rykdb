// ===========================================================================
// RykDb.Protocol — クライアント / サーバ間の通信プロトコル。
//
// 改行区切りの1行テキストを交換し、応答の先頭タグで成否を分ける:
//   OK <行数>\t<列名,...>   成功(続く行がデータ。SELECTは0行でも列名を返す)
//   OK <行数>               DMLなど列を持たない成功
//   STREAM\t<列名,...>      ストリーミングSELECTのヘッダ(続く行がデータ、ENDで終端)
//   END                     STREAMの終端
//   ERR <コード> <メッセージ> 失敗（コードは `RYKDB_*`。旧形式 `ERR <メッセージ>` も受理する）
//   HALT                    接続終了
//
// データ行の中のバックスラッシュ・改行・CRは `\\` / `\n` / `\r` にエスケープする
// （TEXTに生の改行が入っていても1応答 = 1行を保つ）。
// ===========================================================================

namespace RykDb

/// クライアント / サーバ間の通信プロトコル。
module Protocol =
    /// OK応答のタグ。
    [<Literal>]
    let OkTag = "OK"

    /// OKヘッダーの接頭辞（タグ + 空白）。
    [<Literal>]
    let OkPrefix = "OK "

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

    /// 接続終了コマンド。
    [<Literal>]
    let ExitCommand = ".exit"

    /// 疎通確認コマンド。
    [<Literal>]
    let PingCommand = ".ping"

    /// テーブル一覧コマンド。
    [<Literal>]
    let TablesCommand = ".tables"

    /// ストリーミングSELECTのコマンド。
    [<Literal>]
    let StreamCommand = ".stream"

    /// ストリーミングSELECTの接頭辞（SQL付き）。
    [<Literal>]
    let StreamPrefix = ".stream "

    /// 診断コマンド。
    [<Literal>]
    let StatsCommand = ".stats"

    /// 検証コマンド。
    [<Literal>]
    let VerifyCommand = ".verify"

    /// 接続一覧コマンド。
    [<Literal>]
    let ConnectionsCommand = ".connections"

    /// 接続強制切断コマンドの接頭辞（ID付き）。
    [<Literal>]
    let DisconnectPrefix = ".disconnect "

    /// 列名の区切り文字。
    [<Literal>]
    let ColumnSeparator = "\t"

    /// 応答の1データ行をプロトコルに載せられる形にする。
    /// バックスラッシュ・改行・CRをエスケープする。
    let escapeLine (s: string) =
        let sb = System.Text.StringBuilder s.Length

        s
        |> String.iter (function
            | '\\' -> sb.Append "\\\\" |> ignore
            | '\n' -> sb.Append "\\n" |> ignore
            | '\r' -> sb.Append "\\r" |> ignore
            | c -> sb.Append c |> ignore)

        sb.ToString()

    /// エスケープを1文字ずつ元へ戻してsbへ積む（末尾再帰）。
    [<TailCall>]
    let rec private unescapeLineLoop (sb: System.Text.StringBuilder) (s: string) (i: int) =
        if i >= s.Length then
            sb.ToString()
        else
            match s.[i] with
            | '\\' when i + 1 < s.Length ->
                match s.[i + 1] with
                | 'n' ->
                    sb.Append '\n' |> ignore
                    unescapeLineLoop sb s (i + 2)
                | 'r' ->
                    sb.Append '\r' |> ignore
                    unescapeLineLoop sb s (i + 2)
                | '\\' ->
                    sb.Append '\\' |> ignore
                    unescapeLineLoop sb s (i + 2)
                | _ ->
                    sb.Append '\\' |> ignore
                    unescapeLineLoop sb s (i + 1)
            | c ->
                sb.Append c |> ignore
                unescapeLineLoop sb s (i + 1)

    /// サーバが付けたエスケープ（`\\` / `\n` / `\r`）を1パスで元へ戻す。
    let unescapeLine (s: string) =
        let sb = System.Text.StringBuilder s.Length
        unescapeLineLoop sb s 0

    /// 列名をプロトコル用にURLエンコードして連結する。
    let encodedColumns (columns: string array) =
        columns |> Array.map System.Uri.EscapeDataString |> String.concat ","

    /// 列名がある場合だけタブ + 列名を付ける。
    let columnsSuffix (columns: string array) =
        if columns.Length = 0 then
            ""
        else
            ColumnSeparator + encodedColumns columns

    /// 列名と行数を持つOKヘッダー。
    let okHeader (rowCount: int) (columns: string array) =
        sprintf "%s %d%s" OkTag rowCount (columnsSuffix columns)

    /// 列を持たないOKヘッダー（影響行数のみ）。
    let affectedHeader (rowsAffected: int) = sprintf "%s %d" OkTag rowsAffected

    /// STREAMヘッダー。
    let streamHeader (columns: string array) =
        sprintf "%s%s" StreamTag (columnsSuffix columns)

    /// ERR応答の1行（コード付き）。
    let errLine (code: string) (message: string) = sprintf "%s %s %s" ErrTag code message

    /// コードなしのERR応答（サーバ内部の簡易エラー用）。
    let errLinePlain (message: string) = sprintf "%s %s" ErrTag message

    /// カンマ区切りの列名をURLデコードしてリストにする。
    let parseColumns (text: string) =
        if text.Length = 0 then
            []
        else
            text.Split ',' |> Array.map System.Uri.UnescapeDataString |> Array.toList

    /// ヘッダのタブ以降を列名として読む。タブが無ければ列なし。
    let columnsOfHeader (header: string) =
        let tab = header.IndexOf(ColumnSeparator, System.StringComparison.Ordinal)

        if tab < 0 then
            []
        else
            parseColumns (header.Substring(tab + ColumnSeparator.Length))

    /// OKヘッダーから列名と行数を取り出す。
    let parseOkHeader (header: string) =
        let tab = header.IndexOf(ColumnSeparator, System.StringComparison.Ordinal)
        let status = if tab < 0 then header else header.Substring(0, tab)
        let columns = columnsOfHeader header
        let countText = status.Substring(OkTag.Length).Trim()

        match System.Int32.TryParse countText with
        | true, count when count >= 0 -> Some(columns, count)
        | _ -> None

    /// ERR行からコードとメッセージを取り出す。
    /// 旧形式（コードなし）は空コードでメッセージだけを返す。
    let parseErrLine (line: string) =
        let rest = line.Substring(ErrTag.Length).Trim()
        let space = rest.IndexOf ' '

        if space > 0 then
            let code = rest.Substring(0, space)
            let message = rest.Substring(space + 1).Trim()

            if code.StartsWith("RYKDB_", System.StringComparison.Ordinal) && message.Length > 0 then
                code, message
            else
                "", rest
        else
            "", rest

    /// ERR行からメッセージを取り出す（コード付き形式ではコードを除く）。
    let errMessage (line: string) = snd (parseErrLine line)
