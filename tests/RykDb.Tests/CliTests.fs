// ===========================================================================
// CLIのSQL実行・表示（ファイル実行も同じ経路を使う）
// ===========================================================================

module RykDb.CliTests

open Xunit
open RykDb.Core
open RykDb.Cli
open RykDb.TestHelpers

let private lines (text: string) =
    text.Replace("\r\n", "\n").TrimEnd('\n').Split '\n' |> Array.toList

[<Fact>]
let ``CLI: ファイル実行のSELECTを逐次表示する`` () =
    withDir "cli-file-stream" (fun dir ->
        use session = ok (Session.OpenWith dir)
        use out = new System.IO.StringWriter()

        let script =
            """
CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT);
INSERT INTO t VALUES (1, 'a'), (2, 'b');
SELECT id, v FROM t ORDER BY id;
"""

        match runScript out session script with
        | Ok() -> ()
        | Error e -> Assert.Fail(sprintf "スクリプトが失敗しました: %s" (DbError.toDisplayString e))

        Assert.Equal<string list>(
            [ "(0 rows)"; "(2 rows)"; "id | v"; "------"; "  1, 'a'"; "  2, 'b'" ],
            lines (out.ToString())
        ))

[<Fact>]
let ``CLI: ファイル実行のSELECTはSessionOptionsの結果上限を適用しない`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 1L
            MaxResultBytes = 1L
        }

    withDir "cli-file-stream-limit" (fun dir ->
        use session = ok (Session.OpenWith(dir, options))
        use out = new System.IO.StringWriter()

        let script =
            """
CREATE TABLE t (id INTEGER PRIMARY KEY);
INSERT INTO t VALUES (1), (2), (3);
SELECT id FROM t ORDER BY id;
"""

        match runScript out session script with
        | Ok() -> ()
        | Error e -> Assert.Fail(sprintf "スクリプトが失敗しました: %s" (DbError.toDisplayString e))

        Assert.Equal<string list>([ "(0 rows)"; "(3 rows)"; "id"; "--"; "  1"; "  2"; "  3" ], lines (out.ToString())))

[<Fact>]
let ``CLI: SELECTの途中エラーで停止し、後続の文を実行しない`` () =
    withDir "cli-file-stream-error" (fun dir ->
        use session = ok (Session.OpenWith dir)
        use out = new System.IO.StringWriter()

        let script =
            """
CREATE TABLE t (id INTEGER PRIMARY KEY);
INSERT INTO t VALUES (1), (2), (3);
SELECT 1 / (id - 2) AS x FROM t ORDER BY id;
INSERT INTO t VALUES (4);
"""

        expectError "SELECT の途中エラーが Ok になっています" (runScript out session script)

        let expected = [ "(0 rows)"; "(3 rows)"; "x"; "-"; "  -1" ]
        Assert.Equal<string list>(expected, lines (out.ToString()))

        let result = ok (session.Execute "SELECT COUNT(*) FROM t")

        Assert.Equal<string list>(
            [ "3" ],
            result.Rows
            |> Array.map (Array.map SqlLiteral.toSqlLiteral >> String.concat ",")
            |> Array.toList
        ))

let private runCli (root: string) (stdin: string option) (fileIndex: int option) (argv: string array) =
    let session = ok (Session.OpenWith root)
    use out = new System.IO.StringWriter()
    use err = new System.IO.StringWriter()

    use input =
        match stdin with
        | Some text -> new System.IO.StringReader(text)
        | None -> new System.IO.StringReader("")

    let outcome = runSession out err input session root fileIndex argv
    closeSession session
    let normalize (text: string) = text.Replace("\r\n", "\n")
    normalize (out.ToString()), normalize (err.ToString()), outcome

[<Fact>]
let ``CLI: REPLのドットコマンドとSQLを実行する`` () =
    withDir "cli-repl" (fun dir ->
        let dbDir = System.IO.Path.Combine(dir, "db")
        let backupDir = System.IO.Path.Combine(dir, "backup")
        let restoreDir = System.IO.Path.Combine(dir, "restored")

        let input =
            String.concat
                "\n"
                [
                    ".tables"
                    "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT);"
                    "INSERT INTO t VALUES (1, 'a');"
                    "CREATE INDEX ix_v ON t (v);"
                    ".tables"
                    ".schema"
                    ".indexes"
                    ".indexes missing_table"
                    ".stats"
                    ".flush"
                    ".verify"
                    ".backup " + backupDir
                    ".restore " + backupDir + " " + restoreDir
                    ".begin"
                    "INSERT INTO t VALUES (2, 'b');"
                    ".rollback"
                    ".begin"
                    "INSERT INTO t VALUES (3, 'c');"
                    ".commit"
                    ".begin"
                    "INSERT INTO t VALUES (4, 'd');"
                    ".help"
                    ".unknown"
                    ".exit"
                ]
            + "\n"

        let out, err, outcome = runCli dbDir (Some input) None [||]
        ok outcome
        Assert.True(out.Contains "(テーブルはありません)", out)
        Assert.True(out.Contains "  t\n", out)
        Assert.True(out.Contains "CREATE TABLE t", out)
        Assert.True(out.Contains "ix_v", out)
        Assert.True(out.Contains "level files:", out)
        Assert.True(out.Contains "memtable:", out)
        Assert.True(out.Contains "(flushしました)", out)
        Assert.True(out.Contains "検証OK", out)
        Assert.True(out.Contains "バックアップOK", out)
        Assert.True(out.Contains "(restoreしました)", out)
        Assert.True(out.Contains "(beginしました)", out)
        Assert.True(out.Contains "(rollbackしました)", out)
        Assert.True(out.Contains "(commitしました)", out)
        Assert.True(out.Contains "コマンド:", out)
        Assert.True(out.Contains "未知のコマンド", out)
        Assert.True(err.Contains "エラー:", err)
        Assert.True(err.Contains "missing_table", err)
        let session = ok (Session.OpenWithSync(dbDir, SessionOptions.Default))

        try
            let rows = ok (session.Execute "SELECT id FROM t ORDER BY id")
            Assert.Equal<int64 array>([| 1L; 3L |], rows.Rows |> Array.map (fun r -> asInt r.[0]))
        finally
            session.Close() |> ignore

        let restored = ok (Session.OpenWithSync(restoreDir, SessionOptions.Default))

        try
            let count = ok (restored.Execute "SELECT COUNT(*) FROM t")
            Assert.Equal<int64>(1L, asInt count.Rows.[0].[0])
        finally
            restored.Close() |> ignore)

[<Fact>]
let ``CLI: --fileでSQLファイルを実行しエラー時はFailureを返す`` () =
    withDir "cli-file" (fun dir ->
        let dbDir = System.IO.Path.Combine(dir, "db")
        let script = System.IO.Path.Combine(dir, "script.sql")

        System.IO.File.WriteAllText(
            script,
            "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT);\nINSERT INTO t VALUES (1, 'x');\nSELECT id, v FROM t ORDER BY id;\n"
        )

        let out, err, outcome = runCli dbDir None (Some 1) [| dbDir; "--file"; script |]
        ok outcome
        Assert.True(out.Contains "1, 'x'", out)
        Assert.Equal("", err.Trim())
        let dbDir2 = System.IO.Path.Combine(dir, "db2")
        let missing = System.IO.Path.Combine(dir, "missing.sql")
        let _, err2, outcome2 = runCli dbDir2 None (Some 1) [| dbDir2; "--file"; missing |]
        expectErrorKind ErrorKind.NotFound "存在しないファイルを成功にしました" outcome2
        Assert.True(err2.Contains "ありません", err2)
        let _, _, outcome3 = runCli dbDir2 None (Some 1) [| dbDir2; "--file" |]
        expectErrorKind ErrorKind.SyntaxError "--fileのファイル名欠落を成功にしました" outcome3)
