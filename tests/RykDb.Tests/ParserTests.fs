// ===========================================================================
// Parser.fs（文のディスパッチ・複数文・パラメータ・トランザクション・EXPLAIN / ANALYZE）
// ===========================================================================

module RykDb.ParserTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers


/// 全ての文をパースする（1文でも複数文でも使う）。
let private parseStatementsOk (sql: string) =
    match Parser.parseStatementsWith [||] sql with
    | Ok statements -> statements
    | Error e -> failwithf "パースできません: %s" (DbError.toDisplayString e)

[<Fact>]
let ``Parser: SHOW / DESCRIBEを受理する`` () =
    match parseStatementsOk "SHOW TABLES" with
    | [ Statement.ShowTables ] -> ()
    | other -> failActual "SHOW TABLES" other

    match parseStatementsOk "SHOW INDEXES FROM t" with
    | [ Statement.ShowIndexes "t" ] -> ()
    | other -> failActual "SHOW INDEXES FROM t" other

    match parseStatementsOk "SHOW CREATE TABLE t" with
    | [ Statement.ShowCreateTable "t" ] -> ()
    | other -> failActual "SHOW CREATE TABLE t" other

    match parseStatementsOk "DESCRIBE t" with
    | [ Statement.Describe "t" ] -> ()
    | other -> failActual "DESCRIBE t" other

    match parseStatementsOk "DESCRIBE TABLE t" with
    | [ Statement.Describe "t" ] -> ()
    | other -> failActual "DESCRIBE TABLE t" other

    expectErrorKind ErrorKind.SyntaxError "SHOW の未知の対象" (Parser.parseStatementsWith [||] "SHOW NOPE")
    expectErrorKind ErrorKind.SyntaxError "SHOW INDEXES の FROM 不足" (Parser.parseStatementsWith [||] "SHOW INDEXES t")

[<Fact>]
let ``Parser: 複数文`` () =
    match ok (Parser.parseStatementsWith [||] "CREATE TABLE t (a INTEGER); INSERT INTO t VALUES (1);") with
    | [ Statement.CreateTable _; Statement.Insert _ ] -> ()
    | other -> failActual "想定外の文列" other

[<Fact>]
let ``Parser: 位置パラメータを値へ置き換える`` () =
    let parsed =
        Parser.parseStatementsWith [| SqlValue.Int 1L; SqlValue.Text "x" |] "SELECT id FROM t WHERE a = ? AND b = ?"

    match ok parsed with
    | [ Statement.Select sel ] ->
        match sel.Where with
        | Some(Expr.Binary(BinaryOp.And,
                           Expr.Binary(BinaryOp.Eq, _, Expr.Value a),
                           Expr.Binary(BinaryOp.Eq, _, Expr.Value b))) ->
            Assert.Equal(SqlValue.Int 1L, a)
            Assert.Equal(SqlValue.Text "x", b)
        | other -> failActual "WHERE が想定外" other
    | other -> failActual "SELECT ではない" other

[<Fact>]
let ``Parser: パラメータの個数が一致しないときはTypeError`` () =
    expectErrorKind ErrorKind.TypeError "パラメータ不足" (Parser.parseStatementsWith [||] "SELECT ?")
    expectErrorKind ErrorKind.TypeError "パラメータ過剰" (Parser.parseStatementsWith [| SqlValue.Int 1L |] "SELECT 1")

[<Fact>]
let ``Parser: 複数文は ; で区切る`` () =
    expectErrorKind ErrorKind.SyntaxError "区切りなし" (parseStatement "SELECT a FROM t SELECT a FROM t")

    Assert.Equal<int>(2, (ok (Parser.parseStatementsWith [||] "SELECT a FROM t; SELECT a FROM t")).Length)

[<Fact>]
let ``Parser: トランザクション制御`` () =
    // xUnitのIsTypeはF# のオーバーロード解決が噛み合わないため、
    // パターンマッチで検証する。
    (match parseOneOk "BEGIN" with
     | Statement.Begin(false, IsolationLevel.Snapshot) -> ()
     | other -> failActual "BEGIN ではない" other)

    (match parseOneOk "COMMIT" with
     | Statement.Commit -> ()
     | other -> failActual "COMMIT ではない" other)

    match parseOneOk "ROLLBACK" with
    | Statement.Rollback -> ()
    | other -> failActual "ROLLBACK ではない" other

[<Fact>]
let ``Parser: BEGIN READ ONLYは読み取り専用のtransactionになる`` () =
    for sql in
        [
            "BEGIN READ ONLY"
            "BEGIN TRANSACTION READ ONLY"
            "START TRANSACTION READ ONLY"
        ] do
        match parseOneOk sql with
        | Statement.Begin(true, IsolationLevel.Snapshot) -> ()
        | other -> failActual (sprintf "%s が読み取り専用になっていない" sql) other

    for sql in [ "BEGIN READ WRITE"; "BEGIN READ"; "START TRANSACTION READ" ] do
        expectErrorKind ErrorKind.SyntaxError (sprintf "%s が通った" sql) (parseStatement sql)

[<Fact>]
let ``Parser: トランザクションの別綴り`` () =
    (match parseOneOk "BEGIN TRANSACTION" with
     | Statement.Begin(false, IsolationLevel.Snapshot) -> ()
     | other -> failActual "BEGIN ではない" other)

    (match parseOneOk "START TRANSACTION" with
     | Statement.Begin(false, IsolationLevel.Snapshot) -> ()
     | other -> failActual "START ではない" other)

[<Fact>]
let ``Parser: BEGIN ISOLATION LEVEL SERIALIZABLE`` () =
    for sql in
        [
            "BEGIN ISOLATION LEVEL SERIALIZABLE"
            "BEGIN TRANSACTION ISOLATION LEVEL SERIALIZABLE"
            "START TRANSACTION ISOLATION LEVEL SERIALIZABLE"
            "BEGIN READ ONLY ISOLATION LEVEL SERIALIZABLE"
        ] do
        match parseOneOk sql with
        | Statement.Begin(_, IsolationLevel.Serializable) -> ()
        | other -> failActual (sprintf "%s がSERIALIZABLEになっていない" sql) other

    for sql in [ "BEGIN ISOLATION LEVEL SNAPSHOT"; "BEGIN READ ONLY ISOLATION LEVEL SNAPSHOT" ] do
        match parseOneOk sql with
        | Statement.Begin(_, IsolationLevel.Snapshot) -> ()
        | other -> failActual (sprintf "%s がSNAPSHOTになっていない" sql) other

    for sql in [ "BEGIN ISOLATION LEVEL"; "BEGIN ISOLATION LEVEL READ COMMITTED" ] do
        expectErrorKind ErrorKind.SyntaxError (sprintf "%s が通った" sql) (parseStatement sql)

[<Fact>]
let ``Parser: SAVEPOINTとROLLBACK TOとRELEASE`` () =
    (match parseOneOk "SAVEPOINT s1" with
     | Statement.Savepoint "s1" -> ()
     | other -> failActual "SAVEPOINT ではない" other)

    (match parseOneOk "ROLLBACK TO s1" with
     | Statement.RollbackTo "s1" -> ()
     | other -> failActual "ROLLBACK TO ではない" other)

    (match parseOneOk "ROLLBACK TO SAVEPOINT s1" with
     | Statement.RollbackTo "s1" -> ()
     | other -> failActual "ROLLBACK TO SAVEPOINT ではない" other)

    (match parseOneOk "ROLLBACK WORK TO SAVEPOINT s1" with
     | Statement.RollbackTo "s1" -> ()
     | other -> failActual "ROLLBACK WORK TO ではない" other)

    (match parseOneOk "RELEASE s1" with
     | Statement.ReleaseSavepoint "s1" -> ()
     | other -> failActual "RELEASE ではない" other)

    (match parseOneOk "RELEASE SAVEPOINT s1" with
     | Statement.ReleaseSavepoint "s1" -> ()
     | other -> failActual "RELEASE SAVEPOINT ではない" other)

    expectErrorKind ErrorKind.SyntaxError "SAVEPOINTに名前なし" (parseStatement "SAVEPOINT")

    expectErrorKind ErrorKind.SyntaxError "ROLLBACK TOに名前なし" (parseStatement "ROLLBACK TO")

    expectErrorKind ErrorKind.SyntaxError "RELEASEに名前なし" (parseStatement "RELEASE")

    (match parseOneOk "COMMIT WORK" with
     | Statement.Commit -> ()
     | other -> failActual "COMMIT ではない" other)

    (match parseOneOk "ROLLBACK TRANSACTION" with
     | Statement.Rollback -> ()
     | other -> failActual "ROLLBACK ではない" other)

    match parseOneOk "END" with
    | Statement.Commit -> ()
    | other -> failActual "END ではない" other

[<Fact>]
let ``Parser: 構文エラーは位置つきDbError`` () =
    match parseStatement "SELECT * FROM" with
    | Error e ->
        Assert.Equal<ErrorKind>(ErrorKind.SyntaxError, e.Kind)
        let position = e.Position |> Option.map (fun p -> p.Line, p.Column)
        Assert.Equal(Some(1, 14), position)
    | Ok _ -> Assert.Fail "エラーになるべき"

[<Fact>]
let ``Parser: 文法エラーの諸形`` () =
    // 式の括弧閉じ
    expectErrorKind ErrorKind.SyntaxError ") が無い" (parseStatement "SELECT (1 FROM t")
    // INの閉じ括弧
    expectErrorKind ErrorKind.SyntaxError "IN の ) が無い" (parseStatement "SELECT * FROM t WHERE a IN (1, 2")
    // NOTの後ろ
    expectErrorKind ErrorKind.SyntaxError "NOT の後ろが不正" (parseStatement "SELECT * FROM t WHERE a NOT 1")
    // BETWEENのAND
    expectErrorKind ErrorKind.SyntaxError "BETWEEN の AND が無い" (parseStatement "SELECT * FROM t WHERE a BETWEEN 1")
    // CASE
    expectErrorKind ErrorKind.SyntaxError "CASE の WHEN が無い" (parseStatement "SELECT CASE END FROM t")
    expectErrorKind ErrorKind.SyntaxError "CASE の END が無い" (parseStatement "SELECT CASE WHEN 1 THEN 2 FROM t")
    // JOINのON
    expectErrorKind ErrorKind.SyntaxError "JOIN の ON が無い" (parseStatement "SELECT * FROM t JOIN u")
    // ORDER BY / GROUP BY / LIMITの式
    expectErrorKind ErrorKind.SyntaxError "ORDER BY の式が無い" (parseStatement "SELECT * FROM t ORDER BY")
    expectErrorKind ErrorKind.SyntaxError "GROUP BY の式が無い" (parseStatement "SELECT * FROM t GROUP BY")
    expectErrorKind ErrorKind.SyntaxError "LIMIT の式が無い" (parseStatement "SELECT * FROM t LIMIT")
    // 関数呼び出しの閉じ括弧
    expectErrorKind ErrorKind.SyntaxError "関数呼び出しの ) が無い" (parseStatement "SELECT f(a FROM t")
    // DDLの形
    expectErrorKind ErrorKind.SyntaxError "未知の型" (parseStatement "CREATE TABLE t (id NOPE PRIMARY KEY)")
    expectErrorKind ErrorKind.SyntaxError "型名が無い" (parseStatement "CREATE TABLE t (id (1) PRIMARY KEY)")

    expectErrorKind
        ErrorKind.SyntaxError
        "NOT の後ろが NULL でない"
        (parseStatement "CREATE TABLE t (id INTEGER PRIMARY KEY, v NOT 1)")

    expectErrorKind
        ErrorKind.SyntaxError
        "DEFAULT の式が無い"
        (parseStatement "CREATE TABLE t (id INTEGER PRIMARY KEY, v DEFAULT)")

    expectErrorKind
        ErrorKind.SyntaxError
        "DEFAULT の重複"
        (parseStatement "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER DEFAULT 1 DEFAULT 2)")

[<Fact>]
let ``Parser.parseExpression: 余分なトークンのエラーに位置が付く`` () =
    match Parser.parseExpression "1 2" with
    | Ok _ -> Assert.Fail("エラーにならないはず")
    | Error e ->
        Assert.Equal<ErrorKind>(ErrorKind.SyntaxError, e.Kind)
        Assert.True(e.Position.IsSome, sprintf "位置がありません: %A" e)

    expectErrorKind ErrorKind.SyntaxError "テーブル主キーの ( が無い" (parseStatement "CREATE TABLE t (a INTEGER, PRIMARY KEY a)")
    expectErrorKind ErrorKind.SyntaxError "テーブル主キーの KEY が無い" (parseStatement "CREATE TABLE t (a INTEGER, PRIMARY (a))")
    expectErrorKind ErrorKind.SyntaxError "主キー列の後に要素が無い" (parseStatement "CREATE TABLE t (a INTEGER, PRIMARY KEY (a,))")

    expectErrorKind
        ErrorKind.SyntaxError
        "列制約の PRIMARY の後に KEY が無い"
        (parseStatement "CREATE TABLE t (a INTEGER PRIMARY 1)")

    expectErrorKind
        ErrorKind.SyntaxError
        "型引数の式が不正"
        (parseStatement "CREATE TABLE t (a INTEGER PRIMARY KEY, v DECIMAL()")
    // 式の細かいエラー
    expectErrorKind ErrorKind.SyntaxError "関数引数の後続が不正" (parseStatement "SELECT f(a,) FROM t")
    expectErrorKind ErrorKind.SyntaxError "IN の ( が無い" (parseStatement "SELECT * FROM t WHERE a IN 1")
    expectErrorKind ErrorKind.SyntaxError "IN リストが空" (parseStatement "SELECT * FROM t WHERE a IN ()")
    expectErrorKind ErrorKind.SyntaxError "COUNT(*) の ) が無い" (parseStatement "SELECT COUNT(* FROM t")
    expectErrorKind ErrorKind.SyntaxError "MIN(*)" (parseStatement "SELECT MIN(*) FROM t")
    expectErrorKind ErrorKind.SyntaxError "MAX(*)" (parseStatement "SELECT MAX(*) FROM t")
    expectErrorKind ErrorKind.SyntaxError "SUM(*)" (parseStatement "SELECT SUM(*) FROM t")
    expectErrorKind ErrorKind.SyntaxError "COUNT(t.*)" (parseStatement "SELECT COUNT(t.*) FROM t")
    expectErrorKind ErrorKind.SyntaxError "修飾名の後続が不正" (parseStatement "SELECT * FROM t WHERE t. = 1")

    // 選択リストの「t. の後が列名でない」場合は式として読み直す（結果として文法エラー）
    expectErrorKind ErrorKind.SyntaxError "選択リストの t. が不正" (parseStatement "SELECT t. FROM t")
    expectErrorKind ErrorKind.SyntaxError "IS NOT の後ろが NULL でない" (parseStatement "SELECT * FROM t WHERE a IS NOT 1")
    expectErrorKind ErrorKind.SyntaxError "CASE WHEN の条件が無い" (parseStatement "SELECT CASE WHEN THEN 2 END FROM t")
    expectErrorKind ErrorKind.SyntaxError "CASE WHEN の THEN が無い" (parseStatement "SELECT CASE WHEN 1 2 END FROM t")
    expectErrorKind ErrorKind.SyntaxError "CASE THEN の結果が無い" (parseStatement "SELECT CASE WHEN 1 THEN END FROM t")

    expectErrorKind
        ErrorKind.SyntaxError
        "CASE ELSE の後に END が無い"
        (parseStatement "SELECT CASE WHEN 1 THEN 2 ELSE 3 FROM t")
    // JOINの細かいエラー
    expectErrorKind ErrorKind.SyntaxError "JOIN のテーブルが無い" (parseStatement "SELECT * FROM t JOIN")
    expectErrorKind ErrorKind.SyntaxError "JOIN の ON 式が無い" (parseStatement "SELECT * FROM t JOIN u ON")
    // DMLの細かいエラー
    expectErrorKind ErrorKind.SyntaxError "INSERT の行の ( が無い" (parseStatement "INSERT INTO t VALUES 1")
    expectErrorKind ErrorKind.SyntaxError "INSERT の行が空" (parseStatement "INSERT INTO t VALUES ()")
    expectErrorKind ErrorKind.SyntaxError "INSERT の値の後に要素が無い" (parseStatement "INSERT INTO t VALUES (1,)")
    expectErrorKind ErrorKind.SyntaxError "UPDATE の列名が無い" (parseStatement "UPDATE t SET")
    expectErrorKind ErrorKind.SyntaxError "UPDATE の = が無い" (parseStatement "UPDATE t SET a 1")
    expectErrorKind ErrorKind.SyntaxError "UPDATE の値が無い" (parseStatement "UPDATE t SET a =")
    // 文の種類
    expectErrorKind ErrorKind.SyntaxError "CREATE VIEW" (parseStatement "CREATE VIEW v")
    expectErrorKind ErrorKind.SyntaxError "DROP VIEW" (parseStatement "DROP VIEW v")
    // 空・複数文
    expectErrorKind ErrorKind.SyntaxError "空 SQL" (parseStatement "")
    expectErrorKind ErrorKind.SyntaxError "複数文" (parseStatement "SELECT * FROM t; SELECT * FROM t")
    expectErrorKind ErrorKind.SyntaxError "エラーになるべき" (parseStatement "SELCT * FROM t")

[<Fact>]
let ``Parser: 未対応語でも列名と明示ASの別名には使える`` () =
    parseOneOk "SELECT right FROM t" |> ignore
    parseOneOk "SELECT a AS union FROM t" |> ignore
    parseOneOk "SELECT a FROM t AS union" |> ignore
    parseOneOk "CREATE TABLE x (right INTEGER PRIMARY KEY)" |> ignore
    parseOneOk "SELECT a FROM t AS lateral" |> ignore

    // 裸のテーブル別名には使えない（ASを付ける）
    expectErrorKind ErrorKind.SyntaxError "裸の RIGHT 別名" (parseStatement "SELECT a FROM t right")
    expectErrorKind ErrorKind.SyntaxError "裸の LATERAL 別名" (parseStatement "SELECT a FROM t lateral")
    // 裸の列別名にも使えない（集合演算を飲み込まないため）
    expectErrorKind ErrorKind.SyntaxError "裸の RIGHT 列別名" (parseStatement "SELECT a right FROM t")

[<Fact>]
let ``Parser: EXPLAINはSELECTを包む`` () =
    match parseOneOk "EXPLAIN SELECT id FROM t WHERE id = 1;" with
    | Statement.Explain sel ->
        Assert.Single<SelectItem> sel.Items |> ignore
        Assert.True sel.Where.IsSome
    | other -> failActual "EXPLAIN ではない" other

    // 未対応の文・欠落は明示的なSyntaxError
    expectErrorKind ErrorKind.SyntaxError "EXPLAIN の後に SELECT 以外" (parseStatement "EXPLAIN INSERT INTO t VALUES (1)")
    expectErrorKind ErrorKind.SyntaxError "EXPLAIN だけ" (parseStatement "EXPLAIN")

[<Fact>]
let ``Parser: EXPLAIN ANALYZEは実行付きのEXPLAINになる`` () =
    match parseOneOk "EXPLAIN ANALYZE SELECT id FROM t;" with
    | Statement.ExplainAnalyze sel -> Assert.Single<SelectItem> sel.Items |> ignore
    | other -> failActual "EXPLAIN ANALYZE ではない" other

    expectErrorKind
        ErrorKind.SyntaxError
        "EXPLAIN ANALYZE の後に SELECT 以外"
        (parseStatement "EXPLAIN ANALYZE INSERT INTO t VALUES (1)")

[<Fact>]
let ``Parser: ANALYZEはテーブル名を受ける`` () =
    match parseOneOk "ANALYZE t" with
    | Statement.Analyze(Some name, None) -> Assert.Equal<string>("t", name)
    | other -> failActual "ANALYZE ではない" other

    match parseOneOk "ANALYZE TABLE t;" with
    | Statement.Analyze(Some name, None) -> Assert.Equal<string>("t", name)
    | other -> failActual "ANALYZE TABLE ではない" other

    match parseOneOk "ANALYZE t SAMPLE 100" with
    | Statement.Analyze(Some name, Some sample) ->
        Assert.Equal<string>("t", name)
        Assert.Equal<int>(100, sample)
    | other -> failActual "ANALYZE SAMPLE ではない" other

[<Fact>]
let ``末尾再帰: 大量の文を分解できる`` () =
    let n = 10_000

    let sql =
        System.String.Join(";", Array.init n (fun i -> sprintf "SELECT a FROM t%d WHERE a = %d" (i % 7) i))

    Assert.Equal(n, (ok (Parser.parseStatementsWith [||] sql)).Length)

    // SAMPLEの直後が整数ならテーブル名を省略した節として読む
    match parseOneOk "ANALYZE SAMPLE 10" with
    | Statement.Analyze(None, Some sample) -> Assert.Equal<int>(10, sample)
    | other -> failActual "ANALYZE 全テーブル SAMPLE ではない" other

    match parseOneOk "ANALYZE TABLE SAMPLE 10" with
    | Statement.Analyze(None, Some sample) -> Assert.Equal<int>(10, sample)
    | other -> failActual "ANALYZE TABLE SAMPLE ではない" other

    // 整数が続かないSAMPLEはテーブル名（予約語にしない）
    match parseOneOk "ANALYZE SAMPLE" with
    | Statement.Analyze(Some name, None) -> Assert.Equal<string>("SAMPLE", name)
    | other -> failActual "テーブル名 SAMPLE ではない" other

    match parseOneOk "ANALYZE" with
    | Statement.Analyze(None, None) -> ()
    | other -> failActual "ANALYZE 全テーブルではない" other

    match parseOneOk "ANALYZE TABLE" with
    | Statement.Analyze(None, None) -> ()
    | other -> failActual "ANALYZE TABLE 全テーブルではない" other

    expectErrorKind ErrorKind.SyntaxError "SAMPLE 0" (parseStatement "ANALYZE t SAMPLE 0")
    expectErrorKind ErrorKind.SyntaxError "SAMPLE 欠落" (parseStatement "ANALYZE t SAMPLE")
    expectErrorKind ErrorKind.SyntaxError "全テーブル SAMPLE 0" (parseStatement "ANALYZE SAMPLE 0")
