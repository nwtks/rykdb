// ===========================================================================
// Parser.fs（文法・演算子優先順位・CPSの式構文規則・深さ無制限）
// ===========================================================================

module RykDb.ParserTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers


/// FROMの実テーブル参照（派生テーブルやFROMなしはNone）。
let private fromTable (sel: SelectStatement) =
    match sel.From with
    | Some(TableSource.Named r) -> Some r
    | _ -> None

/// 全ての文をパースする（1文でも複数文でも使う）。
let private parseStatementsOk (sql: string) =
    match Parser.parseStatements sql with
    | Ok statements -> statements
    | Error e -> failwithf "パースできません: %s" (DbError.toDisplayString e)

let private parseInsertOk (sql: string) : InsertStatement =
    expectVariant
        "INSERT"
        (function
        | Statement.Insert i -> Some i
        | _ -> None)
        sql

let private parseUpdateOk (sql: string) : UpdateStatement =
    expectVariant
        "UPDATE"
        (function
        | Statement.Update u -> Some u
        | _ -> None)
        sql

let private parseDeleteOk (sql: string) : DeleteStatement =
    expectVariant
        "DELETE"
        (function
        | Statement.Delete d -> Some d
        | _ -> None)
        sql

let private parseCreateTableOk (sql: string) : CreateTable =
    expectVariant
        "CREATE TABLE"
        (function
        | Statement.CreateTable c -> Some c
        | _ -> None)
        sql

let private parseCreateIndexOk (sql: string) : CreateIndex =
    expectVariant
        "CREATE INDEX"
        (function
        | Statement.CreateIndex c -> Some c
        | _ -> None)
        sql

let private parseDropTableOk (sql: string) : string * bool =
    expectVariant
        "DROP TABLE"
        (function
        | Statement.DropTable(n, ifEx) -> Some(n, ifEx)
        | _ -> None)
        sql

/// WHERE式の表示文字列（無いときは "(なし)"）。
let private whereTextOf (sql: string) : string =
    match (parseSelectOk sql).Where with
    | Some e -> Expr.toDisplayString e
    | None -> "(なし)"

/// 解析が通ることだけを確かめる（内容は見ない）。
let private parsesOk (sql: string) = ok (parseStatement sql) |> ignore

/// 同じWHEREを5回分けて、その表示がすべて一致すること（継続の再入性）。
let private repeatedWhere (sql: string) =
    [ 1..5 ] |> List.map (fun _ -> whereTextOf sql) |> List.distinct

/// 深さ上限は設けない。深い入力も構文エラーにならず、StackOverflowもしないことを確かめる。
let private assertDeepParse (name: string) (sql: string) =
    match parseStatement sql with
    | Ok _ -> ()
    | Error e -> Assert.Fail(sprintf "%s は解析できるはず: %s" name (DbError.toDisplayString e))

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

    expectErrorKind ErrorKind.SyntaxError "SHOW の未知の対象" (Parser.parseStatements "SHOW NOPE")
    expectErrorKind ErrorKind.SyntaxError "SHOW INDEXES の FROM 不足" (Parser.parseStatements "SHOW INDEXES t")

[<Fact>]
let ``Parser: ALTER COLUMNのSET / DROP DEFAULTとNOT NULLを受理する`` () =
    let action sql =
        match parseStatementsOk sql with
        | [ Statement.AlterTable a ] -> a.Action
        | other -> failwithf "ALTER TABLE ではありません: %A" other

    match action "ALTER TABLE t ALTER COLUMN v SET DEFAULT 7" with
    | AlterTableAction.SetDefault("v", e) -> Assert.Equal<string>("7", Expr.toDisplayString e)
    | other -> failActual "SET DEFAULT" other

    match action "ALTER TABLE t ALTER v DROP DEFAULT" with
    | AlterTableAction.DropDefault "v" -> ()
    | other -> failActual "DROP DEFAULT" other

    match action "ALTER TABLE t ALTER COLUMN v SET NOT NULL" with
    | AlterTableAction.SetNotNull "v" -> ()
    | other -> failActual "SET NOT NULL" other

    match action "ALTER TABLE t ALTER COLUMN v DROP NOT NULL" with
    | AlterTableAction.DropNotNull "v" -> ()
    | other -> failActual "DROP NOT NULL" other

    expectErrorKind ErrorKind.SyntaxError "SET の未知の対象" (Parser.parseStatements "ALTER TABLE t ALTER COLUMN v SET NOPE")

[<Fact>]
let ``Parser: ALTER TABLE / ALTER INDEXのRENAME TOを受理する`` () =
    match parseStatementsOk "ALTER TABLE t RENAME TO u" with
    | [ Statement.AlterTable a ] ->
        match a.Action with
        | AlterTableAction.RenameTable "u" -> ()
        | other -> failActual "RENAME TO" other
    | other -> failActual "ALTER TABLE" other

    match parseStatementsOk "ALTER INDEX ix RENAME TO iy" with
    | [ Statement.AlterIndex a ] ->
        Assert.Equal<string>("ix", a.Name)
        Assert.Equal<string>("iy", a.NewName)
    | other -> failActual "ALTER INDEX" other

    expectErrorKind ErrorKind.SyntaxError "ALTER INDEX の RENAME 不足" (Parser.parseStatements "ALTER INDEX ix TO iy")

[<Fact>]
let ``Parser: INSERT / UPDATE / DELETE`` () =
    let ins = parseInsertOk "INSERT INTO t (a, b) VALUES (1, 'x'), (2, 'y')"

    match ins.Source with
    | InsertSource.Values rows -> Assert.Equal(2, rows.Length)
    | other -> failActual "VALUES ではない" other

    Assert.Equal<string list option>(Some [ "a"; "b" ], ins.Columns)

    let ins2 = parseInsertOk "INSERT INTO t VALUES (1)"
    Assert.True ins2.Columns.IsNone

    let upd = parseUpdateOk "UPDATE t SET a = 1, b = 2 WHERE id = 3"
    Assert.Equal(2, upd.Assignments.Length)
    Assert.True upd.Where.IsSome

    let del = parseDeleteOk "DELETE FROM t WHERE id = 1"
    Assert.True del.Where.IsSome

[<Fact>]
let ``Parser: INSERT ... SELECT`` () =
    let ins = parseInsertOk "INSERT INTO t (a, b) SELECT x, y FROM u WHERE x > 0"
    Assert.Equal<string list option>(Some [ "a"; "b" ], ins.Columns)

    match ins.Source with
    | InsertSource.Select sel ->
        Assert.Equal(2, sel.Items.Length)
        Assert.True sel.Where.IsSome
    | other -> failActual "SELECT ではない" other

    // 列リストなし・ORDER BY / LIMIT付き
    let ins2 = parseInsertOk "INSERT INTO t SELECT * FROM u ORDER BY x LIMIT 2"
    Assert.True ins2.Columns.IsNone

    match ins2.Source with
    | InsertSource.Select sel ->
        Assert.Equal(1, sel.OrderBy.Length)
        Assert.True sel.Limit.IsSome
    | other -> failActual "SELECT ではない" other

[<Fact>]
let ``Parser: DMLのテーブル別名は明示エラー`` () =
    // 別名は列解決に使われないため、受理して黙って無視するのをやめた
    expectErrorKind ErrorKind.SyntaxError "UPDATE の別名" (parseStatement "UPDATE t AS x SET a = 1")
    expectErrorKind ErrorKind.SyntaxError "DELETE の別名" (parseStatement "DELETE FROM t AS x")
    expectErrorKind ErrorKind.SyntaxError "INSERT の別名" (parseStatement "INSERT INTO t AS x VALUES (1)")

[<Fact>]
let ``Parser: CREATE TABLE / INDEX / DROP`` () =
    let ct =
        parseCreateTableOk
            "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL, age INTEGER DEFAULT 0, UNIQUE(name, age))"

    Assert.Equal("users", ct.Name)
    Assert.Equal(3, ct.Columns.Length)
    Assert.Equal<DataType>(DataType.Integer, ct.Columns.[0].DataType)
    Assert.True(ct.Columns.[0].Constraint.PrimaryKey)
    Assert.True(ct.Columns.[1].Constraint.NotNull)
    Assert.True(ct.Columns.[2].Constraint.Default.IsSome)
    Assert.Equal(1, ct.Constraints.Length)

    let ci = parseCreateIndexOk "CREATE UNIQUE INDEX idx ON users (name)"
    Assert.Equal("idx", ci.Name)
    Assert.Equal("users", ci.Table)
    Assert.Equal<string list>([ "name" ], ci.Columns)
    Assert.True ci.Unique

    let n, ifEx = parseDropTableOk "DROP TABLE IF EXISTS users"
    Assert.Equal("users", n)
    Assert.True ifEx

[<Fact>]
let ``Parser: CREATE INDEX IF NOT EXISTS`` () =
    match parseOneOk "CREATE INDEX IF NOT EXISTS ix ON t (a)" with
    | Statement.CreateIndex ci ->
        Assert.True ci.IfNotExists
        Assert.Equal<string>("ix", ci.Name)
    | other -> failActual "CREATE INDEX ではない" other

[<Fact>]
let ``Parser: IF EXISTSとIF NOT EXISTSを取り違えない`` () =
    // CREATEはIF NOT EXISTS、DROPはIF EXISTSだけを受理する。
    // 逆の綴りを黙って受け入れると、DROP TABLE IF NOT EXISTSが削除を実行してしまう。
    expectErrorKind
        ErrorKind.SyntaxError
        "CREATE TABLE IF EXISTS はエラー"
        (parseStatement "CREATE TABLE IF EXISTS t (id INTEGER PRIMARY KEY)")

    expectErrorKind
        ErrorKind.SyntaxError
        "CREATE INDEX IF EXISTS はエラー"
        (parseStatement "CREATE INDEX IF EXISTS ix ON t (a)")

    expectErrorKind ErrorKind.SyntaxError "DROP TABLE IF NOT EXISTS はエラー" (parseStatement "DROP TABLE IF NOT EXISTS t")
    expectErrorKind ErrorKind.SyntaxError "DROP INDEX IF NOT EXISTS はエラー" (parseStatement "DROP INDEX IF NOT EXISTS ix")

    // 正しい綴りはフラグが立つ。
    match parseOneOk "CREATE TABLE IF NOT EXISTS t (id INTEGER PRIMARY KEY)" with
    | Statement.CreateTable ct -> Assert.True ct.IfNotExists
    | other -> failActual "CREATE TABLE ではない" other

    let n, ifEx = parseDropTableOk "DROP TABLE IF EXISTS users"
    Assert.Equal("users", n)
    Assert.True ifEx

[<Fact>]
let ``Parser: ALTER TABLE`` () =
    match parseOneOk "ALTER TABLE t ADD COLUMN z INTEGER DEFAULT 0" with
    | Statement.AlterTable a ->
        Assert.Equal("t", a.Table)

        match a.Action with
        | AlterTableAction.AddColumn c ->
            Assert.Equal("z", c.Name)
            Assert.Equal<DataType>(DataType.Integer, c.DataType)
            Assert.True c.Constraint.Default.IsSome
        | other -> failActual "ADD COLUMN ではない" other
    | other -> failActual "ALTER TABLE ではない" other

    // COLUMNは省略できる
    match parseOneOk "ALTER TABLE t ADD z INTEGER" with
    | Statement.AlterTable {
                               Action = AlterTableAction.AddColumn c
                           } -> Assert.Equal("z", c.Name)
    | other -> failActual "ADD ではない" other

    match parseOneOk "ALTER TABLE t DROP COLUMN z" with
    | Statement.AlterTable {
                               Action = AlterTableAction.DropColumn z
                           } -> Assert.Equal("z", z)
    | other -> failActual "DROP COLUMN ではない" other

    match parseOneOk "ALTER TABLE t DROP z" with
    | Statement.AlterTable {
                               Action = AlterTableAction.DropColumn z
                           } -> Assert.Equal("z", z)
    | other -> failActual "DROP ではない" other

    match parseOneOk "ALTER TABLE t RENAME COLUMN a TO b" with
    | Statement.AlterTable {
                               Action = AlterTableAction.RenameColumn(a, b)
                           } ->
        Assert.Equal("a", a)
        Assert.Equal("b", b)
    | other -> failActual "RENAME COLUMN ではない" other

    match parseOneOk "ALTER TABLE t RENAME a TO b" with
    | Statement.AlterTable {
                               Action = AlterTableAction.RenameColumn(a, b)
                           } ->
        Assert.Equal("a", a)
        Assert.Equal("b", b)
    | other -> failActual "RENAME ではない" other

    match parseOneOk "ALTER TABLE t RENAME TO u" with
    | Statement.AlterTable {
                               Action = AlterTableAction.RenameTable "u"
                           } -> ()
    | other -> failActual "RENAME TO" other

    // 未対応の操作は黙って無視せずSyntaxError
    expectErrorKind ErrorKind.SyntaxError "型変更" (parseStatement "ALTER TABLE t ALTER COLUMN a TYPE INTEGER")
    expectErrorKind ErrorKind.SyntaxError "TO 忘れ" (parseStatement "ALTER TABLE t RENAME COLUMN a b")
    expectErrorKind ErrorKind.SyntaxError "操作なし" (parseStatement "ALTER TABLE t")

[<Fact>]
let ``Parser: 複数文`` () =
    match ok (Parser.parseStatements "CREATE TABLE t (a INTEGER); INSERT INTO t VALUES (1);") with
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

    Assert.Equal<int>(2, (ok (Parser.parseStatements "SELECT a FROM t; SELECT a FROM t")).Length)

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
let ``Parser: 型引数を読める`` () =
    let ct =
        parseCreateTableOk
            "CREATE TABLE t (id INTEGER PRIMARY KEY, price DECIMAL(10, 2), rate DECIMAL(5), note DECIMAL(nope))"

    Assert.Equal<(string * int) list>([ "n", 10; "n", 2 ], ct.Columns.[1].TypeArguments)
    Assert.Equal<(string * int) list>([ ("n", 5) ], ct.Columns.[2].TypeArguments)
    // 整数リテラルでない引数は落とす
    Assert.Empty(ct.Columns.[3].TypeArguments)

[<Fact>]
let ``Parser: 引用した識別子`` () =
    let ct =
        parseCreateTableOk "CREATE TABLE \"my tbl\" (\"id\" INTEGER PRIMARY KEY, \"va lue\" TEXT)"

    Assert.Equal("my tbl", ct.Name)
    Assert.Equal<string array>([| "id"; "va lue" |], ct.Columns |> List.map _.Name |> List.toArray)

    let sel = parseSelectOk "SELECT \"p\".*, \"p\".\"id\" FROM people AS \"p\""
    Assert.Equal(Some "p", fromTable sel |> Option.bind (fun t -> t.Alias))

    match sel.Items.[0].Expression with
    | Expr.QualifiedStar q -> Assert.Equal("p", q)
    | other -> failActual "QualifiedStar ではない" other

[<Fact>]
let ``Parser: NULL.* をQualifiedStarにしない`` () =
    // 修飾子にできるのは識別子だけ。
    expectErrorKind ErrorKind.SyntaxError "NULL.*" (parseStatement "SELECT NULL.* FROM t")

[<Fact>]
let ``Parser: 型名は識別子にも使える`` () =
    // 型名は予約語ではなくIdentとして字句解析されるので、識別子の位置でそのまま使える
    let ct =
        parseCreateTableOk "CREATE TABLE t (id INTEGER PRIMARY KEY, text TEXT, integer INTEGER)"

    Assert.Equal<string array>([| "id"; "text"; "integer" |], ct.Columns |> List.map _.Name |> List.toArray)
    Assert.Equal<DataType>(DataType.Text, ct.Columns.[1].DataType)

[<Fact>]
let ``Parser: 列制約の諸形`` () =
    let ct =
        parseCreateTableOk
            "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE, nick NOT NULL, v DEFAULT 1, u PRIMARY KEY)"

    Assert.True(ct.Columns.[1].Constraint.Unique)
    Assert.True(ct.Columns.[2].Constraint.NotNull)
    // 型を書かない列はTEXT（制約だけの定義）
    Assert.Equal<DataType>(DataType.Text, ct.Columns.[2].DataType)
    Assert.True(ct.Columns.[3].Constraint.Default.IsSome)
    Assert.Equal<DataType>(DataType.Text, ct.Columns.[3].DataType)
    Assert.True(ct.Columns.[4].Constraint.PrimaryKey)

[<Fact>]
let ``Parser: テーブル制約の主キー`` () =
    let ct =
        parseCreateTableOk "CREATE TABLE t (a INTEGER, b INTEGER, PRIMARY KEY (a, b))"

    match ct.Constraints with
    | [ TableConstraint.PrimaryKeyColumns cols ] -> Assert.Equal<string list>([ "a"; "b" ], cols)
    | other -> failActual "テーブル制約が違う" other

[<Fact>]
let ``Parser: 列レベルのREFERENCES`` () =
    let ct =
        parseCreateTableOk "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p (id))"

    match ct.Columns.[1].Constraint.References with
    | Some r ->
        Assert.Equal("p", r.ParentTable)
        Assert.Equal<string list option>(Some [ "id" ], r.ParentColumns)
    | None -> Assert.Fail "REFERENCES が読まれていません"

[<Fact>]
let ``Parser: テーブルレベルのFOREIGN KEY`` () =
    let ct =
        parseCreateTableOk
            "CREATE TABLE c (id INTEGER PRIMARY KEY, x INTEGER, y INTEGER, FOREIGN KEY (x, y) REFERENCES p)"

    match ct.Constraints with
    | [ TableConstraint.ForeignKey(cols, r) ] ->
        Assert.Equal<string list>([ "x"; "y" ], cols)
        Assert.Equal("p", r.ParentTable)
        Assert.Equal<string list option>(None, r.ParentColumns)
    | other -> failActual "テーブル制約が違う" other

[<Fact>]
let ``Parser: 参照アクション・MATCH・名前付き制約は未対応`` () =
    expectErrorKind
        ErrorKind.SyntaxError
        "ON DELETE を受理しました"
        (parseStatement "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p (id) ON DELETE CASCADE)")

    expectErrorKind
        ErrorKind.SyntaxError
        "MATCH を受理しました"
        (parseStatement "CREATE TABLE c (id INTEGER PRIMARY KEY, x INTEGER, FOREIGN KEY (x) REFERENCES p MATCH FULL)")

    expectErrorKind
        ErrorKind.SyntaxError
        "CONSTRAINT を受理しました"
        (parseStatement "CREATE TABLE c (id INTEGER PRIMARY KEY, CONSTRAINT fk FOREIGN KEY (id) REFERENCES p (id))")

[<Fact>]
let ``Parser: DROP INDEX`` () =
    match parseOneOk "DROP INDEX IF EXISTS ix_g" with
    | Statement.DropIndex(n, ifEx) ->
        Assert.Equal("ix_g", n)
        Assert.True(ifEx)
    | other -> failActual "DROP INDEX ではない" other

[<Fact>]
let ``Parser: リテラルと引用識別子を式として読める`` () =
    // REAL / NULL / TRUE / FALSEのリテラル
    parsesOk "SELECT * FROM t WHERE a > 1.5 AND b = NULL AND c = TRUE AND d = FALSE"
    // 式の中の引用識別子
    parsesOk "SELECT * FROM t WHERE \"a\" > 1"
    // 式の中のスター（検証は後段）
    parsesOk "SELECT * FROM t WHERE *"

[<Fact>]
let ``Parser: 別名と並び替え・グループ化の複数指定`` () =
    // ASなしの別名
    let sel = parseSelectOk "SELECT * FROM t x"

    Assert.Equal(Some "x", fromTable sel |> Option.bind (fun t -> t.Alias))

    // ASなしの引用した別名
    let sel2 = parseSelectOk "SELECT * FROM t \"x\""
    Assert.Equal(Some "x", fromTable sel2 |> Option.bind (fun t -> t.Alias))

    // GROUP BY / ORDER BYのカンマ区切り
    let sel3 = parseSelectOk "SELECT a, COUNT(*) FROM t GROUP BY a, b ORDER BY a, b"
    Assert.Equal<int>(2, sel3.GroupBy.Length)
    Assert.Equal<int>(2, sel3.OrderBy.Length)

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
let ``Parser: UNION / INTERSECT / EXCEPTは集合演算としてパースされる`` () =
    let kindsOf (sql: string) =
        (parseSelectOk sql).SetOperations |> List.map _.Kind

    Assert.Equal<SetOperationKind list>([ SetOperationKind.Union ], kindsOf "SELECT a FROM t UNION SELECT a FROM t")

    Assert.Equal<SetOperationKind list>(
        [ SetOperationKind.Intersect ],
        kindsOf "SELECT a FROM t INTERSECT SELECT a FROM t"
    )

    Assert.Equal<SetOperationKind list>([ SetOperationKind.Except ], kindsOf "SELECT a FROM t EXCEPT SELECT a FROM t")

    // ASTは出現順に並ぶ（優先順位は計画時に解釈する）
    Assert.Equal<SetOperationKind list>(
        [ SetOperationKind.Intersect; SetOperationKind.Union; SetOperationKind.Except ],
        kindsOf "SELECT a FROM t INTERSECT SELECT b FROM u UNION SELECT c FROM v EXCEPT SELECT d FROM w"
    )

    // WHEREの後に来ても集合演算として読む
    Assert.Equal<SetOperationKind list>(
        [ SetOperationKind.Union ],
        kindsOf "SELECT a FROM t WHERE a = 1 UNION SELECT a FROM t"
    )

    // ALLを受け付けるのはUNIONだけ
    Assert.Equal<SetOperationKind list>(
        [ SetOperationKind.UnionAll ],
        kindsOf "SELECT a FROM t UNION ALL SELECT a FROM t"
    )

    expectErrorKind
        ErrorKind.SyntaxError
        "INTERSECT ALL"
        (parseStatement "SELECT a FROM t INTERSECT ALL SELECT a FROM t")

    expectErrorKind ErrorKind.SyntaxError "EXCEPT ALL" (parseStatement "SELECT a FROM t EXCEPT ALL SELECT a FROM t")

    // ORDER BY / LIMITは複合文全体に掛かるので、集合演算より後ろにしか書けない
    expectErrorKind
        ErrorKind.SyntaxError
        "ORDER BY の後の UNION ALL"
        (parseStatement "SELECT a FROM t ORDER BY a UNION ALL SELECT a FROM t")

    expectErrorKind
        ErrorKind.SyntaxError
        "LIMIT の後の UNION ALL"
        (parseStatement "SELECT a FROM t LIMIT 1 UNION ALL SELECT a FROM t")

[<Fact>]
let ``Parser: UNION ALLは集合演算としてパースされる`` () =
    // 枝が1つ。末尾のORDER BY / LIMIT / OFFSETは複合文全体に付く。
    let sel =
        parseSelectOk "SELECT a FROM t UNION ALL SELECT b FROM u ORDER BY 1 DESC LIMIT 3 OFFSET 1"

    Assert.Equal<int>(1, sel.SetOperations.Length)

    let branch = sel.SetOperations.Head
    Assert.Equal(SetOperationKind.UnionAll, branch.Kind)
    Assert.Equal<int>(1, branch.Statement.Items.Length)
    Assert.True branch.Statement.OrderBy.IsEmpty
    Assert.True branch.Statement.Limit.IsNone
    Assert.Equal<int>(1, sel.OrderBy.Length)
    Assert.Equal(SortDirection.Descending, sel.OrderBy.Head.Direction)
    Assert.True sel.Limit.IsSome
    Assert.True sel.Offset.IsSome

    // 3つ以上も連結できる
    let chained = parseSelectOk "SELECT 1 UNION ALL SELECT 2 UNION ALL SELECT 3"
    Assert.Equal<int>(2, chained.SetOperations.Length)

    Assert.Equal<SetOperationKind list>(
        [ SetOperationKind.UnionAll; SetOperationKind.UnionAll ],
        chained.SetOperations |> List.map _.Kind
    )

[<Fact>]
let ``Parser: 列別名が集合演算を飲み込まない`` () =
    // `UNION` は別名ではなく集合演算として読む。
    let united = parseSelectOk "SELECT 1 UNION SELECT 2"
    Assert.Equal(SetOperationKind.Union, united.SetOperations.Head.Kind)

    // UNION ALLは集合演算としてパースされ、2つ目のSELECTが別の文にならない
    let sel = parseSelectOk "SELECT 1 UNION ALL SELECT 2"
    Assert.Equal<int>(1, sel.SetOperations.Length)
    Assert.Equal<int>(1, sel.SetOperations.Head.Statement.Items.Length)

    // ASを付ければ別名として使える
    let aliased = parseSelectOk "SELECT a AS union FROM t"
    Assert.Equal<string option>(Some "union", aliased.Items.[0].Alias)

[<Fact>]
let ``Parser: 未対応のJOINは明示エラー`` () =
    expectErrorKind ErrorKind.SyntaxError "RIGHT JOIN" (parseStatement "SELECT * FROM t RIGHT JOIN u ON t.id = u.id")

    // 明示ASの別名が付いていても、後ろのRIGHT JOINは別名として飲み込まない
    expectErrorKind
        ErrorKind.SyntaxError
        "AS 別名の後の RIGHT JOIN"
        (parseStatement "SELECT * FROM t AS x RIGHT JOIN u ON x.id = u.id")

    expectErrorKind ErrorKind.SyntaxError "FULL JOIN" (parseStatement "SELECT * FROM t FULL JOIN u ON t.id = u.id")
    expectErrorKind ErrorKind.SyntaxError "NATURAL JOIN" (parseStatement "SELECT * FROM t NATURAL JOIN u")
    expectErrorKind ErrorKind.SyntaxError "USING" (parseStatement "SELECT * FROM t JOIN u USING (id)")

    expectErrorKind
        ErrorKind.SyntaxError
        "LATERAL JOIN"
        (parseStatement "SELECT * FROM t JOIN LATERAL (SELECT 1) AS x ON 1 = 1")

    expectErrorKind ErrorKind.SyntaxError "FROM の LATERAL" (parseStatement "SELECT * FROM LATERAL (SELECT 1) AS x")
    expectErrorKind ErrorKind.SyntaxError "カンマ結合" (parseStatement "SELECT * FROM t, u")
    expectErrorKind ErrorKind.SyntaxError "JOIN の後のカンマ" (parseStatement "SELECT * FROM t JOIN u ON 1 = 1, v")

[<Fact>]
let ``Parser: JOINの種類だけでJOINが無い入力はエラー`` () =
    // JOINの種類を読んだら、続くJOIN本体まで要求する。
    expectErrorKind ErrorKind.SyntaxError "FROM の後の LEFT" (parseStatement "SELECT * FROM t LEFT")
    expectErrorKind ErrorKind.SyntaxError "FROM の後の INNER" (parseStatement "SELECT * FROM t INNER")
    expectErrorKind ErrorKind.SyntaxError "FROM の後の LEFT OUTER" (parseStatement "SELECT * FROM t LEFT OUTER")
    expectErrorKind ErrorKind.SyntaxError "FROM の後の CROSS" (parseStatement "SELECT * FROM t CROSS")
    expectErrorKind ErrorKind.SyntaxError "LEFT の後の WHERE" (parseStatement "SELECT * FROM t LEFT WHERE 1 = 1")
    expectErrorKind ErrorKind.SyntaxError "INNER の後の ORDER BY" (parseStatement "SELECT * FROM t INNER ORDER BY 1")

    expectErrorKind
        ErrorKind.SyntaxError
        "既存 JOIN の後の LEFT"
        (parseStatement "SELECT * FROM t JOIN u ON 1 = 1 LEFT WHERE 1 = 1")


[<Fact>]
let ``Parser: CROSS JOIN`` () =
    let sel = parseSelectOk "SELECT * FROM a CROSS JOIN b CROSS JOIN c"
    Assert.Equal<int>(2, sel.Joins.Length)
    Assert.Equal<JoinKind>(JoinKind.Cross, sel.Joins.[0].Kind)
    Assert.Equal<JoinKind>(JoinKind.Cross, sel.Joins.[1].Kind)

    // CROSS JOINはONを取らない（INNER JOIN ... ON TRUEと同じ意味）。
    match sel.Joins.[0].On with
    | Expr.Literal(Literal.Bool true) -> ()
    | other -> failActual "CROSS JOIN の ON が TRUE ではない" other

    // CROSS JOINにON / USINGは書けない。
    expectErrorKind
        ErrorKind.SyntaxError
        "CROSS JOIN の ON"
        (parseStatement "SELECT * FROM a CROSS JOIN b ON a.id = b.id")

    expectErrorKind
        ErrorKind.SyntaxError
        "CROSS JOIN の USING"
        (parseStatement "SELECT * FROM a CROSS JOIN b USING (id)")

    // CROSSは裸の別名にできない（ASを付ければ別名にできる）。
    expectErrorKind ErrorKind.SyntaxError "裸の CROSS 別名" (parseStatement "SELECT a FROM t cross")
    parseOneOk "SELECT a FROM t AS cross" |> ignore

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
let ``Parser: DELETE ... USINGは明示エラー`` () =
    expectErrorKind ErrorKind.SyntaxError "DELETE USING" (parseStatement "DELETE FROM t USING u")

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

    Assert.Equal(n, (ok (Parser.parseStatements sql)).Length)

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
