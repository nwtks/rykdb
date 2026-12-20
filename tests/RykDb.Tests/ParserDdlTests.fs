// ===========================================================================
// ParserDdl.fsのテスト（CREATE / DROP / ALTER）
// ===========================================================================

module RykDb.ParserDdlTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 全ての文をパースする（1文でも複数文でも使う）。
let private parseStatementsOk (sql: string) =
    match Parser.parseStatementsWith [||] sql with
    | Ok statements -> statements
    | Error e -> failwithf "パースできません: %s" (DbError.toDisplayString e)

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
let ``Parser: 参照アクションを読み、MATCH・DEFERRABLE・非CHECKの名前付き制約は拒否する`` () =
    let ct =
        parseCreateTableOk
            "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p (id) ON DELETE CASCADE ON UPDATE SET NULL)"

    match ct.Columns.[1].Constraint.References with
    | Some r ->
        Assert.Equal(ReferentialAction.Cascade, r.OnDelete)
        Assert.Equal(ReferentialAction.SetNull, r.OnUpdate)
    | None -> failActual "REFERENCES がない" None

    let ct2 =
        parseCreateTableOk
            "CREATE TABLE c (id INTEGER PRIMARY KEY, x INTEGER, FOREIGN KEY (x) REFERENCES p ON DELETE RESTRICT ON UPDATE NO ACTION)"

    match
        ct2.Constraints
        |> List.tryFind (function
            | TableConstraint.ForeignKey _ -> true
            | _ -> false)
    with
    | Some(TableConstraint.ForeignKey(_, r)) ->
        Assert.Equal(ReferentialAction.Restrict, r.OnDelete)
        Assert.Equal(ReferentialAction.NoAction, r.OnUpdate)
    | _ -> failActual "FOREIGN KEY 制約がない" ct2.Constraints

    expectErrorKind
        ErrorKind.SyntaxError
        "MATCH を受理しました"
        (parseStatement "CREATE TABLE c (id INTEGER PRIMARY KEY, x INTEGER, FOREIGN KEY (x) REFERENCES p MATCH FULL)")

    expectErrorKind
        ErrorKind.SyntaxError
        "DEFERRABLE を受理しました"
        (parseStatement "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p (id) DEFERRABLE)")

    expectErrorKind
        ErrorKind.SyntaxError
        "SET DEFAULT を受理しました"
        (parseStatement "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p (id) ON DELETE SET DEFAULT)")

    expectErrorKind
        ErrorKind.SyntaxError
        "CONSTRAINT を受理しました"
        (parseStatement "CREATE TABLE c (id INTEGER PRIMARY KEY, CONSTRAINT fk FOREIGN KEY (id) REFERENCES p (id))")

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
let ``Parser: DROP INDEX`` () =
    match parseOneOk "DROP INDEX IF EXISTS ix_g" with
    | Statement.DropIndex(n, ifEx) ->
        Assert.Equal("ix_g", n)
        Assert.True(ifEx)
    | other -> failActual "DROP INDEX ではない" other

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

    expectErrorKind
        ErrorKind.SyntaxError
        "SET の未知の対象"
        (Parser.parseStatementsWith [||] "ALTER TABLE t ALTER COLUMN v SET NOPE")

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

    expectErrorKind
        ErrorKind.SyntaxError
        "ALTER INDEX の RENAME 不足"
        (Parser.parseStatementsWith [||] "ALTER INDEX ix TO iy")
