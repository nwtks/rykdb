// ===========================================================================
// ParserDml.fsのテスト（INSERT / UPDATE / DELETE）
// ===========================================================================

module RykDb.ParserDmlTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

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
let ``Parser: DELETE ... USINGは明示エラー`` () =
    expectErrorKind ErrorKind.SyntaxError "DELETE USING" (parseStatement "DELETE FROM t USING u")
