// ===========================================================================
// ParserExpr.fs（文法・演算子優先順位・CPSの式構文規則・深さ無制限）
// ===========================================================================

module RykDb.ParserExprTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// FROMの実テーブル参照（派生テーブルやFROMなしはNone）。
let private fromTable (sel: SelectStatement) =
    match sel.From with
    | Some(TableSource.Named r) -> Some r
    | _ -> None

let private parseUpdateOk (sql: string) : UpdateStatement =
    expectVariant
        "UPDATE"
        (function
        | Statement.Update u -> Some u
        | _ -> None)
        sql

let private parseCreateTableOk (sql: string) : CreateTable =
    expectVariant
        "CREATE TABLE"
        (function
        | Statement.CreateTable c -> Some c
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
let ``Parser: 演算子優先順位`` () =
    // * が + より優先される（(a + (b * c)) = 1になるはず。a + (b * (c = 1)) ではない）
    match whereOf "SELECT * FROM t WHERE a + b * c = 1" with
    | Expr.Binary(BinaryOp.Eq, _, _) -> ()
    | other -> Assert.Fail(sprintf "想定外の式: %s" (Expr.toDisplayString other))

    // ANDがORより優先される
    match whereOf "SELECT * FROM t WHERE a = 1 OR b = 2 AND c = 3" with
    | Expr.Binary(BinaryOp.Or, _, right) ->
        match right with
        | Expr.Binary(BinaryOp.And, _, _) -> ()
        | other -> Assert.Fail(sprintf "OR の右が AND でない: %s" (Expr.toDisplayString other))
    | other -> Assert.Fail(sprintf "OR ではない: %s" (Expr.toDisplayString other))

[<Fact>]
let ``Parser: BETWEENは後続のANDを飲み込まない`` () =
    match whereOf "SELECT * FROM t WHERE a BETWEEN 1 AND 10 AND b = 2" with
    | Expr.Binary(BinaryOp.And, Expr.Between _, _) -> ()
    | other -> Assert.Fail(sprintf "BETWEEN が正しく結合されていない: %s" (Expr.toDisplayString other))

[<Fact>]
let ``Parser: IS NULL / IN / LIKE / NOT`` () =
    match whereOf "SELECT * FROM t WHERE a IS NULL" with
    | Expr.IsNull(_, false) -> ()
    | other -> failActual "IS NULL ではない" other

    match whereOf "SELECT * FROM t WHERE a IS NOT NULL" with
    | Expr.IsNull(_, true) -> ()
    | other -> failActual "IS NOT NULL ではない" other

    match whereOf "SELECT * FROM t WHERE a IN (1, 2, 3)" with
    | Expr.InList(_, xs, false) -> Assert.Equal(3, xs.Length)
    | other -> failActual "IN ではない" other

    match whereOf "SELECT * FROM t WHERE a NOT IN (1)" with
    | Expr.InList(_, _, true) -> ()
    | other -> failActual "NOT IN ではない" other

    match whereOf "SELECT * FROM t WHERE a LIKE 'x%'" with
    | Expr.Like(_, _, false, None) -> ()
    | other -> failActual "LIKE ではない" other

    match whereOf "SELECT * FROM t WHERE NOT a = 1" with
    | Expr.Unary(UnaryOp.Not, _) -> ()
    | other -> failActual "NOT ではない" other

[<Fact>]
let ``Parser: IS TRUE / FALSE / UNKNOWNとLIKE ESCAPE`` () =
    match whereOf "SELECT * FROM t WHERE a IS TRUE" with
    | Expr.IsTruth(_, TruthValue.True, false) -> ()
    | other -> failActual "IS TRUE ではない" other

    match whereOf "SELECT * FROM t WHERE a IS NOT FALSE" with
    | Expr.IsTruth(_, TruthValue.False, true) -> ()
    | other -> failActual "IS NOT FALSE ではない" other

    match whereOf "SELECT * FROM t WHERE a IS UNKNOWN" with
    | Expr.IsTruth(_, TruthValue.Unknown, false) -> ()
    | other -> failActual "IS UNKNOWN ではない" other

    match whereOf "SELECT * FROM t WHERE a IS NOT UNKNOWN" with
    | Expr.IsTruth(_, TruthValue.Unknown, true) -> ()
    | other -> failActual "IS NOT UNKNOWN ではない" other

    match whereOf "SELECT * FROM t WHERE a LIKE 'x!%' ESCAPE '!'" with
    | Expr.Like(_, _, false, Some _) -> ()
    | other -> failActual "LIKE ESCAPE ではない" other

    match whereOf "SELECT * FROM t WHERE a NOT LIKE 'x!_' ESCAPE '!'" with
    | Expr.Like(_, _, true, Some _) -> ()
    | other -> failActual "NOT LIKE ESCAPE ではない" other

[<Fact>]
let ``Parser: CASEと関数`` () =
    match (parseSelectOk "SELECT CASE WHEN a = 1 THEN 'one' ELSE 'other' END FROM t").Items.[0].Expression with
    | Expr.Case(_, Some _) -> ()
    | other -> failActual "CASE ではない" other

    let sel = parseSelectOk "SELECT UPPER(name), LENGTH(name), COALESCE(a, b, 0) FROM t"
    Assert.Equal(3, sel.Items.Length)

    let sel2 =
        parseSelectOk "SELECT COUNT(DISTINCT a), SUM(b), AVG(c), MIN(d), MAX(e) FROM t"

    Assert.True(sel2.Items.[0].Expression |> Expr.isAggregate)
    Assert.True(sel2.Items.[1].Expression |> Expr.isAggregate)

[<Fact>]
let ``Parser: CASTとDEFAULT`` () =
    match (parseSelectOk "SELECT CAST(a AS INTEGER) FROM t").Items with
    | [ {
            Expression = Expr.Cast(_, DataType.Integer)
        } ] -> ()
    | other -> failActual "CAST ではない" other

    match parseOneOk "INSERT INTO t DEFAULT VALUES" with
    | Statement.Insert ins ->
        match ins.Source with
        | InsertSource.Values [ [] ] -> ()
        | other -> failActual "DEFAULT VALUES ではない" other
    | other -> failActual "INSERT ではない" other

    match parseOneOk "INSERT INTO t VALUES (1, DEFAULT)" with
    | Statement.Insert ins ->
        match ins.Source with
        | InsertSource.Values [ [ _; Expr.Default ] ] -> ()
        | other -> failActual "DEFAULT ではない" other
    | other -> failActual "INSERT ではない" other

[<Fact>]
let ``Parser: 集約関数のDISTINCT`` () =
    let item (sql: string) =
        match (parseSelectOk sql).Items with
        | [ it ] -> it.Expression
        | other -> failwithf "項目数が違う: %A" other

    match item "SELECT SUM(DISTINCT a) FROM t" with
    | Expr.AggCall(AggFunc.Sum, true, _) -> ()
    | other -> failActual "SUM DISTINCT ではない" other

    match item "SELECT AVG(DISTINCT a) FROM t" with
    | Expr.AggCall(AggFunc.Avg, true, _) -> ()
    | other -> failActual "AVG DISTINCT ではない" other

    match item "SELECT MIN(DISTINCT a) FROM t" with
    | Expr.AggCall(AggFunc.Min, true, _) -> ()
    | other -> failActual "MIN DISTINCT ではない" other

    match item "SELECT MAX(DISTINCT a) FROM t" with
    | Expr.AggCall(AggFunc.Max, true, _) -> ()
    | other -> failActual "MAX DISTINCT ではない" other

[<Fact>]
let ``Parser: リテラルとコメント`` () =
    // ブロックコメントと -- コメント
    match whereOf "SELECT * FROM t /* comment */ WHERE a = 1 -- trailing" with
    | Expr.Binary(BinaryOp.Eq, _, _) -> ()
    | other -> Assert.Fail(sprintf "コメント処理が誤り: %s" (Expr.toDisplayString other))

    // '' によるエスケープ
    match whereOf "SELECT * FROM t WHERE a = 'it''s'" with
    | Expr.Binary(BinaryOp.Eq, _, Expr.Literal(Literal.String s)) -> Assert.Equal("it's", s)
    | other -> Assert.Fail(sprintf "文字列エスケープが誤り: %s" (Expr.toDisplayString other))

    // バイナリリテラル
    match whereOf "SELECT * FROM t WHERE a = X'00FF'" with
    | Expr.Binary(BinaryOp.Eq, _, Expr.Literal(Literal.Blob b)) -> Assert.Equal<byte[]>([| 0uy; 255uy |], b)
    | other -> Assert.Fail(sprintf "バイナリリテラルが誤り: %s" (Expr.toDisplayString other))

    // 負数
    match whereOf "SELECT * FROM t WHERE a = -1" with
    | Expr.Binary(BinaryOp.Eq, _, Expr.Unary(UnaryOp.Neg, _)) -> ()
    | other -> Assert.Fail(sprintf "負数が誤り: %s" (Expr.toDisplayString other))

[<Fact>]
let ``Parser: JOIN`` () =
    let sel =
        parseSelectOk "SELECT * FROM a INNER JOIN b ON a.id = b.id LEFT JOIN c ON c.id = a.id"

    Assert.Equal(2, sel.Joins.Length)
    Assert.Equal<JoinKind>(JoinKind.Inner, sel.Joins.[0].Kind)
    Assert.Equal<JoinKind>(JoinKind.Left, sel.Joins.[1].Kind)

[<Fact>]
let ``Parser: LEFT OUTER JOIN`` () =
    match parseOneOk "SELECT * FROM t LEFT OUTER JOIN u ON t.id = u.id" with
    | Statement.Select sel ->
        match sel.Joins with
        | [ j ] ->
            match j.Kind with
            | JoinKind.Left -> ()
            | _ -> Assert.Fail("LEFT JOIN ではない")
        | other -> failActual "JOIN の数が違う" other
    | other -> failActual "SELECT ではない" other

[<Fact>]
let ``Parser: SELECT各種`` () =
    let sel = parseSelectOk "SELECT * FROM users"

    Assert.Equal("users", fromTable sel |> Option.map (fun t -> t.Name) |> Option.defaultValue "")
    Assert.Equal(1, sel.Items.Length)
    Assert.Empty sel.Joins

    let sel2 =
        parseSelectOk
            "SELECT DISTINCT a, b AS bb, COUNT(*) FROM t WHERE a > 1 GROUP BY a HAVING COUNT(*) > 2 ORDER BY a DESC LIMIT 10 OFFSET 5"

    Assert.True sel2.Distinct
    Assert.Equal(3, sel2.Items.Length)
    Assert.Equal(1, sel2.GroupBy.Length)
    Assert.True sel2.Having.IsSome
    Assert.Equal(1, sel2.OrderBy.Length)
    Assert.Equal<SortDirection>(SortDirection.Descending, sel2.OrderBy.[0].Direction)
    Assert.True sel2.Limit.IsSome
    Assert.True sel2.Offset.IsSome

    // SELECT ALLは既定（重複を残す）の明示で、DISTINCTにはならない
    let selAll = parseSelectOk "SELECT ALL a FROM t"
    Assert.False selAll.Distinct
    Assert.Equal(1, selAll.Items.Length)

[<Fact>]
let ``Parser: 構文の診断（DISTINCT ALL・単純CASE・集約の引数・3部名）`` () =
    let expectMessage (fragment: string) (sql: string) =
        match parseStatement sql with
        | Ok _ -> Assert.Fail(sprintf "エラーにならないはず: %s" sql)
        | Error e -> Assert.Contains(fragment, DbError.toDisplayString e)

    // 重複の扱いが矛盾するので拒否する。
    expectMessage "DISTINCTとALLは同時に書けません" "SELECT DISTINCT ALL a FROM t"
    // 単純CASEは未対応。WHENを書いているのに「WHENが必要」という誤った案内にしない。
    expectMessage "単純CASE" "SELECT CASE a WHEN 1 THEN 'x' END FROM t"
    // 集約に2個以上渡したら、未知のスカラー関数ではなく引数個数のエラーにする。
    expectMessage "SUMの引数は1個です" "SELECT SUM(a, b) FROM t"
    expectMessage "COUNTの引数は1個です" "SELECT COUNT(DISTINCT a, b) FROM t"
    // 3部名は修飾を1段だけにする。
    expectMessage "3部名" "SELECT x.y.z FROM t AS x"

[<Fact>]
let ``Parser: サブクエリ（スカラー / IN / EXISTS）`` () =
    parseOneOk "SELECT (SELECT MAX(v) FROM t) FROM t" |> ignore
    parseOneOk "SELECT id FROM t WHERE id IN (SELECT id FROM t)" |> ignore
    parseOneOk "SELECT id FROM t WHERE id NOT IN (SELECT id FROM t)" |> ignore
    parseOneOk "SELECT id FROM t WHERE EXISTS (SELECT 1 FROM t)" |> ignore
    parseOneOk "SELECT id FROM t WHERE NOT EXISTS (SELECT 1 FROM t)" |> ignore
    parseOneOk "SELECT id FROM t WHERE id = (SELECT MAX(id) FROM t)" |> ignore

    parseOneOk "SELECT id FROM t WHERE id IN (SELECT id FROM t WHERE v > (SELECT MIN(v) FROM t))"
    |> ignore

    // 派生テーブル（FROMのサブクエリ）
    let derived = parseSelectOk "SELECT id FROM (SELECT id FROM t) x"

    match derived.From with
    | Some(TableSource.Derived(inner, alias)) ->
        Assert.Equal("x", alias)
        Assert.Equal<int>(1, inner.Items.Length)
    | other -> failActual "派生テーブルではない" other

    parseOneOk "SELECT id FROM (SELECT id FROM t) AS x JOIN u ON u.id = x.id"
    |> ignore

    parseOneOk "SELECT id FROM t JOIN (SELECT id FROM u) AS y ON y.id = t.id"
    |> ignore

    // 派生テーブルには別名が必要
    expectErrorKind ErrorKind.SyntaxError "派生テーブルの別名" (parseStatement "SELECT id FROM (SELECT id FROM t)")

    // 括弧の中にはSELECTだけを書ける
    expectErrorKind ErrorKind.SyntaxError "FROM の括弧" (parseStatement "SELECT id FROM (t)")

    // EXISTSの後ろには括弧付きのサブクエリが必要
    expectErrorKind ErrorKind.SyntaxError "EXISTS の引数" (parseStatement "SELECT id FROM t WHERE EXISTS id")

    // サブクエリでもFROMは省略できる（`EXISTS (SELECT 1)` は常に真）
    parseOneOk "SELECT id FROM t WHERE EXISTS (SELECT 1)" |> ignore

[<Fact>]
let ``Parser: FROMを省略したSELECT`` () =
    // FROMなし: From = None / Joinsは空
    let sel = parseSelectOk "SELECT 1"
    Assert.True sel.From.IsNone
    Assert.Empty sel.Joins
    Assert.Empty sel.GroupBy
    Assert.True sel.Where.IsNone

    // 式・別名・WHERE / ORDER BY / LIMITも書ける
    let sel2 =
        parseSelectOk "SELECT 1 + 2 AS x, 'a' WHERE 1 = 1 ORDER BY x LIMIT 1 OFFSET 0"

    Assert.True sel2.From.IsNone
    Assert.Equal<int>(2, sel2.Items.Length)
    Assert.True sel2.Where.IsSome
    Assert.Equal<int>(1, sel2.OrderBy.Length)

    // サブクエリのASTでもFrom = Noneになる
    let exists =
        match parseSelectOk "SELECT id FROM t WHERE EXISTS (SELECT 1)" with
        | {
              Where = Some(Expr.Exists { From = None })
          } -> true
        | _ -> false

    Assert.True exists

    // JOINにはFROMが必要
    expectErrorKind ErrorKind.SyntaxError "FROM なしの JOIN" (parseStatement "SELECT 1 JOIN t ON 1 = 1")
    expectErrorKind ErrorKind.SyntaxError "FROM なしの INNER JOIN" (parseStatement "SELECT 1 INNER JOIN t ON 1 = 1")
    expectErrorKind ErrorKind.SyntaxError "FROM なしの LEFT JOIN" (parseStatement "SELECT 1 LEFT JOIN t ON 1 = 1")

[<Fact>]
let ``Parser: サブクエリのAST形`` () =
    match parseOneOk "SELECT id FROM t WHERE id IN (SELECT id FROM t)" with
    | Statement.Select {
                           Where = Some(Expr.InSubquery(Expr.Name "id", _, false))
                       } -> ()
    | _ -> Assert.Fail "InSubquery ではありません"

    match parseOneOk "SELECT (SELECT MAX(v) FROM t) FROM t" with
    | Statement.Select {
                           Items = [ { Expression = Expr.Subquery _ } ]
                       } -> ()
    | _ -> Assert.Fail "スカラーサブクエリではありません"

    match parseOneOk "SELECT id FROM t WHERE EXISTS (SELECT 1 FROM t)" with
    | Statement.Select { Where = Some(Expr.Exists _) } -> ()
    | _ -> Assert.Fail "EXISTS ではありません"

    match parseOneOk "SELECT id FROM t WHERE EXISTS (SELECT 1 FROM t)" with
    | Statement.Select { Where = Some(Expr.Exists _) } -> ()
    | _ -> Assert.Fail "EXISTS ではありません"

[<Fact>]
let ``式: 述語は1つの式に1回だけ`` () =
    // 比較・述語は非結合。連続して書いたら括弧を要求する。
    expectErrorKind ErrorKind.SyntaxError "= の連続" (parseStatement "SELECT * FROM t WHERE a = b = c")
    expectErrorKind ErrorKind.SyntaxError "IS NULL の後の =" (parseStatement "SELECT * FROM t WHERE a IS NULL = 1")
    expectErrorKind ErrorKind.SyntaxError "BETWEEN の後の =" (parseStatement "SELECT * FROM t WHERE a BETWEEN 1 AND 2 = 3")
    expectErrorKind ErrorKind.SyntaxError "述語の後の *" (parseStatement "SELECT * FROM t WHERE a IS NULL * 2")
    // 括弧で囲めば述語の結果を比較できる
    parsesOk "SELECT * FROM t WHERE (a = b) = c"

[<Fact>]
let ``式: NOTは述語の前置に置けない`` () =
    // 比較の右辺は加算以上なので、前置NOT（結合強度30）は入れない
    expectErrorKind ErrorKind.SyntaxError "= の右の NOT" (parseStatement "SELECT * FROM t WHERE a = NOT b")
    expectErrorKind ErrorKind.SyntaxError "NOT の後の比較" (parseStatement "SELECT * FROM t WHERE a NOT = 1")

[<Fact>]
let ``式: 不正な修飾子はその場でエラー`` () =
    // 識別子以外の後ろの `.` は修飾子として認めない
    expectErrorKind ErrorKind.SyntaxError "式の後ろの ." (parseStatement "SELECT (a + b) . c FROM t")
    // 正しい修飾子はそのまま
    parsesOk "SELECT a.b, a + b.c FROM t WHERE a.b = 1"

[<Theory>]
// CPS化した各経路をなぞる。継続の戻り値の型が多様（Expr / (Expr*Expr) list /
// Expr option）なので取り違えの検証も兼ねる。期待値はExpr.toDisplayStringの出力。
[<InlineData("1 + 2 * 3", "(1 + (2 * 3))")>]
[<InlineData("NOT NOT NOT a", "(NOT (NOT (NOT a)))")>]
[<InlineData("a IS NULL AND b IS NOT NULL", "((a IS NULL) AND (b IS NOT NULL))")>]
[<InlineData("a BETWEEN 1 AND 10", "(a BETWEEN 1 AND 10)")>]
[<InlineData("a NOT BETWEEN 1 AND 10", "(a NOT BETWEEN 1 AND 10)")>]
[<InlineData("a IN (1, 2, 3)", "(a IN (1, 2, 3))")>]
[<InlineData("a NOT IN (1, 2, 3)", "(a NOT IN (1, 2, 3))")>]
[<InlineData("a IN (1)", "(a IN (1))")>]
[<InlineData("a LIKE 'x%'", "(a LIKE 'x%')")>]
[<InlineData("a NOT LIKE 'x%'", "(a NOT LIKE 'x%')")>]
[<InlineData("CASE WHEN a THEN 1 WHEN b THEN 2 ELSE 3 END", "(CASE WHEN a THEN 1 WHEN b THEN 2 ELSE 3 END)")>]
[<InlineData("CASE WHEN a THEN 1 END", "(CASE WHEN a THEN 1 END)")>]
[<InlineData("COUNT(*)", "COUNT(*)")>]
[<InlineData("COUNT(DISTINCT a)", "COUNT(DISTINCT a)")>]
[<InlineData("f(a, b + c, -d)", "F(a, (b + c), (- d))")>]
[<InlineData("t.c = 1", "(t.c = 1)")>]
[<InlineData("t.*", "t.*")>]
[<InlineData("(a + b) * (c - d) / (e % f)", "(((a + b) * (c - d)) / (e % f))")>]
[<InlineData("a || b || c", "((a || b) || c)")>]
[<InlineData("a OR b OR c", "((a OR b) OR c)")>]
[<InlineData("a AND b AND c", "((a AND b) AND c)")>]
[<InlineData("-1 + +2", "((- 1) + (+ 2))")>]
let ``CPS: 式構文規則の各経路が解析できる`` (expr: string) (expected: string) =
    Assert.Equal<string>(expected, whereTextOf ("SELECT * FROM t WHERE " + expr))

[<Fact>]
let ``CPS: 継続は1回だけ呼ばれ、呼び出しごとに影響されない`` () =
    // 継続が0回・2回以上だと式が壊れる。同じ式を繰り返し解析して
    // いつでも同一のASTになることを確かめる。
    let sql = "SELECT a FROM t WHERE a BETWEEN 1 AND 9 AND b IN (1, 2) OR c IS NULL"

    let rendered = repeatedWhere sql
    Assert.Single<string> rendered |> ignore
    Assert.Equal<string>("(((a BETWEEN 1 AND 9) AND (b IN (1, 2))) OR (c IS NULL))", rendered.[0])

[<Fact>]
let ``CPS: 継続は1回だけ呼ばれ、同じ式が連続しても影響されない`` () =
    // 同じ式を2回続けて解析してもASTが変わらないこと。
    let sql = "SELECT a FROM t WHERE a BETWEEN 1 AND 9 AND b IN (1, 2) OR c IS NULL"

    let rendered = repeatedWhere sql

    Assert.Single<string> rendered |> ignore
    Assert.Equal<string>("(((a BETWEEN 1 AND 9) AND (b IN (1, 2))) OR (c IS NULL))", rendered.[0])

[<Theory>]
// hoistした比較演算子の分岐を全部なぞる（判定をOptionにして「関数を作る」束縛を避けていること）。
[<InlineData("a = 1", "(a = 1)")>]
[<InlineData("a <> 1", "(a <> 1)")>]
[<InlineData("a != 1", "(a <> 1)")>]
[<InlineData("a <= 1", "(a <= 1)")>]
[<InlineData("a >= 1", "(a >= 1)")>]
[<InlineData("a < 1", "(a < 1)")>]
[<InlineData("a > 1", "(a > 1)")>]
[<InlineData("a IS NULL", "(a IS NULL)")>]
[<InlineData("a IS NOT NULL", "(a IS NOT NULL)")>]
[<InlineData("a + 1 = 2", "((a + 1) = 2)")>]
[<InlineData("f(a) = 1", "(F(a) = 1)")>]
[<InlineData("CASE WHEN a THEN 1 END = 2", "((CASE WHEN a THEN 1 END) = 2)")>]
let ``末尾再帰: 比較演算子の判定がhoist後も正しい`` (expr: string) (expected: string) =
    Assert.Equal<string>(expected, whereTextOf ("SELECT * FROM t WHERE " + expr))

[<Fact>]
let ``末尾再帰: 1000000段の深い括弧の入れ子もスタックを食わない`` () =
    // 深さ上限はない。括弧はASTに残らないので、中身は定数1になる。
    let depth = 1_000_000
    let nest = System.String('(', depth) + "1" + System.String(')', depth)
    Assert.Equal<string>("1", whereTextOf ("SELECT * FROM t WHERE " + nest))

[<Fact>]
let ``末尾再帰: 長い文字列リテラルを字句解析できる`` () =
    let len = 100_000
    let body = System.String('a', len)
    let sql = sprintf "SELECT * FROM t WHERE a = '%s'" body

    match whereOf sql with
    | Expr.Binary(BinaryOp.Eq, _, Expr.Literal(Literal.String s)) -> Assert.Equal(len, s.Length)
    | other -> failActual "想定外の式" other

[<Fact>]
let ``末尾再帰: 長いバイナリリテラルを字句解析できる`` () =
    let len = 50_000
    let hex = System.String('A', len)
    let sql = sprintf "SELECT * FROM t WHERE a = X'%s'" hex
    parsesOk sql

[<Fact>]
let ``末尾再帰: 長いコメントを読み飛ばせる`` () =
    let len = 100_000
    let body = System.String('x', len)
    let sql = sprintf "SELECT * FROM t /* %s */ WHERE a = 1" body
    parsesOk sql

[<Fact>]
let ``末尾再帰: 大量のトークンを解析できる`` () =
    // 50000個の要素を持つIN句
    let n = 50_000
    let body = Array.init n (fun i -> string (i % 1000)) |> String.concat ","
    let sql = sprintf "SELECT * FROM t WHERE a IN (%s)" body
    parsesOk sql

[<Fact>]
let ``末尾再帰: 5000段の深い入れ子も解析できる`` () =
    let depth = 5_000
    let deep = System.String('(', depth) + "1" + System.String(')', depth)
    parsesOk ("SELECT * FROM t WHERE " + deep)

[<Fact>]
let ``末尾再帰: 5000段の深いサブクエリの入れ子も解析できる`` () =
    // サブクエリは式のパーサとSELECTのパーサが相互再帰する。
    // 継続がヒープに積まれるので、深さに比例してスタックは積み上がらない。
    let nested depth =
        [ 1..depth ]
        |> List.fold (fun e _ -> sprintf "(SELECT %s FROM t WHERE id = 1)" e) "v"

    parsesOk (sprintf "SELECT %s AS x FROM t" (nested 5_000))

[<Fact>]
let ``末尾再帰: 200000個のNOTが連なってもスタックを食わない`` () =
    let depth = 200_000
    assertDeepParse "200000個の NOT" ("SELECT * FROM t WHERE " + String.replicate depth "NOT " + "a")

[<Fact>]
let ``末尾再帰: 200000個の単項マイナスが連なってもスタックを食わない`` () =
    let depth = 200_000
    assertDeepParse "200000個の単項 '-'" ("SELECT * FROM t WHERE " + String.replicate depth "- " + "a")

[<Fact>]
let ``末尾再帰: 50000個のORが連なってもスタックを食わない`` () =
    let depth = 50_000
    assertDeepParse "50000個の OR" ("SELECT * FROM t WHERE " + String.replicate depth "a OR " + "a")

[<Fact>]
let ``末尾再帰: BETWEENを大量並べてもスタックを食わない`` () =
    let depth = 50_000

    assertDeepParse "大量の BETWEEN" ("SELECT * FROM t WHERE " + String.replicate depth "a BETWEEN 1 AND 2 OR " + "a")

[<Fact>]
let ``末尾再帰: 大量のJOIN句がパースできる`` () =
    // JOINの走査は継続の中で次のJOINへ進む。
    // 継続呼び出しが末尾になっていないとJOINの数だけフレームが積まれる。
    let n = 10_000

    let joins =
        Array.init n (fun i -> sprintf "JOIN t%d ON x = y" (i + 1)) |> String.concat " "

    let sel = parseSelectOk (sprintf "SELECT * FROM t0 %s" joins)
    Assert.Equal(n, sel.Joins.Length)

[<Fact>]
let ``末尾再帰: 大量のSET句がパースできる`` () =
    let n = 20_000
    let body = Array.init n (fun i -> sprintf "c%d = %d" i i) |> String.concat ", "
    let upd = parseUpdateOk (sprintf "UPDATE t SET %s" body)
    Assert.Equal(n, upd.Assignments.Length)

[<Fact>]
let ``末尾再帰: 大量のSELECT項目・GROUP BY・ORDER BYがパースできる`` () =
    // サブクエリ対応でSELECTの各句を式と同じCPSグループへ入れた。
    // 句のリスト（項目 / GROUP BY / ORDER BY）の走査も継続の中で次の項目へ進むので、
    // 継続呼び出しが末尾になっていないと項目数だけフレームが積まれる。
    let n = 20_000
    let items = Array.init n (fun i -> sprintf "c%d" i) |> String.concat ", "
    Assert.Equal(n, (parseSelectOk (sprintf "SELECT %s FROM t" items)).Items.Length)

    let sel =
        parseSelectOk (sprintf "SELECT c0 FROM t GROUP BY %s ORDER BY %s" items items)

    Assert.Equal(n, sel.GroupBy.Length)
    Assert.Equal(n, sel.OrderBy.Length)

[<Fact>]
let ``末尾再帰: 20000個の加算の鎖もスタックを食わない`` () =
    let depth = 20_000
    assertDeepParse "20000個の +" ("SELECT * FROM t WHERE a" + String.replicate depth " + 1")

[<Fact>]
let ``末尾再帰: 50000個のANDの鎖もスタックを食わない`` () =
    let depth = 50_000
    assertDeepParse "50000個の AND" ("SELECT * FROM t WHERE " + String.replicate depth "a AND " + "a")

[<Fact>]
let ``末尾再帰: 20000個の単項プラスと乗算の鎖もスタックを食わない`` () =
    assertDeepParse "20000個の単項 '+'" ("SELECT * FROM t WHERE " + String.replicate 20_000 "+ " + "a")
    assertDeepParse "20000個の *" ("SELECT * FROM t WHERE a" + String.replicate 20_000 " * a")

[<Fact>]
let ``末尾再帰: 演算子チェーンを繰り返し解析できる`` () =
    let sql = "SELECT * FROM t WHERE " + String.replicate 100 "a OR " + "b"

    for _ in 1..3 do
        Assert.True((parseSelectOk sql).Where.IsSome)

[<Fact>]
let ``Parser: CASTの型引数と構文エラー`` () =
    match (parseSelectOk "SELECT CAST(a AS DECIMAL(10, 2)) FROM t").Items with
    | [ {
            Expression = Expr.Cast(_, DataType.Decimal)
        } ] -> ()
    | other -> failActual "CAST DECIMAL(10, 2) ではない" other

    match (parseSelectOk "SELECT CAST(a AS TEXT(5)) FROM t").Items with
    | [ {
            Expression = Expr.Cast(_, DataType.Text)
        } ] -> ()
    | other -> failActual "CAST TEXT(5) ではない" other

    // 型名・閉じ括弧・型引数の閉じ括弧が無い場合はSyntaxError。
    expectErrorKind ErrorKind.SyntaxError "CASTの型名欠落" (parseStatement "SELECT CAST(a AS) FROM t")
    expectErrorKind ErrorKind.SyntaxError "CASTの閉じ括弧欠落" (parseStatement "SELECT CAST(a AS INTEGER FROM t")
    expectErrorKind ErrorKind.SyntaxError "CASTの型引数の閉じ括弧欠落" (parseStatement "SELECT CAST(a AS DECIMAL(10, 2 FROM t")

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
