// ===========================================================================
// Ast.fs（式・文の走査ユーティリティ）
// ===========================================================================

module RykDb.AstTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private literal l = Expr.Literal l
let private column q n = Expr.Column { Qualifier = q; Name = n }
let private name n = Expr.Name n
let private unary op e = Expr.Unary(op, e)
let private binary op a b = Expr.Binary(op, a, b)

/// サブクエリを含むノードのための空の SELECT。
let private emptySelect =
    {
        Distinct = false
        Items = [ { Expression = Expr.Star; Alias = None } ]
        From = None
        Joins = []
        Where = None
        GroupBy = []
        Having = None
        OrderBy = []
        Limit = None
        Offset = None
        SetOperations = []
    }

/// `children` / `plugChildren` の arity 検査に使う全ノード種のサンプル。
/// <remarks>
/// `Expr` のケースを増やしたらここにも足す
/// （ここに無いノードは arity のずれを検出できない）。
/// </remarks>
let private allNodeKinds =
    let l = literal (Literal.Int 1L)
    let l2 = literal (Literal.Int 2L)
    let text = literal (Literal.String "a%")
    let col = column (Some "t") "id"
    let bare = name "n"

    [
        // 子を持たないノード
        l
        col
        bare
        Expr.Star
        Expr.QualifiedStar "t"
        Expr.Value(SqlValue.Int 1L)
        Expr.Subquery emptySelect
        Expr.Exists emptySelect
        Expr.CorrelatedSubquery
            {
                Id = "test"
                Run = fun _ -> ret SqlValue.Null
                Depths = [ 1 ]
            }
        Expr.Default
        // 子を 1つ持つノード
        unary UnaryOp.Neg col
        Expr.IsNull(col, false)
        Expr.IsNull(col, true)
        Expr.IsTruth(col, TruthValue.Unknown, false)
        Expr.Cast(col, DataType.Text)
        Expr.AggCall(AggFunc.Sum, false, col)
        Expr.AggCall(AggFunc.Count, true, Expr.Star)
        Expr.InSubquery(col, emptySelect, false)
        // 子を 2つ持つノード
        binary BinaryOp.Add col l
        Expr.Like(col, text, false, None)
        // 子を可変数持つノード
        Expr.Between(col, l, l2, false)
        Expr.InList(col, [ l; l2 ], true)
        Expr.InList(col, [], false)
        Expr.FuncCall("COALESCE", [ col; l; l2 ])
        Expr.FuncCall("ABS", [ col ])
        // ELSE あり（子の個数が奇数になる）
        Expr.Case([ col, l; bare, l2 ], Some text)
        // ELSE なし（子の個数が偶数になる）
        Expr.Case([ col, l; bare, l2 ], None)
        Expr.Case([], Some text)
        // ESCAPE あり（子が 3 つになる）
        Expr.Like(col, text, true, Some(literal (Literal.String "\\")))
    ]

[<Fact>]
let ``Expr.plugChildren: children と同じ順・同じ内容で復元する（全ノード種）`` () =
    for e in allNodeKinds do
        let kids = Expr.children e
        let rebuilt = ok (Expr.plugChildren kids e)
        Assert.Equal<string>(Expr.toDisplayString e, Expr.toDisplayString rebuilt)
        Assert.Equal<int>(kids.Length, (Expr.children rebuilt).Length)

[<Fact>]
let ``Expr.plugChildren: 子を渡した順にそのまま入れる`` () =
    for e in allNodeKinds do
        let n = (Expr.children e).Length
        let markers = List.init n (fun i -> literal (Literal.Int(int64 i)))
        let rebuilt = ok (Expr.plugChildren markers e)
        let after = Expr.children rebuilt
        Assert.Equal<int>(n, after.Length)

        for i, child in List.indexed after do
            match child with
            | Expr.Literal(Literal.Int v) ->
                Assert.True((v = int64 i), sprintf "子が入れ替わっている: 期待 %d だが %d（%s）" i v (Expr.toDisplayString e))
            | other -> Assert.Fail(sprintf "子がマーカーでない: %s" (Expr.toDisplayString other))

[<Fact>]
let ``Expr.plugChildren: arity が children と合わないと InternalError`` () =
    let marker = literal (Literal.Int 99L)

    for e in allNodeKinds do
        let n = (Expr.children e).Length

        expectErrorKind
            ErrorKind.InternalError
            "1 つ多く渡しても arity のずれを検出できる"
            (Expr.plugChildren (List.replicate (n + 1) marker) e)

        if n > 0 then
            expectErrorKind
                ErrorKind.InternalError
                "1 つ少なく渡しても arity のずれを検出できる"
                (Expr.plugChildren (List.replicate (n - 1) marker) e)

[<Fact>]
let ``Expr.fold: 全ノードを訪問する`` () =
    let e = Expr.Binary(BinaryOp.Add, Expr.Name "a", Expr.Name "b")
    let count = Expr.fold (fun acc _ -> acc + 1) 0 e
    Assert.Equal(3, count)

[<Fact>]
let ``Expr.columnRefs: 各ノードから列参照を集める`` () =
    let c1 = column (Some "t") "a"
    let c2 = column None "b"

    // Binary / AggCall / FuncCall / IsNull を 1 つの式に混ぜる
    let sample =
        Expr.Binary(
            BinaryOp.Add,
            Expr.AggCall(AggFunc.Max, false, c1),
            Expr.FuncCall("ABS", [ c2; Expr.IsNull(c1, false) ])
        )

    let got = Expr.columnRefs sample |> List.map (fun c -> c.Display) |> List.sort
    Assert.Equal<string list>([ "b"; "t.a"; "t.a" ] |> List.sort, got)

    // Case の中（WHEN 条件・THEN 本体・ELSE）も集める
    let caseE =
        Expr.Case([ (Expr.Binary(BinaryOp.Gt, column None "x", c1), column None "y") ], Some(column None "z"))

    let caseRefs = Expr.columnRefs caseE |> List.map (fun c -> c.Display) |> List.sort
    Assert.Equal<string list>([ "x"; "t.a"; "y"; "z" ] |> List.sort, caseRefs)

    // 列参照のない式は空
    Assert.Empty(Expr.columnRefs (Expr.Binary(BinaryOp.Add, name "a", literal (Literal.Int 1L))))

[<Fact>]
let ``Expr.toDisplayString: InList と Case の表示が壊れない（回帰）`` () =
    let inList =
        Expr.InList(name "a", [ literal (Literal.Int 1L); literal (Literal.Int 2L) ], false)

    Assert.Equal<string>("(a IN (1, 2))", Expr.toDisplayString inList)

    // 要素 1 個でも括弧が閉じる
    let one = Expr.InList(name "a", [ literal (Literal.Int 1L) ], true)
    Assert.Equal<string>("(a NOT IN (1))", Expr.toDisplayString one)

    let caseE =
        Expr.Case(
            [ name "a", literal (Literal.Int 1L); name "b", literal (Literal.Int 2L) ],
            Some(literal (Literal.Int 3L))
        )

    Assert.Equal<string>("(CASE WHEN a THEN 1 WHEN b THEN 2 ELSE 3 END)", Expr.toDisplayString caseE)

    // ELSE なし
    let caseNoElse = Expr.Case([ (name "a", literal (Literal.Int 1L)) ], None)
    Assert.Equal<string>("(CASE WHEN a THEN 1 END)", Expr.toDisplayString caseNoElse)

[<Fact>]
let ``Expr.toDisplayString: その他の演算子の表示`` () =
    let a = name "a"
    Assert.Equal<string>("(a IS NULL)", Expr.toDisplayString (Expr.IsNull(a, false)))
    Assert.Equal<string>("(a IS NOT NULL)", Expr.toDisplayString (Expr.IsNull(a, true)))

    Assert.Equal<string>(
        "(a BETWEEN 1 AND 2)",
        Expr.toDisplayString (Expr.Between(a, literal (Literal.Int 1L), literal (Literal.Int 2L), false))
    )

    Assert.Equal<string>(
        "(a NOT BETWEEN 1 AND 2)",
        Expr.toDisplayString (Expr.Between(a, literal (Literal.Int 1L), literal (Literal.Int 2L), true))
    )

    Assert.Equal<string>("(NOT a)", Expr.toDisplayString (Expr.Unary(UnaryOp.Not, a)))
    Assert.Equal<string>("(- a)", Expr.toDisplayString (Expr.Unary(UnaryOp.Neg, a)))

    Assert.Equal<string>(
        "(a LIKE 'x%')",
        Expr.toDisplayString (Expr.Like(a, literal (Literal.String "x%"), false, None))
    )

    Assert.Equal<string>("t.*", Expr.toDisplayString (Expr.QualifiedStar "t"))

[<Fact>]
let ``Ast: BLOB リテラルは SqlValue へ変換できる`` () =
    match (Literal.Blob [| 1uy; 2uy |]).ToSqlValue with
    | SqlValue.Blob b -> Assert.Equal<byte array>([| 1uy; 2uy |], b)
    | v -> failActual "BLOB が Blob になりません" v

[<Fact>]
let ``Ast: AggFunc と BinaryOp の表示名`` () =
    Assert.Equal("AVG", AggFunc.Avg.Name)
    Assert.Equal("LIKE", BinaryOp.Like.Display)
    Assert.Equal<string>("(a LIKE b)", Expr.toDisplayString (binary BinaryOp.Like (name "a") (name "b")))

[<Fact>]
let ``末尾再帰: AST の深い走査でスタックを食わない`` () =
    let depth = 20_000

    // テスト側も末尾再帰（fold）で深い式を作る
    let deep =
        List.init depth (fun _ -> ())
        |> List.fold (fun acc _ -> unary UnaryOp.Neg acc) (name "x")

    // Expr.columnRefs（明示スタック版）。最も深い式は EName なので列参照は 0 個。
    Assert.Empty(Expr.columnRefs deep)

    // isAggregate（明示スタック版）
    Assert.False(Expr.isAggregate deep)

    // toDisplayString（StringBuilder 蓄積版）
    let rendered = Expr.toDisplayString deep
    Assert.Equal(depth * 4 + 1, rendered.Length) // 1 段ごとに "(-" と ")" の 4 文字

[<Fact>]
let ``末尾再帰: 集計呼び出しを含む深い AST も走査できる`` () =
    let depth = 10_000

    let deep =
        List.init depth (fun _ -> ())
        |> List.fold (fun acc _ -> binary BinaryOp.Add acc (Expr.AggCall(AggFunc.Count, false, name "x"))) (name "y")

    Assert.True(Expr.isAggregate deep)
    Assert.Empty(Expr.columnRefs deep)

[<Fact>]
let ``末尾再帰: 深い派生テーブルの入れ子でも構文キーを作れる`` () =
    let depth = 10_000

    // `FROM (SELECT ...) AS d` の入れ子を depth 段作る。
    // 構文キーは各段で `FROM:D:d(...)` を 1つ追加する。
    let deep =
        List.init depth (fun _ -> ())
        |> List.fold
            (fun acc _ ->
                { acc with
                    From = Some(TableSource.Derived(acc, "d"))
                })
            emptySelect

    let key = SubqueryKey.ofStatement deep
    Assert.StartsWith("ITEMS:*@|FROM:D:d(", key)
    Assert.EndsWith("|OFFSET:-|SETOPS:", key)
