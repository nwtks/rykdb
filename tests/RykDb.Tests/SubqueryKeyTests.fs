// ===========================================================================
// SubqueryKey.fs（サブクエリの構文キー）
// ===========================================================================

// ===========================================================================
// Ast.fs（式・文の走査ユーティリティ）
// ===========================================================================

module RykDb.SubqueryKeyTests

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
