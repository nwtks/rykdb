// ===========================================================================
// Predicate.fsのテスト（述語の分解と再結合）
// ===========================================================================

module RykDb.PredicateTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private pCol (n: string) =
    Expr.Column { Qualifier = Some "people"; Name = n }

[<Fact>]
let ``Predicate.joinConjuncts: splitしたconjunctをANDで戻せる`` () =
    let e = Expr.Binary(BinaryOp.And, pCol "id", pCol "age")
    let parts = Predicate.splitConjuncts e
    let rejoined = Predicate.joinConjuncts parts
    Assert.True(rejoined |> Option.isSome)
    // 分割 → 再結合 でconjunctが2個のまま保たれる
    Assert.Equal<int>(2, Predicate.splitConjuncts (expectSome "rejoined" rejoined) |> List.length)
