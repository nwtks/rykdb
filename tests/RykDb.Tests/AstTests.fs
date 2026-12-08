// ===========================================================================
// Ast.fs（ASTの型）
// ===========================================================================

module RykDb.AstTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private name n = Expr.Name n
let private binary op a b = Expr.Binary(op, a, b)

[<Fact>]
let ``Ast: BLOBリテラルはSqlValueへ変換できる`` () =
    match (Literal.Blob [| 1uy; 2uy |]).ToSqlValue with
    | SqlValue.Blob b -> Assert.Equal<byte array>([| 1uy; 2uy |], b)
    | v -> failActual "BLOB が Blob になりません" v

[<Fact>]
let ``Ast: AggFuncとBinaryOpの表示名`` () =
    Assert.Equal("AVG", AggFunc.Avg.Name)
    Assert.Equal("LIKE", BinaryOp.Like.Display)
    Assert.Equal<string>("(a LIKE b)", Expr.toDisplayString (binary BinaryOp.Like (name "a") (name "b")))
