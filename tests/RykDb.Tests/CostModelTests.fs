// ===========================================================================
// CostModel.fsのテスト（共有プリミティブ）
// ===========================================================================

module RykDb.CostModelTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``CostModel.spilledBuildRows: 収まらなければはみ出した割合だけ退避する`` () =
    // 無制限・収まる・はみ出す の3通り。
    Assert.Equal(0.0, CostModel.spilledBuildRows 100.0 10.0 -1.0, 3)
    Assert.Equal(0.0, CostModel.spilledBuildRows 10.0 10.0 1000.0, 3)
    Assert.Equal(50.0, CostModel.spilledBuildRows 100.0 10.0 500.0, 3)

[<Fact>]
let ``CostModel: 型別の行バイト数とNDV上限と等値結合キーの判定`` () =
    let baseBytes = CostModel.rowBytesOfTypes ([]: DataType option list)

    let sizeOf dt =
        CostModel.rowBytesOfTypes [ Some dt ] - baseBytes

    Assert.Equal(1.0, sizeOf DataType.Boolean)
    Assert.Equal(8.0, sizeOf DataType.Integer)
    Assert.Equal(8.0, sizeOf DataType.Real)
    Assert.Equal(16.0, sizeOf DataType.Decimal)
    Assert.Equal(4.0, sizeOf DataType.Date)
    Assert.Equal(8.0, sizeOf DataType.Timestamp)
    Assert.Equal(16.0, sizeOf DataType.Uuid)
    Assert.Equal(32.0, sizeOf DataType.Text)
    Assert.Equal(32.0, sizeOf DataType.Blob)
    Assert.Equal(0.0, sizeOf DataType.Null)
    // 型が不明な列は16バイト。
    Assert.Equal(16.0, CostModel.rowBytesOfTypes [ None ] - baseBytes)

    // literalOf: Expr.Valueと負号付きのValue。
    Assert.Equal(Some 5.0, CostModel.numericLiteral (Expr.Value(SqlValue.Int 5L)))
    Assert.Equal(Some 1.5, CostModel.numericLiteral (Expr.Value(SqlValue.Real 1.5)))
    Assert.Equal(Some -2.0, CostModel.numericLiteral (Expr.Unary(UnaryOp.Neg, Expr.Value(SqlValue.Int 2L))))
    Assert.Equal(Some -1.5, CostModel.numericLiteral (Expr.Unary(UnaryOp.Neg, Expr.Value(SqlValue.Real 1.5))))
    Assert.True((CostModel.numericLiteral (Expr.Value(SqlValue.Text "x"))).IsNone)

    Assert.True((CostModel.numericLiteral (Expr.Unary(UnaryOp.Neg, Expr.Value(SqlValue.Text "x")))).IsNone)

    // ndvBoundLoop: Mod/Divの分岐と、非数値・0除算のNone。
    let stats = tableStats "t" 1000L [ colStats "a" 100L 0L (Some 0.0) (Some 100.0) ] []
    let statsOf name = if name = "t" then Some stats else None
    let a = Expr.Column { Qualifier = Some "t"; Name = "a" }

    let ndvOf e =
        CostModel.ndvProductOfExprs statsOf [ e ]

    Assert.Equal(Some 10.0, ndvOf (Expr.Binary(BinaryOp.Mod, a, Expr.Literal(Literal.Int 10L))))
    Assert.Equal(Some 51.0, ndvOf (Expr.Binary(BinaryOp.Div, a, Expr.Literal(Literal.Int 2L))))
    Assert.True((ndvOf (Expr.Binary(BinaryOp.Mod, a, Expr.Literal(Literal.Int 0L)))).IsNone)
    Assert.True((ndvOf (Expr.Binary(BinaryOp.Div, a, Expr.Literal(Literal.String "x")))).IsNone)

    // Addは右辺を無視して左辺のNDV以下。
    Assert.Equal(Some 100.0, ndvOf (Expr.Binary(BinaryOp.Add, a, Expr.Literal(Literal.Int 1L))))

    // 除算でMin/Maxが無い列は上界を作らず左辺のNDVを使う。
    let noRangeStats = tableStats "t2" 1000L [ colStats "b" 10L 0L None None ] []

    let statsOf2 name =
        if name = "t2" then Some noRangeStats else None

    let b = Expr.Column { Qualifier = Some "t2"; Name = "b" }

    Assert.Equal(
        Some 10.0,
        CostModel.ndvProductOfExprs statsOf2 [ Expr.Binary(BinaryOp.Div, b, Expr.Literal(Literal.Int 2L)) ]
    )

    // 除算の左辺が列でなければ上界を作れません。
    let noColumnDiv =
        CostModel.ndvProductOfExprs
            statsOf2
            [
                Expr.Binary(BinaryOp.Div, Expr.Literal(Literal.Int 4L), Expr.Literal(Literal.Int 2L))
            ]

    Assert.True noColumnDiv.IsNone

    // isJoinKeyEquality: 同型の列だけが結合キー、未解決・型違いは対象外。
    let schema =
        outSchema
            [
                outCol "a" None (Some DataType.Integer)
                outCol "b" None (Some DataType.Integer)
                outCol "s" None (Some DataType.Text)
            ]

    let c name =
        Expr.Column { Qualifier = None; Name = name }

    Assert.True(CostModel.isJoinKeyEquality schema (Expr.Binary(BinaryOp.Eq, c "a", c "b")))
    Assert.False(CostModel.isJoinKeyEquality schema (Expr.Binary(BinaryOp.Eq, c "a", c "s")))
    Assert.False(CostModel.isJoinKeyEquality schema (Expr.Binary(BinaryOp.Eq, c "a", c "zzz")))
    Assert.False(CostModel.isJoinKeyEquality schema (Expr.Binary(BinaryOp.Eq, c "zzz", c "a")))
    Assert.False(CostModel.isJoinKeyEquality schema (Expr.Literal(Literal.Bool true)))
    Assert.False(CostModel.isJoinKeyEquality schema (Expr.Binary(BinaryOp.Lt, c "a", c "b")))
    // qualifierOf / equalitySelectivityの未修飾・未解決分岐。
    Assert.True((CostModel.qualifierOf (c "a")).IsNone)
    Assert.True((CostModel.equalitySelectivity statsOf (Expr.Binary(BinaryOp.Eq, c "a", c "b"))).IsNone)
    Assert.True((CostModel.equalitySelectivity statsOf (Expr.Literal(Literal.Bool true))).IsNone)
