// ===========================================================================
// SqlValueCompare.fs（値の型・正規化・比較可能性）
// ===========================================================================

module RykDb.SqlValueCompareTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``SqlValueCompare.dataType: UnloadedはInternalError`` () =
    Assert.Equal<DataType>(DataType.Integer, ok (SqlValueCompare.dataType (SqlValue.Int 1L)))
    expectErrorKind ErrorKind.InternalError "Unloaded の型は取れない" (SqlValueCompare.dataType SqlValue.Unloaded)

[<Fact>]
let ``SqlValueCompare.asNumeric: NaNと無限大を拒否する`` () =
    Assert.True((SqlValueCompare.asNumeric (SqlValue.Real System.Double.NaN)).IsNone)
    Assert.True((SqlValueCompare.asNumeric (SqlValue.Real System.Double.PositiveInfinity)).IsNone)
    Assert.True((SqlValueCompare.asNumeric (SqlValue.Real System.Double.NegativeInfinity)).IsNone)
    Assert.Equal<decimal option>(Some 2.5M, SqlValueCompare.asNumeric (SqlValue.Real 2.5))
    Assert.Equal<decimal option>(Some 3M, SqlValueCompare.asNumeric (SqlValue.Int 3L))
    Assert.True((SqlValueCompare.asNumeric (SqlValue.Real 1e30)).IsNone)
    Assert.True((SqlValueCompare.asNumeric (SqlValue.Text "3")).IsNone)
    Assert.True((SqlValueCompare.asNumeric SqlValue.Null).IsNone)

[<Fact>]
let ``SqlValueCompare.asText: TextだけSome`` () =
    Assert.Equal(Some "hi", SqlValueCompare.asText (SqlValue.Text "hi"))
    Assert.True((SqlValueCompare.asText (SqlValue.Int 1L)).IsNone)
    Assert.True((SqlValueCompare.asText SqlValue.Null).IsNone)

[<Fact>]
let ``SqlValueCompare.typesComparable: NULLはどの型とも、数値3型と日付/時刻は相互、それ以外は同型だけ比較できる`` () =
    let comparable = SqlValueCompare.typesComparable

    // NULLは3値論理でNULLになるのでどの型とも比べられる。
    for dt in [ DataType.Integer; DataType.Text; DataType.Boolean; DataType.Date ] do
        Assert.True(comparable DataType.Null dt)
        Assert.True(comparable dt DataType.Null)

    // 数値3型は相互に比較できる。
    for a in [ DataType.Integer; DataType.Decimal; DataType.Real ] do
        for b in [ DataType.Integer; DataType.Decimal; DataType.Real ] do
            Assert.True(comparable a b, sprintf "%A と %A" a b)

    Assert.True(comparable DataType.Date DataType.Timestamp)
    Assert.True(comparable DataType.Timestamp DataType.Date)
    Assert.True(comparable DataType.Text DataType.Text)
    Assert.True(comparable DataType.Blob DataType.Blob)
    Assert.True(comparable DataType.Uuid DataType.Uuid)
    Assert.True(comparable DataType.Boolean DataType.Boolean)

    // 型の異なる組み合わせは比較できない（実行時のcompareValuesVと同じ）。
    Assert.False(comparable DataType.Integer DataType.Text)
    Assert.False(comparable DataType.Text DataType.Blob)
    Assert.False(comparable DataType.Boolean DataType.Integer)
    Assert.False(comparable DataType.Date DataType.Text)
    Assert.False(comparable DataType.Uuid DataType.Text)
