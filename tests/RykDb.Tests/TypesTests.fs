// ===========================================================================
// Types.fs（3値論理・データ型タグ）
// ===========================================================================

module RykDb.TypesTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``TruthValue: AND/OR`` () =
    Assert.Equal(TruthValue.False, TruthValue.and2 TruthValue.False TruthValue.Unknown)
    Assert.Equal(TruthValue.False, TruthValue.and2 TruthValue.Unknown TruthValue.False)
    Assert.Equal(TruthValue.Unknown, TruthValue.and2 TruthValue.True TruthValue.Unknown)
    Assert.Equal(TruthValue.Unknown, TruthValue.and2 TruthValue.Unknown TruthValue.True)
    Assert.Equal(TruthValue.True, TruthValue.and2 TruthValue.True TruthValue.True)
    Assert.Equal(TruthValue.True, TruthValue.or2 TruthValue.True TruthValue.Unknown)
    Assert.Equal(TruthValue.True, TruthValue.or2 TruthValue.Unknown TruthValue.True)
    Assert.Equal(TruthValue.Unknown, TruthValue.or2 TruthValue.False TruthValue.Unknown)
    Assert.Equal(TruthValue.Unknown, TruthValue.or2 TruthValue.Unknown TruthValue.False)
    Assert.Equal(TruthValue.False, TruthValue.or2 TruthValue.False TruthValue.False)

[<Fact>]
let ``DataType: 型タグの往復と未知タグの扱い`` () =
    let all =
        [
            DataType.Null
            DataType.Boolean
            DataType.Integer
            DataType.Real
            DataType.Decimal
            DataType.Date
            DataType.Timestamp
            DataType.Text
            DataType.Blob
            DataType.Uuid
        ]

    for t in all do
        Assert.Equal(t, ok (DataType.fromTag (DataType.toTag t)))

    // 既存のカタログとの互換性のため、タグの値そのものを固定する
    all
    |> List.mapi (fun i t -> t, byte i)
    |> List.iter (fun (t, expected) -> Assert.Equal(expected, DataType.toTag t))

    // タグは照合順（rank順）に単調増加する
    all
    |> List.map DataType.toTag
    |> List.pairwise
    |> List.iter (fun (a, b) -> Assert.True(a < b, "型タグが単調増加でない"))

    expectErrorKind ErrorKind.CorruptionError "未知のタグは CorruptionError になるはず" (DataType.fromTag 200uy)
