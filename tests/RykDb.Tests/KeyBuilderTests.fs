// ===========================================================================
// KeyBuilder.fsのテスト
// ===========================================================================

module RykDb.KeyBuilderTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``KeyBuilder.ofValues: 空列は空キー`` () =
    let k = KeyBuilder.ofValues [] |> ok
    Assert.Equal(0, k.Length)

[<Fact>]
let ``KeyBuilder.ofValues: 値を符号化する`` () =
    let k = KeyBuilder.ofValues [ SqlValue.Int 1L ] |> ok
    Assert.True(k.Length > 0)

[<Fact>]
let ``KeyBuilder.ofValues: REALの -0.0は +0.0と同じキー`` () =
    let negativeZero = System.BitConverter.Int64BitsToDouble 0x8000000000000000L
    let positive = KeyBuilder.ofValues [ SqlValue.vReal 0.0 ] |> ok
    let negative = KeyBuilder.ofValues [ SqlValue.Real negativeZero ] |> ok
    Assert.Equal<byte array>(positive, negative)

[<Fact>]
let ``KeyBuilder.ofValues: UnloadedはInternalError`` () =
    expectErrorKind ErrorKind.InternalError "Unloaded をキーに符号化できてしまう" (KeyBuilder.ofValues [ SqlValue.Unloaded ])

[<Fact>]
let ``KeyBuilder.ofIndexAndPrimary: 索引列 + 主キー列`` () =
    let k = KeyBuilder.ofIndexAndPrimary [ SqlValue.Int 20L ] [ SqlValue.Int 7L ] |> ok
    let prefix = KeyBuilder.ofValues [ SqlValue.Int 20L ] |> ok
    Assert.True(KeyBuilder.startsWithPrefix k prefix)

[<Fact>]
let ``KeyBuilder.startsWithPrefix: 前缀一致`` () =
    let key = [| 1uy; 2uy; 3uy |]
    let prefix = [| 1uy; 2uy |]
    Assert.True(KeyBuilder.startsWithPrefix key prefix)
    Assert.False(KeyBuilder.startsWithPrefix [| 1uy |] prefix)
    Assert.True(KeyBuilder.startsWithPrefix key [||])

[<Fact>]
let ``KeyBuilder.inEqualityPrefix: NUL継続値を等値から除外する`` () =
    // TEXT/BLOBのNULは0x00 0xFFにエスケープされるため、
    // 短い値の符号化は「NULを含むより長い値」の接頭辞になる。
    let shortValue = SqlValue.Blob [| 0x61uy |]
    let longValue = SqlValue.Blob [| 0x61uy; 0x00uy; 0x62uy |]
    let prefix = KeyBuilder.ofValues [ shortValue ] |> ok
    let upper = KeyBuilder.equalityPrefixUpper prefix
    let exact = KeyBuilder.ofIndexAndPrimary [ shortValue ] [ SqlValue.Int 7L ] |> ok
    let longer = KeyBuilder.ofIndexAndPrimary [ longValue ] [ SqlValue.Int 7L ] |> ok
    // 生の接頭辞一致はより長い値にも当たる（startsWithPrefixの契約）。
    Assert.True(KeyBuilder.startsWithPrefix longer prefix)
    // 等値用の範囲は主キーが続くexactだけを通す。
    Assert.True(KeyBuilder.inEqualityPrefix prefix upper exact)
    Assert.True(KeyBuilder.inEqualityPrefix prefix upper prefix)
    Assert.False(KeyBuilder.inEqualityPrefix prefix upper longer)

    let textPrefix = KeyBuilder.ofValues [ SqlValue.Text "a" ] |> ok
    let textUpper = KeyBuilder.equalityPrefixUpper textPrefix

    let textLonger =
        KeyBuilder.ofIndexAndPrimary [ SqlValue.Text("a" + string (char 0) + "b") ] [ SqlValue.Int 1L ]
        |> ok

    Assert.True(KeyBuilder.startsWithPrefix textLonger textPrefix)
    Assert.False(KeyBuilder.inEqualityPrefix textPrefix textUpper textLonger)
