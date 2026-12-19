// ===========================================================================
// Reader.fsのテスト（プリミティブ読み出し）
// ===========================================================================

module RykDb.ReaderTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``Reader: 負のバイト数はCorruptionError`` () =
    expectErrorKind ErrorKind.CorruptionError "負のバイト数はエラー" (Reader.readBytes -1 (Cursor.create [| 1uy |]))

[<Fact>]
let ``Reader: 10バイトを超えるvarintはCorruptionError`` () =
    expectErrorKind
        ErrorKind.CorruptionError
        "長すぎる varint はエラー"
        (Reader.readVarint (Cursor.create (Array.create 10 0x80uy)))

[<Fact>]
let ``Reader: varintの10バイト目の値が1を超えるとCorruptionError`` () =
    // 9バイト目まで継続ビット、10バイト目のpayloadが1超だとuint64に収まらない。
    let bytes = Array.append (Array.create 9 0x80uy) [| 0x7Fuy |]
    expectErrorKind ErrorKind.CorruptionError "10バイト目の値が1を超えるとエラー" (Reader.readVarint (Cursor.create bytes))

[<Fact>]
let ``Reader: varintの10バイト目が1ならUInt64.MaxValueを読む`` () =
    let bytes = Array.append (Array.create 9 0xFFuy) [| 0x01uy |]
    Assert.Equal<uint64>(System.UInt64.MaxValue, ok (Reader.readVarint (Cursor.create bytes)) |> fst)

[<Fact>]
let ``Reader: Int32.MaxValueを超える長さ指定はCorruptionError`` () =
    let bytes = Writer.build [ Writer.varint (uint64 System.Int32.MaxValue + 1UL) ]
    expectErrorKind ErrorKind.CorruptionError "長すぎる長さ指定はエラー" (Reader.readLengthPrefixed (Cursor.create bytes))

[<Fact>]
let ``Reader: readItemsはn件読む`` () =
    let w =
        Writer.Empty
        |> Writer.writeByte 1uy
        |> Writer.writeByte 2uy
        |> Writer.writeByte 3uy
        |> Writer.toArray

    let c = Cursor.create w

    let items, c2 =
        ok (Reader.readItems (fun c -> Reader.readByte c |> Result.map (fun (b, c) -> int b, c)) 3UL c)

    Assert.Equal<int list>([ 1; 2; 3 ], items)
    Assert.True(Cursor.atEnd c2)

[<Fact>]
let ``Reader: readItemsはreadOneのエラーを伝播する`` () =
    expectErrorKind
        ErrorKind.CorruptionError
        "要素の読み取りエラーは伝播する"
        (Reader.readItems Reader.readByte 1UL (Cursor.create [||]))
