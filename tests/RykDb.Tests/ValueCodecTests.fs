// ===========================================================================
// ValueCodec.fsのテスト
// ===========================================================================

module RykDb.ValueCodecTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``ValueCodec.writeValues: UnloadedはInternalError`` () =
    expectErrorKind
        ErrorKind.InternalError
        "Unloaded を行値に符号化できてしまう"
        (ValueCodec.writeValues [ SqlValue.Int 1L; SqlValue.Unloaded ] Writer.Empty)

[<Fact>]
let ``ValueCodec.writeValuesTo: UnloadedはInternalError`` () =
    let out = Array.zeroCreate<byte> 64

    expectErrorKind
        ErrorKind.InternalError
        "Unloaded を行値に符号化できてしまう"
        (ValueCodec.writeValuesTo out 0 [| SqlValue.Unloaded |])

[<Fact>]
let ``ValueCodec: 全型の往復`` () =
    let values = Array.init 3000 (fun _ -> randomValue ())
    let w = ValueCodec.writeValues values Writer.Empty |> ok
    let got, _ = ok (ValueCodec.readValues (Cursor.create (Writer.toArray w)))
    Assert.Equal(values.Length, got.Length)

    for i in 0 .. values.Length - 1 do
        let a, b = values.[i], got.[i]

        let same =
            match a, b with
            | SqlValue.Real x, SqlValue.Real y -> System.Double.IsNaN x && System.Double.IsNaN y || x = y
            | SqlValue.Blob x, SqlValue.Blob y -> x = y
            | SqlValue.Timestamp x, SqlValue.Timestamp y -> x.UtcTicks = y.UtcTicks
            | _ -> a = b

        Assert.True(same, sprintf "往復に失敗: %s" (SqlLiteral.toSqlLiteral a))

[<Fact>]
let ``ValueCodec: 負のゼロは正のゼロと同じ符号化`` () =
    let negativeZero = System.BitConverter.Int64BitsToDouble 0x8000000000000000L

    let positive =
        ValueCodec.writeValues [ SqlValue.vReal 0.0; SqlValue.Decimal 0M ] Writer.Empty
        |> ok
        |> Writer.toArray

    let negative =
        ValueCodec.writeValues [ SqlValue.Real negativeZero; SqlValue.Decimal(-0.0M) ] Writer.Empty
        |> ok
        |> Writer.toArray

    Assert.Equal<byte array>(positive, negative)

    let got, _ = ok (ValueCodec.readValues (Cursor.create negative))

    match got with
    | [| SqlValue.Real f; SqlValue.Decimal d |] ->
        let bits = System.Decimal.GetBits d
        Assert.Equal(0L, System.BitConverter.DoubleToInt64Bits f)
        Assert.Equal(0u, uint32 bits.[3] &&& 0x80000000u)
    | other -> failActual "往復結果が想定外" other

[<Fact>]
let ``ValueCodec: 不明な型タグはCorruptionError`` () =
    // 要素数1 + 不明なタグ0x7F
    expectErrorKind ErrorKind.CorruptionError "不明な型タグはエラー" (ValueCodec.readValues (Cursor.create [| 1uy; 0x7Fuy |]))

[<Fact>]
let ``ValueCodec: 要素数が大きすぎるとCorruptionError`` () =
    let bytes = Writer.build [ Writer.varint (uint64 System.Int32.MaxValue + 1UL) ]
    expectErrorKind ErrorKind.CorruptionError "要素数が大きすぎる場合はエラー" (ValueCodec.readValues (Cursor.create bytes))

[<Fact>]
let ``ValueCodec: 要素数がカーソル残りを超えるとCorruptionError`` () =
    // 2^31-1個を宣言するが値は1バイトも無い。確保より先に弾かないと巨大な配列を確保する。
    let bytes = Writer.build [ Writer.varint (uint64 System.Int32.MaxValue - 1UL) ]
    expectErrorKind ErrorKind.CorruptionError "確保前に要素数をカーソル残りと突き合わせる" (ValueCodec.readValues (Cursor.create bytes))

    expectErrorKind
        ErrorKind.CorruptionError
        "マスク復号も同じ検査をする"
        (ValueCodec.readValuesMasked [| true |] (Cursor.create bytes))

[<Fact>]
let ``ValueCodec.readValues: スピル専用のUnloadedはCorruptionError`` () =
    let w = ok (ValueCodec.writeValuesSparse [| SqlValue.Unloaded |] Writer.Empty)
    let bytes = Writer.toArray w
    expectErrorKind ErrorKind.CorruptionError "永続データに Unloaded が現れている" (ValueCodec.readValues (Cursor.create bytes))

    match ValueCodec.readValuesSparse (Cursor.create bytes) with
    | Ok(values, _) ->
        match values.[0] with
        | SqlValue.Unloaded -> ()
        | other -> failActual "Unloaded ではない" other
    | Error e -> Assert.Fail(sprintf "sparse 復号が失敗しました: %s" (DbError.toDisplayString e))

[<Fact>]
let ``ValueCodec.readValuesMasked: 切り詰められた固定長値はCorruptionError`` () =
    let w =
        ok (ValueCodec.writeValues [| SqlValue.Int 1L; SqlValue.Decimal 2M |] Writer.Empty)

    let bytes = Writer.toArray w
    // 最後のDECIMAL（33バイト）を途中で切る。読まない列でも境界を確かめる。
    let truncated = Array.sub bytes 0 (bytes.Length - 10)

    expectErrorKind
        ErrorKind.CorruptionError
        "切り詰められた値を読み飛ばしている"
        (ValueCodec.readValuesMasked [| false; false |] (Cursor.create truncated))

[<Fact>]
let ``ValueCodec.managedBytes: 参照型とUTF-16を含む管理メモリの概算`` () =
    // 符号化サイズ（ファイルサイズ見積り）より大きい（SqlValue本体 + string/配列）
    let short = SqlValue.Text "abc"
    let long = SqlValue.Text(System.String('x', 300))

    Assert.True(ValueCodec.managedBytes short > ValueCodec.approximateBytes short)
    Assert.Equal(48 + 2 * 300, ValueCodec.managedBytes long)
    Assert.True(ValueCodec.managedBytes long > ValueCodec.managedBytes short)

    // 固定長は24バイト（NULLは共有インスタンスなので0）
    Assert.Equal(24, ValueCodec.managedBytes (SqlValue.Int 42L))
    Assert.Equal(32, ValueCodec.managedBytes (SqlValue.Decimal 1.5M))
    Assert.Equal(0, ValueCodec.managedBytes SqlValue.Null)

    // 行は配列ヘッダ24 + スロット8 × 列数 + 各値
    let row = [| SqlValue.Int 1L; SqlValue.Null |]
    Assert.Equal(24 + 8 * 2 + 24, ValueCodec.managedRowBytes row)
