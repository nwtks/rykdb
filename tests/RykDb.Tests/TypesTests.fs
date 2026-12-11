// ===========================================================================
// Types.fs（3値論理・値の比較）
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
let ``SqlValue.ensureLoaded: Unloadedは結果境界でエラー`` () =
    Assert.Equal<SqlValue array>([| SqlValue.Int 1L |], ok (SqlValue.ensureLoaded [| SqlValue.Int 1L |]))

    expectErrorKind
        ErrorKind.InternalError
        "Unloaded が結果に漏れている"
        (SqlValue.ensureLoaded [| SqlValue.Int 1L; SqlValue.Unloaded |])

[<Fact>]
let ``SqlValueCompare.dataType: UnloadedはInternalError`` () =
    Assert.Equal<DataType>(DataType.Integer, ok (SqlValueCompare.dataType (SqlValue.Int 1L)))
    expectErrorKind ErrorKind.InternalError "Unloaded の型は取れない" (SqlValueCompare.dataType SqlValue.Unloaded)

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

[<Fact>]
let ``SqlValueCompare: asNumericはNaNと無限大を拒否する`` () =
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
let ``SqlValue.normalizeFloat: NaN以外はそのまま返す`` () =
    Assert.Equal(1.5, SqlValue.normalizeFloat 1.5)

[<Fact>]
let ``SqlValue.normalizeFloat: -0.0は +0.0に正規化される`` () =
    let negativeZero = System.BitConverter.Int64BitsToDouble 0x8000000000000000L
    Assert.Equal(0L, System.BitConverter.DoubleToInt64Bits(SqlValue.normalizeFloat negativeZero))
    Assert.Equal(0L, System.BitConverter.DoubleToInt64Bits(SqlValue.normalizeFloat 0.0))

    match SqlValue.vReal negativeZero with
    | SqlValue.Real f -> Assert.Equal(0L, System.BitConverter.DoubleToInt64Bits f)
    | other -> failActual "vReal が REAL ではありません" other

[<Fact>]
let ``SqlValue.toDisplayString: 各型`` () =
    Assert.Equal("NULL", SqlValue.toDisplayString SqlValue.Null)
    Assert.Equal("true", SqlValue.toDisplayString (SqlValue.Bool true))
    Assert.Equal("false", SqlValue.toDisplayString (SqlValue.Bool false))
    Assert.Equal("42", SqlValue.toDisplayString (SqlValue.Int 42L))
    Assert.Equal("2.5", SqlValue.toDisplayString (SqlValue.Real 2.5))
    Assert.Equal("hi", SqlValue.toDisplayString (SqlValue.Text "hi"))
    Assert.Equal("<blob 3 bytes>", SqlValue.toDisplayString (SqlValue.Blob [| 1uy; 2uy; 3uy |]))
    Assert.Equal("2026-01-02", SqlValue.toDisplayString (SqlValue.Date(System.DateOnly(2026, 1, 2))))

    Assert.Equal(
        "2026-01-02T03:04:05.000Z",
        SqlValue.toDisplayString (
            SqlValue.Timestamp(System.DateTimeOffset(System.DateTime(2026, 1, 2, 3, 4, 5, System.DateTimeKind.Utc)))
        )
    )

    Assert.Equal("1.5", SqlValue.toDisplayString (SqlValue.Decimal 1.5M))

    Assert.Equal(
        "11111111-1111-1111-1111-111111111111",
        SqlValue.toDisplayString (SqlValue.Uuid(System.Guid "11111111-1111-1111-1111-111111111111"))
    )

[<Fact>]
let ``SqlValue.coerce: Int -> Real`` () =
    match SqlValue.coerce DataType.Real (SqlValue.Int 3L) with
    | Ok(SqlValue.Real f) -> Assert.Equal(3.0, f)
    | other -> failActual "coerce Int->Real が想定外" other

[<Fact>]
let ``SqlValue.coerce: Realは数値と真偽値を受ける`` () =
    match SqlValue.coerce DataType.Real (SqlValue.Real 2.5) with
    | Ok(SqlValue.Real f) -> Assert.Equal(2.5, f)
    | other -> failActual "coerce Real->Real が想定外" other

    Assert.Equal(SqlValue.Real 1.0, ok (SqlValue.coerce DataType.Real (SqlValue.Bool true)))
    Assert.Equal(SqlValue.Real 0.0, ok (SqlValue.coerce DataType.Real (SqlValue.Bool false)))
    Assert.Equal(SqlValue.Real 2.5, ok (SqlValue.coerce DataType.Real (SqlValue.Decimal 2.5M)))
    expectErrorKind ErrorKind.TypeError "文字列は型エラー" (SqlValue.coerce DataType.Real (SqlValue.Text "1.0"))

[<Fact>]
let ``SqlValue.coerce: Booleanは0/1と真偽値だけ受ける`` () =
    Assert.Equal(SqlValue.Bool true, ok (SqlValue.coerce DataType.Boolean (SqlValue.Bool true)))
    Assert.Equal(SqlValue.Bool false, ok (SqlValue.coerce DataType.Boolean (SqlValue.Bool false)))
    Assert.Equal(SqlValue.Bool true, ok (SqlValue.coerce DataType.Boolean (SqlValue.Int 1L)))
    Assert.Equal(SqlValue.Bool false, ok (SqlValue.coerce DataType.Boolean (SqlValue.Int 0L)))
    Assert.Equal(SqlValue.Bool true, ok (SqlValue.coerce DataType.Boolean (SqlValue.Real 1.0)))
    Assert.Equal(SqlValue.Bool false, ok (SqlValue.coerce DataType.Boolean (SqlValue.Real 0.0)))
    expectErrorKind ErrorKind.TypeError "0/1 以外の整数は型エラー" (SqlValue.coerce DataType.Boolean (SqlValue.Int 2L))
    expectErrorKind ErrorKind.TypeError "0/1 以外の実数は型エラー" (SqlValue.coerce DataType.Boolean (SqlValue.Real 2.0))
    expectErrorKind ErrorKind.TypeError "文字列は型エラー" (SqlValue.coerce DataType.Boolean (SqlValue.Text "true"))

[<Fact>]
let ``SqlValue.coerce: Integerは整数的な値だけ受ける`` () =
    Assert.Equal(SqlValue.Int 1L, ok (SqlValue.coerce DataType.Integer (SqlValue.Bool true)))
    Assert.Equal(SqlValue.Int 0L, ok (SqlValue.coerce DataType.Integer (SqlValue.Bool false)))
    Assert.Equal(SqlValue.Int 3L, ok (SqlValue.coerce DataType.Integer (SqlValue.Real 3.0)))
    Assert.Equal(SqlValue.Int 4L, ok (SqlValue.coerce DataType.Integer (SqlValue.Decimal 4.0M)))
    expectErrorKind ErrorKind.TypeError "小数は型エラー" (SqlValue.coerce DataType.Integer (SqlValue.Real 3.5))
    expectErrorKind ErrorKind.TypeError "小数の DECIMAL は型エラー" (SqlValue.coerce DataType.Integer (SqlValue.Decimal 4.5M))
    expectErrorKind ErrorKind.TypeError "NaN は型エラー" (SqlValue.coerce DataType.Integer (SqlValue.Real System.Double.NaN))
    // int64の範囲外は飽和させず型エラー
    expectErrorKind ErrorKind.TypeError "正の範囲外" (SqlValue.coerce DataType.Integer (SqlValue.Real 1e30))
    expectErrorKind ErrorKind.TypeError "負の範囲外" (SqlValue.coerce DataType.Integer (SqlValue.Real -1e30))

    Assert.Equal(
        SqlValue.Int System.Int64.MinValue,
        ok (SqlValue.coerce DataType.Integer (SqlValue.Real -9223372036854775808.0))
    )

[<Fact>]
let ``SqlValue.coerce: Decimalは有限の数値だけ受ける`` () =
    Assert.Equal(SqlValue.Decimal 2.5M, ok (SqlValue.coerce DataType.Decimal (SqlValue.Decimal 2.5M)))
    Assert.Equal(SqlValue.Decimal 2M, ok (SqlValue.coerce DataType.Decimal (SqlValue.Int 2L)))
    Assert.Equal(SqlValue.Decimal 2.5M, ok (SqlValue.coerce DataType.Decimal (SqlValue.Real 2.5)))
    Assert.Equal(SqlValue.Decimal 1.0M, ok (SqlValue.coerce DataType.Decimal (SqlValue.Bool true)))
    Assert.Equal(SqlValue.Decimal 0.0M, ok (SqlValue.coerce DataType.Decimal (SqlValue.Bool false)))
    expectErrorKind ErrorKind.TypeError "NaN は型エラー" (SqlValue.coerce DataType.Decimal (SqlValue.Real System.Double.NaN))

    expectErrorKind
        ErrorKind.TypeError
        "Infinity は型エラー"
        (SqlValue.coerce DataType.Decimal (SqlValue.Real System.Double.PositiveInfinity))

    expectErrorKind ErrorKind.TypeError "decimal の範囲外は型エラー" (SqlValue.coerce DataType.Decimal (SqlValue.Real 1e30))
    expectErrorKind ErrorKind.TypeError "文字列は型エラー" (SqlValue.coerce DataType.Decimal (SqlValue.Text "1"))

[<Fact>]
let ``SqlValue.coerce: Text / Blob / Uuidへの変換`` () =
    Assert.Equal(SqlValue.Text "42", ok (SqlValue.coerce DataType.Text (SqlValue.Int 42L)))

    match SqlValue.coerce DataType.Blob (SqlValue.Blob [| 1uy |]) with
    | Ok(SqlValue.Blob b) -> Assert.Equal<byte array>([| 1uy |], b)
    | other -> failActual "coerce Blob->Blob が想定外" other

    match SqlValue.coerce DataType.Blob (SqlValue.Text "hi") with
    | Ok(SqlValue.Blob b) -> Assert.Equal<byte array>([| 104uy; 105uy |], b)
    | other -> failActual "coerce Text->Blob が想定外" other

    let g = System.Guid "11111111-1111-1111-1111-111111111111"
    Assert.Equal(SqlValue.Uuid g, ok (SqlValue.coerce DataType.Uuid (SqlValue.Uuid g)))
    Assert.Equal(SqlValue.Uuid g, ok (SqlValue.coerce DataType.Uuid (SqlValue.Text(g.ToString "D"))))
    expectErrorKind ErrorKind.TypeError "GUID でない文字列は型エラー" (SqlValue.coerce DataType.Uuid (SqlValue.Text "not-a-guid"))
    expectErrorKind ErrorKind.TypeError "整数は UUID にできない" (SqlValue.coerce DataType.Uuid (SqlValue.Int 1L))
    expectErrorKind ErrorKind.TypeError "整数は Blob にできない" (SqlValue.coerce DataType.Blob (SqlValue.Int 1L))

[<Fact>]
let ``SqlValue.coerce: Date / Timestampの相互変換とText解析`` () =
    let d = System.DateOnly(2026, 1, 2)

    let t =
        System.DateTimeOffset(System.DateTime(2026, 1, 2, 3, 4, 5, System.DateTimeKind.Utc))

    // TIMESTAMP -> DATEはUTCの日付、DATE -> TIMESTAMPはUTC午夜
    Assert.Equal(SqlValue.Date d, ok (SqlValue.coerce DataType.Date (SqlValue.Timestamp t)))

    Assert.Equal(
        SqlValue.Timestamp(System.DateTimeOffset(System.DateTime(2026, 1, 2, 0, 0, 0, System.DateTimeKind.Utc))),
        ok (SqlValue.coerce DataType.Timestamp (SqlValue.Date d))
    )

    // 同じ型はそのまま通る
    Assert.Equal(SqlValue.Date d, ok (SqlValue.coerce DataType.Date (SqlValue.Date d)))
    Assert.Equal(SqlValue.Timestamp t, ok (SqlValue.coerce DataType.Timestamp (SqlValue.Timestamp t)))

    // Textはyyyy-MM-ddとISO 8601を受け付ける
    Assert.Equal(SqlValue.Date d, ok (SqlValue.coerce DataType.Date (SqlValue.Text "2026-01-02")))
    Assert.Equal(SqlValue.Timestamp t, ok (SqlValue.coerce DataType.Timestamp (SqlValue.Text "2026-01-02T03:04:05Z")))
    expectErrorKind ErrorKind.TypeError "不正な日付文字列は型エラー" (SqlValue.coerce DataType.Date (SqlValue.Text "2026/01/02"))
    expectErrorKind ErrorKind.TypeError "不正な日時文字列は型エラー" (SqlValue.coerce DataType.Timestamp (SqlValue.Text "garbage"))
    expectErrorKind ErrorKind.TypeError "整数は日付にできない" (SqlValue.coerce DataType.Date (SqlValue.Int 1L))
    expectErrorKind ErrorKind.TypeError "整数は日時にできない" (SqlValue.coerce DataType.Timestamp (SqlValue.Int 1L))

[<Fact>]
let ``SqlValue.coerce: NULLはどの型へもNULLのまま`` () =
    Assert.Equal(SqlValue.Null, ok (SqlValue.coerce DataType.Integer SqlValue.Null))
    Assert.Equal(SqlValue.Null, ok (SqlValue.coerce DataType.Text SqlValue.Null))
    Assert.Equal(SqlValue.Null, ok (SqlValue.coerce DataType.Null (SqlValue.Int 1L)))

[<Fact>]
let ``SqlValue.coerce: 不変換はtypeError`` () =
    expectErrorKind ErrorKind.TypeError "型エラーになるはず" (SqlValue.coerce DataType.Integer (SqlValue.Text "x"))

[<Fact>]
let ``SqlValueCompare.typesComparable: compareValuesVと同じ組み合わせだけ比較できる`` () =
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
