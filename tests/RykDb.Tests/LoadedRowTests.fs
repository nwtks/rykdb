// ===========================================================================
// LoadedRow.fs（結果境界の行）
// ===========================================================================

module RykDb.LoadedRowTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``Row.ensureLoaded: Unloadedは結果境界でエラー`` () =
    Assert.Equal<SqlValue array>([| SqlValue.Int 1L |], ok (Row.ensureLoaded [| SqlValue.Int 1L |]))

    expectErrorKind
        ErrorKind.InternalError
        "Unloaded が結果に漏れている"
        (Row.ensureLoaded [| SqlValue.Int 1L; SqlValue.Unloaded |])

[<Fact>]
let ``LoadedRow.create: Unloadedを含む行はInternalError`` () =
    let loaded = ok (LoadedRow.create [| SqlValue.Int 1L; SqlValue.Null |])
    Assert.Equal(2, loaded.Length)
    Assert.Equal<SqlValue>(SqlValue.Int 1L, loaded.[0])
    Assert.Equal<SqlValue>(SqlValue.Null, loaded.[1])

    expectErrorKind
        ErrorKind.InternalError
        "Unloaded を含む行は結果にできない"
        (LoadedRow.create [| SqlValue.Int 1L; SqlValue.Unloaded |])
