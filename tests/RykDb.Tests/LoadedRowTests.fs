// ===========================================================================
// LoadedRow.fs（結果境界の行）
// ===========================================================================

// ===========================================================================
// Types.fs（3 値論理・値の比較）
// ===========================================================================

module RykDb.LoadedRowTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``LoadedRow.create: Unloaded を含む行は InternalError`` () =
    let loaded = ok (LoadedRow.create [| SqlValue.Int 1L; SqlValue.Null |])
    Assert.Equal(2, loaded.Length)
    Assert.Equal<SqlValue>(SqlValue.Int 1L, loaded.[0])
    Assert.Equal<SqlValue>(SqlValue.Null, loaded.[1])

    expectErrorKind
        ErrorKind.InternalError
        "Unloaded を含む行は結果にできない"
        (LoadedRow.create [| SqlValue.Int 1L; SqlValue.Unloaded |])
