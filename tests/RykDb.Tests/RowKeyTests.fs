// ===========================================================================
// RowKey.fs（主キー・索引キーの符号化）
// ===========================================================================

module RykDb.RowKeyTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``RowKey.primary: 主キー列を符号化する`` () =
    let schema = peopleSchema
    let row = [| SqlValue.Int 7L; SqlValue.Text "alice"; SqlValue.Int 20L |]
    let k = RowKey.primary schema row |> ok
    Assert.True(k.Length > 0)
