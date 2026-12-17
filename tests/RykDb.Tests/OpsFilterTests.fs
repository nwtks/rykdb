// ===========================================================================
// OpsFilter.fsのテスト（filter）
// ===========================================================================

module RykDb.OpsFilterTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsFixtures

[<Fact>]
let ``filter: 未知の列は行が0件でも演算子の構築時にError`` () =
    // 入力が0行だと述語は一度も評価されない。
    // 列解決は構築時に検査し、行数に依存せずNameErrorにする。
    expectErrorKind ErrorKind.NameError "filter が OK になっています" (UnlimitedOps.filter schema2 (col "nope") Op.Empty)
