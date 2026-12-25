// ===========================================================================
// OpsProject.fsのテスト（project）
// ===========================================================================

module RykDb.OpsProjectTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsFixtures

[<Fact>]
let ``project: 項目が空なら入力をそのまま返す`` () =
    let op = opOfRows [ row [ SqlValue.Int 1L ] ]

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (OpsProject.project schema2 schema2 [] [] op))
        )

    Assert.Equal<int>(1, rows.Length)
    Assert.Equal<int64>(1L, asInt rows.[0].[0])

[<Fact>]
let ``project: 未知の列は行が0件でも演算子の構築時にError`` () =
    // 入力が0行だと射影は一度も評価されない。
    // 列解決は構築時に検査し、行数に依存せずNameErrorにする。
    let item =
        {
            Expression = col "nope"
            Alias = None
        }

    expectErrorKind ErrorKind.NameError "project が OK になっています" (OpsProject.project schema2 schema2 [] [ item ] Op.Empty)
