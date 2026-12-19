// ===========================================================================
// StatementResult.fsのテスト（結果の行列表現）
// ===========================================================================

module RykDb.StatementResultTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``StatementResult.ToDisplayLines: 表示行はヘッダ・区切り・行を並べる`` () =
    Assert.Equal<string list>([ "(0 rows)" ], StatementResult.Empty.ToDisplayLines())

    let r: StatementResult =
        ok (StatementResult.ofRows 0 [| "a"; "b" |] [| [| SqlValue.Int 1L; SqlValue.Text "x" |] |])

    Assert.Equal<string list>([ "a | b"; "-----"; "  1, 'x'" ], r.ToDisplayLines())

[<Fact>]
let ``StatementResult.ToDisplayLines: 0行のSELECTでもヘッダと区切りは出る`` () =
    let r: StatementResult = ok (StatementResult.ofRows 0 [| "id"; "v" |] [||])
    Assert.Equal<string list>([ "id | v"; "------" ], r.ToDisplayLines())

[<Fact>]
let ``StatementResult.OfRows: Unloadedを含む行は拒否する`` () =
    expectErrorKind
        ErrorKind.InternalError
        "Unloaded を含む結果は作れない"
        (StatementResult.ofRows 0 [| "a" |] [| [| SqlValue.Unloaded |] |])
