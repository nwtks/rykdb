// ===========================================================================
// CostModel.fsのテスト（共有プリミティブ）
// ===========================================================================

module RykDb.CostModelTests

open Xunit
open RykDb.Core

[<Fact>]
let ``CostModel.spilledBuildRows: 収まらなければはみ出した割合だけ退避する`` () =
    // 無制限・収まる・はみ出す の3通り。
    Assert.Equal(0.0, CostModel.spilledBuildRows 100.0 10.0 -1.0, 3)
    Assert.Equal(0.0, CostModel.spilledBuildRows 10.0 10.0 1000.0, 3)
    Assert.Equal(50.0, CostModel.spilledBuildRows 100.0 10.0 500.0, 3)
