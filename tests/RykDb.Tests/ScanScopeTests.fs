// ===========================================================================
// ScanScope.fs — クエリ単位の資源台帳
// ===========================================================================

module RykDb.ScanScopeTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``ScanScope: 早期終了しても登録した走査を閉じられる`` () =
    let entries = sstEntries 3
    let mutable closed = false
    let close () = closed <- true
    let loadNext (_: int) = SstStepDone
    let scan = SstScan.ofArray entries 0 0 0 loadNext close
    let scope = ScanScope()
    let scoped = SstScan.filter (fun _ -> true) (SstScan.scoped scope scan)
    Assert.Equal(1, scope.ActiveCount)
    Assert.True((ok (SstScan.next scoped)).IsSome)
    Assert.Equal(1, scope.ActiveCount)
    scope.DisposeAll()
    Assert.Equal(0, scope.ActiveCount)
    Assert.True closed
    SstScan.dispose scoped

[<Fact>]
let ``ScanScope: 最後まで読むと登録が外れる`` () =
    let entries = sstEntries 2
    let scope = ScanScope()
    let scoped = SstScan.scoped scope (scanOfEntries entries)
    let got = ok (SstScan.toArray scoped)
    Assert.Equal<int>(2, got.Length)
    Assert.Equal(0, scope.ActiveCount)
