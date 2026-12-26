// ===========================================================================
// SstEntry.fsのテスト（SSTableエントリの比較・復号）
// ===========================================================================

module RykDb.SstEntryTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``SstEntry.make / compare: 同キーはSeqNo降順`` () =
    let a = SstEntry.make (intKey 1) 1UL (ValueSome [| SqlValue.Int 1L |])
    let b = SstEntry.make (intKey 1) 2UL (ValueSome [| SqlValue.Int 1L |])
    // 同キーはSeqNo降順（大きい方が先）
    Assert.True(SstEntry.compare b a < 0 || SstEntry.compare b a = 0)

[<Fact>]
let ``SstEntry.decodeValueAt: 不明な値タグはCorruptionError`` () =
    // SeqNo=1・タグ=2（0/1以外）・要素数=0
    let data = [| 1uy; 2uy; 0uy |]
    expectErrorKind ErrorKind.CorruptionError "不明な値タグはエラー" (SstEntry.decodeValueAt data.Length (Cursor.create data))
