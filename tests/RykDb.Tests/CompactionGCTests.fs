// ===========================================================================
// CompactionGC.fsのテスト: 同一キー版グループのGC（可視行の保存）
// ===========================================================================

module RykDb.CompactionGCTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// snapshot以下で最も新しい版の値（tombstoneはNone）。
let private visibleValue (entries: SstEntry list) (snapshot: uint64) =
    entries
    |> List.filter (fun e -> SstEntry.seqNo e <= snapshot)
    |> List.sortByDescending SstEntry.seqNo
    |> List.tryHead
    |> function
        | Some e -> SstEntry.value e
        | None -> ValueNone

let private showValue =
    function
    | ValueNone -> "None"
    | ValueSome(v: SqlValue array) -> v |> Array.map SqlLiteral.toSqlLiteral |> String.concat ","

[<Fact>]
let ``CompactionGC.gcGroup: 任意のsnapshotで可視行が変わらない`` () =
    let random = System.Random 20261113

    for _ in 1..300 do
        let n = random.Next(1, 8)

        let entries =
            [
                for seqNo in 1..n ->
                    SstEntry.make
                        (intKey 1)
                        (uint64 seqNo)
                        (if random.Next 3 = 0 then
                             ValueNone
                         else
                             ValueSome [| SqlValue.Int(int64 seqNo) |])
            ]
            |> List.sortWith (fun a b -> compare (SstEntry.seqNo b) (SstEntry.seqNo a))

        let newest = List.head entries
        let older = List.tail entries
        let activeSnapshot = uint64 (random.Next(0, n + 2))
        let dropTombstones = random.Next 2 = 0

        let kept, dropped, tombstones =
            CompactionGC.gcGroup activeSnapshot dropTombstones older newest

        // 件数の会計が合う（入力の全版が「残す / 捨てる / tombstoneを捨てる」のどれか）。
        Assert.Equal<int>(entries.Length, kept.Length + dropped + tombstones)
        // 残った版は入力の部分集合で、SeqNoが重複しない。
        Assert.Equal<int>(kept.Length, (kept |> List.map SstEntry.seqNo |> List.distinct).Length)

        Assert.True(
            kept
            |> List.forall (fun e -> entries |> List.exists (fun x -> SstEntry.seqNo x = SstEntry.seqNo e))
        )

        // activeSnapshot以降のどのsnapshotでも可視行が一致する。
        for snapshot in activeSnapshot .. uint64 n + 1UL do
            Assert.Equal<string>(showValue (visibleValue entries snapshot), showValue (visibleValue kept snapshot))
