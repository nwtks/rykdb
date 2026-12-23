// ===========================================================================
// DurabilityImage — 電源断モデルの耐久画像（イベント適用とprefix再生）
// ===========================================================================

module RykDb.DurabilityImageTests

open Xunit
open RykDb.DurabilitySupport

let private text (value: string) =
    System.Text.Encoding.UTF8.GetBytes value

[<Fact>]
let ``DurabilityImage: 新規ファイルはディレクトリ同期まで耐久イメージに現れない`` () =
    let events =
        [
            DurabilityImage.FileSynced("000001.wal", text "wal-1")
            DurabilityImage.DirectorySynced(Map [ ("000001.wal", text "wal-1") ])
        ]

    let before = DurabilityImage.filesAfter Map.empty events 1
    Assert.True(before.IsEmpty, sprintf "ディレクトリ同期前の新規ファイルが見えています: %A" (before |> Map.keys |> Seq.toList))

    let after = DurabilityImage.filesAfter Map.empty events 2
    Assert.True(after.ContainsKey "000001.wal", "ディレクトリ同期後のファイルが見えません")
    Assert.True(after.["000001.wal"] = text "wal-1", "ディレクトリ同期後の内容が違います")

[<Fact>]
let ``DurabilityImage: 耐久済みファイルはSyncFileで内容が更新される`` () =
    let initial = Map [ ("000001.wal", text "v1") ]
    let events = [ DurabilityImage.FileSynced("000001.wal", text "v2") ]
    let image = DurabilityImage.filesAfter initial events 1
    Assert.Equal<int>(1, image.Count)
    Assert.True(image.["000001.wal"] = text "v2", "SyncFile の内容が耐久イメージに反映されていません")

[<Fact>]
let ``DurabilityImage: ディレクトリ同期のスナップショットで削除と新規作成が確定する`` () =
    let initial = Map [ "a.sst", text "a"; "b.sst", text "b" ]

    let events =
        [
            DurabilityImage.DirectorySynced(Map [ "a.sst", text "a"; "c.sst", text "c" ])
        ]

    let image = DurabilityImage.filesAfter initial events 1
    Assert.Equal<string list>([ "a.sst"; "c.sst" ], image |> Map.keys |> Seq.toList)
    Assert.False(image.ContainsKey "b.sst", "削除が耐久イメージに反映されていません")
    Assert.True(image.["c.sst"] = text "c", "新規ファイルが耐久イメージにありません")

[<Fact>]
let ``DurabilityImage: イベントprefixごとに耐久イメージが再生できる`` () =
    let initial = Map [ ("base", text "0") ]

    let events =
        [
            DurabilityImage.FileSynced("000001.wal", text "1")
            DurabilityImage.DirectorySynced(Map [ "base", text "0"; "000001.wal", text "1" ])
            DurabilityImage.DirectorySynced(Map [ "base", text "0"; "000001.wal", text "2" ])
        ]

    let k0 = DurabilityImage.filesAfter initial events 0
    let k1 = DurabilityImage.filesAfter initial events 1
    let k2 = DurabilityImage.filesAfter initial events 2
    let k3 = DurabilityImage.filesAfter initial events 3
    Assert.Equal<string list>([ "base" ], k0 |> Map.keys |> Seq.toList)
    Assert.Equal<string list>([ "base" ], k1 |> Map.keys |> Seq.toList)
    Assert.Equal<string list>([ "000001.wal"; "base" ], k2 |> Map.keys |> Seq.toList)
    Assert.True(k2.["000001.wal"] = text "1", "prefix 2 の内容が違います")
    Assert.True(k3.["000001.wal"] = text "2", "prefix 3 の内容が違います")
