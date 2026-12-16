// ===========================================================================
// Compaction.fsのテスト: Leveled compactionと不要バージョン回収（GC）
// ===========================================================================

module RykDb.CompactionTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 与えたエントリ列をSSTableとして書き、メタデータを返す。
let private mkSst (dir: string) (num: int64) (level: int) (entries: Entry list) =
    let sstEntries =
        entries
        |> List.map (fun e -> SstEntry.make e.Key e.SeqNo e.Value)
        |> List.toArray

    writeSstable dir num level 0.01 sstEntries.Length sstEntries |> ok

/// 書いたSSTableを開く（検証用。値は復号する）。
let private openBack (dir: string) (f: FileMetaData) =
    SstableReader.openPartial (FileMetaData.path dir f.FileNumber)
    >>= fun partial -> ret (SstableReader.rangeScanPartial [||] 0 partial)

/// compactionの入力用。値は復号せずスライスのまま渡す。
let private openBackRaw (dir: string) (f: FileMetaData) =
    SstableReader.openPartial (FileMetaData.path dir f.FileNumber)
    >>= fun partial -> ret (SstableReader.rangeScanPartialRaw [||] 0 partial)

/// 書いたSSTableを読み戻す（検証用）。
let private readBack (dir: string) (f: FileMetaData) = openBack dir f >>= SstScan.toArray

/// 閾値を全レベル0にして「最初の非空レベル」からcompactionさせる。
let private pickFirstLevel =
    { CompactionOptions.Defaults with
        MaxLevelBytes = Array.create Levels.Count 0L
    }

let private compact
    (dir: string)
    (version: Version)
    (options: CompactionOptions)
    (activeSnapshot: uint64)
    (nextFileNumber: FileNumber)
    (openScan: FileMetaData -> Result<SstScan, DbError>)
    =
    Compaction.compactSyncWithConfig
        dir
        version
        options
        activeSnapshot
        nextFileNumber
        openScan
        BlockCompression.None
        (BclStorageSync.Instance :> IStorageSync)
        None

let private compactWith
    (dir: string)
    (version: Version)
    (options: CompactionOptions)
    (activeSnapshot: uint64)
    (openScan: FileMetaData -> Result<SstScan, DbError>)
    (allocateFileNumber: unit -> FileNumber)
    (shouldStop: unit -> bool)
    =
    Compaction.compactWithConfig
        dir
        version
        options
        activeSnapshot
        openScan
        allocateFileNumber
        shouldStop
        BlockCompression.None
        (BclStorageSync.Instance :> IStorageSync)
        None

/// 1回compactして結果だけ返す。
let private compactAll (dir: string) (version: Version) (activeSnapshot: uint64) (options: CompactionOptions) =
    ok (compact dir version options activeSnapshot 100L (openBackRaw dir))

let private entryOf (i: int) =
    Entry.put (intKey i) (uint64 i) (intRow i)

/// snapshot以下で最も新しい版の値（tombstoneはNone）。
let private visibleValue (entries: SstEntry list) (snapshot: uint64) =
    entries
    |> List.filter (fun e -> SstEntry.seqNo e <= snapshot)
    |> List.sortByDescending SstEntry.seqNo
    |> List.tryHead
    |> Option.bind SstEntry.value

let private showValue =
    function
    | None -> "None"
    | Some(v: SqlValue array) -> v |> Array.map SqlLiteral.toSqlLiteral |> String.concat ","

[<Fact>]
let ``Compaction.gcGroup: 任意のsnapshotで可視行が変わらない`` () =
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
                             None
                         else
                             Some [| SqlValue.Int(int64 seqNo) |])
            ]
            |> List.sortWith (fun a b -> compare (SstEntry.seqNo b) (SstEntry.seqNo a))

        let newest = List.head entries
        let older = List.tail entries
        let activeSnapshot = uint64 (random.Next(0, n + 2))
        let dropTombstones = random.Next 2 = 0

        let kept, dropped, tombstones =
            Compaction.gcGroup activeSnapshot dropTombstones older newest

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

[<Fact>]
let ``Compaction.compactWith: 停止したら出力を残さず入力の走査を閉じる`` () =
    withDir "comp-stop" (fun dir ->
        let files = [ for i in 1..3 -> mkSst dir (int64 (10 + i)) 0 [ entryOf i ] ]
        let version = files |> List.fold (fun v f -> Version.addFile f v) Version.Empty

        // 2グループ目で1ファイル出力させ、3回目の判定で停止する。
        let options =
            { pickFirstLevel with
                L0CompactionTrigger = 3
                OutputFileTargetBytes = 1L
            }

        let checks = ref 0

        let shouldStop () =
            checks.Value <- checks.Value + 1
            checks.Value > 2

        let result, _ =
            compactWith dir version options 0UL (openBackRaw dir) (fun () -> 900L) shouldStop
            |> ok

        Assert.Equal(3, checks.Value)
        // 停止した回は何もinstallしない。
        Assert.Empty result.Added
        Assert.Empty result.Removed

        // 停止までに書いた出力は消え、入力だけが残る。
        let remaining =
            System.IO.Directory.GetFiles(dir, "*.sst")
            |> Array.map System.IO.Path.GetFileName
            |> Array.sort

        Assert.Equal<string array>([| "000011.sst"; "000012.sst"; "000013.sst" |], remaining)

        // 入力の走査を閉じていないと共有違反になる
        // （Linuxは開いたままでも削除できるため、この検査が無いとWindowsだけで露見する）。
        for num in [ 11L; 12L; 13L ] do
            use _ =
                new System.IO.FileStream(
                    FileMetaData.path dir num,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.ReadWrite,
                    System.IO.FileShare.None
                )

            ())

[<Fact>]
let ``Compaction.compactWith: 同一キーのグループ途中でも停止できる`` () =
    withDir "comp-stop-group" (fun dir ->
        // 同じキー1の版を別ファイルに置き、gatherがグループを畳んでいる途中で停止する。
        let files =
            [
                mkSst dir 21L 0 [ Entry.put (intKey 1) 2UL (intRow 2) ]
                mkSst dir 22L 0 [ Entry.put (intKey 1) 1UL (intRow 1) ]
            ]

        let version = files |> List.fold (fun v f -> Version.addFile f v) Version.Empty

        let options =
            { pickFirstLevel with
                L0CompactionTrigger = 2
            }

        let checks = ref 0

        let shouldStop () =
            checks.Value <- checks.Value + 1
            // pumpの先頭とnextGroupの先頭を通過し、gatherの先頭で停止する。
            checks.Value > 2

        let result, _ =
            compactWith dir version options 0UL (openBackRaw dir) (fun () -> 900L) shouldStop
            |> ok

        Assert.Empty result.Added
        Assert.Empty result.Removed

        let remaining =
            System.IO.Directory.GetFiles(dir, "*.sst")
            |> Array.map System.IO.Path.GetFileName
            |> Array.sort

        Assert.Equal<string array>([| "000021.sst"; "000022.sst" |], remaining)

        for num in [ 21L; 22L ] do
            use _ =
                new System.IO.FileStream(
                    FileMetaData.path dir num,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.ReadWrite,
                    System.IO.FileShare.None
                )

            ())

[<Fact>]
let ``Compaction.compact: ホットキーの多数の版はsnapshot以降の全版と境界の1版を残す`` () =
    withDir "compact-hot-key" (fun dir ->
        // 1つのキーに600版。ファイルを跨がせてマージ経路も通す。
        let versions = [ 1..600 ]
        let half = 300

        let file1 =
            mkSst
                dir
                1L
                0
                (versions
                 |> List.take half
                 |> List.rev
                 |> List.map (fun i -> Entry.put (intKey 1) (uint64 i) (intRow i)))

        let file2 =
            mkSst
                dir
                2L
                0
                (versions
                 |> List.skip half
                 |> List.rev
                 |> List.map (fun i -> Entry.put (intKey 1) (uint64 i) (intRow i)))

        let version = Version.Empty |> Version.addFile file1 |> Version.addFile file2
        let version = { version with NextFileNumber = 10L }

        let result, _ =
            compactAll
                dir
                version
                500UL
                { pickFirstLevel with
                    L0CompactionTrigger = 1
                }

        Assert.Single(result.Added) |> ignore
        let entries = ok (readBack dir (List.exactlyOne result.Added))
        // snapshotより新しい版（501〜600）と、snapshotが見る最新版（500）を残し、
        // それより古い版（1〜499）だけを落とす（版グループのストリーミング経路）。
        let expected = [ for i in 600..-1..500 -> uint64 i ]
        Assert.Equal<uint64 list>(expected, entries |> Array.toList |> List.map SstEntry.seqNo)
        Assert.Equal<int>(499, result.DroppedVersions)
        Assert.Equal(0, result.DroppedTombstones)
        // 可視行は変わらない（どのsnapshotでも同じ版が見える）。
        let keptEntries = Array.toList entries
        Assert.Equal("600", showValue (visibleValue keptEntries 600UL))
        Assert.Equal("550", showValue (visibleValue keptEntries 550UL))
        Assert.Equal("500", showValue (visibleValue keptEntries 500UL)))

[<Fact>]
let ``Compaction.compact: 同名キーは最新版と最古snapshotが見る版を残す`` () =
    withDir "comp-gc" (fun dir ->
        let f =
            mkSst
                dir
                10L
                1
                [
                    Entry.put (intKey 1) 5UL (intRow 5)
                    Entry.put (intKey 1) 3UL (intRow 3)
                    Entry.put (intKey 1) 1UL (intRow 1)
                    Entry.put (intKey 2) 2UL (intRow 2)
                ]

        let version = Version.addFile f Version.Empty
        let result, _ = compactAll dir version 4UL pickFirstLevel
        // snapshot 4が見るのはkey1のseq 3（SeqNo <= 4の最新）。
        // seq 1だけがどのsnapshotからも見えないので落ちる。
        Assert.Equal(1, result.DroppedVersions)
        Assert.Equal(0, result.DroppedTombstones)
        Assert.Equal<int64 list>([ 10L ], result.Removed |> List.map _.FileNumber)

        let out = List.exactlyOne result.Added
        Assert.Equal(2, out.Level)
        Assert.Equal(3L, out.EntryCount)

        let entries = ok (readBack dir out)
        Assert.Equal<int>(3, entries.Length)
        Assert.Equal<byte array>(intKey 1, SstEntry.key entries.[0])
        Assert.Equal<uint64>(5UL, SstEntry.seqNo entries.[0])
        Assert.Equal<byte array>(intKey 1, SstEntry.key entries.[1])
        Assert.Equal<uint64>(3UL, SstEntry.seqNo entries.[1])
        Assert.Equal<byte array>(intKey 2, SstEntry.key entries.[2]))

[<Fact>]
let ``Compaction.compact: snapshotが生きている版はGCしない`` () =
    withDir "comp-snap" (fun dir ->
        let f =
            mkSst
                dir
                10L
                1
                [
                    Entry.put (intKey 1) 5UL (intRow 5)
                    Entry.put (intKey 1) 3UL (intRow 3)
                    Entry.put (intKey 1) 1UL (intRow 1)
                ]

        let version = Version.addFile f Version.Empty
        // snapshot 2が見るのはseq 1。落とすとデータ損失になる。
        // seq 5, 3も将来のsnapshot用に残るので、何も落ちない。
        let result, _ = compactAll dir version 2UL pickFirstLevel
        Assert.Equal(0, result.DroppedVersions)

        let entries = ok (readBack dir (List.exactlyOne result.Added))
        Assert.Equal<int>(3, entries.Length)
        Assert.Equal<uint64>(5UL, SstEntry.seqNo entries.[0])
        Assert.Equal<uint64>(3UL, SstEntry.seqNo entries.[1])
        Assert.Equal<uint64>(1UL, SstEntry.seqNo entries.[2]))

[<Fact>]
let ``Compaction.compact: 新しい版があってもactive snapshotが見る旧版を残す`` () =
    withDir "comp-gc-visible" (fun dir ->
        let f =
            mkSst dir 10L 1 [ Entry.put (intKey 1) 10UL (intRow 10); Entry.put (intKey 1) 5UL (intRow 5) ]

        let version = Version.addFile f Version.Empty
        // snapshot 7はseq 10を見ない。seq 5が唯一の可視版になる。
        let result, _ = compactAll dir version 7UL pickFirstLevel
        Assert.Equal(0, result.DroppedVersions)

        let entries = ok (readBack dir (List.exactlyOne result.Added))
        Assert.Equal<int>(2, entries.Length)
        Assert.Equal<uint64>(10UL, SstEntry.seqNo entries.[0])
        Assert.Equal<uint64>(5UL, SstEntry.seqNo entries.[1]))

[<Fact>]
let ``Compaction.compact: active snapshotより古い版だけなら最新版以外を落とす`` () =
    withDir "comp-gc-optimal" (fun dir ->
        let f =
            mkSst dir 10L 1 [ Entry.put (intKey 1) 5UL (intRow 5); Entry.put (intKey 1) 3UL (intRow 3) ]

        let version = Version.addFile f Version.Empty
        // activeが無いときの境界はLastCommitSeqNo + 1。
        // 最新版5が境界以下なので、3はどのsnapshotからも見えない。
        let result, _ = compactAll dir version 6UL pickFirstLevel
        Assert.Equal(1, result.DroppedVersions)

        let entries = ok (readBack dir (List.exactlyOne result.Added))
        Assert.Equal<int>(1, entries.Length)
        Assert.Equal<uint64>(5UL, SstEntry.seqNo entries.[0]))

[<Fact>]
let ``Compaction.compact: 閾値を超えないレベルはcompactionしない`` () =
    withDir "comp-none" (fun dir ->
        let f = mkSst dir 10L 1 [ entryOf 1 ]
        let version = Version.addFile f Version.Empty
        // 既定の閾値（L1 = 10MiB）には遠く届かない
        let result, info = compactAll dir version 0UL CompactionOptions.Defaults
        Assert.Empty result.Added
        Assert.Empty result.Removed
        Assert.Equal(0, result.DroppedVersions)
        Assert.Equal(-1L, info.FileNumber)
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 10L)))

[<Fact>]
let ``Compaction.compact: 上のレベルの重なるファイルも入力に含める`` () =
    withDir "comp-inputs" (fun dir ->
        let f1 =
            mkSst dir 10L 1 [ entryOf 1; entryOf 2; Entry.put (intKey 3) 3UL (intRow 3) ]
        // key3でf1と重なるL2のファイル
        let f2 = mkSst dir 11L 2 [ Entry.put (intKey 3) 33UL (intRow 3); entryOf 4 ]
        let version = Version.Empty |> Version.addFile f1 |> Version.addFile f2
        let result, _ = compactAll dir version 10UL pickFirstLevel
        // 入力はL1のf1と、重なるL2のf2の両方
        Assert.Equal<int64 list>([ 10L; 11L ], result.Removed |> List.map _.FileNumber)
        // key3のseq 3はsnapshot 10が見る版なので残す（seq 33はそれより新しい）
        Assert.Equal(0, result.DroppedVersions)

        let out = List.exactlyOne result.Added
        Assert.Equal(2, out.Level)
        Assert.Equal(5L, out.EntryCount)

        let entries = ok (readBack dir out)
        Assert.Equal<int>(5, entries.Length)
        Assert.Equal<uint64>(1UL, SstEntry.seqNo entries.[0])
        Assert.Equal<uint64>(33UL, SstEntry.seqNo entries.[2]))

[<Fact>]
let ``Compaction.compact: 重ならない上のレベルファイルは入力に含めない`` () =
    withDir "comp-no-overlap" (fun dir ->
        // L1のキー域は5..6
        let f1 = mkSst dir 10L 1 [ entryOf 5; entryOf 6 ]
        // L2には下側（0）と上側（9）の、重ならないファイルを置く
        let below = mkSst dir 11L 2 [ entryOf 0 ]
        let above = mkSst dir 12L 2 [ entryOf 9 ]

        let version =
            Version.Empty
            |> Version.addFile f1
            |> Version.addFile below
            |> Version.addFile above

        let result, _ = compactAll dir version 0UL pickFirstLevel
        // 入力はL1のf1だけ。重ならないL2の2ファイルは入力に含めない
        Assert.Equal<int64 list>([ 10L ], result.Removed |> List.map _.FileNumber)
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 11L))
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 12L)))

[<Fact>]
let ``Compaction.compact: 入力の重なり閉包は入力外の古い版も取り込む`` () =
    withDir "comp-overlap-closure" (fun dir ->
        let selected =
            [ 1..32 ] |> List.map (fun i -> mkSst dir (int64 (10 + i)) 5 [ entryOf i ])

        let excluded = mkSst dir 99L 5 [ Entry.put (intKey 100) 3UL (intRow 100) ]

        let bottom =
            mkSst dir 200L 6 [ Entry.delete (intKey 1) 5UL; Entry.delete (intKey 100) 5UL ]

        let version =
            selected @ [ excluded; bottom ]
            |> List.fold (fun v f -> Version.addFile f v) Version.Empty

        let result, _ = compactAll dir version 6UL pickFirstLevel
        let removed = result.Removed |> List.map _.FileNumber |> List.sort
        Assert.Equal<int64 list>([ 11L .. 42L ] @ [ 99L; 200L ] |> List.sort, removed)
        Assert.Equal(2, result.DroppedVersions)
        Assert.Equal(2, result.DroppedTombstones)

        let entries =
            result.Added |> List.collect (fun f -> ok (readBack dir f) |> Array.toList)

        Assert.False(
            entries
            |> List.exists (fun e -> Bytes.compare (SstEntry.key e) (intKey 100) = 0),
            "入力外の古い値が残ると削除済みの行が復活する"
        ))

[<Fact>]
let ``Compaction.compact: 次レベルの広いファイルに合わせて同レベルのseedを広げる`` () =
    withDir "comp-overlap-expand" (fun dir ->
        let left = mkSst dir 10L 1 [ entryOf 1 ]
        let middle = mkSst dir 11L 1 [ entryOf 5; entryOf 6 ]
        let right = mkSst dir 12L 1 [ entryOf 10 ]
        let wide = mkSst dir 20L 2 [ entryOf 1; entryOf 5; entryOf 6; entryOf 10 ]

        let version =
            Version.Empty
            |> Version.addFile left
            |> Version.addFile middle
            |> Version.addFile right
            |> Version.addFile wide

        let options =
            { pickFirstLevel with
                MaxInputFiles = 1
            }

        let result, _ = compactAll dir version 0UL options
        let removed = result.Removed |> List.map _.FileNumber |> List.sort
        Assert.Equal<int64 list>([ 10L; 11L; 12L; 20L ], removed)

        let entries =
            result.Added |> List.collect (fun f -> ok (readBack dir f) |> Array.toList)

        for i in [ 1; 5; 6; 10 ] do
            Assert.True(
                entries |> List.exists (fun e -> Bytes.compare (SstEntry.key e) (intKey i) = 0),
                $"key {i} が出力にありません"
            ))

[<Fact>]
let ``Compaction.compact: 最下位レベルへの出力ではtombstoneを落とす`` () =
    withDir "comp-bottom" (fun dir ->
        let f =
            mkSst dir 10L 5 [ Entry.delete (intKey 1) 5UL; Entry.put (intKey 2) 2UL (intRow 2) ]

        let version = Version.addFile f Version.Empty
        // 全レベル閾値0 → L5が選ばれ、出力はL6（最下位）
        let result, _ = compactAll dir version 0UL pickFirstLevel
        Assert.Equal(0, result.DroppedVersions)
        Assert.Equal(1, result.DroppedTombstones)

        let out = List.exactlyOne result.Added
        Assert.Equal(Levels.Max, out.Level)

        let entries = ok (readBack dir out)
        Assert.Equal<int>(1, entries.Length)
        Assert.Equal<byte array>(intKey 2, SstEntry.key entries.[0]))

[<Fact>]
let ``Compaction.compact: 途中のレベルへの出力ではtombstoneを残す`` () =
    withDir "comp-keep-tomb" (fun dir ->
        let f =
            mkSst dir 10L 1 [ Entry.delete (intKey 1) 5UL; Entry.put (intKey 2) 2UL (intRow 2) ]

        let version = Version.addFile f Version.Empty
        // 出力はL2。まだ下に古い版が残りうるのでtombstoneは消せない
        let result, _ = compactAll dir version 0UL pickFirstLevel
        Assert.Equal(0, result.DroppedVersions)
        Assert.Equal(0, result.DroppedTombstones)

        let entries = ok (readBack dir (List.exactlyOne result.Added))
        Assert.Equal<int>(2, entries.Length)
        Assert.True(SstEntry.isDelete entries.[0]))

[<Fact>]
let ``Compaction.compact: 最下位レベルのcompactionでtombstoneだけなら出力しない`` () =
    withDir "comp-last-empty" (fun dir ->
        let f =
            mkSst dir 10L Levels.Max [ Entry.delete (intKey 1) 5UL; Entry.delete (intKey 2) 6UL ]

        let version = Version.addFile f Version.Empty
        // L6だけが閾値超え → 出力先もL6。tombstoneは全部落ちて空になる
        let result, info = compactAll dir version 0UL pickFirstLevel
        Assert.Empty result.Added
        Assert.Equal<int64 list>([ 10L ], result.Removed |> List.map _.FileNumber)
        Assert.Equal(0, result.DroppedVersions)
        Assert.Equal(2, result.DroppedTombstones)
        Assert.Equal(Levels.Max, info.Level)
        // 実ファイルの削除は呼び出し側（MANIFEST更新後）の責務
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 10L)))

[<Fact>]
let ``Compaction.compact: L0のファイル数が閾値に達したらL1へcompactionする`` () =
    withDir "comp-l0" (fun dir ->
        let files =
            [
                for i in 1..3 -> mkSst dir (int64 (10 + i)) 0 [ Entry.put (intKey i) (uint64 i) (intRow i) ]
            ]

        let version = files |> List.fold (fun v f -> Version.addFile f v) Version.Empty
        let before, _ = compactAll dir version 0UL CompactionOptions.Defaults
        Assert.Empty before.Added
        Assert.Equal(3, Version.filesAt 0 version |> Array.length)

        let fourth = mkSst dir 20L 0 [ Entry.put (intKey 4) 4UL (intRow 4) ]
        let version = Version.addFile fourth version
        let result, _ = compactAll dir version 0UL CompactionOptions.Defaults
        Assert.Equal<int64 list>([ 11L; 12L; 13L; 20L ], result.Removed |> List.map _.FileNumber |> List.sort)
        Assert.Equal(1, result.Added.Length)
        Assert.Equal(1, result.Added.[0].Level)
        Assert.Equal(4L, result.Added.[0].EntryCount))

[<Fact>]
let ``Compaction.compact: 古い版が残るなら最下位でもtombstoneを消さない`` () =
    withDir "comp-keep-old-tomb" (fun dir ->
        let f =
            mkSst dir 10L Levels.Max [ Entry.delete (intKey 1) 5UL; Entry.put (intKey 1) 3UL (intRow 1) ]

        let version = Version.addFile f Version.Empty
        let result, _ = compactAll dir version 0UL pickFirstLevel
        Assert.Equal(0, result.DroppedVersions)
        Assert.Equal(0, result.DroppedTombstones)

        let entries = ok (readBack dir (List.exactlyOne result.Added))
        Assert.Equal<int>(2, entries.Length)
        Assert.True(SstEntry.isDelete entries.[0])
        Assert.Equal<uint64>(3UL, SstEntry.seqNo entries.[1]))

[<Fact>]
let ``Compaction.compact: 出力はエントリ数ではなくOutputFileTargetBytesごとに分ける`` () =
    withDir "comp-split-bytes" (fun dir ->
        let text = String.replicate 2000 "x"

        let es =
            [ 1..5 ]
            |> List.map (fun i -> Entry.put (intKey i) (uint64 i) [| SqlValue.Text text |])

        let f = mkSst dir 10L 1 es
        let version = Version.addFile f Version.Empty

        // 1エントリ約2KB。
        // 目標5KBなら2 + 2 + 1に割れる。
        let options =
            { pickFirstLevel with
                OutputFileTargetBytes = 5000L
            }

        let result, _ = compactAll dir version 0UL options
        let counts = result.Added |> List.sortBy _.FileNumber |> List.map _.EntryCount
        Assert.Equal<int64 list>([ 2L; 2L; 1L ], counts))

[<Fact>]
let ``Compaction.compact: 同じキーの版は出力ファイルを跨がない`` () =
    withDir "comp-key-boundary" (fun dir ->
        let f =
            mkSst
                dir
                10L
                1
                [
                    Entry.put (intKey 1) 5UL (intRow 5)
                    Entry.put (intKey 1) 3UL (intRow 3)
                    Entry.put (intKey 1) 1UL (intRow 1)
                    Entry.put (intKey 2) 2UL (intRow 2)
                ]

        let version = Version.addFile f Version.Empty

        // 目標1バイト → キーが変わるたびにファイルを切り替える。
        let options =
            { pickFirstLevel with
                OutputFileTargetBytes = 1L
            }

        let result, _ = compactAll dir version 0UL options
        Assert.Equal(2, result.Added.Length)

        for out in result.Added do
            let entries = ok (readBack dir out)
            let keys = entries |> Array.map SstEntry.key |> Array.distinct
            Assert.Equal(1, keys.Length)

        // GCなしなので4版すべてが残る（どのファイルにも欠けない）。
        let all =
            result.Added |> List.collect (fun out -> ok (readBack dir out) |> Array.toList)

        Assert.Equal<int>(4, all.Length))

[<Fact>]
let ``Compaction.compact: 複数ブロックの入力をストリーミングで読み書きできる`` () =
    withDir "comp-blocks" (fun dir ->
        // 1ブロック128件なので400件は4ブロック（部分読みのバッチも跨ぐ）。
        let entries =
            [ 0..399 ]
            |> List.map (fun i -> Entry.put (intKey i) (uint64 (i + 1)) (intRow i))

        let f = mkSst dir 10L 1 entries
        let version = Version.addFile f Version.Empty
        let result, _ = compactAll dir version 0UL pickFirstLevel
        let out = List.exactlyOne result.Added
        Assert.Equal(400L, out.EntryCount)

        let read = ok (readBack dir out)
        Assert.Equal<int>(400, read.Length)
        Assert.Equal<int>(400, read |> Array.map SstEntry.key |> Array.distinct |> Array.length)

        let ordered =
            read
            |> Array.pairwise
            |> Array.forall (fun (a, b) -> Bytes.compare (SstEntry.key a) (SstEntry.key b) <= 0)

        Assert.True(ordered, "出力がキー昇順ではありません"))

[<Fact>]
let ``Compaction.compact: 多数の入力ファイルをストリーミングでマージする`` () =
    withDir "comp-many-files" (fun dir ->
        let perFile = 300

        let files =
            [ 0..3 ]
            |> List.map (fun fi ->
                let entries =
                    [ 0 .. perFile - 1 ]
                    |> List.map (fun i ->
                        let n = fi * perFile + i
                        Entry.put (intKey n) (uint64 (n + 1)) (intRow n))

                mkSst dir (int64 (10 + fi)) 0 entries)

        let version = files |> List.fold (fun v f -> Version.addFile f v) Version.Empty
        let result, _ = compactAll dir version 0UL CompactionOptions.Defaults
        // L0が閾値（4）に達したので1回でL1へ。
        let out = List.exactlyOne result.Added
        Assert.Equal(int64 (perFile * files.Length), out.EntryCount)

        let read = ok (readBack dir out)
        Assert.Equal(perFile * files.Length, read.Length)

        let ordered =
            read
            |> Array.pairwise
            |> Array.forall (fun (a, b) -> Bytes.compare (SstEntry.key a) (SstEntry.key b) <= 0)

        Assert.True(ordered, "マージ結果がキー昇順ではありません"))

[<Fact>]
let ``Compaction.compact: 出力の書き込みに失敗したらErrorを返す`` () =
    withDir "comp-write-fail" (fun dir ->
        let f = mkSst dir 10L 1 [ entryOf 1 ]
        let version = Version.addFile f Version.Empty
        // 存在しないディレクトリを出力先にする → 書き込みがIoErrorで失敗する
        let missing = System.IO.Path.Combine(dir, "missing")
        let r = compact missing version pickFirstLevel 0UL 100L (openBackRaw dir)
        expectErrorKind ErrorKind.IoError "書き込み失敗は IoError になる" r
        // 入力ファイルは消さない（削除は呼び出し側の責務）
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 10L)))

[<Fact>]
let ``Compaction.compact: 入力の読み込みに失敗したらそのエラーを返す`` () =
    withDir "comp-read-fail" (fun dir ->
        let f = fmd 10L 1 1 1
        let version = Version.addFile f Version.Empty
        let broken (_: FileMetaData) = err (DbError.corruption "壊れたSSTable")
        let r = compact dir version pickFirstLevel 0UL 100L broken
        expectErrorKind ErrorKind.CorruptionError "読み込みエラーはそのまま伝播する" r)

[<Fact>]
let ``Compaction.compact: L0が閾値超えでもL1が大きく超過していればL1を選ぶ`` () =
    withDir "comp-level-fairness" (fun dir ->
        let l0 = [ for i in 1..4 -> mkSst dir (int64 i) 0 [ entryOf i ] ]
        let l1 = [ mkSst dir 11L 1 [ entryOf 100 ] ]
        let version = l0 @ l1 |> List.fold (fun v f -> Version.addFile f v) Version.Empty

        let options =
            { pickFirstLevel with
                L0CompactionTrigger = 4
            }

        let result, _ = compactAll dir version 0UL options
        let removed = result.Removed |> List.map _.FileNumber |> Set.ofList
        Assert.True(Set.contains 11L removed, sprintf "L1 が選ばれませんでした: %A" removed)
        Assert.False(Set.contains 1L removed, sprintf "L0 が選ばれてしまいました: %A" removed))

[<Fact>]
let ``Compaction.compact: Smallest > Largestの入力はCorruptionErrorになる`` () =
    withDir "comp-broken-range" (fun dir ->
        // MANIFESTの破損でLargest < SmallestのファイルだけのVersion。
        // seed自身がinRangeを外れるためexpandの入力が空になり、
        // boundsOfがCorruptionErrorを返す。
        let broken = fmd 1L 0 2 1
        let version = Version.addFile broken Version.Empty
        // L0はファイル数が閾値以上でしか選ばれないため1にする。
        let options =
            { CompactionOptions.Defaults with
                L0CompactionTrigger = 1
            }

        let r = compact dir version options 0UL 100L (openBackRaw dir)
        expectErrorKind ErrorKind.CorruptionError "壊れたキー範囲は CorruptionError になる" r)
