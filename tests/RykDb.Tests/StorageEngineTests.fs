// ===========================================================================
// StorageEngine.fs
// ===========================================================================

module RykDb.StorageEngineTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private withEngine (dir: string) (f: StorageEngine -> unit) =
    let engine =
        ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

    f engine

/// 与えたエントリ列をSSTableとして書き、メタデータを返す。
let private mkSst (dir: string) (num: int64) (level: int) (entries: Entry list) =
    let sstEntries =
        entries
        |> List.map (fun e -> SstEntry.make e.Key e.SeqNo e.Value)
        |> List.toArray

    writeSstable dir num level 0.01 sstEntries.Length sstEntries |> ok

/// SSTableの本文を書き換え、メタデータ・Footerのチェックサムを合わせ直す。
/// 「開けるが中身が壊れたファイル」を作る
/// （FooterSize = 84、metadata checksumは +76、Footer checksumは +80）。
let private patchSstable (dir: string) (fileNumber: FileNumber) (patch: byte array -> unit) =
    let path = FileMetaData.path dir fileNumber
    let data = System.IO.File.ReadAllBytes path
    let footerStart = data.Length - SstFormat.FooterSize

    let readI64 offset =
        [ 0..7 ]
        |> List.fold (fun acc i -> acc ||| (int64 data.[data.Length - SstFormat.FooterSize + offset + i] <<< i * 8)) 0L

    let writeU32 offset (value: uint32) =
        for i in 0..3 do
            data.[footerStart + offset + i] <- byte (value >>> i * 8 &&& 0xFFu)

    patch data
    let metadataOffset = int (readI64 52)
    let indexOffset = int (readI64 20)
    let indexLength = int (readI64 28)

    let metadataChecksum =
        Hashing.checksumRange data metadataOffset (indexOffset + indexLength - metadataOffset)

    writeU32 76 metadataChecksum

    let footerChecksum =
        Hashing.checksum (Array.sub data footerStart (SstFormat.FooterSize - 4))

    writeU32 (SstFormat.FooterSize - 4) footerChecksum

    System.IO.File.WriteAllBytes(path, data)

/// キー1..2のファイル（10）とキー3..4のファイル（11）を作り、11のマジックを
/// 壊す（`Sstable.openPartial` が失敗する＝開封時に検出される壊れたファイル）。
/// <remarks>
/// `writeSstable` は書き込み時に `ReadInfo` を作るので、書き込み後にファイルを壊しても
/// そのままでは気付かない。ここでは「MANIFESTから復元したファイル」と同じ状態
/// （`ReadInfo = None`）にして、必要なときに開く経路を検査する。
/// </remarks>
let private twoFilesWithBrokenSecond (dir: string) =
    let f1 =
        mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1); Entry.put (intKey 2) 2UL (intRow 2) ]

    let f2 =
        mkSst dir 11L 0 [ Entry.put (intKey 3) 3UL (intRow 3); Entry.put (intKey 4) 4UL (intRow 4) ]

    patchSstable dir 11L (fun data -> data.[data.Length - SstFormat.FooterSize] <- 0x00uy)

    let f2 = { f2 with ReadInfo = None }
    f1, f2

[<Fact>]
let ``StorageEngineRead.getAtMasked: 古いsnapshotはSSTable内の見える版まで戻る`` () =
    withDir "se-snapshot" (fun dir ->
        withEngine dir (fun engine ->
            let f =
                mkSst dir 10L 0 [ Entry.put (intKey 1) 5UL (intRow 5); Entry.put (intKey 1) 3UL (intRow 3) ]

            let engine =
                { engine with
                    Version = Version.addFile f Version.Empty
                }

            // snapshot 4には最新版seq5は見えず、1つ古いseq3が見える
            match ok (StorageEngineRead.getAtMasked (intKey 1) [| true |] (Some 4UL) engine) with
            | Some e -> Assert.Equal<uint64>(3UL, SstEntry.seqNo e)
            | None -> Assert.Fail "seq3 が見えるはず"))

/// 走査はtombstoneを結果に含めず、ポイント検索は「削除」をValue = Noneで返す。
/// <remarks>
/// `Dml` のoverlayは「走査はtombstoneを返さない」ことを前提にしている
/// （返ってきたら捨てる防御分岐はあるが、通常経路では通らない）。
/// ポイント検索は最新版が削除なら `Value = None` を返し、`RowStoreScan.getAtMasked` がNoneにする。
/// memtableとSSTableの両方で、その契約を固定する。
/// </remarks>
[<Fact>]
let ``StorageEngine: 走査はtombstoneを返さず、ポイント検索は削除をValue = Noneで返す`` () =
    withDir "se-tombstone" (fun dir ->
        withEngine dir (fun engine ->
            // memtable: 1は生存、2は削除（seq 3が最新）
            let engine =
                ok (
                    StorageEngineWrite.writeBatch
                        [|
                            Entry.put (intKey 1) 1UL (intRow 1)
                            Entry.put (intKey 2) 2UL (intRow 2)
                            Entry.delete (intKey 2) 3UL
                        |]
                        engine
                )

            let keysOf scan =
                ok scan |> SstScan.toArray |> ok |> Array.toList |> List.map SstEntry.key

            let expectTombstone key (engine: StorageEngine) =
                match ok (StorageEngineRead.getAtMasked key [| true |] None engine) with
                | Some e ->
                    Assert.True((SstEntry.value e).IsNone, sprintf "tombstone ではなく値が返りました: %A" (SstEntry.key e))
                | None -> Assert.Fail "エンジンは tombstone を Value = None で返すはず"

            Assert.Equal<byte array list>(
                [ intKey 1 ],
                keysOf (StorageEngineRead.scanAtValues [||] 0 None true engine)
            )

            Assert.Equal<byte array list>(
                [ intKey 1 ],
                keysOf (StorageEngineRead.scanAtMasked [||] 0 [| true |] None engine)
            )

            expectTombstone (intKey 2) engine

            // SSTable: 3は削除だけ、4は生存、5は値の後に削除（最新がtombstone）。
            // 並びは「キー昇順・同一キーはSeqNo降順」。
            let f =
                mkSst
                    dir
                    10L
                    0
                    [
                        Entry.delete (intKey 3) 5UL
                        Entry.put (intKey 4) 4UL (intRow 4)
                        Entry.delete (intKey 5) 7UL
                        Entry.put (intKey 5) 6UL (intRow 6)
                    ]

            let engine =
                { engine with
                    Version = Version.addFile f engine.Version
                }

            Assert.Equal<byte array list>(
                [ intKey 1; intKey 4 ],
                keysOf (StorageEngineRead.scanAtValues [||] 0 None true engine)
            )

            expectTombstone (intKey 3) engine
            expectTombstone (intKey 5) engine))

[<Fact>]
let ``StorageEngineRead.getAtMasked: 壊れたブロックはCorruptionError`` () =
    withDir "se-bad-block" (fun dir ->
        withEngine dir (fun engine ->
            let f =
                mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1); Entry.put (intKey 2) 2UL (intRow 2) ]

            // ブロック末尾のチェックサムを壊す（Footerのチェックサムは合わせ直す）
            let block = (ok (SstReader.openPartial (FileMetaData.path dir 10L))).Index.[0]

            patchSstable dir 10L (fun data ->
                let at = block.Offset + block.Length - 4
                data.[at] <- 0xFFuy
                data.[at + 1] <- 0xFFuy
                data.[at + 2] <- 0xFFuy
                data.[at + 3] <- 0x00uy)

            let engine =
                { engine with
                    Version = Version.addFile f Version.Empty
                }

            expectErrorKind
                ErrorKind.CorruptionError
                "壊れたブロックは CorruptionError"
                (StorageEngineRead.getAtMasked (intKey 1) [||] None engine)))

[<Fact>]
let ``StorageEngineRead.scanAtValues: 多数のファイルをキー昇順にマージする`` () =
    withDir "se-many-files" (fun dir ->
        withEngine dir (fun engine ->
            // 32ファイル × 2エントリ。左偏ヒープのマージ（明示スタック）を多ソースで通す。
            let files =
                [ 1..32 ]
                |> List.map (fun i ->
                    mkSst
                        dir
                        (int64 (100 + i))
                        0
                        [
                            Entry.put (intKey (i * 2)) (uint64 i) (intRow (i * 2))
                            Entry.put (intKey (i * 2 + 100)) (uint64 i) (intRow (i * 2 + 100))
                        ])

            let engine =
                { engine with
                    Version = List.fold (fun v f -> Version.addFile f v) Version.Empty files
                }

            let got =
                ok (StorageEngineRead.scanAtValues [||] 0 None true engine)
                |> SstScan.toArray
                |> ok

            let expected = [ 2..2..64 ] @ [ 102..2..164 ]
            Assert.Equal(expected.Length, got.Length)

            expected
            |> List.iteri (fun i n ->
                Assert.True(Bytes.compare (SstEntry.key got.[i]) (intKey n) = 0, sprintf "位置 %d が %d ではありません" i n))))

[<Fact>]
let ``StorageEngineRead.scanAtMasked: memtableが空でもSSTableだけを走査できる`` () =
    withDir "se-file-only" (fun dir ->
        withEngine dir (fun engine ->
            // Close後や再オープン直後は「SSTableだけ / memtable空」になる。
            // 未オープンのファイルを開いたらpendingから外さないと、毎行開き直して無限に積む。
            let f =
                mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1); Entry.put (intKey 2) 2UL (intRow 2) ]

            let engine =
                { engine with
                    Version = Version.Empty |> Version.addFile f
                }

            let got =
                ok (StorageEngineRead.scanAtMasked [||] 0 [| true |] None engine)
                |> SstScan.toArray
                |> ok

            Assert.Equal(2, got.Length)
            Assert.Equal<byte array>(intKey 1, SstEntry.key got.[0])
            Assert.Equal<byte array>(intKey 2, SstEntry.key got.[1])))

[<Fact>]
let ``StorageEngineRead.scanAtMasked: 先頭1件だけなら全件を実体化しない`` () =
    withDir "se-lazy-pull" (fun dir ->
        withEngine dir (fun engine ->
            // 2000件 = 16ブロック。先頭1件の走査が全ブロックを読まないことを確保量で見る。
            let entries =
                [ for i in 0..1999 -> Entry.put (intKey i) (uint64 (i + 1)) (intRow i) ]

            let f = mkSst dir 10L 0 entries

            let engine =
                { engine with
                    Version = Version.Empty |> Version.addFile f
                }

            // SstReadInfoの読み込みを先に済ませる（計測からindex/Bloomの解析を除く）。
            let all =
                ok (StorageEngineRead.scanAtMasked [||] 0 [||] None engine)
                |> SstScan.toArray
                |> ok

            Assert.Equal<int>(2000, all.Length)

            let before = System.GC.GetAllocatedBytesForCurrentThread()

            let first =
                ok (StorageEngineRead.scanAtMasked [||] 1 [||] None engine)
                |> SstScan.toArray
                |> ok

            let firstBytes = System.GC.GetAllocatedBytesForCurrentThread() - before
            let fullBefore = System.GC.GetAllocatedBytesForCurrentThread()

            let full =
                ok (StorageEngineRead.scanAtMasked [||] 0 [||] None engine)
                |> SstScan.toArray
                |> ok

            let fullBytes = System.GC.GetAllocatedBytesForCurrentThread() - fullBefore
            Assert.Equal<int>(1, first.Length)
            Assert.Equal<int>(2000, full.Length)

            Assert.True(
                firstBytes < fullBytes / 10L,
                sprintf "先頭 1件の確保 %d バイトが全件 %d バイトに対して大きすぎます" firstBytes fullBytes
            )))

[<Fact>]
let ``StorageEngineRead.scanAtMasked: limitの終端で走査のファイルを閉じる`` () =
    withDir "se-limit-close" (fun dir ->
        withEngine dir (fun engine ->
            let f =
                mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1); Entry.put (intKey 2) 2UL (intRow 2) ]

            let engine =
                { engine with
                    Version = Version.Empty |> Version.addFile f
                }

            let scan = ok (StorageEngineRead.scanAtMasked [||] 1 [| true |] None engine)

            let rest =
                match SstScan.nextStep scan with
                | SstStepEntry(_, rest) -> rest
                | _ -> failwith "1 行目が取れませんでした"

            // limitの終端。ScanScopeを持たない呼び出しでもここで閉じる。
            match SstScan.nextStep rest with
            | SstStepDone -> ()
            | _ -> Assert.Fail "limit 1 の終端が None ではありませんでした"

            // SSTableのFileStreamが残っていないことを、FileShare.Noneで開き直して確かめる。
            use _ =
                new System.IO.FileStream(
                    FileMetaData.path dir 10L,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.Read,
                    System.IO.FileShare.None
                )

            ()))

[<Fact>]
let ``StorageEngineRead.scanAtMasked: limit 1は後続の壊れたファイルを開かない`` () =
    withDir "se-lazy-open" (fun dir ->
        withEngine dir (fun engine ->
            let f1, f2 = twoFilesWithBrokenSecond dir

            let engine =
                { engine with
                    Version = Version.Empty |> Version.addFile f1 |> Version.addFile f2
                }

            // 先頭1行はファイル10だけで足りる。ファイル11の下限はキー3なので開かない。
            let scanned =
                ok (StorageEngineRead.scanAtMasked (intKey 1) 1 [| true |] None engine)
                |> SstScan.toArray
                |> ok

            Assert.Equal(1, scanned.Length)
            Assert.Equal(0, Bytes.compare (SstEntry.key scanned.[0]) (intKey 1))

            // 全4行が必要ならファイル11を開くので、壊れていることを検出できる。
            expectErrorKind
                ErrorKind.CorruptionError
                "必要なファイルの破損は検出する"
                (ok (StorageEngineRead.scanAtMasked (intKey 1) 10 [| true |] None engine)
                 |> SstScan.toArray)))

[<Fact>]
let ``StorageEngineRead.scanAtMasked: 制限なしの走査も読んだ時点で破損を検出する`` () =
    withDir "se-lazy-open" (fun dir ->
        withEngine dir (fun engine ->
            let f1, f2 = twoFilesWithBrokenSecond dir

            let engine =
                { engine with
                    Version = Version.Empty |> Version.addFile f1 |> Version.addFile f2
                }

            // 走査はpullなので、呼び出し時ではなく列挙が壊れたファイルに
            // 到達した時点でResultがErrorになる。
            expectErrorKind
                ErrorKind.CorruptionError
                "制限なしの走査は壊れたファイルを検出する"
                (ok (StorageEngineRead.scanAtMasked [||] 0 [||] None engine) |> SstScan.toArray)))

[<Fact>]
let ``StorageEngineRead.scanAtMasked: 欠落ファイルは必要になった時点で検出する`` () =
    withDir "se-missing-open" (fun dir ->
        withEngine dir (fun engine ->
            let f1, f2 = twoFilesWithBrokenSecond dir
            System.IO.File.Delete(FileMetaData.path dir 11L)

            let engine =
                { engine with
                    Version = Version.Empty |> Version.addFile f1 |> Version.addFile f2
                }

            // limit 1はファイル11を必要としないので、欠落していても先頭1行は返せる。
            let scanned =
                ok (StorageEngineRead.scanAtMasked (intKey 1) 1 [||] None engine)
                |> SstScan.toArray
                |> ok

            Assert.Equal(1, scanned.Length)
            // 全行が必要ならファイル11を開こうとしてIoErrorになる。
            expectErrorKind
                ErrorKind.IoError
                "欠落ファイルは必要になれば検出する"
                (ok (StorageEngineRead.scanAtMasked (intKey 1) 10 [||] None engine)
                 |> SstScan.toArray)))

[<Fact>]
let ``StorageEngineRead.getAtMasked / scanAtMasked: 必要なブロックだけを部分読みする`` () =
    withDir "se-partial-blocks" (fun dir ->
        withEngine dir (fun engine ->
            // 300件 = 3ブロック（128件ずつ）
            let entries =
                [ for i in 0..299 -> Entry.put (intKey i) (uint64 (i + 1)) (intRow i) ]

            let f = mkSst dir 10L 0 entries

            // 2番目のブロックの内部を壊す（ブロックのチェックサムも合わなくなる）。
            let path = FileMetaData.path dir 10L
            let reader = ok (SstReader.openPartial path)
            let block = reader.Index.[1]
            let data = System.IO.File.ReadAllBytes path
            data.[block.Offset + 2] <- data.[block.Offset + 2] ^^^ 0xFFuy
            System.IO.File.WriteAllBytes(path, data)
            System.IO.File.SetLastWriteTimeUtc(path, System.DateTime.UtcNow.AddSeconds 1.0)

            let engine =
                { engine with
                    Version = Version.Empty |> Version.addFile f
                }

            // ブロック0のキーは読める
            Assert.True((ok (StorageEngineRead.getAtMasked (intKey 1) [||] None engine)).IsSome)
            // ブロック1のキーは壊れている
            expectErrorKind
                ErrorKind.CorruptionError
                "必要なブロックの破損は検出する"
                (StorageEngineRead.getAtMasked (intKey 200) [||] None engine)
            // limit 5はブロック0だけで足りる
            let five =
                ok (StorageEngineRead.scanAtMasked [||] 5 [||] None engine)
                |> SstScan.toArray
                |> ok

            Assert.Equal<int>(5, five.Length)
            // 全件走査は壊れたブロックのチェックサムで検出する
            expectErrorKind
                ErrorKind.CorruptionError
                "全件走査は壊れたブロックを検出する"
                (ok (StorageEngineRead.scanAtMasked [||] 0 [||] None engine) |> SstScan.toArray)))

[<Fact>]
let ``StorageEngineWrite.maybeFlush: flush後にcompactionが不要ならcompactOnceはnoopで返す`` () =
    withDir "se-mf-noop" (fun dir ->
        withEngine dir (fun engine ->
            let engine = { engine with MemLimitBytes = 1 }

            let engine =
                ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 1) 1UL (intRow 1) |] engine)

            let after, _ = ok (StorageEngineWrite.maybeFlush engine)
            // flushした1ファイルがL0に残り、compactionは走っていない
            Assert.Equal(1, (Version.filesAt 0 after.Version).Length)))

[<Fact>]
let ``StorageEngineWrite.maybeFlush: 4本目のL0でcompactOnceがL0→L1 compactionを実行する`` () =
    withDir "se-mf-run" (fun dir ->
        withEngine dir (fun engine ->
            let f1 = mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1) ]
            let f2 = mkSst dir 11L 0 [ Entry.put (intKey 2) 2UL (intRow 2) ]
            let f3 = mkSst dir 12L 0 [ Entry.put (intKey 3) 3UL (intRow 3) ]

            let version =
                Version.Empty |> Version.addFile f1 |> Version.addFile f2 |> Version.addFile f3

            let version = { version with NextFileNumber = 100L }

            let engine =
                { engine with
                    Version = version
                    MemLimitBytes = 1
                    DeferDeletes = false
                }

            let engine =
                ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 4) 4UL (intRow 4) |] engine)

            let after, _ = ok (StorageEngineWrite.maybeFlush engine)
            // compactionが走り、L0は空、L1にファイルが存在する
            Assert.Equal(0, (Version.filesAt 0 after.Version).Length)
            Assert.True((Version.filesAt 1 after.Version).Length > 0)
            // 元の3ファイルはディスクから削除される
            Assert.False(System.IO.File.Exists(FileMetaData.path dir 10L))
            Assert.False(System.IO.File.Exists(FileMetaData.path dir 11L))
            Assert.False(System.IO.File.Exists(FileMetaData.path dir 12L))))

[<Fact>]
let ``StorageEngineWrite.maybeFlush: compactionが失敗してもflush後のengineを返す`` () =
    withDir "se-mf-err" (fun dir ->
        withEngine dir (fun engine ->
            let f1 = mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1) ]
            let f2 = mkSst dir 11L 0 [ Entry.put (intKey 2) 2UL (intRow 2) ]
            let f3 = mkSst dir 12L 0 [ Entry.put (intKey 3) 3UL (intRow 3) ]
            // チェックサムを合わせずに1バイト壊す
            let path = FileMetaData.path dir 11L
            let data = System.IO.File.ReadAllBytes path
            data.[0] <- data.[0] ^^^ 0xFFuy
            System.IO.File.WriteAllBytes(path, data)

            let version =
                Version.Empty |> Version.addFile f1 |> Version.addFile f2 |> Version.addFile f3

            let version = { version with NextFileNumber = 100L }

            let engine =
                { engine with
                    Version = version
                    MemLimitBytes = 1
                }

            let engine =
                ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 4) 4UL (intRow 4) |] engine)

            let after, compactionError = ok (StorageEngineWrite.maybeFlush engine)
            // flushは成功している（memtableは空、L0に4本）
            Assert.True(Memtable.isEmpty after.Mem)
            Assert.Equal(4, (Version.filesAt 0 after.Version).Length)
            // compactionの失敗は診断として返る
            Assert.True compactionError.IsSome
            // 入力ファイルは削除されない
            Assert.True(System.IO.File.Exists(FileMetaData.path dir 10L))
            Assert.True(System.IO.File.Exists(FileMetaData.path dir 11L))
            Assert.True(System.IO.File.Exists(FileMetaData.path dir 12L))))

[<Fact>]
let ``StorageEngineWrite.maybeFlush: compaction失敗後もflush結果を保持し、次のwriteと再起動でcommitを失わない`` () =
    withDir "se-mf-next-write" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let f1 = mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1) ]
        let f2 = mkSst dir 11L 0 [ Entry.put (intKey 2) 2UL (intRow 2) ]
        let f3 = mkSst dir 12L 0 [ Entry.put (intKey 3) 3UL (intRow 3) ]

        // f2を開けるが壊れたファイルにする（データブロックのチェックサム不一致）
        let path = FileMetaData.path dir 11L
        let data = System.IO.File.ReadAllBytes path
        data.[0] <- data.[0] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(path, data)

        let version =
            Version.Empty |> Version.addFile f1 |> Version.addFile f2 |> Version.addFile f3

        let engine =
            { engine with
                Version = { version with NextFileNumber = 100L }
                MemLimitBytes = 1
            }

        // 1回目のwriteでflush + compactionが走り、compactionはf2で失敗する。
        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 5) 5UL (intRow 5) |] engine)

        let engine, compactionError = ok (StorageEngineWrite.maybeFlush engine)
        Assert.True compactionError.IsSome

        // 2回目のwriteはflush済みの新しいWALに載る。
        ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 6) 6UL (intRow 6) |] engine)
        |> ignore

        // クラッシュ相当: 同じディレクトリを開き直す。
        let reopened =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 5) [||] None reopened)).IsSome)
        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 6) [||] None reopened)).IsSome))

[<Fact>]
let ``StorageEngineWrite.maybeFlush: compaction失敗で中断した走査は入力SSTableのハンドルを残さない`` () =
    withDir "se-mf-handles" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let f1 = mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1) ]
        let f2 = mkSst dir 11L 0 [ Entry.put (intKey 2) 2UL (intRow 2) ]
        let f3 = mkSst dir 12L 0 [ Entry.put (intKey 3) 3UL (intRow 3) ]

        // f2を開けるが壊れたファイルにする（データブロックのチェックサム不一致）。
        let path = FileMetaData.path dir 11L
        let data = System.IO.File.ReadAllBytes path
        data.[0] <- data.[0] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(path, data)

        let version =
            Version.Empty |> Version.addFile f1 |> Version.addFile f2 |> Version.addFile f3

        let engine =
            { engine with
                Version = { version with NextFileNumber = 100L }
                MemLimitBytes = 1
            }

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 5) 5UL (intRow 5) |] engine)

        // flush後のcompactionはf2で失敗し、他の入力の走査は途中で捨てられる。
        let engine, compactionError = ok (StorageEngineWrite.maybeFlush engine)
        Assert.True compactionError.IsSome

        // 捨てた走査がハンドルを残していると共有違反になる。
        // Linuxは開いたままでも削除・renameできるため、この検査が無いとWindowsだけで露見する。
        for num in [ 10L; 11L; 12L ] do
            use _ =
                new System.IO.FileStream(
                    FileMetaData.path dir num,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.ReadWrite,
                    System.IO.FileShare.None
                )

            ()

        ok (StorageEngine.close engine) |> ignore)

[<Fact>]
let ``DiskStorageEngine.FlushIfNeeded: wrapper経由でも上限超過をflushする`` () =
    withDir "se-disk-flush" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let disk = DiskStorageEngine { engine with MemLimitBytes = 1 } :> IStorageEngine
        let disk = ok (disk.WriteBatch [| Entry.put (intKey 1) 1UL (intRow 1) |])

        let disk, flushed =
            ok (disk.FlushIfNeeded(fun () -> disk.PublishedState.Version.NextFileNumber))

        Assert.True flushed
        Assert.NotEmpty(System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension))
        Assert.True((ok (disk.GetAtMasked (intKey 1) [||] None)).IsSome))

[<Fact>]
let ``StorageEngineWrite.maybeFlush: WAL作成に失敗しても旧WALを残し、次のflushで回復する`` () =
    withDir "flush-wal-create-fail" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let engine = { engine with MemLimitBytes = 1 }

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 1) 1UL (intRow 1) |] engine)

        let oldWal = Wal.path dir engine.Wal.FileNumber
        let nextWal = Wal.path dir (engine.Wal.FileNumber + 1L)

        // 新しいWALの作成をディレクトリで塞ぐ。
        System.IO.Directory.CreateDirectory(nextWal) |> ignore

        let engine, error = ok (StorageEngineWrite.maybeFlush engine)
        Assert.True error.IsSome
        Assert.True engine.Runtime.LastFlushError.IsSome
        // 旧WALは削除されず、engineの位置も変わらない。
        Assert.True(System.IO.File.Exists oldWal)
        Assert.Equal(oldWal, Wal.path dir engine.Wal.FileNumber)

        // 障害を取り除けば、次のwrite / flushで回復する。
        System.IO.Directory.Delete nextWal

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 2) 2UL (intRow 2) |] engine)

        let engine, error = ok (StorageEngineWrite.maybeFlush engine)
        Assert.True(error.IsNone)
        Assert.True engine.Runtime.LastFlushError.IsNone
        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 1) [||] None engine)).IsSome)
        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 2) [||] None engine)).IsSome))

[<Fact>]
let ``StorageEngineWrite.maybeFlush: MANIFESTローテーション後のWAL失敗でも番号を進めて次のflushを失わない`` () =
    withDir "flush-rotate-manifest-fail" (fun dir ->
        let engine =
            ok (
                StorageEngine.openDatabaseWithOptions
                    { StorageEngineOpenOptions.Default with
                        MemLimitBytes = Some 1
                    }
                    dir
            )

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 1) 1UL (intRow 1) |] engine)

        // MANIFESTを上限（4MiB）超に膨らませ、次の追記でローテーションさせる。
        let manifest = System.IO.Path.Combine(dir, "MANIFEST-000001")
        Assert.True(System.IO.File.Exists manifest, "MANIFEST-000001 があるはず")
        System.IO.File.AppendAllText(manifest, System.String('\n', 4 * 1024 * 1024))

        // 次のWALの作成をディレクトリで塞ぐ（ローテーション後のfinishFlushを失敗させる）。
        let nextWal = Wal.path dir (engine.Wal.FileNumber + 1L)
        System.IO.Directory.CreateDirectory(nextWal) |> ignore

        let engine =
            match StorageEngineWrite.maybeFlush engine with
            | Ok(flushed, Some _) -> flushed
            | Ok(_, None) -> failwith "flush が失敗するはず"
            | Error e -> failwithf "想定外のエラー: %A" e

        // 古い番号を保持すると次のflushがCURRENTの指さないMANIFESTへ追記してしまう。
        Assert.Equal<ManifestNumber>(2L<manifestNo>, engine.ManifestNumber)

        System.IO.Directory.Delete nextWal

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 2) 2UL (intRow 2) |] engine)

        let engine, error = ok (StorageEngineWrite.maybeFlush engine)
        Assert.True error.IsNone
        ok (StorageEngine.close engine)

        // 再オープンで両方のcommitが見える（2行目を失わない）。
        let reopened =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 1) [||] None reopened)).IsSome)
        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 2) [||] None reopened)).IsSome))

/// 指定回数目の SyncDirectory で MANIFEST を消す同期バックエンド。
/// 同期 compaction の出力書き出し時に MANIFEST 反映を失敗させるために使う。
type private ManifestDeletingSync(dir: string, deleteAt: int) =
    let inner = BclStorageSync.Instance :> IStorageSync
    let mutable calls = 0

    interface IStorageSync with
        member _.SyncFile path = inner.SyncFile path

        member _.SyncDirectory path =
            calls <- calls + 1

            if calls = deleteAt then
                for manifest in System.IO.Directory.GetFiles(dir, "MANIFEST-*") do
                    System.IO.File.Delete manifest

            inner.SyncDirectory path

        member _.SupportsDirectorySync = true

[<Fact>]
let ``StorageEngineWrite.maybeFlush: compactionのMANIFEST反映失敗はflush後のengineを返し出力を残さない`` () =
    withDir "se-mf-compaction-manifest-missing" (fun dir ->
        withEngine dir (fun engine ->
            let f1 = mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1) ]
            let f2 = mkSst dir 11L 0 [ Entry.put (intKey 2) 2UL (intRow 2) ]
            let f3 = mkSst dir 12L 0 [ Entry.put (intKey 3) 3UL (intRow 3) ]

            let version =
                Version.Empty |> Version.addFile f1 |> Version.addFile f2 |> Version.addFile f3

            let version = { version with NextFileNumber = 100L }

            let engine =
                { engine with
                    Version = version
                    MemLimitBytes = 1
                    DeferDeletes = false
                    // flushのSST書き出し(#1)・WAL作成(#2)の後、compaction出力の書き出し(#3)で
                    // MANIFESTを消す（flushは成功、compactionのMANIFEST反映だけ失敗させる）。
                    Sync = ManifestDeletingSync(dir, 3) :> IStorageSync
                }

            let engine =
                ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 4) 4UL (intRow 4) |] engine)

            let after, compactionError = ok (StorageEngineWrite.maybeFlush engine)
            Assert.True compactionError.IsSome
            // flushは成功し、compactionは反映されていない（L0はflush後の4本のまま）。
            Assert.Equal<FileNumber list>(
                [ 10L; 11L; 12L; 100L ],
                Version.filesAt 0 after.Version
                |> Array.map _.FileNumber
                |> Array.sort
                |> Array.toList
            )
            // compactionの出力は残さない。
            Assert.False(System.IO.File.Exists(FileMetaData.path dir 102L))
            // 失敗しても次の採番は進む（出力番号を再利用しない）。
            Assert.True(
                after.Version.NextFileNumber >= 103L,
                sprintf "NextFileNumber=%d" after.Version.NextFileNumber
            )
            // 入力ファイルは削除されない。
            for num in [ 10L; 11L; 12L ] do
                Assert.True(System.IO.File.Exists(FileMetaData.path dir num))))

[<Fact>]
let ``StorageEngineWrite.maybeFlush: MANIFESTへ追記できないときはflushの出力を残さない`` () =
    withDir "flush-manifest-missing" (fun dir ->
        let engine =
            ok (
                StorageEngine.openDatabaseWithOptions
                    { StorageEngineOpenOptions.Default with
                        MemLimitBytes = Some 1
                    }
                    dir
            )

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 1) 1UL (intRow 1) |] engine)

        let engine, error = ok (StorageEngineWrite.maybeFlush engine)
        Assert.True error.IsNone
        let sstsBefore = System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension)
        Assert.Equal(1, sstsBefore.Length)

        // MANIFESTを消すと追記はNotAppliedになりflushは失敗する。
        for manifest in System.IO.Directory.GetFiles(dir, "MANIFEST-*") do
            System.IO.File.Delete manifest

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 2) 2UL (intRow 2) |] engine)

        let engine, error = ok (StorageEngineWrite.maybeFlush engine)
        Assert.True error.IsSome
        Assert.True engine.Runtime.LastFlushError.IsSome
        // 参照されない出力は残さない（残すと失敗のたびに孤児が増える）。
        Assert.Equal(sstsBefore.Length, System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension).Length)
        // memtableは残っているので、障害を取り除けば次のflushで再試行できる。
        Assert.False(Memtable.isEmpty engine.Mem))

[<Fact>]
let ``StorageEngine.openDatabaseWithOptions: 書き込み後に壊れたファイルは再オープンで検出する`` () =
    withDir "se-hydrate-corrupt" (fun dir ->
        let _f = mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1) ]
        // `ReadInfo` は書き込み時点の内容なので、後から壊してもopen中のhydrateで初めて検出する。
        patchSstable dir 10L (fun data -> data.[data.Length - SstFormat.FooterSize] <- 0x00uy)

        expectErrorKind
            ErrorKind.CorruptionError
            "再オープンで Footer の破損を検出する"
            (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir))

[<Fact>]
let ``StorageEngine.openDatabaseWithOptions: MANIFESTが参照するSSTableが無ければCorruptionError`` () =
    withDir "re-missing-file" (fun dir ->
        ensureDirectory dir

        let _ =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let _ =
            Manifest.logAndApplyWithSync
                dir
                1L<manifestNo>
                Version.Empty
                (VersionEdit.addFile (fmd 1L 0 1 1))
                (BclStorageSync.Instance :> IStorageSync)

        expectErrorKind
            ErrorKind.CorruptionError
            "欠落した SSTable を黙って捨てない"
            (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir))

[<Fact>]
let ``StorageEngine.openDatabaseWithOptions: ディスク上の最大ファイル番号の次から採番する`` () =
    withDir "re-next-file" (fun dir ->
        ensureDirectory dir

        let _ =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let f = mkSst dir 11L 0 [ Entry.put (intKey 1) 1UL (intRow 1) ]

        let _ =
            Manifest.logAndApplyWithSync
                dir
                1L<manifestNo>
                Version.Empty
                (VersionEdit.addFile f)
                (BclStorageSync.Instance :> IStorageSync)

        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        Assert.Equal(12L, engine.Version.NextFileNumber)
        Assert.Equal<int>(1, Version.allFiles engine.Version |> List.length))

[<Fact>]
let ``StorageEngine.openDatabaseWithOptions: 最大SeqNoはファイルの並び順に関係なく取れる`` () =
    withDir "re-seqmax" (fun dir ->
        ensureDirectory dir

        let _ =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))
        // SeqNoが「後のファイルで小さくなる」並び（キー順ではfA → fB）
        let fA = mkSst dir 10L 0 [ Entry.put (intKey 1) 5UL (intRow 1) ]
        let fB = mkSst dir 11L 0 [ Entry.put (intKey 2) 3UL (intRow 2) ]

        match
            Manifest.logAndApplyWithSync
                dir
                1L<manifestNo>
                Version.Empty
                (VersionEdit.addFile fA)
                (BclStorageSync.Instance :> IStorageSync)
        with
        | ManifestApplyResult.Applied(v1, m1) ->
            Manifest.logAndApplyWithSync dir m1 v1 (VersionEdit.addFile fB) (BclStorageSync.Instance :> IStorageSync)
            |> ignore
        | ManifestApplyResult.NotApplied e
        | ManifestApplyResult.Unknown e -> Assert.Fail(DbError.toDisplayString e)

        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)
        // 再開後はファイル内の最大SeqNo（5）の次から書ける
        Assert.Equal(6UL, engine.NextSeqNo))

[<Fact>]
let ``StorageEngine.openDatabaseWithOptions: NextTxnIdはWALの最大txnId + 1から再開する`` () =
    withDir "re-next-txn" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 1) 1UL (intRow 1) |] engine)

        Assert.Equal<TxnId>(2UL<txnId>, engine.NextTxnId)

        // WALを再生して採番を巻き戻さない
        let reopened =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        Assert.Equal<TxnId>(2UL<txnId>, reopened.NextTxnId)

        let reopened =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 2) 2UL (intRow 2) |] reopened)

        Assert.Equal<TxnId>(3UL<txnId>, reopened.NextTxnId)

        Assert.Equal<TxnId>(
            3UL<txnId>,
            (ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)).NextTxnId
        ))

[<Fact>]
let ``StorageEngine.openDatabaseWithOptions: WALの不完全な末尾を切り詰めて次のcommitを失わない`` () =
    withDir "wal-torn-tail" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let engine =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 1) 1UL (intRow 1) |] engine)

        // フレームヘッダだけを末尾に足し、ペイロードが欠けた状態を作る。
        do
            use fs =
                new System.IO.FileStream(
                    Wal.path dir engine.Wal.FileNumber,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.ReadWrite
                )

            let garbage = [| 0xFFuy; 0xFFuy; 0xFFuy; 0xFFuy; 0uy; 0uy; 0uy; 0uy |]
            fs.Seek(0L, System.IO.SeekOrigin.End) |> ignore
            fs.Write(garbage, 0, garbage.Length)
            fs.Flush true

        let reopened =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 1) [||] None reopened)).IsSome)

        let _ =
            ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 2) 2UL (intRow 2) |] reopened)

        let reopened =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 1) [||] None reopened)).IsSome)
        Assert.True((ok (StorageEngineRead.getAtMasked (intKey 2) [||] None reopened)).IsSome))

[<Fact>]
let ``StorageEngine.openDatabaseWithOptions: 検疫済みの孤児は保持期間を過ぎたら削除する`` () =
    withDir "orphan-sweep" (fun dir ->
        withEngine dir (fun _ -> ())

        let quarantine = System.IO.Path.Combine(dir, ".orphans")
        System.IO.Directory.CreateDirectory quarantine |> ignore
        let oldPath = System.IO.Path.Combine(quarantine, "999998.sst")
        let newPath = System.IO.Path.Combine(quarantine, "999999.sst")
        System.IO.File.WriteAllBytes(oldPath, [| 1uy |])
        System.IO.File.WriteAllBytes(newPath, [| 1uy |])
        System.IO.File.SetLastWriteTimeUtc(oldPath, System.DateTime.UtcNow.AddDays -30.0)
        System.IO.File.SetLastWriteTimeUtc(newPath, System.DateTime.UtcNow.AddDays -1.0)

        withEngine dir (fun _ ->
            // 保持期間を過ぎた孤児だけを回収する（最近の孤児は調査用に残す）。
            Assert.False(System.IO.File.Exists oldPath)
            Assert.True(System.IO.File.Exists newPath)))

[<Fact>]
let ``StorageEngine.openDatabaseWithOptions: 孤児のSSTableは削除せず退避する`` () =
    withDir "re5" (fun dir ->
        withEngine dir (fun _ -> ())
        // MANIFESTに無いファイルを1個置いてから開く
        System.IO.File.WriteAllBytes(System.IO.Path.Combine(dir, "000999.sst"), [| 1uy; 2uy; 3uy |])

        withEngine dir (fun _ ->
            // 消さずに .orphansへ移す（manifestの読み落としで消すと復元できない）
            Assert.False(System.IO.File.Exists(System.IO.Path.Combine(dir, "000999.sst")))

            Assert.Single(System.IO.Directory.GetFiles(System.IO.Path.Combine(dir, ".orphans")))
            |> ignore))

[<Fact>]
let ``StorageEngineRead.getManyMasked: memtableに無いキーをSSTableから引く`` () =
    withDir "se-getmany-sst" (fun dir ->
        withEngine dir (fun engine ->
            let f1 =
                mkSst dir 10L 0 [ Entry.put (intKey 1) 1UL (intRow 1); Entry.put (intKey 3) 3UL (intRow 3) ]

            let f2 = mkSst dir 11L 0 [ Entry.put (intKey 2) 2UL (intRow 2) ]

            let engine =
                { engine with
                    Version = Version.addFile f1 (Version.addFile f2 Version.Empty)
                }

            let engine =
                ok (StorageEngineWrite.writeBatch [| Entry.put (intKey 4) 4UL (intRow 4) |] engine)

            let found =
                ok (
                    StorageEngineRead.getManyMasked
                        [| intKey 1; intKey 2; intKey 3; intKey 4; intKey 99 |]
                        [| true |]
                        None
                        engine
                )

            Assert.Equal<uint64>(1UL, SstEntry.seqNo (expectSome "found0" found.[0]))
            Assert.Equal<uint64>(2UL, SstEntry.seqNo (expectSome "found1" found.[1]))
            Assert.Equal<uint64>(3UL, SstEntry.seqNo (expectSome "found2" found.[2]))
            Assert.Equal<uint64>(4UL, SstEntry.seqNo (expectSome "found3" found.[3]))
            Assert.True(found.[4].IsNone)))

[<Fact>]
let ``StorageEngineRead.getManyMasked: 同じブロックの複数キーとブロックを跨ぐキーを正しく引く`` () =
    withDir "se-getmany-blocks" (fun dir ->
        withEngine dir (fun engine ->
            // 128件/ブロックなので300件は3ブロックに跨がる。
            let entries = [ for i in 1..300 -> Entry.put (intKey i) (uint64 i) (intRow i) ]
            let f = mkSst dir 10L 0 entries

            let engine =
                { engine with
                    Version = Version.addFile f Version.Empty
                }

            let ks = [| 5; 130; 2; 128; 129; 256; 257; 300; 999 |]

            let found =
                ok (StorageEngineRead.getManyMasked (ks |> Array.map intKey) [| true |] None engine)

            ks
            |> Array.iteri (fun i k ->
                if k <= 300 then
                    Assert.Equal<uint64>(uint64 k, SstEntry.seqNo (expectSome "found" found.[i]))
                else
                    Assert.True(found.[i].IsNone))

            // 1件ずつの取得と同じ結果になる。
            ks
            |> Array.iteri (fun i k ->
                match ok (StorageEngineRead.getAtMasked (intKey k) [| true |] None engine), found.[i] with
                | Some e, Some batch ->
                    Assert.Equal<uint64>(SstEntry.seqNo e, SstEntry.seqNo batch)

                    Assert.Equal<SqlValue array>(
                        SstEntry.value e |> expectValueSome "value",
                        SstEntry.value batch |> expectValueSome "value"
                    )
                | None, None -> ()
                | single, batch ->
                    Assert.Fail(
                        sprintf
                            "1件ずつと結果が一致しません: k=%d single=%A batch=%A"
                            k
                            (single |> Option.isSome)
                            (batch |> Option.isSome)
                    ))))

[<Fact>]
let ``StorageEngineRead.getManyMasked: SSTableを開けないエラーを返す`` () =
    withDir "se-getmany-error" (fun dir ->
        withEngine dir (fun engine ->
            let f1, f2 = twoFilesWithBrokenSecond dir

            let engine =
                { engine with
                    Version = Version.addFile f1 (Version.addFile f2 Version.Empty)
                }

            expectErrorKind
                ErrorKind.CorruptionError
                "壊れたSSTableを読み飛ばしました"
                (StorageEngineRead.getManyMasked [| intKey 3 |] [| true |] None engine)))
