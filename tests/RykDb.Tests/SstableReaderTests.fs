// ===========================================================================
// SstableReader.fsのテスト（部分読み・走査・ポイント検索）
// ===========================================================================

module RykDb.SstableReaderTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// バイト列を一時ファイルに書き、部分読みリーダーを開く。
let private writeTempSst (data: byte array) =
    let path =
        System.IO.Path.Combine(System.IO.Path.GetTempPath(), System.Guid.NewGuid().ToString "N" + ".sst")

    System.IO.File.WriteAllBytes(path, data)
    path

/// Footer末尾の4バイト（先頭FooterSize-4バイトのチェックサム）を付け直す。
let private fixFooterChecksum (bytes: byte array) =
    let footerStart = bytes.Length - SstableFooter.FooterSize

    let checksum =
        Hashing.checksum (Array.sub bytes footerStart (SstableFooter.FooterSize - 4))

    for i in 0..3 do
        bytes.[footerStart + SstableFooter.FooterSize - 4 + i] <- byte (checksum >>> 8 * i &&& 0xFFu)

/// Footerのint64フィールドを読む。
let private readI64At (bytes: byte array) (off: int) =
    let mutable v = 0L

    for i in 0..7 do
        v <- v ||| (int64 bytes.[off + i] <<< 8 * i)

    v

/// Footerのint64フィールドを書く。
let private writeI64At (bytes: byte array) (off: int) (v: int64) =
    for i in 0..7 do
        bytes.[off + i] <- byte (v >>> 8 * i &&& 0xFFL)

/// varintを読んで (値, 次の位置) を返す。
let private readVarintAtBytes (bytes: byte array) (pos: int) =
    let rec go shift acc p =
        let b = int bytes.[p]
        let acc = acc ||| (b &&& 0x7F <<< shift)

        if b &&& 0x80 = 0 then
            acc, p + 1
        else
            go (shift + 7) acc (p + 1)

    go 0 0 pos

/// 索引を書き換えたときに呼ぶ: metadataChecksumとFooterのチェックサムを付け直す。
let private refreshMetadataChecksums (bytes: byte array) =
    let footerStart = bytes.Length - SstableFooter.FooterSize
    let indexOff = int (readI64At bytes (footerStart + 20))
    let indexLen = int (readI64At bytes (footerStart + 28))
    let metaOff = int (readI64At bytes (footerStart + 52))
    let metaLen = int (readI64At bytes (footerStart + 60))
    let bloomOff = int (readI64At bytes (footerStart + 36))
    let bloomLen = int (readI64At bytes (footerStart + 44))

    let metadataChecksum =
        Hashing.checksumChunks
            [|
                Array.sub bytes metaOff metaLen
                Array.sub bytes bloomOff bloomLen
                Array.sub bytes indexOff indexLen
            |]

    for i in 0..3 do
        bytes.[footerStart + 76 + i] <- byte (metadataChecksum >>> 8 * i &&& 0xFFu)

    fixFooterChecksum bytes

/// 先頭から全エントリを配列で返す（全件必要ならこちら）。
let private readEntries (partial: SstReadInfo) =
    SstableReader.rangeScanPartial [||] 0 partial |> SstScan.toArray

[<Fact>]
let ``SstableReader: 構築と全件走査の往復`` () =
    let entries = sstEntries 1000
    let data = ok (buildSstable 0.01 entries)
    let reader = ok (SstableReader.openPartial (writeTempSst data))
    Assert.Equal<int64>(int64 entries.Length, reader.EntryCount)

    let all = ok (readEntries reader) |> Seq.toArray
    Assert.Equal(entries.Length, all.Length)

    for i in 0 .. entries.Length - 1 do
        Assert.Equal(SstEntry.seqNo entries.[i], SstEntry.seqNo all.[i])

        Assert.Equal<string>(
            (expectSome "値" (SstEntry.value entries.[i])).[0] |> SqlLiteral.toSqlLiteral,
            (expectSome "値" (SstEntry.value all.[i])).[0] |> SqlLiteral.toSqlLiteral
        )

[<Fact>]
let ``SstableReader: rawスキャンは復号なしで同じ値・削除タグを返す`` () =
    let entries =
        Array.append (sstEntries 300) [| SstEntry.make (intKey 10_000) 1UL None |]

    let reader =
        ok (SstableReader.openPartial (writeTempSst (ok (buildSstable 0.01 entries))))

    let decoded = ok (readEntries reader)
    let raw = ok (SstableReader.rangeScanPartialRaw [||] 0 reader |> SstScan.toArray)
    Assert.Equal(decoded.Length, raw.Length)

    for i in 0 .. decoded.Length - 1 do
        let d = decoded.[i]
        let r = raw.[i]
        Assert.Equal<byte array>(SstEntry.key d, SstEntry.key r)
        Assert.Equal<uint64>(SstEntry.seqNo d, SstEntry.seqNo r)
        Assert.Equal<bool>(SstEntry.isDelete d, SstEntry.isDelete r)
        Assert.Equal<SqlValue array option>(SstEntry.value d, ok (SstEntry.decoded r))

[<Fact>]
let ``SstableReader: 列マスクで必要な列だけ復号する`` () =
    let entries =
        [|
            SstEntry.make (intKey 1) 1UL (Some [| SqlValue.Int 10L; SqlValue.Text "skip-me"; SqlValue.Int 30L |])
        |]

    let reader =
        ok (SstableReader.openPartial (writeTempSst (ok (buildSstable 0.01 entries))))

    let masked =
        SstableReader.rangeScanPartialMasked [| true; false; true |] [||] 0 reader
        |> SstScan.toArray
        |> ok

    let values = SstEntry.value masked.[0] |> expectSome "値"
    Assert.Equal<SqlValue>(SqlValue.Int 10L, values.[0])
    Assert.Equal<SqlValue>(SqlValue.Unloaded, values.[1])
    Assert.Equal<SqlValue>(SqlValue.Int 30L, values.[2])

[<Fact>]
let ``SstableReader: lookupMaskedは必要な列だけ復号する`` () =
    let entries =
        [|
            SstEntry.make (intKey 1) 1UL (Some [| SqlValue.Int 10L; SqlValue.Text "skip-me"; SqlValue.Int 30L |])
        |]

    let reader =
        ok (SstableReader.openPartial (writeTempSst (ok (buildSstable 0.01 entries))))

    let found =
        ok (SstableReader.lookupMasked (intKey 1) [| true; false; true |] None reader)

    Assert.True found.IsSome
    let values = SstEntry.value (expectSome "SstEntry" found) |> expectSome "値"
    Assert.Equal<SqlValue>(SqlValue.Int 10L, values.[0])
    Assert.Equal<SqlValue>(SqlValue.Unloaded, values.[1])
    Assert.Equal<SqlValue>(SqlValue.Int 30L, values.[2])

[<Fact>]
let ``SstableReader: 複数ブロックに分割される`` () =
    // EntriesPerBlock = 128なので1000件で8ブロック
    let entries = sstEntries 1000

    let reader =
        ok (SstableReader.openPartial (writeTempSst (ok (buildSstable 0.01 entries))))

    Assert.Equal(8, reader.Index.Length)
    // ブロック境界をまたぐ探索ができること
    Assert.Equal<int64>(int64 entries.Length, reader.EntryCount)

[<Fact>]
let ``SstableReader: 全10型の値を往復できる`` () =
    let values =
        [|
            [| SqlValue.Null |]
            [| SqlValue.Bool true; SqlValue.Bool false |]
            [|
                SqlValue.Int System.Int64.MinValue
                SqlValue.Int 0L
                SqlValue.Int System.Int64.MaxValue
            |]
            [|
                SqlValue.Real -1.5
                SqlValue.Real 0.0
                SqlValue.Real System.Double.PositiveInfinity
            |]
            [|
                SqlValue.Decimal -12345.6789M
                SqlValue.Decimal 0M
                SqlValue.Decimal System.Decimal.MaxValue
            |]
            [| SqlValue.Text ""; SqlValue.Text "hello"; SqlValue.Text "中文" |]
            [| SqlValue.Blob [||]; SqlValue.Blob [| 1uy; 2uy; 3uy |] |]
            [|
                SqlValue.Date System.DateOnly.MinValue
                SqlValue.Date System.DateOnly.MaxValue
            |]
            [|
                SqlValue.Timestamp(System.DateTimeOffset(System.DateTime(0L, System.DateTimeKind.Utc)))
            |]
            [| SqlValue.Uuid(System.Guid.Parse "01234567-89ab-cdef-0123-456789abcdef") |]
        |]

    let entries =
        values
        |> Array.mapi (fun i vs -> SstEntry.make (KeyBuilder.ofValues [ SqlValue.Int(int64 i) ] |> ok) 1UL (Some vs))
        |> Array.sortWith SstEntry.compare

    let reader =
        ok (SstableReader.openPartial (writeTempSst (ok (buildSstable 0.01 entries))))

    let all = ok (readEntries reader) |> Seq.toArray

    for i in 0 .. values.Length - 1 do
        let got = SstEntry.value all.[i] |> expectSome "値"
        Assert.Equal(values.[i].Length, got.Length)

        for j in 0 .. values.[i].Length - 1 do
            Assert.Equal<string>(SqlLiteral.toSqlLiteral values.[i].[j], SqlLiteral.toSqlLiteral got.[j])

[<Fact>]
let ``SstableReader: maxSeqNoが保存・復元される`` () =
    let entries =
        [|
            SstEntry.make (intKey 1) 7UL (Some [| SqlValue.Int 1L |])
            SstEntry.make (intKey 2) 99UL (Some [| SqlValue.Int 2L |])
            SstEntry.make (intKey 3) 42UL (Some [| SqlValue.Int 3L |])
        |]

    let bytes = ok (buildSstable 0.01 entries)
    let reader = ok (SstableReader.openPartial (writeTempSst bytes))
    Assert.Equal<uint64>(99UL, reader.MaxSeqNo)
    Assert.Equal<int64>(3L, reader.EntryCount)

[<Fact>]
let ``SstableReader: 空のテーブルはmaxSeqNo 0`` () =
    let bytes = ok (buildSstable 0.01 [||])
    let reader = ok (SstableReader.openPartial (writeTempSst bytes))
    Assert.Equal<uint64>(0UL, reader.MaxSeqNo)

[<Fact>]
let ``SstableReader: 空のテーブル`` () =
    let data = ok (buildSstable 0.01 [||])
    let reader = ok (SstableReader.openPartial (writeTempSst data))
    Assert.Equal<int64>(0L, reader.EntryCount)
    Assert.Equal(0, ok (readEntries reader) |> Seq.length)

[<Fact>]
let ``SstableReader: lookupMaskedは値長が範囲外のブロックをCorruptionErrorにする`` () =
    withDir "sst-value-len" (fun dir ->
        let path = System.IO.Path.Combine(dir, "crafted.sst")
        let entryKey = intKey 1
        let lookupKey = intKey 2

        // valueLenをInt32.MaxValue超にして、符号変換で位置が負になる入口を作る。
        let body =
            Writer.build
                [
                    Writer.varint 0UL
                    Writer.varint (uint64 entryKey.Length)
                    Writer.varint 0x80000000UL
                    Writer.writeBytes entryKey
                ]

        let block =
            Array.append body (Writer.build [ Writer.uint32LE (Hashing.checksumRange body 0 body.Length) ])

        System.IO.File.WriteAllBytes(path, block)

        let info: SstReadInfo =
            {
                Path = path
                FormatVersion = 6
                Cache = None
                Index =
                    [|
                        {
                            LastKey = lookupKey
                            Offset = 0
                            Length = block.Length
                        }
                    |]
                MinKey = entryKey
                MaxKey = lookupKey
                Bloom = None
                EntryCount = 1L
                MaxSeqNo = 1UL
            }

        expectErrorKind
            ErrorKind.CorruptionError
            "値長が範囲外のブロックは CorruptionError"
            (SstableReader.lookupMasked lookupKey [||] None info))

[<Fact>]
let ``SstableReader.openPartial: 全件・limit・lookupが全読みと一致する`` () =
    withDir "sst-partial" (fun dir ->
        let entries = sstEntries 300
        let path = System.IO.Path.Combine(dir, "1.sst")
        System.IO.File.WriteAllBytes(path, ok (buildSstable 0.01 entries))

        let partial = ok (SstableReader.openPartial path)
        let all = ok (SstableReader.rangeScanPartial [||] 0 partial |> SstScan.toArray)
        Assert.Equal<int>(entries.Length, all.Length)
        Assert.Equal<int>(0, Bytes.compare (SstEntry.key entries.[0]) (SstEntry.key all.[0]))

        Assert.Equal<int>(
            0,
            Bytes.compare (SstEntry.key entries.[entries.Length - 1]) (SstEntry.key all.[all.Length - 1])
        )

        let limited = ok (SstableReader.rangeScanPartial [||] 10 partial |> SstScan.toArray)
        Assert.Equal<int>(10, limited.Length)

        match ok (SstableReader.lookupMasked (intKey 150) [||] None partial) with
        | Some e -> Assert.Equal<uint64>(151UL, SstEntry.seqNo e)
        | None -> Assert.Fail "lookup が行を見つけられません"

        // 可視性: SeqNo 2ではキー150（SeqNo 151）は見えない
        Assert.True((ok (SstableReader.lookupMasked (intKey 150) [||] (Some 2UL) partial)).IsNone))

[<Fact>]
let ``SstableReader.openPartial: Metaが壊れていればCorruptionError`` () =
    // 1個目の長さ付きキーは読めるが2個目が途中で切れているmeta領域
    let body = [| 0x01uy; 0x61uy |]

    let footerBody =
        Writer.build
            [
                Writer.writeBytes (System.Text.Encoding.ASCII.GetBytes "RykDbSST")
                Writer.uint32LE 6u
                Writer.int64LE 0L
                Writer.int64LE 0L
                Writer.int64LE 0L
                Writer.int64LE 0L
                Writer.int64LE 0L
                Writer.int64LE 0L
                Writer.int64LE 2L
                Writer.int64LE 0L
                Writer.uint32LE (Hashing.checksum [||])
            ]

    let footerChecksum = Hashing.checksum footerBody

    let footer =
        Writer.build [ Writer.writeBytes footerBody; Writer.uint32LE footerChecksum ]

    expectErrorKind
        ErrorKind.CorruptionError
        "Meta の破損は CorruptionError"
        (SstableReader.openPartial (writeTempSst (Array.append body footer)))

[<Fact>]
let ``SstableReader.openPartial: チェックサム不一致は読み出し時にCorruptionError`` () =
    let data = ok (buildSstable 0.01 (sstEntries 500))
    let corrupted = Array.copy data
    corrupted.[corrupted.Length / 2] <- corrupted.[corrupted.Length / 2] ^^^ 0xFFuy
    let partial = ok (SstableReader.openPartial (writeTempSst corrupted))

    expectErrorKind
        ErrorKind.CorruptionError
        "チェックサム不一致はエラーになるはず"
        (SstableReader.rangeScanPartial [||] 0 partial |> SstScan.toArray)

[<Fact>]
let ``SstableReader.openPartial: マジック不一致はCorruptionError`` () =
    let data = ok (buildSstable 0.01 (sstEntries 500))
    let badMagic = Array.copy data
    let footerStart = badMagic.Length - SstableFooter.FooterSize
    badMagic.[footerStart] <- badMagic.[footerStart] ^^^ 0xFFuy
    fixFooterChecksum badMagic
    expectErrorKind ErrorKind.CorruptionError "マジック不一致はエラーになるはず" (SstableReader.openPartial (writeTempSst badMagic))

[<Fact>]
let ``SstableReader.openPartial: 未対応バージョンはCorruptionError`` () =
    let data = ok (buildSstable 0.01 (sstEntries 3))
    let bad = Array.copy data
    bad.[bad.Length - SstableFooter.FooterSize + 8] <- byte (SstableFooter.CurrentVersion + 1)
    fixFooterChecksum bad
    expectErrorKind ErrorKind.CorruptionError "未対応バージョンはエラーになるはず" (SstableReader.openPartial (writeTempSst bad))

[<Fact>]
let ``SstableReader.openPartial: Footerの範囲が不正ならCorruptionError`` () =
    let baseBytes = ok (buildSstable 0.01 (sstEntries 3))
    let footerStart = baseBytes.Length - SstableFooter.FooterSize

    let writeI64 (bytes: byte array) (off: int) (v: int64) =
        for i in 0..7 do
            bytes.[off + i] <- byte (v >>> 8 * i &&& 0xFFL)

    let cases: (string * (byte array -> unit)) list =
        [
            "IndexOff 負", (fun b -> writeI64 b (footerStart + 20) -1L)
            "IndexLen 負", (fun b -> writeI64 b (footerStart + 28) -1L)
            "Index 範囲外", (fun b -> writeI64 b (footerStart + 28) (int64 footerStart))
            "BloomOff 負", (fun b -> writeI64 b (footerStart + 36) -1L)
            "BloomLen 負", (fun b -> writeI64 b (footerStart + 44) -1L)
            "Bloom 範囲外", (fun b -> writeI64 b (footerStart + 44) (int64 footerStart))
            "MetaOff 負", (fun b -> writeI64 b (footerStart + 52) -1L)
            "MetaLen 負", (fun b -> writeI64 b (footerStart + 60) -1L)
            "Meta 範囲外", (fun b -> writeI64 b (footerStart + 60) (int64 footerStart))
        ]

    for name, patch in cases do
        let bytes = Array.copy baseBytes
        patch bytes
        // Footerのチェックサムを直して、範囲検証まで到達させる。
        fixFooterChecksum bytes
        expectErrorKind ErrorKind.CorruptionError name (SstableReader.openPartial (writeTempSst bytes))

[<Fact>]
let ``SstableReader.openPartial: Footerに満たないデータはCorruptionError`` () =
    expectErrorKind
        ErrorKind.CorruptionError
        "短すぎるデータはエラー"
        (SstableReader.openPartial (writeTempSst (Array.create 10 0uy)))

[<Fact>]
let ``SstableReader.openPartial: Footerのチェックサム不一致はCorruptionError`` () =
    withDir "sst-footer-checksum" (fun dir ->
        let data = ok (buildSstable 0.01 (sstEntries 100))
        let path = System.IO.Path.Combine(dir, "1.sst")
        System.IO.File.WriteAllBytes(path, data)

        // FooterのindexOffを壊す（Footerチェックサムは直さない）。
        let bad = Array.copy data
        let footerStart = bad.Length - SstableFooter.FooterSize
        bad.[footerStart + 20] <- bad.[footerStart + 20] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(path, bad)
        expectErrorKind ErrorKind.CorruptionError "部分読みでも Footer の破損を検出する" (SstableReader.openPartial path)

        expectErrorKind
            ErrorKind.CorruptionError
            "全体読みでも Footer の破損を検出する"
            (SstableReader.openPartial (writeTempSst bad)))

[<Fact>]
let ``SstableReader.openPartial: Bloomメタデータの破損はchecksumで検出`` () =
    withDir "sst-partial-meta-checksum" (fun dir ->
        let data = ok (buildSstable 0.01 (sstEntries 100))
        let path = System.IO.Path.Combine(dir, "1.sst")
        let footerStart = data.Length - SstableFooter.FooterSize

        let bloomOffset =
            [ 0..7 ]
            |> List.fold (fun acc i -> acc ||| (int64 data.[footerStart + 36 + i] <<< i * 8)) 0L
            |> int

        data.[bloomOffset] <- data.[bloomOffset] ^^^ 0x01uy
        System.IO.File.WriteAllBytes(path, data)
        expectErrorKind ErrorKind.CorruptionError "部分読みで Bloom の改変を見逃さない" (SstableReader.openPartial path))

[<Fact>]
let ``SstableReader.openPartial: 壊れたブロックは読み出し時にCorruptionError`` () =
    withDir "sst-partial-corrupt" (fun dir ->
        let entries = sstEntries 300
        let path = System.IO.Path.Combine(dir, "1.sst")
        System.IO.File.WriteAllBytes(path, ok (buildSstable 0.01 entries))

        // indexを読んだ後にブロック0の内部を壊す
        let partial = ok (SstableReader.openPartial path)
        let data = System.IO.File.ReadAllBytes path
        let block = partial.Index.[0]
        data.[block.Offset + 2] <- data.[block.Offset + 2] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(path, data)

        expectErrorKind
            ErrorKind.CorruptionError
            "部分読みでも壊れたブロックを検出する"
            (SstableReader.rangeScanPartial [||] 0 partial |> SstScan.toArray))

[<Fact>]
let ``SstableReader.openPartial: FooterのMaxSeqNoが負ならCorruptionError`` () =
    withDir "sst-footer-negative-seq" (fun dir ->
        let data = ok (buildSstable 0.01 (sstEntries 10))
        let footerStart = data.Length - SstableFooter.FooterSize
        writeI64At data (footerStart + 12) -1L
        fixFooterChecksum data

        let path = System.IO.Path.Combine(dir, "negative.sst")
        System.IO.File.WriteAllBytes(path, data)
        expectErrorKind ErrorKind.CorruptionError "負の MaxSeqNo は CorruptionError" (SstableReader.openPartial path))

[<Fact>]
let ``SstableReader.openPartial: エントリ数と索引の有無が食い違えばCorruptionError`` () =
    withDir "sst-footer-entry-count" (fun dir ->
        let data = ok (buildSstable 0.01 (sstEntries 10))
        let footerStart = data.Length - SstableFooter.FooterSize
        writeI64At data (footerStart + 68) 0L
        fixFooterChecksum data

        let path = System.IO.Path.Combine(dir, "entry-count.sst")
        System.IO.File.WriteAllBytes(path, data)
        expectErrorKind ErrorKind.CorruptionError "エントリ数 0 で索引があるのは CorruptionError" (SstableReader.openPartial path))

[<Fact>]
let ``SstableReader.openPartial: 索引の範囲がファイル外ならCorruptionError`` () =
    withDir "sst-partial-index-range" (fun dir ->
        let path = System.IO.Path.Combine(dir, "1.sst")
        let bytes = Array.copy (ok (buildSstable 0.01 (sstEntries 300)))
        let footerStart = bytes.Length - SstableFooter.FooterSize
        let indexOff = int (readI64At bytes (footerStart + 20))

        // 先頭エントリ（長さ付きLastKey + Offset + Length）を飛ばし、2個目のOffsetを範囲外へ書き換える。
        let keyLen0, afterLen0 = readVarintAtBytes bytes indexOff
        let secondEntry = afterLen0 + keyLen0 + 16
        let keyLen1, afterLen1 = readVarintAtBytes bytes secondEntry
        writeI64At bytes (afterLen1 + keyLen1) 1_000_000_000L
        // 索引を書き換えたのでmetadataChecksumとfooterChecksumを付け直す。
        refreshMetadataChecksums bytes
        System.IO.File.WriteAllBytes(path, bytes)
        // チェックサムが正しくても、範囲はopen時にファイルサイズで上界を検査する
        // （読み出し時の巨大なブロック割当・範囲外読みに到達させない）。
        expectErrorKind ErrorKind.CorruptionError "索引の範囲外は open で検出する" (SstableReader.openPartial path))

[<Fact>]
let ``SstableReader.openPartial: 索引のLastKeyが昇順でなければCorruptionError`` () =
    withDir "sst-partial-index-order" (fun dir ->
        let path = System.IO.Path.Combine(dir, "1.sst")
        let bytes = Array.copy (ok (buildSstable 0.01 (sstEntries 300)))
        let footerStart = bytes.Length - SstableFooter.FooterSize
        let indexOff = int (readI64At bytes (footerStart + 20))

        // 先頭エントリのLastKeyの先頭バイト（型タグ0x20）を0x7Fにして、
        // 2個目以降のLastKeyより大きいキーにする（二分探索の前提を壊す）。
        let keyLen0, keyStart0 = readVarintAtBytes bytes indexOff
        Assert.True(keyLen0 > 0)
        bytes.[keyStart0] <- 0x7Fuy
        refreshMetadataChecksums bytes
        System.IO.File.WriteAllBytes(path, bytes)
        expectErrorKind ErrorKind.CorruptionError "LastKey が降順の索引は open で検出する" (SstableReader.openPartial path))

[<Fact>]
let ``SstableReader.rangeScanPartial: ブロック内のキーが昇順でなければCorruptionError`` () =
    withDir "sst-block-order" (fun dir ->
        // TEXT "b" の次にINTEGER 1（バイト順はINTEGERが先）を置いたブロック。
        // 接頭辞共有は0にして、並びだけを壊す。
        let textKey = ok (KeyBuilder.ofValues [ SqlValue.Text "b" ])
        let intK = intKey 1
        let tombstone = [| 1uy; 0uy; 0uy |]

        let entry (key: byte array) =
            Array.concat [ [| 0uy; byte key.Length; byte tombstone.Length |]; key; tombstone ]

        let content = Array.append (entry textKey) (entry intK)
        let crc = Hashing.checksum content

        let block =
            Array.append content [| for i in 0..3 -> byte (crc >>> (8 * i) &&& 0xFFu) |]

        let path = System.IO.Path.Combine(dir, "unordered.sst")
        System.IO.File.WriteAllBytes(path, block)

        let info =
            {
                Path = path
                FormatVersion = 6
                Cache = None
                Index =
                    [|
                        {
                            LastKey = intK
                            Offset = 0
                            Length = block.Length
                        }
                    |]
                MinKey = textKey
                MaxKey = intK
                Bloom = None
                EntryCount = 2L
                MaxSeqNo = 1UL
            }

        expectErrorKind
            ErrorKind.CorruptionError
            "降順のブロックは CorruptionError"
            (SstScan.toArray (SstableReader.rangeScanPartial [||] 0 info)))

[<Fact>]
let ``SstableReader.verifyBlocks: 正常なファイルのブロック数と件数を返す`` () =
    let entries = sstEntries 300
    let path = writeTempSst (ok (buildSstable 0.01 entries))
    let partial = ok (SstableReader.openPartial path)
    let stats = ok (SstableReader.verifyBlocks partial)
    Assert.True(partial.Index.Length > 1, "複数ブロックのファイルで検証する")
    Assert.Equal(partial.Index.Length, stats.BlocksChecked)
    Assert.Equal(int64 entries.Length, stats.EntriesChecked)

[<Fact>]
let ``SstableReader.verifyBlocks: 未読の壊れたブロックを検出する`` () =
    withDir "sst-verify-corrupt" (fun dir ->
        let path = System.IO.Path.Combine(dir, "1.sst")
        System.IO.File.WriteAllBytes(path, ok (buildSstable 0.01 (sstEntries 300)))
        let partial = ok (SstableReader.openPartial path)
        // openPartialはデータブロックを読まない。ブロックを壊してもopenは通る。
        let data = System.IO.File.ReadAllBytes path
        let lastBlock = partial.Index.[partial.Index.Length - 1]
        data.[lastBlock.Offset] <- data.[lastBlock.Offset] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(path, data)
        expectErrorKind ErrorKind.CorruptionError "未読の最終ブロックの破損をverifyBlocksが検出する" (SstableReader.verifyBlocks partial))

[<Fact>]
let ``SstableReader.verifyBlocks: ファイルが失われていればIoError`` () =
    withDir "sst-verify-missing" (fun dir ->
        let path = System.IO.Path.Combine(dir, "1.sst")
        System.IO.File.WriteAllBytes(path, ok (buildSstable 0.01 (sstEntries 10)))
        let partial = ok (SstableReader.openPartial path)
        System.IO.File.Delete path
        expectErrorKind ErrorKind.IoError "検証中にファイルがなければIoError" (SstableReader.verifyBlocks partial))

[<Fact>]
let ``SstableReader: キャッシュからファイル削除後もブロックを読める`` () =
    withDir "sst-cache-delete" (fun dir ->
        let path = System.IO.Path.Combine(dir, "1.sst")
        System.IO.File.WriteAllBytes(path, ok (buildSstable 0.01 (sstEntries 300)))
        let partial = ok (SstableReader.openPartial path)
        let cache = BlockCache(1024L * 1024L)
        let cached = { partial with Cache = Some cache }
        let first = ok (readEntries cached)
        Assert.Equal(300, first.Length)

        for entry in partial.Index do
            Assert.True(cache.Contains(path, entry.Offset), "読み終えたブロックがキャッシュにありません")

        System.IO.File.Delete path
        let second = ok (readEntries cached)
        Assert.Equal(first.Length, second.Length)

        let toText entry =
            SstEntry.value entry
            |> expectSome "値"
            |> Array.map SqlLiteral.toSqlLiteral
            |> String.concat ","

        let expected = first |> Array.map toText |> Array.ofSeq
        let actual = second |> Array.map toText |> Array.ofSeq
        Assert.Equal<string array>(expected, actual))

[<Fact>]
let ``SstableReader: 壊れた圧縮ブロックを拒否する`` () =
    withDir "sst-compressed-corrupt" (fun dir ->
        let entries =
            Array.init 30 (fun i ->
                SstEntry.make
                    (intKey i)
                    (uint64 (i + 1))
                    (Some [| SqlValue.Int(int64 i); SqlValue.Text(System.String('a', 256)) |]))
            |> Array.sortWith SstEntry.compare

        let path = System.IO.Path.Combine(dir, "1.sst")

        let _ =
            protect (fun () ->
                use stream =
                    new System.IO.FileStream(path, System.IO.FileMode.CreateNew, System.IO.FileAccess.Write)

                SstableWriter.writeToWithCompression stream BlockCompression.Deflate 0.01 entries.Length entries
                |> Result.map (fun info ->
                    stream.Flush true
                    info))
            |> ok
            |> ok

        let partial = ok (SstableReader.openPartial path)
        let block = partial.Index.[0]
        let data = System.IO.File.ReadAllBytes path
        Assert.Equal(1uy, data.[block.Offset])
        // 先頭ブロックの圧縮ペイロードの1バイトを壊す。
        let _, payloadStart = readVarintAtBytes data (block.Offset + 1)
        data.[payloadStart + 1] <- data.[payloadStart + 1] ^^^ 0xFFuy
        System.IO.File.WriteAllBytes(path, data)

        expectErrorKind
            ErrorKind.CorruptionError
            "壊れた圧縮ブロックを読み取れました"
            (SstScan.toArray (SstableReader.rangeScanPartial [||] 0 partial))

        expectErrorKind
            ErrorKind.CorruptionError
            "壊れた圧縮ブロックをverifyBlocksが検出しませんでした"
            (SstableReader.verifyBlocks partial))

[<Fact>]
let ``SstableReader: 展開長が不正な圧縮ブロックを拒否する`` () =
    withDir "sst-compressed-bad-len" (fun dir ->
        let entries = sstEntries 30
        let path = System.IO.Path.Combine(dir, "1.sst")

        let _ =
            protect (fun () ->
                use stream =
                    new System.IO.FileStream(path, System.IO.FileMode.CreateNew, System.IO.FileAccess.Write)

                SstableWriter.writeToWithCompression stream BlockCompression.Deflate 0.01 entries.Length entries
                |> Result.map (fun info ->
                    stream.Flush true
                    info))
            |> ok
            |> ok

        let partial = ok (SstableReader.openPartial path)
        let block = partial.Index.[0]
        let data = System.IO.File.ReadAllBytes path
        // codec=1、展開長varintを巨大な値に差し替える。
        data.[block.Offset] <- 1uy
        data.[block.Offset + 1] <- 0xFFuy
        data.[block.Offset + 2] <- 0xFFuy
        data.[block.Offset + 3] <- 0xFFuy
        data.[block.Offset + 4] <- 0x7Fuy
        System.IO.File.WriteAllBytes(path, data)

        expectErrorKind
            ErrorKind.CorruptionError
            "展開長が不正なブロックを読み取れました"
            (SstScan.toArray (SstableReader.rangeScanPartial [||] 0 partial)))

[<Fact>]
let ``SstableReader: 短すぎる圧縮ブロックを拒否する`` () =
    withDir "sst-compressed-short" (fun dir ->
        let path = System.IO.Path.Combine(dir, "short.sst")
        System.IO.File.WriteAllBytes(path, [| 1uy |])

        let info =
            {
                Path = path
                FormatVersion = 7
                Cache = None
                Index =
                    [|
                        {
                            LastKey = intKey 1
                            Offset = 0
                            Length = 1
                        }
                    |]
                MinKey = intKey 1
                MaxKey = intKey 1
                Bloom = None
                EntryCount = 1L
                MaxSeqNo = 1UL
            }

        expectErrorKind
            ErrorKind.CorruptionError
            "短すぎる圧縮ブロックを読み取れました"
            (SstScan.toArray (SstableReader.rangeScanPartial [||] 0 info)))

[<Fact>]
let ``SstableReader.verifyBlocks: 空の索引では件数とMaxSeqNoを検証する`` () =
    let info entryCount maxSeq =
        {
            Path = ""
            FormatVersion = 7
            Cache = None
            Index = [||]
            MinKey = [||]
            MaxKey = [||]
            Bloom = None
            EntryCount = entryCount
            MaxSeqNo = maxSeq
        }

    let stats = ok (SstableReader.verifyBlocks (info 0L 0UL))
    Assert.Equal(0, stats.BlocksChecked)
    Assert.Equal(0L, stats.EntriesChecked)
    expectErrorKind ErrorKind.CorruptionError "件数不一致を拒否しません" (SstableReader.verifyBlocks (info 1L 0UL))
    expectErrorKind ErrorKind.CorruptionError "MaxSeqNo不一致を拒否しません" (SstableReader.verifyBlocks (info 0L 1UL))

[<Fact>]
let ``SstableReader.verifyBlocks: Footerと不一致な件数やMaxSeqNoを拒否する`` () =
    let entries = sstEntries 300
    let path = writeTempSst (ok (buildSstable 0.01 entries))
    let partial = ok (SstableReader.openPartial path)

    expectErrorKind
        ErrorKind.CorruptionError
        "FooterのEntryCountと不一致を拒否しません"
        (SstableReader.verifyBlocks
            { partial with
                EntryCount = partial.EntryCount + 1L
            })

    expectErrorKind
        ErrorKind.CorruptionError
        "FooterのMaxSeqNoと不一致を拒否しません"
        (SstableReader.verifyBlocks
            { partial with
                MaxSeqNo = partial.MaxSeqNo + 1UL
            })
