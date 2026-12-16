// ===========================================================================
// SstableWriter.fsのテスト（書き出し）
// ===========================================================================

module RykDb.SstableWriterTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``SstableWriter.writeTo: 入力のseqは1回だけ列挙する`` () =
    let items =
        [|
            for i in 1..5 -> SstEntry.make (intKey i) (uint64 i) (Some [| SqlValue.Int(int64 i) |])
        |]

    let mutable enumerations = 0

    let once =
        seq {
            enumerations <- enumerations + 1

            if enumerations > 1 then
                failwith "入力が 2回列挙されています"

            yield! items
        }

    use stream = new System.IO.MemoryStream()

    let info =
        ok (SstableWriter.writeToWithCompression stream BlockCompression.None 0.01 items.Length once)

    Assert.Equal(1, enumerations)
    Assert.Equal<int64>(5L, info.EntryCount)
    Assert.Equal<byte array>(intKey 1, info.FirstKey)
    Assert.Equal<byte array>(intKey 5, info.LastKey)
    Assert.Equal<uint64>(5UL, info.MaxSeqNo)
    // 書いたバイト数とSizeが食い違わない
    Assert.Equal<int64>(int64 (stream.ToArray().Length), info.Size)

[<Fact>]
let ``SstableWriter.writeTo: 見積りより実件数が多くてもBloomはfalse negativeを出さない`` () =
    let items =
        [|
            for i in 1..200 -> SstEntry.make (intKey i) (uint64 i) (Some [| SqlValue.Int(int64 i) |])
        |]

    use stream = new System.IO.MemoryStream()
    // 見積り1件で200件を書く（BloomBuilderは件数超過を許容する）。
    let info =
        ok (SstableWriter.writeToWithCompression stream BlockCompression.None 0.01 1 items)

    let bloom = expectSome "Bloom" info.Bloom

    items
    |> Array.iter (fun e ->
        let hash = Hashing.hashBytes (SstEntry.key e) |> Hashing.mix
        Assert.True(BloomFilter.mightContain bloom hash, "Bloom の false negative"))

let private compressibleEntries () =
    Array.init 200 (fun i ->
        SstEntry.make
            (intKey i)
            (uint64 (i + 1))
            (Some [| SqlValue.Int(int64 i); SqlValue.Text(System.String('a', 256)) |]))
    |> Array.sortWith SstEntry.compare

let private writeCompressedSst (dir: string) (name: string) (compression: BlockCompression) (entries: SstEntry array) =
    let path = System.IO.Path.Combine(dir, name)

    let info =
        protect (fun () ->
            use stream =
                new System.IO.FileStream(
                    path,
                    System.IO.FileMode.CreateNew,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.None
                )

            SstableWriter.writeToWithCompression stream compression 0.01 entries.Length entries
            |> Result.map (fun info ->
                stream.Flush true
                info))
        |> Result.bind id

    path, ok info

[<Fact>]
let ``Sstable: DeflateとBrotliで往復でき圧縮される`` () =
    withDir "sstable-compression" (fun dir ->
        let entries = compressibleEntries ()
        let _, noneInfo = writeCompressedSst dir "none.sst" BlockCompression.None entries

        let deflatePath, _ =
            writeCompressedSst dir "deflate.sst" BlockCompression.Deflate entries

        let brotliPath, _ =
            writeCompressedSst dir "brotli.sst" BlockCompression.Brotli entries

        Assert.True(noneInfo.Size > 0L, "無圧縮SSTableが空です")

        for label, path, codec in [ "Deflate", deflatePath, 1uy; "Brotli", brotliPath, 2uy ] do
            let size = System.IO.FileInfo(path).Length
            Assert.True(size < noneInfo.Size, sprintf "%sが無圧縮より小さくありません（%d >= %d）" label size noneInfo.Size)
            let partial = ok (SstableReader.openPartial path)
            Assert.Equal(7, partial.FormatVersion)
            let raw = System.IO.File.ReadAllBytes path
            Assert.True(raw.[partial.Index.[0].Offset] = codec, sprintf "%sのコーデックが想定と違います" label)
            let decoded = ok (SstableReader.rangeScanPartial [||] 0 partial |> SstScan.toArray)
            Assert.Equal(entries.Length, decoded.Length)

            for i in 0 .. entries.Length - 1 do
                Assert.Equal<byte array>(SstEntry.key entries.[i], SstEntry.key decoded.[i])

                let expected = expectSome "元の値" (SstEntry.value entries.[i])
                let actual = expectSome "復号した値" (SstEntry.value decoded.[i])

                let toText row =
                    row |> Array.map SqlLiteral.toSqlLiteral |> String.concat ","

                Assert.Equal<string>(toText expected, toText actual))
