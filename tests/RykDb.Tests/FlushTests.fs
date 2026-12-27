// ===========================================================================
// Flush.fs
// ===========================================================================

module RykDb.FlushTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private memWithOneRow () =
    Memtable.insert (Entry.put (intKey 1) 1UL (intRow 1)) Memtable.Empty

let private flush (dir: string) (manifestNumber: ManifestNumber) (version: Version) (mem: Memtable) (wal: WalState) =
    Flush.flushWithOptions
        dir
        manifestNumber
        version
        mem
        wal
        BlockCompression.None
        (BclStorageSync.Instance :> IStorageSync)
        None

[<Fact>]
let ``Flush.flush: SSTableを書き、MANIFESTとWALを進める`` () =
    withDir "flush-applied" (fun dir ->
        let version, manifestNumber =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let wal = { FileNumber = 1L; Size = 0L }

        match flush dir manifestNumber version (memWithOneRow ()) wal with
        | Flush.Outcome.Flushed(flushedVersion, flushedManifestNumber, newWal) ->
            Assert.Equal<ManifestNumber>(manifestNumber, flushedManifestNumber)
            Assert.Equal<FileNumber list>([ 1L ], Version.allFiles flushedVersion |> List.map _.FileNumber)
            Assert.Equal<FileNumber>(2L, newWal.FileNumber)
            Assert.Equal<int64>(3L, flushedVersion.NextFileNumber)
            Assert.True(System.IO.File.Exists(FileMetaData.path dir 1L), "SSTableが書かれていません")
            Assert.True(System.IO.File.Exists(Wal.path dir 2L), "新しいWALが作られていません")
        | other -> failActual "Flushed ではない" other)

[<Fact>]
let ``Flush.flush: MANIFESTへ追記できないときは出力SSTを残さない`` () =
    withDir "flush-not-applied" (fun dir ->
        let version, manifestNumber =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let wal = { FileNumber = 1L; Size = 0L }

        // MANIFESTを消して追記を失敗させる（CURRENTはFlushでは読まない）。
        System.IO.Directory.GetFiles(dir, "MANIFEST-*")
        |> Array.iter System.IO.File.Delete

        match flush dir manifestNumber version (memWithOneRow ()) wal with
        | Flush.Outcome.NotFlushed(bumped, error) ->
            Assert.Equal<int64>(2L, bumped.NextFileNumber)
            Assert.Equal<ErrorKind>(ErrorKind.CorruptionError, error.Kind)
            Assert.False(System.IO.File.Exists(FileMetaData.path dir 1L), "未反映のSSTableが残っています")
        | other -> failActual "NotFlushed ではない" other)

[<Fact>]
let ``Flush.flush: WAL切り替えに失敗してもMANIFEST反映済みのVersionを返す`` () =
    withDir "flush-wal-fail" (fun dir ->
        let version, manifestNumber =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let wal = { FileNumber = 1L; Size = 0L }

        // 次のWAL番号2をディレクトリで塞ぎ、Wal.createを失敗させる。
        System.IO.Directory.CreateDirectory(Wal.path dir 2L) |> ignore

        match flush dir manifestNumber version (memWithOneRow ()) wal with
        | Flush.Outcome.FlushedWithRotateError(flushedVersion, flushedManifestNumber, error) ->
            Assert.Equal<ManifestNumber>(manifestNumber, flushedManifestNumber)
            Assert.Equal<FileNumber list>([ 1L ], Version.allFiles flushedVersion |> List.map _.FileNumber)
            Assert.Equal<int64>(2L, flushedVersion.NextFileNumber)
            Assert.Equal<ErrorKind>(ErrorKind.IoError, error.Kind)
            Assert.True(System.IO.File.Exists(FileMetaData.path dir 1L), "MANIFEST反映済みのSSTableが消えています")
        | other -> failActual "FlushedWithRotateError ではない" other)

[<Fact>]
let ``Flush.flush: 空のmemtableは何もしない`` () =
    withDir "flush-empty" (fun dir ->
        let version, manifestNumber =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        match flush dir manifestNumber version Memtable.Empty { FileNumber = 1L; Size = 0L } with
        | Flush.Outcome.Nothing -> ()
        | other -> failActual "Nothing ではない" other)
