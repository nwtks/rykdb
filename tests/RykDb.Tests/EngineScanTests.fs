// ===========================================================================
// EngineScan.fs
// ===========================================================================

module RykDb.EngineScanTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private scanKeys (visible: uint64 option) (engine: StorageEngine) =
    EngineScan.scanAtWith engine.Dir engine.Version engine.Mem [||] 0 None visible
    |> ok
    |> SstScan.toArray
    |> ok
    |> Array.map SstEntry.key
    |> Array.toList

[<Fact>]
let ``EngineScan.scanAtWith: memtableとSSTableをキー昇順にマージする`` () =
    withDir "engine-scan-merge" (fun dir ->
        let engine = ok (StorageEngine.openDatabaseWith (Some 1) dir)

        let engine =
            ok (StorageEngine.writeBatch [| Entry.put (intKey 1) 1UL (intRow 1) |] engine)

        let engine, flushed = ok (StorageEngine.flushIfNeededWith (fun () -> 2L) engine)
        Assert.True flushed

        let engine =
            ok (
                StorageEngine.writeBatch
                    [| Entry.put (intKey 2) 2UL (intRow 2); Entry.put (intKey 3) 3UL (intRow 3) |]
                    engine
            )

        Assert.Equal<byte array list>([ intKey 1; intKey 2; intKey 3 ], scanKeys None engine))

[<Fact>]
let ``EngineScan.scanAtWith: visibleで古い版を選び、tombstoneを返さない`` () =
    withDir "engine-scan-visible" (fun dir ->
        let engine = ok (StorageEngine.openDatabaseWith (Some 1) dir)

        let engine =
            ok (
                StorageEngine.writeBatch
                    [| Entry.put (intKey 1) 1UL (intRow 1); Entry.put (intKey 2) 2UL (intRow 2) |]
                    engine
            )

        let engine, flushed = ok (StorageEngine.flushIfNeededWith (fun () -> 2L) engine)
        Assert.True flushed

        let engine =
            ok (
                StorageEngine.writeBatch [| Entry.delete (intKey 1) 3UL; Entry.put (intKey 2) 4UL (intRow 22) |] engine
            )

        Assert.Equal<byte array list>([ intKey 1; intKey 2 ], scanKeys (Some 2UL) engine)

        let latest =
            EngineScan.scanAtWith engine.Dir engine.Version engine.Mem [||] 0 None None
            |> ok
            |> SstScan.toArray
            |> ok

        Assert.Equal<byte array list>([ intKey 2 ], latest |> Array.map SstEntry.key |> Array.toList)

        match SstEntry.value latest.[0] with
        | Some [| SqlValue.Int v |] -> Assert.Equal(22L, v)
        | other -> failActual "value" other)

[<Fact>]
let ``EngineScan.scanAtWith: limit件を出力した時点で終端になる`` () =
    withDir "engine-scan-limit" (fun dir ->
        let engine = ok (StorageEngine.openDatabaseWith None dir)

        let engine =
            ok (
                StorageEngine.writeBatch
                    [|
                        Entry.put (intKey 1) 1UL (intRow 1)
                        Entry.put (intKey 2) 2UL (intRow 2)
                        Entry.put (intKey 3) 3UL (intRow 3)
                    |]
                    engine
            )

        let rows =
            EngineScan.scanAtWith engine.Dir engine.Version engine.Mem [||] 2 None None
            |> ok
            |> SstScan.toArray
            |> ok

        Assert.Equal(2, rows.Length)
        Assert.Equal<byte array list>([ intKey 1; intKey 2 ], rows |> Array.map SstEntry.key |> Array.toList))
