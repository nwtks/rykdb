// ===========================================================================
// EngineScan.fs
// ===========================================================================

module RykDb.EngineScanTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private scanKeys (visible: uint64 option) (engine: StorageEngine) =
    EngineScan.scanAtWithMemsWithCache engine.Dir engine.Version [ engine.Mem ] [||] 0 None visible None
    |> ok
    |> SstScan.toArray
    |> ok
    |> Array.map SstEntry.key
    |> Array.toList

[<Fact>]
let ``EngineScan.scanAtWith: memtableとSSTableをキー昇順にマージする`` () =
    withDir "engine-scan-merge" (fun dir ->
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

        let engine, flushed =
            ok (StorageEngineWrite.flushIfNeededWith (fun () -> 2L) engine)

        Assert.True flushed

        let engine =
            ok (
                StorageEngineWrite.writeBatch
                    [| Entry.put (intKey 2) 2UL (intRow 2); Entry.put (intKey 3) 3UL (intRow 3) |]
                    engine
            )

        Assert.Equal<byte array list>([ intKey 1; intKey 2; intKey 3 ], scanKeys None engine))

[<Fact>]
let ``EngineScan.scanAtWith: visibleで古い版を選び、tombstoneを返さない`` () =
    withDir "engine-scan-visible" (fun dir ->
        let engine =
            ok (
                StorageEngine.openDatabaseWithOptions
                    { StorageEngineOpenOptions.Default with
                        MemLimitBytes = Some 1
                    }
                    dir
            )

        let engine =
            ok (
                StorageEngineWrite.writeBatch
                    [| Entry.put (intKey 1) 1UL (intRow 1); Entry.put (intKey 2) 2UL (intRow 2) |]
                    engine
            )

        let engine, flushed =
            ok (StorageEngineWrite.flushIfNeededWith (fun () -> 2L) engine)

        Assert.True flushed

        let engine =
            ok (
                StorageEngineWrite.writeBatch
                    [| Entry.delete (intKey 1) 3UL; Entry.put (intKey 2) 4UL (intRow 22) |]
                    engine
            )

        Assert.Equal<byte array list>([ intKey 1; intKey 2 ], scanKeys (Some 2UL) engine)

        let latest =
            EngineScan.scanAtWithMemsWithCache engine.Dir engine.Version [ engine.Mem ] [||] 0 None None None
            |> ok
            |> SstScan.toArray
            |> ok

        Assert.Equal<byte array list>([ intKey 2 ], latest |> Array.map SstEntry.key |> Array.toList)

        match SstEntry.value latest.[0] with
        | ValueSome [| SqlValue.Int v |] -> Assert.Equal(22L, v)
        | other -> failActual "value" other)

[<Fact>]
let ``EngineScan.scanAtWith: limit件を出力した時点で終端になる`` () =
    withDir "engine-scan-limit" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let engine =
            ok (
                StorageEngineWrite.writeBatch
                    [|
                        Entry.put (intKey 1) 1UL (intRow 1)
                        Entry.put (intKey 2) 2UL (intRow 2)
                        Entry.put (intKey 3) 3UL (intRow 3)
                    |]
                    engine
            )

        let rows =
            EngineScan.scanAtWithMemsWithCache engine.Dir engine.Version [ engine.Mem ] [||] 2 None None None
            |> ok
            |> SstScan.toArray
            |> ok

        Assert.Equal(2, rows.Length)
        Assert.Equal<byte array list>([ intKey 1; intKey 2 ], rows |> Array.map SstEntry.key |> Array.toList))

let private scanDesc
    (visible: uint64 option)
    (startKey: byte array option)
    (endKey: byte array option)
    (limit: int)
    (engine: StorageEngine)
    =
    EngineScan.scanDescAtWithMemsWithCache
        engine.Dir
        engine.Version
        [ engine.Mem ]
        startKey
        endKey
        limit
        None
        visible
        None
    |> ok
    |> SstScan.toArray
    |> ok

[<Fact>]
let ``EngineScan.scanDescAtWith: memtableとSSTableをキー降順にマージしtombstoneを飛ばす`` () =
    withDir "engine-scan-desc" (fun dir ->
        let engine =
            ok (
                StorageEngine.openDatabaseWithOptions
                    { StorageEngineOpenOptions.Default with
                        MemLimitBytes = Some 1
                    }
                    dir
            )

        let engine =
            ok (
                StorageEngineWrite.writeBatch
                    [|
                        for i in 1..5 do
                            Entry.put (intKey i) (uint64 i) (intRow i)
                    |]
                    engine
            )

        let engine, flushed =
            ok (StorageEngineWrite.flushIfNeededWith (fun () -> 6L) engine)

        Assert.True flushed

        // 4をtombstone化し、2を更新して6を追加する。
        let engine =
            ok (
                StorageEngineWrite.writeBatch
                    [|
                        Entry.delete (intKey 4) 7UL
                        Entry.put (intKey 2) 8UL (intRow 22)
                        Entry.put (intKey 6) 9UL (intRow 6)
                    |]
                    engine
            )

        let keys (rows: SstEntry array) =
            rows |> Array.map SstEntry.key |> Array.toList

        Assert.Equal<byte array list>(
            [ intKey 6; intKey 5; intKey 3; intKey 2; intKey 1 ],
            scanDesc None None None 0 engine |> keys
        )

        let latest = scanDesc None None None 0 engine

        match SstEntry.value latest.[3] with
        | ValueSome [| SqlValue.Int v |] -> Assert.Equal(22L, v)
        | other -> failActual "intRow 22" other

        // limit件を出した時点で閉じて終端する。
        Assert.Equal<byte array list>([ intKey 6; intKey 5 ], scanDesc None None None 2 engine |> keys)

        // 下限で止まる（3以上）。
        Assert.Equal<byte array list>(
            [ intKey 6; intKey 5; intKey 3 ],
            scanDesc None (Some(intKey 3)) None 0 engine |> keys
        )

        // 上限で止まる（3以下）。
        Assert.Equal<byte array list>(
            [ intKey 3; intKey 2; intKey 1 ],
            scanDesc None None (Some(intKey 3)) 0 engine |> keys
        )

        // 可視性: visible 6 では tombstone(seq7) と更新(seq8)・追加(seq9) が見えない。
        Assert.Equal<byte array list>(
            [ intKey 5; intKey 4; intKey 3; intKey 2; intKey 1 ],
            scanDesc (Some 6UL) None None 0 engine |> keys
        ))

[<Fact>]
let ``EngineScan: memtableの走査に列マスクを適用する（昇順・降順）`` () =
    withDir "engine-scan-mask" (fun dir ->
        let engine =
            ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

        let engine =
            ok (
                StorageEngineWrite.writeBatch
                    [| Entry.put (intKey 1) 1UL [| SqlValue.Int 10L; SqlValue.Text "x" |] |]
                    engine
            )

        let mask: Mask = [| true; false |]

        let check (entries: SstEntry array) =
            Assert.Equal(1, entries.Length)

            match SstEntry.value entries.[0] with
            | ValueSome values -> Assert.Equal<SqlValue array>([| SqlValue.Int 10L; SqlValue.Unloaded |], values)
            | ValueNone -> failActual "値" ValueNone

        let asc =
            EngineScan.scanAtWithMemsWithCache engine.Dir engine.Version [ engine.Mem ] [||] 0 (Some mask) None None
            |> ok
            |> SstScan.toArray
            |> ok

        check asc

        let desc =
            EngineScan.scanDescAtWithMemsWithCache
                engine.Dir
                engine.Version
                [ engine.Mem ]
                None
                None
                0
                (Some mask)
                None
                None
            |> ok
            |> SstScan.toArray
            |> ok

        check desc)
