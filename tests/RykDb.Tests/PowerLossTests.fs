// ===========================================================================
// PowerLossTests — 電源断モデルによる耐久画像のリプレイ（L2: C2/C3）。
// 同期イベントごとのスナップショットから各prefixの耐久画像を作り、openして検証する。
// ===========================================================================

module RykDb.PowerLossTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.DurabilitySupport

/// SQLシナリオのACK済み操作。
type private AckedOp =
    | TableCreated of eventCount: int
    | RowsInserted of eventCount: int * ids: int64 list
    | RowUpdated of eventCount: int * id: int64
    | RowDeleted of eventCount: int * id: int64
    | IndexCreated of eventCount: int
    | ColumnAdded of eventCount: int

let private countOf =
    function
    | TableCreated n
    | RowsInserted(n, _)
    | RowUpdated(n, _)
    | RowDeleted(n, _)
    | IndexCreated n
    | ColumnAdded n -> n

let private baseValues =
    Map.ofList [ 1L, 10L; 2L, 20L; 3L, 30L; 4L, 40L; 6L, 60L; 7L, 70L; 8L, 80L ]

/// 同期イベント数を伴うSQLシナリオを実行し、記録したイベントとACK済み操作を返す。
let private runSqlScenario (dbDir: string) =
    let model = DurabilityImage.ModelSync(NativeStorageSync() :> IStorageSync, dbDir)

    let options =
        { SessionOptions.Default with
            DurabilityProfile = DurabilityProfile.PowerLoss model
            BackgroundFlush = false
            CompactionIntervalMs = 0
        }

    let session = ok (Session.OpenWithSync(dbDir, options))
    let acked = ResizeArray<AckedOp>()

    try
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER NOT NULL, name TEXT)")
        |> ignore

        acked.Add(TableCreated model.Events.Length)

        ok (session.Begin())
        ok (session.Execute "INSERT INTO t (id, v, name) VALUES (1, 10, 'a')") |> ignore
        ok (session.Execute "INSERT INTO t (id, v, name) VALUES (2, 20, 'b')") |> ignore
        ok (session.Execute "INSERT INTO t (id, v, name) VALUES (3, 30, 'c')") |> ignore
        ok (session.Commit())
        acked.Add(RowsInserted(model.Events.Length, [ 1L; 2L; 3L ]))

        ok (session.Execute "INSERT INTO t (id, v, name) VALUES (4, 40, 'd')") |> ignore
        acked.Add(RowsInserted(model.Events.Length, [ 4L ]))

        ok (session.Execute "UPDATE t SET v = 110 WHERE id = 1") |> ignore
        acked.Add(RowUpdated(model.Events.Length, 1L))

        ok (session.Execute "DELETE FROM t WHERE id = 2") |> ignore
        acked.Add(RowDeleted(model.Events.Length, 2L))

        // ROLLBACKした行はどの画像でも見えてはいけない。
        ok (session.Begin())
        ok (session.Execute "INSERT INTO t (id, v, name) VALUES (5, 50, 'e')") |> ignore
        ok (session.Rollback())

        ok (session.Execute "CREATE INDEX ix_v ON t (v)") |> ignore
        acked.Add(IndexCreated model.Events.Length)

        ok (session.Execute "ALTER TABLE t ADD COLUMN note INTEGER DEFAULT 7") |> ignore
        acked.Add(ColumnAdded model.Events.Length)

        ok (session.Flush())

        ok (session.Begin())
        ok (session.Execute "INSERT INTO t (id, v, name) VALUES (6, 60, 'f')") |> ignore
        ok (session.Execute "INSERT INTO t (id, v, name) VALUES (7, 70, 'g')") |> ignore
        ok (session.Commit())
        acked.Add(RowsInserted(model.Events.Length, [ 6L; 7L ]))

        ok (session.Execute "INSERT INTO t (id, v, name) VALUES (8, 80, 'h')") |> ignore
        acked.Add(RowsInserted(model.Events.Length, [ 8L ]))
    finally
        session.Close() |> ignore

    model.Events, acked |> Seq.toList

let private readRows (session: Session) : Map<int64, int64> =
    let result = ok (session.Execute "SELECT id, v FROM t")

    result.Rows
    |> Array.map (fun row -> asInt row.[0], asInt row.[1])
    |> Map.ofArray

let private assertIndexConsistent (session: Session) (rows: Map<int64, int64>) =
    let indexes = ok (session.Execute "SHOW INDEXES FROM t")
    let names = indexes.Rows |> Array.map (fun row -> asText row.[0]) |> Set.ofArray

    if Set.contains "ix_v" names && not rows.IsEmpty then
        let _, sampleV = rows |> Map.toSeq |> Seq.head

        let plan =
            ok (session.Execute(sprintf "EXPLAIN SELECT id FROM t WHERE v = %d" sampleV))

        let usesIndex =
            plan.Rows
            |> Array.exists (fun row ->
                match row.[0] with
                | SqlValue.Text text -> text.Contains "ix_v"
                | _ -> false)

        Assert.True(usesIndex, sprintf "ix_v があるのに EXPLAIN が索引を使いません: %A" (plan.Rows |> Array.map (fun row -> row.[0])))

        for entry in rows do
            let result =
                ok (session.Execute(sprintf "SELECT id FROM t WHERE v = %d" entry.Value))

            let ids = result.Rows |> Array.map (fun row -> asInt row.[0]) |> Array.toList
            Assert.Equal<int64 list>([ entry.Key ], ids)

let private verifySqlImage (root: string) (imageIndex: int) (events: DurabilityImage.Event list) (acked: AckedOp list) =
    let files = DurabilityImage.filesAfter Map.empty events imageIndex
    let dir = subdir root (sprintf "image-%03d" imageIndex)
    DurabilityImage.materialize dir files
    let session = ok (Session.OpenWithSync(dir, verifyOptions))
    let tables = ok (session.TableNames())

    let required (n: int) = n <= imageIndex

    let anyRequired = acked |> List.exists (fun op -> required (countOf op))

    let rows =
        try
            if not (List.contains "t" tables) then
                Assert.False(anyRequired, sprintf "image %d: テーブルtが無いのにACK済み操作があります" imageIndex)
                Map.empty
            else
                let rows = readRows session

                let requiredInserts =
                    acked
                    |> List.choose (function
                        | RowsInserted(n, ids) when required n -> Some ids
                        | _ -> None)
                    |> List.concat
                    |> Set.ofList

                let updateDone =
                    acked
                    |> List.exists (function
                        | RowUpdated(n, 1L) when required n -> true
                        | _ -> false)

                let deleteDone =
                    acked
                    |> List.exists (function
                        | RowDeleted(n, 2L) when required n -> true
                        | _ -> false)

                let requiredRows =
                    requiredInserts
                    |> Seq.map (fun id ->
                        let value = if id = 1L && updateDone then 110L else baseValues.[id]

                        id, value)
                    |> Map.ofSeq
                    |> fun map -> if deleteDone then Map.remove 2L map else map

                for KeyValue(id, value) in requiredRows do
                    Assert.Equal<int64 option>(Some value, Map.tryFind id rows)

                if deleteDone then
                    Assert.False(rows.ContainsKey 2L, sprintf "image %d: DELETE済みのid=2が残っています" imageIndex)

                for entry in rows do
                    Assert.True(
                        baseValues.ContainsKey entry.Key,
                        sprintf "image %d: 未知のid %d が現れました" imageIndex entry.Key
                    )

                    let allowed =
                        match entry.Key with
                        | 1L -> entry.Value = 10L || entry.Value = 110L
                        | 2L -> entry.Value = 20L
                        | _ -> baseValues.TryFind entry.Key = Some entry.Value

                    Assert.True(allowed, sprintf "image %d: id=%d の値が不正です: %d" imageIndex entry.Key entry.Value)

                // 未ACKのINSERTグループは、全行が元の値で見えるか全く見えないかのどちらか。
                let pendingGroups =
                    acked
                    |> List.choose (function
                        | RowsInserted(n, ids) when not (required n) -> Some ids
                        | _ -> None)

                for ids in pendingGroups do
                    let present =
                        ids
                        |> List.filter (fun id ->
                            match Map.tryFind id rows with
                            | Some value -> value = baseValues.[id]
                            | None -> false)

                    Assert.True(
                        present.IsEmpty || present.Length = ids.Length,
                        sprintf "image %d: 未ACKのINSERTが部分的に見えます（ids=%A, present=%A）" imageIndex ids present
                    )

                // note列は、あるなら全行がDEFAULTの7であること。
                match session.Execute "SELECT id, note FROM t" with
                | Ok result ->
                    for row in result.Rows do
                        Assert.Equal<int64>(7L, asInt row.[1])
                | Error e ->
                    let columnAdded =
                        acked
                        |> List.exists (function
                            | ColumnAdded n when required n -> true
                            | _ -> false)

                    Assert.False(columnAdded, sprintf "image %d: ALTERがACK済みなのにnote列がありません" imageIndex)
                    Assert.Equal<ErrorKind>(ErrorKind.NameError, e.Kind)

                // 索引は、ACK済みなら存在し、存在するなら完全でなければならない。
                let indexRequired =
                    acked
                    |> List.exists (function
                        | IndexCreated n when required n -> true
                        | _ -> false)

                let indexes = ok (session.Execute "SHOW INDEXES FROM t")

                let indexNames =
                    indexes.Rows |> Array.map (fun row -> asText row.[0]) |> Set.ofArray

                if indexRequired then
                    Assert.True(Set.contains "ix_v" indexNames, sprintf "image %d: ACK済みのix_vがありません" imageIndex)

                assertIndexConsistent session rows
                ok (session.Verify()) |> ignore
                rows
        finally
            session.Close() |> ignore

    // 再オープンしても同じ内容（冪等）。
    let reopened = ok (Session.OpenWithSync(dir, verifyOptions))

    try
        let tables2 = ok (reopened.TableNames())

        if List.contains "t" tables then
            let rows2 = readRows reopened
            Assert.True((rows = rows2), sprintf "image %d: 再オープンで行が変わりました" imageIndex)
        else
            Assert.Equal<string list>([], tables2)
    finally
        reopened.Close() |> ignore

let private verifyEngineImage (root: string) (imageIndex: int) (events: DurabilityImage.Event list) =
    let files = DurabilityImage.filesAfter Map.empty events imageIndex
    let dir = subdir root (sprintf "image-%03d" imageIndex)
    DurabilityImage.materialize dir files

    let reopened =
        ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

    try
        ok (validateVersion reopened.Version) |> ignore

        Assert.True(
            reopened.Version.NextFileNumber > maxSstFileNumber dir,
            sprintf "image %d: NextFileNumber がディスク上の最大SSTable番号以下です" imageIndex
        )

        ok (StorageEngine.verifyAll reopened) |> ignore

        let present =
            [ 1..4 ]
            |> List.filter (fun i -> (ok (StorageEngineRead.getAtMasked (intKey i) [||] None reopened)).IsSome)

        // 書き込みは1..4の順なので、見えるキーは先頭からの連番（prefix）でなければならない。
        Assert.Equal<int list>([ 1 .. present.Length ], present)
        present.Length
    finally
        ok (StorageEngine.close reopened) |> ignore

[<Fact>]
let ``PowerLoss: SQLシナリオの全同期イベント境界から復旧できる`` () =
    withDir "power-sql" (fun root ->
        let dbDir = subdir root "db"
        let events, acked = runSqlScenario dbDir
        let summary = sprintf "events=%d acked=%d" events.Length acked.Length
        Assert.True(events.Length >= 10, sprintf "同期イベントが少なすぎます: %s" summary)

        Assert.True(
            events
            |> List.exists (function
                | DurabilityImage.FileSynced(path, _) -> path.EndsWith ".wal"
                | _ -> false),
            sprintf "WALのSyncFileイベントがありません: %s" summary
        )

        let snapshots =
            events
            |> List.choose (function
                | DurabilityImage.DirectorySynced files -> Some files
                | _ -> None)

        Assert.True(snapshots.Length >= 3, sprintf "ディレクトリ同期イベントが足りません: %s" summary)

        let names =
            snapshots
            |> List.collect (fun files -> files |> Map.keys |> Seq.toList)
            |> Set.ofList

        Assert.True(names |> Set.exists (fun name -> name.EndsWith ".sst"), "スナップショットにSSTableが現れません")
        Assert.True(names |> Set.exists (fun name -> name.EndsWith ".wal"), "スナップショットにWALが現れません")
        Assert.True(names |> Set.exists (fun name -> name.Contains "CURRENT.A"), "スナップショットにCURRENT.Aが現れません")
        Assert.True(names |> Set.exists (fun name -> name.Contains "CURRENT.B"), "スナップショットにCURRENT.Bが現れません")
        Assert.True(names |> Set.exists (fun name -> name.Contains "MANIFEST-"), "スナップショットにMANIFESTが現れません")

        for imageIndex in 0 .. events.Length do
            verifySqlImage root imageIndex events acked)

[<Fact>]
let ``PowerLoss: flushとcompactionの全同期イベント境界から復旧できる`` () =
    withDir "power-engine" (fun root ->
        let dbDir = subdir root "db"
        let model = DurabilityImage.ModelSync(NativeStorageSync() :> IStorageSync, dbDir)

        let options =
            { StorageEngineOpenOptions.Default with
                MemLimitBytes = Some 1
                SyncBackend = model
                BackgroundFlush = false
            }

        let mutable engine = ok (StorageEngine.openDatabaseWithOptions options dbDir)

        for i in 1..4 do
            engine <- ok (StorageEngineWrite.writeBatch [| Entry.put (intKey i) (uint64 i) (intRow i) |] engine)

            let next, flushError = ok (StorageEngineWrite.maybeFlush engine)
            Assert.True(flushError.IsNone, sprintf "%d 回目の flush が失敗しました: %A" i flushError)
            engine <- next

        Assert.True((Version.filesAt 1 engine.Version).Length > 0, "L0→L1 compaction が起きていません")
        let events = model.Events
        Assert.True(events.Length >= 6, sprintf "同期イベントが少なすぎます: %d" events.Length)

        Assert.True(
            events
            |> List.exists (function
                | DurabilityImage.FileSynced(path, _) -> path.EndsWith ".wal"
                | _ -> false),
            "WALのSyncFileイベントがありません"
        )

        let snapshots =
            events
            |> List.choose (function
                | DurabilityImage.DirectorySynced files -> Some files
                | _ -> None)

        let names =
            snapshots
            |> List.collect (fun files -> files |> Map.keys |> Seq.toList)
            |> Set.ofList

        Assert.True(names |> Set.exists (fun name -> name.EndsWith ".sst"), "スナップショットにSSTableが現れません")

        let finalCount =
            [ 0 .. events.Length ]
            |> List.map (fun imageIndex -> imageIndex, verifyEngineImage root imageIndex events)

        Assert.Equal<int>(4, snd (List.last finalCount))
        // 途中の画像は0..4件のprefixのどれかになる。
        for _, count in finalCount do
            Assert.True(count >= 0 && count <= 4, sprintf "件数が範囲外: %d" count))
