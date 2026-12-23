// ===========================================================================
// RecoveryCrashTests — 復旧中に再クラッシュしても次のopenで復旧できる（CC-10 / L4）。
// workerがStorageEngineのRecoveryHookでチェックポイントに到達したら即終了する。
// ===========================================================================

module RykDb.RecoveryCrashTests

open System.IO
open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.DurabilitySupport

let private hasRow (engine: StorageEngine) (i: int) =
    (ok (StorageEngineRead.getAtMasked (intKey i) [||] None engine)).IsSome

/// クラッシュ直後相当の状態（flush済みSST + 未反映WAL + 孤児SST）を作る。closeはしない。
let private makeCrashedState (dir: string) =
    let options =
        { StorageEngineOpenOptions.Default with
            MemLimitBytes = Some 1
        }

    let mutable engine = ok (StorageEngine.openDatabaseWithOptions options dir)

    for i in 1..3 do
        engine <- ok (StorageEngineWrite.writeBatch [| Entry.put (intKey i) (uint64 i) (intRow i) |] engine)

        let next, flushError = ok (StorageEngineWrite.maybeFlush engine)
        Assert.True(flushError.IsNone, sprintf "%d 回目の flush が失敗しました: %A" i flushError)
        engine <- next

    // flush前の行を現在のWALに残す（closeしないのでmemtableは失われる）。
    for i in 4..5 do
        engine <- ok (StorageEngineWrite.writeBatch [| Entry.put (intKey i) (uint64 i) (intRow i) |] engine)

    // 参照されないSSTableを1つ置き、検疫を通す。
    let sstFiles = Directory.GetFiles(dir, "*.sst")
    Assert.True(sstFiles.Length > 0, "クラッシュ状態にSSTableがありません")
    let orphanPath = FileMetaData.path dir engine.Version.NextFileNumber
    File.Copy(sstFiles.[0], orphanPath, true)

let private checkpoints =
    [
        "manifest-open"
        "manifest-gc"
        "orphan-quarantine"
        "orphan-sweep"
        "hydrate"
        "wal-enumerated"
        "wal-replay-read:"
        "wal-replay-truncated:"
        "wal-collected"
        "wal-state-ready"
        "before-final-sync"
        "after-final-sync"
    ]

let private crashAt (dir: string) (checkpoint: string) =
    use worker =
        new WorkerProcess([ "recover-crash"; "--dir"; dir; "--checkpoint"; checkpoint ])

    let exited = worker.WaitForExit 30000
    let code = if exited then worker.ExitCode else -1

    Assert.True(
        exited && code = 86,
        sprintf "%s: workerがチェックポイントで終了しません（exited=%b, code=%d, stderr=%A）" checkpoint exited code worker.StderrLines
    )

let private verifyRows (dir: string) (label: string) =
    let engine =
        ok (StorageEngine.openDatabaseWithOptions StorageEngineOpenOptions.Default dir)

    try
        ok (validateVersion engine.Version) |> ignore

        Assert.True(
            engine.Version.NextFileNumber > maxSstFileNumber dir,
            sprintf "%s: NextFileNumber がディスク上の最大SSTable番号以下です" label
        )

        for i in 1..5 do
            Assert.True(hasRow engine i, sprintf "%s: 行 %d が見えません" label i)

        ok (StorageEngine.verifyAll engine) |> ignore
        let quarantine = Path.Combine(dir, Recovery.QuarantineDirName)

        Assert.True(
            Directory.Exists quarantine
            && Directory.GetFiles(quarantine, "*.sst").Length >= 1,
            sprintf "%s: 孤児が.orphansへ退避されていません" label
        )
    finally
        ok (StorageEngine.close engine) |> ignore

[<Fact>]
let ``RecoveryCrash: 復旧の各チェックポイントで再クラッシュしても次のopenで復旧できる`` () =
    withDir "recovery-crash-phases" (fun root ->
        for checkpoint in checkpoints do
            let dir = subdir root (checkpoint.Replace(':', '_'))
            makeCrashedState dir
            crashAt dir checkpoint
            verifyRows dir checkpoint
            verifyRows dir (checkpoint + "（冪等再open）"))

[<Fact>]
let ``RecoveryCrash: 復旧中に2回続けてクラッシュしても復旧できる`` () =
    withDir "recovery-crash-double" (fun dir ->
        makeCrashedState dir
        crashAt dir "manifest-gc"
        crashAt dir "wal-replay-truncated:"
        verifyRows dir "二重再クラッシュ")

[<Fact>]
let ``RecoveryCrash: RecoveryHookは復旧のチェックポイントを順に通知する`` () =
    withDir "recovery-hook-order" (fun dir ->
        makeCrashedState dir
        let seen = ResizeArray<string>()

        let options =
            { StorageEngineOpenOptions.Default with
                RecoveryHook = Some(fun name -> seen.Add name)
            }

        let engine = ok (StorageEngine.openDatabaseWithOptions options dir)

        try
            ok (validateVersion engine.Version) |> ignore

            for i in 1..5 do
                Assert.True(hasRow engine i, sprintf "行 %d が見えません" i)

            ok (StorageEngine.verifyAll engine) |> ignore
        finally
            ok (StorageEngine.close engine) |> ignore

        let names = seen |> Seq.toList

        let prefix =
            names
            |> List.filter (fun name ->
                [
                    "manifest-open"
                    "manifest-gc"
                    "orphan-quarantine"
                    "orphan-sweep"
                    "hydrate"
                    "wal-enumerated"
                ]
                |> List.contains name)

        Assert.Equal<string list>(
            [
                "manifest-open"
                "manifest-gc"
                "orphan-quarantine"
                "orphan-sweep"
                "hydrate"
                "wal-enumerated"
            ],
            prefix
        )

        let firstIndex (prefixOf: string) =
            names
            |> List.findIndex (fun name -> name.StartsWith(prefixOf, System.StringComparison.Ordinal))

        Assert.True(firstIndex "wal-replay-read:" < firstIndex "wal-replay-truncated:", "WALの読取りと切詰めの順序が逆です")
        Assert.True(firstIndex "wal-replay-truncated:" < List.findIndex ((=) "wal-collected") names, "WAL回収が切詰めより先です")

        Assert.True(
            List.findIndex ((=) "wal-collected") names < List.findIndex ((=) "wal-state-ready") names,
            "wal-state-ready の順序が不正です"
        )

        Assert.Equal<string>("after-final-sync", List.last names)
        Assert.Equal<string>("before-final-sync", names.[names.Length - 2]))
