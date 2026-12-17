// ===========================================================================
// CommitDurability.fs（グループfsync）
// ===========================================================================

// ===========================================================================
// DatabaseHost.fsのテスト: グループコミット（CommitDurability）と
// 共有committed state（snapshot登録・解除）
// ===========================================================================

module RykDb.CommitDurabilityTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private pos (fileNumber: FileNumber) (size: int) : WalState =
    { FileNumber = fileNumber; Size = size }

[<Fact>]
let ``CommitDurability: Normalはcommitで同期せずCloseで同期する`` () =
    let mutable syncs = 0

    let durable =
        CommitDurability(
            (fun _ ->
                syncs <- syncs + 1
                ret ()),
            durabilityMode = DurabilityMode.Normal
        )

    let target = pos 50L 10
    durable.Register target
    ok (durable.Await target)
    Assert.Equal(0, syncs)
    Assert.True durable.Failure.IsNone
    Assert.True (durable.SyncOnClose target).IsNone
    Assert.Equal(1, syncs)

[<Fact>]
let ``CommitDurability: OffはCloseでも同期しない`` () =
    let mutable syncs = 0

    let durable =
        CommitDurability(
            (fun _ ->
                syncs <- syncs + 1
                ret ()),
            durabilityMode = DurabilityMode.Off
        )

    let target = pos 60L 10
    durable.Register target
    ok (durable.Await target)
    Assert.True (durable.SyncOnClose target).IsNone
    Assert.Equal(0, syncs)

[<Fact>]
let ``CommitDurability: BatchDelay付きでも同期に成功する`` () =
    let mutable syncs = 0

    let durable =
        CommitDurability(
            (fun _ ->
                syncs <- syncs + 1
                ret ()),
            batchDelayMicros = 100
        )

    let target = pos 70L 10
    durable.Register target
    ok (durable.Await target)
    Assert.Equal(1, syncs)

[<Fact>]
let ``CommitDurability: 複数登録を1回のfsyncにまとめる`` () =
    let mutable syncs = 0
    let targets = ResizeArray<WalState>()

    let durable =
        CommitDurability(fun target ->
            syncs <- syncs + 1
            targets.Add target
            ret ())

    let first = pos 10L 100
    let second = pos 10L 200
    durable.Register first
    durable.Register second
    ok (durable.Await first)
    ok (durable.Await second)
    Assert.Equal(1, syncs)
    Assert.Equal<WalState>(second, targets.[0])

[<Fact>]
let ``CommitDurability: 後のファイルが同期済みなら古い位置は待たない`` () =
    let mutable syncs = 0

    let durable =
        CommitDurability(fun _ ->
            syncs <- syncs + 1
            ret ())

    let newer = pos 20L 10
    durable.Register newer
    ok (durable.Await newer)
    ok (durable.Await(pos 19L 1000))
    Assert.Equal(1, syncs)

[<Fact>]
let ``CommitDurability: fsync失敗を全待機者に伝播し、再試行しない`` () =
    let mutable syncs = 0

    let durable =
        CommitDurability(fun _ ->
            syncs <- syncs + 1
            err (DbError.internalError "fsync failed"))

    durable.Register(pos 30L 10)
    expectError "最初の待機者がエラーになる" (durable.Await(pos 30L 10))
    expectError "後から来た待機者にもエラーを返す" (durable.Await(pos 30L 20))
    Assert.Equal(1, syncs)
    Assert.True durable.Failure.IsSome

[<Fact>]
let ``CommitDurability: 同時待機でもfsyncは1回だけ`` () =
    let mutable syncs = 0

    let durable =
        CommitDurability(fun _ ->
            System.Threading.Interlocked.Increment(&syncs) |> ignore
            ret ())

    let first = pos 40L 10
    let second = pos 40L 20
    durable.Register first
    durable.Register second

    let tasks =
        [|
            System.Threading.Tasks.Task.Run(fun () -> durable.Await first)
            System.Threading.Tasks.Task.Run(fun () -> durable.Await second)
        |]

    System.Threading.Tasks.Task.WaitAll(tasks |> Array.map (fun t -> t :> System.Threading.Tasks.Task))
    tasks |> Array.iter (fun t -> ok t.Result)
    Assert.Equal(1, syncs)

[<Fact>]
let ``CommitDurability: Recoverは最後に失敗した位置を同期し直す`` () =
    let mutable failSync = true
    let targets = ResizeArray<WalState>()

    let durable =
        CommitDurability(fun target ->
            targets.Add target

            if failSync then
                err (DbError.internalError "fsync failed")
            else
                ret ())

    let failed = pos 50L 10
    durable.Register failed
    expectError "最初のfsyncは失敗する" (durable.Await failed)
    Assert.True durable.Failure.IsSome

    failSync <- false
    ok (durable.Recover())
    Assert.True durable.Failure.IsNone
    Assert.Equal<WalState>(failed, targets.[targets.Count - 1])

    // 回復後は通常のcommitを続けられる。
    let next = pos 50L 20
    durable.Register next
    ok (durable.Await next)

    // 失敗していないときのRecoverは何もしない。
    ok (durable.Recover())

[<Fact>]
let ``CommitDurability: 失敗時に後から登録された位置もRecoverが覆う`` () =
    let syncEntered = new System.Threading.ManualResetEventSlim false
    let releaseSync = new System.Threading.ManualResetEventSlim false
    let targets = ResizeArray<WalState>()
    let mutable failSync = true

    let durable =
        CommitDurability(fun target ->
            targets.Add target
            syncEntered.Set()
            releaseSync.Wait()

            if failSync then
                err (DbError.internalError "fsync failed")
            else
                ret ())

    let first = pos 60L 10
    let later = pos 60L 30
    durable.Register first

    let leader =
        System.Threading.Tasks.Task.Factory.StartNew(
            (fun () -> durable.Await first),
            System.Threading.Tasks.TaskCreationOptions.LongRunning
        )

    Assert.True(syncEntered.Wait 5000, "fsync が始まりません")

    // Leading 中に後から登録された位置は pending に残る。
    durable.Register later
    releaseSync.Set()
    expectError "最初のfsyncは失敗する" leader.Result
    Assert.True durable.Failure.IsSome

    failSync <- false
    ok (durable.Recover())
    Assert.True durable.Failure.IsNone
    // 失敗時の pending まで Recover が同期する。
    Assert.Equal<WalState>(later, targets.[targets.Count - 1])

[<Fact>]
let ``CommitDurability: syncが例外を投げてもFailedになりAwaitが止まらない`` () =
    // SyncWal の契約は Result だが、例外を投げる実装でも
    // Leading のまま残して以後の Await を永久に待たせてはいけない。
    let durable = CommitDurability(fun _ -> failwith "sync boom")
    let failed = pos 70L 10
    let leader = System.Threading.Tasks.Task.Run(fun () -> durable.Await failed)

    try
        Assert.True(leader.Wait 5000, "syncの例外でAwaitが止まりました")
    with :? System.AggregateException as e ->
        Assert.Fail(sprintf "Awaitが例外を投げました: %s" e.InnerException.Message)

    match leader.Result with
    | Error _ -> ()
    | Ok() -> Assert.Fail "syncの例外がエラーになりません"

    Assert.True durable.Failure.IsSome

    // 失敗状態の Await は待たずに同じエラーを返す。
    expectError "失敗状態のAwaitが成功しました" (durable.Await failed)

[<Fact>]
let ``CommitDurability: Full以外のRecoverは何もしない`` () =
    let normal =
        CommitDurability((fun _ -> failwith "NormalのRecoverは同期しない"), durabilityMode = DurabilityMode.Normal)

    ok (normal.Recover())

    let off =
        CommitDurability((fun _ -> failwith "OffのRecoverは同期しない"), durabilityMode = DurabilityMode.Off)

    ok (off.Recover())

[<Fact>]
let ``CommitDurability: Recoverの同期も失敗したらFailedのまま次のRecoverで回復する`` () =
    let mutable failSync = true

    let durable =
        CommitDurability(fun _ ->
            if failSync then
                err (DbError.io (System.IO.IOException "fsync failed"))
            else
                ret ())

    let failed = pos 80L 10
    durable.Register failed
    expectError "最初のfsyncは失敗する" (durable.Await failed)
    expectError "Recover中のfsyncも失敗する" (durable.Recover())
    Assert.True durable.Failure.IsSome

    failSync <- false
    ok (durable.Recover())
    Assert.True durable.Failure.IsNone
    // 失敗状態でも位置は保たれているので、回復後は同じ位置まで待てる。
    ok (durable.Await failed)
