// ===========================================================================
// RootRuntime — DBごとのロックとSeqNo高水位。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// DBごとのRootRuntimeとactive snapshot登録。
/// `RowStore` が所有し、Session間で共有する。
type internal RootRuntime() =
    /// DDL（排他）と文の実行（共有）を分けるロック。
    let gate =
        new System.Threading.ReaderWriterLockSlim(System.Threading.LockRecursionPolicy.SupportsRecursion)

    /// 進行中transactionのsnapshot登録。
    let snapshots = SnapshotRegistry()

    /// 書込みに成功したSeqNoの高水位。
    /// 失敗したDDLで `ExecState` が捨てられても、flush済みのSeqNoを再利用しないために残す。
    /// 同期ストアはVersionを公開しないため、これが唯一の記録になる。
    let mutable seqNoHighWater = 0UL

    [<TailCall>]
    let rec advanceSeqNoHighWaterLoop (seq: uint64) (current: uint64) =
        if seq > current then
            let seen =
                System.Threading.Interlocked.CompareExchange(&seqNoHighWater, seq, current)

            if seen <> current then
                advanceSeqNoHighWaterLoop seq seen

    /// 既に保持していればそのまま実行し、なければロックを取って実行する。
    let withLock
        (gate: System.Threading.ReaderWriterLockSlim)
        (isHeld: System.Threading.ReaderWriterLockSlim -> bool)
        (enter: unit -> unit)
        (exit: unit -> unit)
        (f: unit -> 'r)
        =
        if isHeld gate then
            f ()
        else
            enter ()

            try
                f ()
            finally
                exit ()

    /// 書込みに成功したSeqNoの高水位。
    member _.SeqNoHighWater = System.Threading.Volatile.Read(&seqNoHighWater)

    /// SeqNoの高水位を後退させずに進める。
    member _.AdvanceSeqNoHighWater(seq: uint64) =
        advanceSeqNoHighWaterLoop seq (System.Threading.Volatile.Read(&seqNoHighWater))

    /// 書き込み系（文の実行とcommit）の共有ロック。
    /// 既にこのスレッドがロックを持っていれば何もしない
    /// （DDLの内部commit・入れ子のcommit）。
    member _.WithShared(f: unit -> 'r) =
        withLock
            gate
            (fun g -> g.IsReadLockHeld || g.IsWriteLockHeld)
            (fun () -> gate.EnterReadLock())
            (fun () -> gate.ExitReadLock())
            f

    /// DDLの排他ロック。
    /// 書き込み中の文があれば終わるまで待つ。
    member _.WithExclusive(f: unit -> 'r) =
        withLock gate (fun g -> g.IsWriteLockHeld) (fun () -> gate.EnterWriteLock()) (fun () -> gate.ExitWriteLock()) f

    member _.Register(root: string, snapshot: uint64, kind: ActiveRegistrationKind) =
        snapshots.Register(root, snapshot, kind)

    member _.Unregister(registration: ActiveRegistration) = snapshots.Unregister registration

    member _.OldestExcept(root: string, registration: ActiveRegistration option) =
        snapshots.OldestExcept(root, registration)

    /// そのrootのactive snapshot登録数（診断・テスト用）。
    member internal _.SnapshotCount(root: string) = snapshots.Count root

    /// 文を跨ぐ明示transactionの登録が残っているか（DDLの可否判定）。
    member _.TransactionExists(root: string, registration: ActiveRegistration option) =
        snapshots.TransactionExists(root, registration)
