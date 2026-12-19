// ===========================================================================
// RowStoreScan — keyspaceの読み取り・走査・消去。
// 依存: Engine / KeyBuilder / Keyspace / RowStoreTypes / RowStoreWrite / SstEntry / SstScan / Transaction / TransactionManager
// ===========================================================================

namespace RykDb.Core

module internal RowStoreScan =
    /// keyspace全消去の1チャンク行数。
    [<Literal>]
    let private ClearChunkEntries = 8192

    /// 何も保持しないlease。
    let private emptyLease () =
        { new System.IDisposable with
            member _.Dispose() = ()
        }

    /// 呼び出し単位のスナップショットを取る。
    /// 返したIDisposableをdisposeするまで、このVersionのファイルは削除されない。
    /// 読み取り経路も書き込み経路と同じく、background install後の古いVersionを
    /// pinしないように、ここから現行Versionへrebindして使う。
    let acquireSnapshot (store: RowStore) =
        match store.Host with
        | None -> store, emptyLease ()
        | Some host ->
            let state, lease = host.AcquireCall()

            { store with
                Engine = store.Engine.WithHostState state
            },
            lease

    /// keyspaceから列マスク付きで読む（SeqNo制限つき）。
    let getAtMasked (keyspace: string) (key: byte array) (mask: bool array) (visible: uint64 option) (store: RowStore) =
        let store, lease = acquireSnapshot store

        try
            result {
                let! e = RowStoreTypes.ensure store
                let! sst = e.GetAtMasked (Keyspace.prefixedKey keyspace key) mask visible
                return Option.bind SstEntry.value sst
            }
        finally
            lease.Dispose()

    /// keyspaceから複数キーを列マスク付きで読む（SeqNo制限つき）。
    let getManyAtMasked
        (keyspace: string)
        (keys: byte array array)
        (mask: bool array)
        (visible: uint64 option)
        (store: RowStore)
        =
        let store, lease = acquireSnapshot store
        let physicalKeys = keys |> Array.map (Keyspace.prefixedKey keyspace)

        try
            result {
                let! e = RowStoreTypes.ensure store
                let! ssts = e.GetManyMasked physicalKeys mask visible
                return ssts |> Array.map (Option.bind SstEntry.value)
            }
        finally
            lease.Dispose()

    /// エントリが接頭辞の範囲内か。
    let private entryWithinPrefixOf (prefix: byte array) (e: SstEntry) =
        KeyBuilder.startsWithPrefix (SstEntry.key e) prefix

    /// 物理キーから接頭辞を外した論理キーを持つエントリを作る。
    let private logicalEntryOf (prefix: byte array) (e: SstEntry) =
        let entryKey = SstEntry.key e
        let key = Array.sub entryKey prefix.Length (entryKey.Length - prefix.Length)
        SstEntry.withKey key e

    /// 接頭辞の境界で走査を止め、キーから接頭辞を外す1ステップ。
    let rec private scanWithinPrefixLoop (prefix: byte array) (current: SstScan) =
        match SstScan.next current with
        | Ok None -> ret None
        | Ok(Some(e, rest)) ->
            if not (entryWithinPrefixOf prefix e) then
                SstScan.dispose rest
                ret None
            else
                Some(
                    logicalEntryOf prefix e,
                    SstScan.ofStepWithClose (fun () -> scanWithinPrefixLoop prefix rest) (fun () ->
                        SstScan.dispose rest)
                )
                |> ret
        | Error e -> err e

    /// 接頭辞の境界で走査を止め、返すキーから接頭辞を外す。
    /// 途中で捨てられても下流の走査（SSTableのファイルハンドル）を閉じられるようにする。
    let private scanWithinPrefix (prefix: byte array) (scan: SstScan) =
        SstScan.ofStepWithClose (fun () -> scanWithinPrefixLoop prefix scan) (fun () -> SstScan.dispose scan)

    /// acquireSnapshotのleaseを、走査のDisposeまで保持する。
    /// Sessionのread leaseより長く走査を保持してもcompactionにファイルを消されない。
    let private withVersionPin (lease: System.IDisposable) =
        function
        | Ok scan -> Ok(SstScan.withResource lease scan)
        | Error e ->
            lease.Dispose()
            Error e

    /// keyspaceの走査を開き、接頭辞を外してleaseを保持させる。
    let private scanKeyspaceWith
        (keyspace: string)
        (openScan: IStorageEngine -> Result<SstScan, DbError>)
        (store: RowStore)
        =
        let prefix = Keyspace.prefix keyspace
        let store, lease = acquireSnapshot store

        result {
            let! e = RowStoreTypes.ensure store
            let! scan = openScan e
            return scanWithinPrefix prefix scan
        }
        |> withVersionPin lease

    /// keyspaceをprefixで走査する（最新エントリ。値のfilterはしない）。
    /// 返すキーは接頭辞を外した論理キー。
    /// 1行要求されるまでSSTableのブロックを読まない。
    let private scanAtRawValues
        (keyspace: string)
        (startKey: byte array)
        (limit: int)
        (visible: uint64 option)
        (needsValues: bool)
        (store: RowStore)
        =
        scanKeyspaceWith
            keyspace
            (fun e -> e.ScanAtValues (Keyspace.prefixedKey keyspace startKey) limit visible needsValues)
            store

    /// keyspaceを列マスク付きで走査する（必要な列だけ復号する）。
    let scanAtRawMasked
        (keyspace: string)
        (startKey: byte array)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (store: RowStore)
        =
        let scan =
            scanKeyspaceWith
                keyspace
                (fun e -> e.ScanAtMasked (Keyspace.prefixedKey keyspace startKey) limit mask visible)
                store

        match scope with
        | Some scope -> scan |> Result.map (SstScan.scoped scope)
        | None -> scan

    /// keyspaceを末尾からキー降順で走査する（列マスク付き）。
    /// 返すキーは接頭辞を外した論理キー。keyspaceの外へは出ない。
    let scanAtRawMaskedDesc
        (keyspace: string)
        (startKey: SqlValue array option)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (store: RowStore)
        =
        let prefix = Keyspace.prefix keyspace

        result {
            let! start =
                match startKey with
                | None -> ret (Array.copy prefix)
                | Some values ->
                    KeyBuilder.ofValues values
                    |> Result.map (fun logical -> Array.append prefix logical)

            let! end' =
                match endKey with
                | None -> ret (KeyBuilder.equalityPrefixUpper prefix)
                | Some values ->
                    KeyBuilder.ofValues values
                    |> Result.map (fun logical -> KeyBuilder.equalityPrefixUpper (Array.append prefix logical))

            let! scan =
                scanKeyspaceWith keyspace (fun e -> e.ScanDescMasked (Some start) (Some end') limit mask visible) store

            match scope with
            | Some scope -> return SstScan.scoped scope scan
            | None -> return scan
        }

    /// 値があるエントリだけを通す。
    let private filterLive = SstScan.filter (fun e -> (SstEntry.value e).IsSome)

    /// keyspaceを走査する（制限なし・全列）。
    let scan (keyspace: string) (startKey: byte array) (limit: int) (store: RowStore) =
        scanAtRawValues keyspace startKey limit None true store |> Result.map filterLive

    /// keyspaceをキーだけ走査する（値は復号しない）。
    /// 削除・後始末など、キーしか使わない処理向け。
    let scanKeys (keyspace: string) (startKey: byte array) (limit: int) (store: RowStore) =
        scanAtRawMasked keyspace startKey limit [||] None None store
        |> Result.map filterLive

    /// 走査から最大n個のキーを集める（末尾再帰）。
    [<TailCall>]
    let rec private takeKeys (n: int) (acc: byte array list) (scan: SstScan) =
        if n <= 0 then
            ret (List.rev acc, scan)
        else
            match SstScan.next scan with
            | Ok None -> ret (List.rev acc, SstScan.Empty)
            | Ok(Some(e, rest)) -> takeKeys (n - 1) (SstEntry.key e :: acc) rest
            | Error e ->
                SstScan.dispose scan
                err e

    /// 1チャンクのキーをtombstoneとしてcommitし、書き込む。
    let private commitRemovalChunk
        (space: string)
        (chunk: byte array list)
        (currentStore: RowStore)
        (currentMgr: TransactionManager)
        =
        TransactionManager.beginTxnCheckedWithLimit (System.Int64.MaxValue |> Some) currentMgr
        >>= fun (mgr0, txn) ->
            foldOk (fun t key -> ret (Transaction.remove space key t)) txn chunk
            >>= fun txn2 ->
                TransactionManager.commit txn2 mgr0
                >>= fun (mgr1, _, batches) ->
                    RowStoreWrite.writeBatchesWithCommitSeqWith mgr1.LastCommitSeqNo false 0UL batches currentStore
                    |> Result.map (fun store1 -> store1, mgr1)

    /// 1チャンクずつtombstoneを書き、次のキーから走査し直す（末尾再帰）。
    [<TailCall>]
    let rec private clearKeyspaceLoop
        (space: string)
        (currentStore: RowStore, currentMgr: TransactionManager)
        (startKey: byte array)
        =
        match scanKeys space startKey 0 currentStore with
        | Ok stale ->
            match takeKeys ClearChunkEntries [] stale with
            | Ok(chunk, rest) ->
                SstScan.dispose rest

                match List.tryLast chunk with
                | None -> ret (currentStore, currentMgr)
                | Some lastKey ->
                    match commitRemovalChunk space chunk currentStore currentMgr with
                    | Ok(store1, mgr1) -> clearKeyspaceLoop space (store1, mgr1) lastKey
                    | Error e -> err e
            | Error e -> err e
        | Error e -> err e

    /// keyspaceの全エントリをチャンク単位でtombstone消去する。
    /// <remarks>
    /// 同じkeyspaceを走査しながら書くため、1チャンク書くたびに新しいstoreで
    /// `lastKey` から走査し直す（走査中にcompactionがファイルを消しても安全）。
    /// 呼び出しは起動時のDROP後始末（`DropCleanupRecovery`）だけ。
    /// その時点には `ExecState` が無いので、自前の `TransactionManager` でcommitする。
    /// DDLの文脈で消すときは `Engine.clearSpaceChunksResult`（`commitToStoreWith` 経由）を使う。
    /// 両者は持つ状態（store+mgr / ExecState）が違うため、意図的に分けている。
    /// </remarks>
    let clearKeyspaceChunks (mgr: TransactionManager) (space: string) (store: RowStore) =
        clearKeyspaceLoop space (store, mgr) [||]
