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
        | Some host ->
            let state, lease = host.AcquireCall()

            { store with
                Engine = store.Engine.WithHostState state
            },
            lease
        | None -> store, emptyLease ()

    /// keyspaceから列マスク付きで読む（SeqNo制限つき）。
    let getAtMasked (keyspace: string) (key: byte array) (mask: Mask) (visible: uint64 option) (store: RowStore) =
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
        (mask: Mask)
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

    /// キーを外すかそのまま返す。
    let private entryKeyFor (stripKeys: bool) (prefix: byte array) (e: SstEntry) =
        if stripKeys then logicalEntryOf prefix e else e

    /// 走査の寿命まで固定の接頭辞・lease・スコープ登録。
    type private PrefixLifetime =
        {
            Prefix: byte array
            StripKeys: bool
            Holder: ScanScope
            LeaseKey: obj
            ScopeReg: (ScanScope * obj) option
        }

    /// 走査の自然終端・エラー時に、登録・leaseを解放する。
    let private releasePrefixState (lifetime: PrefixLifetime) =
        match lifetime.ScopeReg with
        | Some(scope, scopeKey) -> scope.Release scopeKey
        | None -> lifetime.Holder.Release lifetime.LeaseKey

    /// 接頭辞付き走査の状態を閉じる（下流走査を閉じてからleaseを返す）。
    let private prefixResourceClose (state: obj) =
        let lifetime, scan = unbox<PrefixLifetime * SstScan> state

        match lifetime.ScopeReg with
        | Some(scope, scopeKey) -> scope.Forget scopeKey
        | None -> ()

        SstScan.dispose scan
        lifetime.Holder.Release lifetime.LeaseKey

    /// 接頭辞の境界で走査を止め、続きの走査を同じ寿命情報で包み直す1ステップ。
    /// スコープがある場合は最新のcontinuationを台帳へ登録し直す。
    /// 自分自身を継続として渡す自己参照があるため `[<TailCall>]` にはできない（TailAudit 既知）。
    let rec private prefixResourceStep (state: obj) =
        let lifetime, scan = unbox<PrefixLifetime * SstScan> state

        match SstScan.nextStep scan with
        | SstStepDone ->
            releasePrefixState lifetime
            SstStepDone
        | SstStepEntry(e, rest) ->
            if not (entryWithinPrefixOf lifetime.Prefix e) then
                SstScan.dispose rest
                releasePrefixState lifetime
                SstStepDone
            else
                let nextScan =
                    SstScan.ofObjState (box (lifetime, rest)) prefixResourceStep prefixResourceClose

                match lifetime.ScopeReg with
                | Some(scope, scopeKey) -> scope.Register(scopeKey, nextScan :> System.IDisposable)
                | None -> ()

                SstStepEntry(entryKeyFor lifetime.StripKeys lifetime.Prefix e, nextScan)
        | SstStepError e ->
            releasePrefixState lifetime
            SstStepError e

    /// 接頭辞の境界を保ち、必要ならキーから接頭辞を外し、leaseとスコープ登録を走査の寿命まで保持する。
    let private scanWithinPrefixWithResource
        (stripKeys: bool)
        (holder: ScanScope)
        (leaseKey: obj)
        (prefix: byte array)
        (scopeReg: (ScanScope * obj) option)
        (scan: SstScan)
        =
        let lifetime =
            {
                Prefix = prefix
                StripKeys = stripKeys
                Holder = holder
                LeaseKey = leaseKey
                ScopeReg = scopeReg
            }

        let wrapped =
            SstScan.ofObjState (box (lifetime, scan)) prefixResourceStep prefixResourceClose

        match scopeReg with
        | Some(scope, scopeKey) -> scope.Register(scopeKey, wrapped :> System.IDisposable)
        | None -> ()

        wrapped

    /// keyspaceの走査を開き、必要なら接頭辞を外してleaseを保持させる。
    let private scanKeyspaceCore
        (keyspace: string)
        (stripPrefix: bool)
        (scope: ScanScope option)
        (openScan: IStorageEngine -> Result<SstScan, DbError>)
        (store: RowStore)
        =
        let prefix = Keyspace.prefix keyspace
        let store, lease = acquireSnapshot store

        let opened =
            result {
                let! e = RowStoreTypes.ensure store
                return! openScan e
            }

        match opened with
        | Error e ->
            lease.Dispose()
            Error e
        | Ok scan ->
            let holder = ScanScope()
            let leaseKey = obj ()
            holder.Register(leaseKey, lease)
            let scopeReg = scope |> Option.map (fun s -> s, obj ())
            Ok(scanWithinPrefixWithResource stripPrefix holder leaseKey prefix scopeReg scan)

    /// keyspaceの走査を開き、接頭辞を外してleaseを保持させる。
    let private scanKeyspaceWith
        (keyspace: string)
        (scope: ScanScope option)
        (openScan: IStorageEngine -> Result<SstScan, DbError>)
        (store: RowStore)
        =
        scanKeyspaceCore keyspace true scope openScan store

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
            None
            (fun e -> e.ScanAtValues (Keyspace.prefixedKey keyspace startKey) limit visible needsValues)
            store

    /// keyspaceを列マスク付きで走査する（必要な列だけ復号する）。
    let scanAtRawMasked
        (keyspace: string)
        (startKey: byte array)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (store: RowStore)
        =
        scanKeyspaceWith
            keyspace
            scope
            (fun e -> e.ScanAtMasked (Keyspace.prefixedKey keyspace startKey) limit mask visible)
            store

    /// keyspaceを列マスク付きで走査するが、キーから接頭辞を外さない。
    /// キーを参照せず値だけを使う呼び出し専用（行ごとのキー複製とラッパーを避ける）。
    let scanAtRawMaskedUnstripped
        (keyspace: string)
        (startKey: byte array)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (scope: ScanScope option)
        (store: RowStore)
        =
        scanKeyspaceCore
            keyspace
            false
            scope
            (fun e -> e.ScanAtMasked (Keyspace.prefixedKey keyspace startKey) limit mask visible)
            store

    /// keyspaceを末尾からキー降順で走査する（列マスク付き）。
    /// 返すキーは接頭辞を外した論理キー。keyspaceの外へは出ない。
    let scanAtRawMaskedDesc
        (keyspace: string)
        (startKey: SqlValue array option)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: Mask)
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

            return!
                scanKeyspaceWith
                    keyspace
                    scope
                    (fun e -> e.ScanDescMasked (Some start) (Some end') limit mask visible)
                    store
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
