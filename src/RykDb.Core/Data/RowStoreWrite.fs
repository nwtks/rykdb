// ===========================================================================
// RowStoreWrite — WALバッチ・commit・flush・公開。
// 依存: Entry / IStorageEngine / Keyspace / PublishedState / TransactionManager
// ===========================================================================

namespace RykDb.Core

module internal RowStoreWrite =
    /// engineの次SeqNoから、保存済みSeqNoを求める。
    let private ownSeqNoOf (engine: IStorageEngine) =
        if engine.NextSeqNo = 0UL then
            0UL
        else
            engine.NextSeqNo - 1UL

    /// 保存済みのSeqNo（= 次に採番する値 - 1）。
    /// <remarks>
    /// engineのNextSeqNoだけでなく、書込みに成功したSeqNoの高水位
    /// （`RootRuntime.SeqNoHighWater`）と、engineが保存済みの最大SeqNo（`IStorageEngine.LastSeqNo`）も含める。
    /// 失敗したDDLのチャンクflushはVersionを進めるが、Managerは進まない。
    /// engineの値だけを見ると、次のcommitが既にディスクに書かれたSeqNoを再利用し、
    /// 同じキーの索引エントリやtombstoneが新しい書き込みに勝ってしまう。
    /// </remarks>
    let lastSeqNo (store: RowStore) =
        max (max store.Engine.LastSeqNo store.Runtime.SeqNoHighWater) (ownSeqNoOf store.Engine)

    /// 明示的なGC境界だけを上書きする（0は現状維持）。
    let private activeSnapshotOf (activeSnapshot: uint64) (current: uint64) =
        if activeSnapshot = 0UL then current else activeSnapshot

    /// commit SeqNoを公開状態へ反映する（0は現状維持、後退はさせない）。
    let private lastCommitSeqNoOf (lastCommitSeqNo: uint64) (current: PublishedState) =
        if lastCommitSeqNo = 0UL then
            current.LastCommitSeqNo
        else
            max current.LastCommitSeqNo lastCommitSeqNo

    /// flush後のVersion / manifest / GC境界 / commit SeqNoを公開状態へ反映する。
    let private publishedAfterFlushOf
        (lastCommitSeqNo: uint64)
        (activeSnapshot: uint64)
        (flushedState: PublishedState)
        (current: PublishedState)
        =
        { current with
            Version = flushedState.Version
            ManifestNumber = flushedState.ManifestNumber
            ActiveSnapshot = activeSnapshotOf activeSnapshot current.ActiveSnapshot
            LastCommitSeqNo = lastCommitSeqNoOf lastCommitSeqNo current
            Frozen = flushedState.Frozen
        }

    /// InstallGate内でFlushNowを実行し、結果を公開する。
    let private flushNowHost (store: RowStore) (host: VersionCoordinator) =
        host.WithInstallGate(fun () ->
            let state = host.Current
            let hinted = store.Engine.WithHostState state

            hinted.FlushNow host.AllocateFileNumber
            |> Result.map (fun (flushed, errorOpt) ->
                let flushedState = flushed.PublishedState
                host.Publish(publishedAfterFlushOf 0UL 0UL flushedState) |> ignore

                if errorOpt.IsNone then
                    host.Signal()

                { store with Engine = flushed }, errorOpt))

    /// 確定済みmemtableを上限に関係なくflushする（明示flush用）。
    /// 空のmemtableなら何もしない。失敗時も採番済みファイル番号を反映したstoreを返し、
    /// エラーを別に返す。
    let flushNow (store: RowStore) =
        match store.Host with
        | Some host -> flushNowHost store host
        | None ->
            let engine = store.Engine

            engine.FlushNow(fun () -> engine.PublishedState.Version.NextFileNumber)
            |> Result.map (fun (next, errorOpt) -> { store with Engine = next }, errorOpt)

    /// 1Entryへkeyspace接頭辞を付ける。
    let private physicalEntryOf (prefix: byte array) (e: Entry) =
        { e with
            Key = Keyspace.prefixedKeyWith prefix e.Key
        }

    /// keyspace接頭辞を付けた物理Entry列にする。
    /// keyspaceごとに接頭辞を1回だけ作る。
    let private physicalEntriesOf (batches: (string * Entry array) list) =
        batches
        |> List.collect (fun (keyspace, entries) ->
            let prefix = Keyspace.prefix keyspace
            entries |> Array.toList |> List.map (physicalEntryOf prefix))
        |> Array.ofList

    /// 永続化の有無を選んでWALバッチを書く。
    let private writeEngineBatchOf (deferDurability: bool) (entries: Entry array) (engine: IStorageEngine) =
        if deferDurability then
            engine.WriteBatchDeferred entries
        else
            engine.WriteBatch entries

    /// 書き込み後のSeqNoを進め、書き込み済み高水位を記録する。
    let private bumpEngineSeqNo (physicalEntries: Entry array) (updated: IStorageEngine) (store: RowStore) =
        let maxSeq = Entry.maxSeqNo physicalEntries
        store.Runtime.AdvanceSeqNoHighWater maxSeq
        updated.WithNextSeqNo(max updated.NextSeqNo (maxSeq + 1UL))

    /// 凍結memtableを追加してGC境界とcommit SeqNoを公開する。
    let private publishFrozenBatch
        (lastCommitSeqNo: uint64)
        (activeSnapshot: uint64)
        (batch: FrozenMemtable)
        (host: VersionCoordinator)
        =
        host.Publish(fun current ->
            { current with
                Frozen = current.Frozen @ [ batch ]
                ActiveSnapshot = activeSnapshotOf activeSnapshot current.ActiveSnapshot
                LastCommitSeqNo = lastCommitSeqNoOf lastCommitSeqNo current
            })
        |> ignore

    /// GC境界とcommit SeqNoを公開状態へ反映する。
    let private publishedSnapshotOf (lastCommitSeqNo: uint64) (activeSnapshot: uint64) (current: PublishedState) =
        { current with
            ActiveSnapshot = activeSnapshotOf activeSnapshot current.ActiveSnapshot
            LastCommitSeqNo = lastCommitSeqNoOf lastCommitSeqNo current
        }

    /// InstallGate内でFlushIfNeededを実行し、結果を公開する。
    let private flushAndPublishSync
        (lastCommitSeqNo: uint64)
        (activeSnapshot: uint64)
        (bumped: IStorageEngine)
        (host: VersionCoordinator)
        =
        host.WithInstallGate(fun () ->
            let state = host.Current
            let hinted = bumped.WithHostState state

            hinted.FlushIfNeeded host.AllocateFileNumber
            |> Result.map (fun (flushed, didFlush) ->
                let flushedState = flushed.PublishedState

                host.Publish(publishedAfterFlushOf lastCommitSeqNo activeSnapshot flushedState)
                |> ignore

                flushed, didFlush))

    /// 書き込み後の状態をflushして公開する（GC境界とcommit SeqNoを明示的に受け取る）。
    let private flushAndPublish
        (lastCommitSeqNo: uint64)
        (activeSnapshot: uint64)
        (bumped: IStorageEngine)
        (host: VersionCoordinator)
        =
        let state = host.Current
        let hinted = bumped.WithHostState state

        if hinted.BackgroundFlushEnabled then
            hinted.FreezeIfNeeded()
            |> Result.map (fun (next, batchOpt) ->
                match batchOpt with
                | Some batch ->
                    publishFrozenBatch lastCommitSeqNo activeSnapshot batch host
                    next, true
                | None ->
                    host.Publish(publishedSnapshotOf lastCommitSeqNo activeSnapshot) |> ignore
                    next, false)
        else
            flushAndPublishSync lastCommitSeqNo activeSnapshot bumped host

    /// coordinatorがある場合の書き込み後処理（flush結果の公開とworker通知）。
    let private afterWriteHost
        (lastCommitSeqNo: uint64)
        (activeSnapshot: uint64)
        (bumped: IStorageEngine)
        (host: VersionCoordinator)
        =
        match flushAndPublish lastCommitSeqNo activeSnapshot bumped host with
        | Ok(flushed, didFlush) ->
            if didFlush || host.LastCompactionError.IsSome then
                host.Signal()

            flushed
        | Error _ ->
            host.Publish(publishedSnapshotOf lastCommitSeqNo activeSnapshot) |> ignore
            bumped

    /// 書き込み後のengineをflushし、必要ならホストへ公開する。
    /// 同期モード（`Host = None`）はflushだけ行い、compactionは行わない。
    let private afterWrite
        (lastCommitSeqNo: uint64)
        (activeSnapshot: uint64)
        (bumped: IStorageEngine)
        (store: RowStore)
        =
        match store.Host with
        | Some host ->
            { store with
                Engine = afterWriteHost lastCommitSeqNo activeSnapshot bumped host
            }
        | None ->
            match bumped.FlushIfNeeded(fun () -> bumped.PublishedState.Version.NextFileNumber) with
            | Ok(flushed, _) -> { store with Engine = flushed }
            | Error _ -> { store with Engine = bumped }

    /// Entryを論理keyspaceの接頭辞付きで書き込む（commit SeqNoも公開状態へ反映する）。
    /// 複数keyspaceの書き込みも同じWALバッチに入るため、途中で分断されない。
    let writeBatchesWithCommitSeqWith
        (lastCommitSeqNo: uint64)
        (deferDurability: bool)
        (activeSnapshot: uint64)
        (batches: (string * Entry array) list)
        (store: RowStore)
        =
        let physicalEntries = physicalEntriesOf batches

        if Array.isEmpty physicalEntries then
            ret store
        else
            match store.Host with
            | Some host -> host.CheckWritePressureNonBlocking()
            | None -> OkUnit
            >>= fun () ->
                let engine = store.Engine.WithActiveSnapshot activeSnapshot

                writeEngineBatchOf deferDurability physicalEntries engine
                >>= fun updated ->
                    let bumped = bumpEngineSeqNo physicalEntries updated store
                    afterWrite lastCommitSeqNo activeSnapshot bumped store |> ret

    /// 自分のactive snapshotと他storeの最古snapshotの小さい方をGC境界にする。
    let private commitSnapshotOf
        (root: string)
        (own: uint64)
        (registration: ActiveRegistration option)
        (store: RowStore)
        =
        match store.Runtime.OldestExcept(root, registration) with
        | Some other -> min own other
        | None -> own

    /// commitの競合検査・採番・エンコードをstoreへ書かずに準備する。
    /// Group commitのleaderが複数transactionを順に検証するために使う。
    let prepareCommitToStore
        (root: string)
        (registration: ActiveRegistration option)
        (mgr: TransactionManager)
        (txn: Transaction)
        (store: RowStore)
        =
        let mgr = TransactionManager.synchronize (lastSeqNo store) mgr

        TransactionManager.commit txn mgr
        |> Result.map (fun (manager, commitSeq, batches) ->
            let snapshot =
                commitSnapshotOf root (TransactionManager.activeSnapshot manager) registration store

            manager, commitSeq, batches, snapshot)

    /// commitしてバッチをStoreに書き込む。
    /// 戻り値は (書き込み後のStore, commit後のManager)。
    /// Active / Pendingのようなstateフィールドの更新は呼び出し側で行う
    /// （backfillIndexはトランザクションを外さないため触らない）。
    /// GC境界は「自分のactive snapshot」と「同じDBを開いている他のstoreのactive snapshot」の最小値。
    /// 後者はDBのactive snapshot登録から集約する（`registration` は自分自身の登録で、除外する）。
    /// 書き込みはDBのRootRuntimeの共有ロックを取り、DDLの排他と交差しないようにする。
    let commitToStoreWith
        (deferDurability: bool)
        (root: string)
        (registration: ActiveRegistration option)
        (mgr: TransactionManager)
        (txn: Transaction)
        (store: RowStore)
        =
        store.Runtime.WithShared(fun () ->
            result {
                let mgr = TransactionManager.synchronize (lastSeqNo store) mgr
                let! manager, _, batches = TransactionManager.commit txn mgr

                let snapshot =
                    commitSnapshotOf root (TransactionManager.activeSnapshot manager) registration store

                let! next =
                    writeBatchesWithCommitSeqWith manager.LastCommitSeqNo deferDurability snapshot batches store

                return next, manager
            })
