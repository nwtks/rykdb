// ===========================================================================
// RowStore — テーブル・索引・カタログを1本のLSMツリーへ載せる層。
//
//   論理keyspace: "t:<table>" / "i:<index>" / "__catalog__"
//   物理キー     : [varint(keyspaceのUTF-8長)][keyspace][論理キー]
//
// keyspaceはキーの前方一致する接頭辞で分離する。
// 別keyspaceのキーが混ざらないよう、走査は接頭辞の境界で停止し、返すキーから接頭辞を外す。
// 行は列順のSqlValue配列。保存時ValueCodecでバイト列に変換する。
// ===========================================================================

namespace RykDb.Core

/// 書き込みの単位。(keyspace, key) -> 値（Noneは削除）。
module internal Keyspace =
    /// カタログ（テーブル・索引の定義）を置くkeyspace。
    [<Literal>]
    let CatalogKeyspace = "__catalog__"

    /// テーブルのkeyspace接頭辞。
    [<Literal>]
    let private TablePrefix = "t:"

    /// インデックスのkeyspace接頭辞。
    [<Literal>]
    let private IndexPrefix = "i:"

    /// テーブル名・索引名の上限（UTF-8バイト）。
    let private MaxNameBytes = 128

    /// テーブルの主キー用keyspace名。
    let table (name: string) = TablePrefix + name

    /// インデックスのキー用keyspace名。
    let index (name: string) = IndexPrefix + name

    /// 接頭辞に一致すれば、それを除いた名前を返す。
    let private nameAfterPrefix (prefix: string) (space: string) =
        if space.StartsWith(prefix, System.StringComparison.Ordinal) then
            Some(space.Substring prefix.Length)
        else
            None

    /// テーブルのkeyspace名ならテーブル名を返す。
    let tryTableName (space: string) = nameAfterPrefix TablePrefix space

    /// インデックスのkeyspace名なら索引名を返す。
    let tryIndexName (space: string) = nameAfterPrefix IndexPrefix space

    /// 物理キーのkeyspace接頭辞。
    /// 長さを先頭に置くため、`t:a` と `t:ab` のような前方一致する名前でも別keyspaceのキーが混ざらない。
    let prefix (keyspace: string) = Writer.build [ Writer.str keyspace ]

    /// 論理キーを1本のLSM用の物理キーにする。
    let prefixedKey (keyspace: string) (key: byte array) = Array.append (prefix keyspace) key

    /// 名前のUTF-8バイト長。
    let private utf8ByteCountOf (name: string) =
        System.Text.Encoding.UTF8.GetByteCount name

    /// テーブル名・索引名の長さを検証する。
    let validateName (kind: string) (name: string) =
        let bytes = utf8ByteCountOf name

        if bytes > MaxNameBytes then
            sprintf "%s名%sは長すぎます（UTF-8で%dバイト以下にしてください）" kind name MaxNameBytes
            |> DbError.name
            |> err
        else
            ret ()

/// RowStoreの開き方。
/// `BackgroundCompaction = false` は同期compaction。
type internal RowStoreOptions =
    {
        BackgroundCompaction: bool
        /// StorageEngineを開くときの設定。
        EngineOptions: StorageEngineOpenOptions
        /// テスト用: background compactionのストレージ操作を差し替える。
        CoordinatorStorageFactory: CoordinatorStorageFactory option
    }

module internal RowStoreOptions =
    /// 既定の設定（同期compaction、メモリ上限なし）。
    let Default =
        {
            BackgroundCompaction = false
            EngineOptions = StorageEngineOpenOptions.Default
            CoordinatorStorageFactory = None
        }

    /// 背景compactionを有効にした設定。
    let Background =
        { Default with
            BackgroundCompaction = true
        }

/// 1本のLSMツリーと、その論理keyspaceを束ねたもの。
/// エンジンを差し替えられるので、テストではディスクに触れない実装を使える。
[<NoEquality; NoComparison>]
type internal RowStore =
    {
        Root: string
        Engine: IStorageEngine
        /// プロセス間ロックの寿命管理。
        /// メモリ上のテスト用storeはNone（ファイルを作らない）。
        Lock: ProcessLockLease option
        /// background compactionの共有状態。同期実装ではNone。
        Host: VersionCoordinator option
        /// DBごとのRootRuntimeとactive snapshot登録。
        Runtime: RootRuntime
    }

module internal RowStore =
    /// keyspace全消去の1チャンク行数。
    [<Literal>]
    let private ClearChunkEntries = 8192

    /// レイアウトのformatマーカーのバージョン。
    /// 索引エントリの値は空で、索引列と主キーはキーから復号する。
    [<Literal>]
    let FormatVersion = "rykdb-prefixed-v2"

    /// 論理keyspace名は物理キーの接頭辞で表すため、エンジンは常に1本。
    let ensure (store: RowStore) = ret store.Engine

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

    /// 1Entryへkeyspace接頭辞を付ける。
    let private physicalEntryOf (keyspace: string) (e: Entry) =
        { e with
            Key = Keyspace.prefixedKey keyspace e.Key
        }

    /// keyspace接頭辞を付けた物理Entry列にする。
    let private physicalEntriesOf =
        List.collect (fun (keyspace, entries) -> entries |> Array.toList |> List.map (physicalEntryOf keyspace))
        >> Array.ofList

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

    /// 明示的なGC境界だけを上書きする（0は現状維持）。
    let private activeSnapshotOf (activeSnapshot: uint64) (current: uint64) =
        if activeSnapshot = 0UL then current else activeSnapshot

    /// commit SeqNoを公開状態へ反映する（0は現状維持、後退はさせない）。
    let private lastCommitSeqNoOf (lastCommitSeqNo: uint64) (current: PublishedState) =
        if lastCommitSeqNo = 0UL then
            current.LastCommitSeqNo
        else
            max current.LastCommitSeqNo lastCommitSeqNo

    /// GC境界とcommit SeqNoを公開状態へ反映する。
    let private publishedSnapshotOf (lastCommitSeqNo: uint64) (activeSnapshot: uint64) (current: PublishedState) =
        { current with
            ActiveSnapshot = activeSnapshotOf activeSnapshot current.ActiveSnapshot
            LastCommitSeqNo = lastCommitSeqNoOf lastCommitSeqNo current
        }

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
                    host.Publish(fun current ->
                        { current with
                            Frozen = current.Frozen @ [ batch ]
                            ActiveSnapshot = activeSnapshotOf activeSnapshot current.ActiveSnapshot
                            LastCommitSeqNo = lastCommitSeqNoOf lastCommitSeqNo current
                        })
                    |> ignore

                    next, true
                | None ->
                    host.Publish(publishedSnapshotOf lastCommitSeqNo activeSnapshot) |> ignore
                    next, false)
        else
            host.WithInstallGate(fun () ->
                let state = host.Current
                let hinted = bumped.WithHostState state

                hinted.FlushIfNeeded host.AllocateFileNumber
                |> Result.map (fun (flushed, didFlush) ->
                    let flushedState = flushed.PublishedState

                    host.Publish(publishedAfterFlushOf lastCommitSeqNo activeSnapshot flushedState)
                    |> ignore

                    flushed, didFlush))

    /// 書き込み後のengineをflushし、必要ならホストへ公開する。
    let private afterWrite
        (lastCommitSeqNo: uint64)
        (activeSnapshot: uint64)
        (bumped: IStorageEngine)
        (store: RowStore)
        =
        match store.Host with
        | None ->
            match bumped.MaybeFlush() with
            | Ok(flushed, _) -> { store with Engine = flushed }
            | Error _ -> { store with Engine = bumped }
        | Some host ->
            match flushAndPublish lastCommitSeqNo activeSnapshot bumped host with
            | Ok(flushed, didFlush) ->
                if didFlush || host.LastCompactionError.IsSome then
                    host.Signal()

                { store with Engine = flushed }
            | Error _ ->
                host.Publish(publishedSnapshotOf lastCommitSeqNo activeSnapshot) |> ignore
                { store with Engine = bumped }

    /// 確定済みmemtableを上限に関係なくflushする（明示flush用）。
    /// 空のmemtableなら何もしない。失敗時も採番済みファイル番号を反映したstoreを返し、
    /// エラーを別に返す。
    let flushNow (store: RowStore) =
        match store.Host with
        | None ->
            let engine = store.Engine

            engine.FlushNow(fun () -> engine.PublishedState.Version.NextFileNumber)
            |> Result.map (fun (next, errorOpt) -> { store with Engine = next }, errorOpt)
        | Some host ->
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
            | None -> ret ()
            >>= fun () ->
                let engine = store.Engine.WithActiveSnapshot activeSnapshot

                writeEngineBatchOf deferDurability physicalEntries engine
                >>= fun updated ->
                    let bumped = bumpEngineSeqNo physicalEntries updated store
                    ret (afterWrite lastCommitSeqNo activeSnapshot bumped store)

    /// Entryを論理keyspaceの接頭辞付きで書き込む。
    /// commit SeqNoを更新しない書き込み（カタログ保存・DDLの後始末）はこちらを使う。
    let writeBatchesWithSnapshotWith = writeBatchesWithCommitSeqWith 0UL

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
                let! e = ensure store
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
                let! e = ensure store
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
            let! e = ensure store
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
                    writeBatchesWithCommitSeqWith mgr1.LastCommitSeqNo false 0UL batches currentStore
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

    /// formatマーカーを読み取る。
    let private readFormatTextOf (format: System.IO.FileStream) =
        protect (fun () ->
            format.Position <- 0L
            use buffer = new System.IO.MemoryStream()
            format.CopyTo buffer
            System.Text.Encoding.UTF8.GetString(buffer.ToArray()).Trim())

    /// formatマーカーを書き込む。
    let private writeFormatOf (format: System.IO.FileStream) =
        protect (fun () ->
            let bytes = System.Text.Encoding.UTF8.GetBytes(FormatVersion + "\n")
            format.Position <- 0L
            format.SetLength 0L
            format.Write(bytes, 0, bytes.Length)
            format.Flush true)

    /// formatが不正なときのエラー。
    let private invalidFormatError (root: string) =
        sprintf "データベース%sのformatが不正です（%s）" root ProcessLock.FormatFileName
        |> DbError.corruption
        |> err

    /// formatマーカーを検証し、新規なら書く。
    /// ファイルは `ProcessLock` が `FileShare.None` で開いたままのストリームを使う
    /// （開き直すと自分のロックに弾かれる）。
    let private ensureFormat (root: string) (format: System.IO.FileStream) =
        result {
            let! text = readFormatTextOf format

            if text = FormatVersion then
                return ()
            elif text = "" then
                do! writeFormatOf format
                return ()
            else
                return! invalidFormatError root
        }

    /// coordinatorが使うstorageを作る。
    let private coordinatorStorageOf (engine: StorageEngine) (options: RowStoreOptions) =
        match options.CoordinatorStorageFactory with
        | Some factory -> factory engine
        | None -> CoordinatorStorage.disk engine None None

    /// background flushで凍結memtableをSSTableへ書き出すcallbackを作る。
    let private frozenFlushOf (engine: StorageEngine) =
        {
            WriteFrozen =
                fun fileNumber (batch: FrozenMemtable) ->
                    match
                        Flush.writeMemtableSstable
                            engine.Dir
                            fileNumber
                            engine.Compression
                            engine.Sync
                            (Some engine.Runtime.Cache)
                            batch.Mem
                    with
                    | Ok meta ->
                        engine.Runtime.LastFlushError <- None
                        ret meta
                    | Error e ->
                        engine.Runtime.LastFlushError <- Some e
                        err e
        }

    /// StorageEngineの起動設定からworkerのscheduleを作る。
    let private scheduleOf (options: StorageEngineOpenOptions) =
        {
            WakeIntervalMs = options.CompactionIntervalMs
            MaxBackoffMs = options.CompactionMaxBackoffMs
            BytesPerSecond = options.CompactionBytesPerSecond
            L0SlowdownThreshold = options.L0SlowdownThreshold
            L0StopThreshold = options.L0StopThreshold
            MaxFrozenCount = options.MaxFrozenCount
            MaxFrozenBytes = options.MaxFrozenBytes
            CompactionWorkers = options.CompactionWorkers
        }

    /// background compaction用のcoordinatorを作る（無効ならNone）。
    let private createCoordinator
        (root: string)
        (engine: StorageEngine)
        (options: RowStoreOptions)
        (runtime: RootRuntime)
        =
        if not options.BackgroundCompaction then
            None
        else
            let published = PublishedState.initial engine.Version engine.ManifestNumber

            new VersionCoordinator(
                { published with
                    LastCommitSeqNo = StorageEngine.lastSeqNoOf engine
                },
                (fun () -> runtime.OldestExcept(root, None)),
                coordinatorStorageOf engine options,
                schedule = scheduleOf options.EngineOptions,
                frozenFlush = frozenFlushOf engine
            )
            |> Some

    /// ストアの実行時状態（runtimeとbackground coordinator）を作る。
    let private createRuntime (root: string) (engine: StorageEngine) (options: RowStoreOptions) =
        let runtime = RootRuntime()
        runtime, createCoordinator root engine options runtime

    /// format検証に失敗したらロックを解放する。
    let private ensureFormatOrRelease (root: string) (format: System.IO.FileStream) (lease: ProcessLockLease) =
        match ensureFormat root format with
        | Ok() -> ret ()
        | Error e ->
            lease.ForceRelease()
            err e

    /// engineを開き、失敗したらロックを解放する。
    let private openEngineOrRelease (options: RowStoreOptions) (root: string) (lease: ProcessLockLease) =
        match StorageEngine.openDatabaseWithOptions options.EngineOptions root with
        | Ok engine -> ret engine
        | Error e ->
            lease.ForceRelease()
            err e

    /// オープン失敗時に確保済みのengineとロックを解放する。
    let private abandonOpen (engine: StorageEngine) (lease: ProcessLockLease) (e: DbError) =
        protect (fun () -> StorageEngine.close engine |> ignore) |> ignore
        lease.ForceRelease()
        err e

    /// runtimeを作り、失敗したらengineとロックを解放する。
    let private buildRuntimeOrAbandon
        (root: string)
        (engine: StorageEngine)
        (options: RowStoreOptions)
        (lease: ProcessLockLease)
        =
        match protect (fun () -> createRuntime root engine options) with
        | Ok built -> ret built
        | Error e -> abandonOpen engine lease e

    /// 開いた構成からRowStoreを組み立てる。
    let private storeOf
        (root: string)
        (engine: StorageEngine)
        (lease: ProcessLockLease)
        (runtime: RootRuntime)
        (host: VersionCoordinator option)
        =
        {
            Root = root
            Engine = DiskStorageEngine engine :> IStorageEngine
            Lock = Some lease
            Host = host
            Runtime = runtime
        }

    /// DBを開く（新規ならルート直下に1本のLSMを作る）。
    /// 同じrootが既にこのプロセスで開かれていれば `IoError`。
    let private openStoreCore (takeOver: bool) (options: RowStoreOptions) (root: string) =
        result {
            do! protect (fun () -> System.IO.Directory.CreateDirectory root |> ignore)
            let! token, format = ProcessLock.acquire root takeOver
            let lease = ProcessLockLease(root, token)
            do! ensureFormatOrRelease root format lease
            let! engine = openEngineOrRelease options root lease
            let! runtime, host = buildRuntimeOrAbandon root engine options lease
            return storeOf root engine lease runtime host
        }

    /// DBを開く。同じrootが既にこのプロセスで開かれていれば `IoError`。
    /// 既定は同期compaction。
    let openStore = openStoreCore false RowStoreOptions.Default

    /// background compactionを有効にして、指定したエンジン設定で開く。
    /// background workerは呼び出し側が `startBackground` で開始する。
    let openStoreWithBackgroundOptions (options: RowStoreOptions) (root: string) = openStoreCore false options root

    /// 既に開いているstoreを「クラッシュで失った」ことにして開き直す（テスト用）。
    /// 本番経路では使わない（二重に開くとmemtableが分かれて古い行を読む）。
    let internal openStoreTakingOver = openStoreCore true RowStoreOptions.Default

    /// background workerを開始する。
    /// オープン直後のカタログ読込・DROP後始末が終わってから呼ぶ
    /// （workerが先に動くと、リカバリの走査中にファイルが消え得る）。
    let startBackground (store: RowStore) =
        match store.Host with
        | Some host ->
            host.Start()
            host.Signal()
        | None -> ()

    /// テスト用: オプションを指定して開く。
    /// DatabaseHostを介さないため、ここでbackground workerを開始する。
    let internal openStoreWithOptions (options: RowStoreOptions) (root: string) =
        openStoreCore false options root
        |> Result.map (fun store ->
            startBackground store
            store)

    /// close対象のengine（hostを止めて現行状態へrebindする）。
    let private engineForClose (store: RowStore) =
        match store.Host with
        | None -> store.Engine
        | Some host ->
            host.Shutdown()
            store.Engine.WithHostState host.Current

    /// プロセス間ロックを外す。
    let private releaseLock (store: RowStore) =
        match store.Lock with
        | Some lease -> lease.ForceRelease()
        | None -> ()

    /// LSMをcloseし、プロセス間ロックを外す。
    /// ロックの解除は二重Closeでも無害（トークンは一度しか外れない）。
    let close (store: RowStore) =
        let outcome = (engineForClose store).Close()
        releaseLock store
        outcome
