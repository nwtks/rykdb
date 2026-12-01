// ===========================================================================
// RowStore — テーブル・索引・カタログを 1本の LSM ツリーへ載せる層。
//
//   論理 keyspace: "t:<table>" / "i:<index>" / "__catalog__"
//   物理キー     : [varint(keyspace の UTF-8 長)][keyspace][論理キー]
//
// keyspace はキーの前方一致する接頭辞で分離する。
// 別 keyspace のキーが混ざらないよう、走査は接頭辞の境界で停止し、返すキーから接頭辞を外す。
// 行は列順の SqlValue 配列。保存時 ValueCodec でバイト列に変換する。
// ===========================================================================

namespace RykDb.Core

/// 書き込みの単位。(keyspace, key) -> 値（None は削除）。
module internal Keyspace =
    /// カタログ（テーブル・索引の定義）を置く keyspace。
    [<Literal>]
    let CatalogKeyspace = "__catalog__"

    /// テーブル名・索引名の上限（UTF-8 バイト）。
    let private MaxNameBytes = 128

    /// テーブルの主キー用 keyspace 名。
    let table (name: string) = "t:" + name

    /// インデックスのキー用 keyspace 名。
    let index (name: string) = "i:" + name

    /// 物理キーの keyspace 接頭辞。
    /// 長さを先頭に置くため、`t:a` と `t:ab` のような前方一致する名前でも別 keyspace のキーが混ざらない。
    let prefix (keyspace: string) = Writer.build [ Writer.str keyspace ]

    /// 論理キーを 1本の LSM 用の物理キーにする。
    let prefixedKey (keyspace: string) (key: byte array) = Array.append (prefix keyspace) key

    /// テーブル名・索引名の長さを検証する。
    let validateName (kind: string) (name: string) =
        let bytes = System.Text.Encoding.UTF8.GetByteCount name

        if bytes > MaxNameBytes then
            sprintf "%s名 %s は長すぎます（UTF-8 で %d バイト以下にしてください）" kind name MaxNameBytes
            |> DbError.name
            |> err
        else
            ret ()

/// RowStore の開き方。
/// `BackgroundCompaction = false` は同期 compaction。
type internal RowStoreOptions =
    {
        BackgroundCompaction: bool
        MemLimitBytes: int option
        /// テスト用: compaction の設定を差し替える。
        Compaction: CompactionOptions option
        /// テスト用: compaction が入力ファイルを開く直前に呼ばれる。
        ScanHook: (FileMetaData -> unit) option
        /// テスト用: MANIFEST への反映結果を差し替える（`None` なら実装どおり）。
        ManifestApplyHook: (VersionEdit -> ManifestApplyResult option) option
        /// compaction の入力をすぐ削除せず、起動時の検証後に回すか。
        DeferDeletes: bool
    }

module internal RowStoreOptions =
    /// 既定の設定（同期 compaction、メモリ上限なし）。
    let Default =
        {
            BackgroundCompaction = false
            MemLimitBytes = None
            Compaction = None
            ScanHook = None
            ManifestApplyHook = None
            DeferDeletes = true
        }

    /// 背景 compaction を有効にした設定。
    let Background =
        { Default with
            BackgroundCompaction = true
        }

/// 1本の LSM ツリーと、その論理 keyspace を束ねたもの。
/// エンジンを差し替えられるので、テストではディスクに触れない実装を使える。
[<NoEquality; NoComparison>]
type internal RowStore =
    {
        Root: string
        Engine: IStorageEngine
        /// プロセス間ロックの寿命管理。
        /// メモリ上のテスト用 store は None（ファイルを作らない）。
        Lock: ProcessLockLease option
        /// background compaction の共有状態。同期実装では None。
        Host: VersionCoordinator option
        /// DB ごとの RootRuntime と active snapshot 登録。
        Runtime: RootRuntime
    }

module internal RowStore =
    /// keyspace 全消去の 1チャンク行数。
    [<Literal>]
    let private ClearChunkEntries = 8192

    /// レイアウトの format マーカーのバージョン。
    /// 索引エントリの値は空で、索引列と主キーはキーから復号する。
    [<Literal>]
    let private FormatVersion = "rykdb-prefixed-v2"

    /// 論理 keyspace 名は物理キーの接頭辞で表すため、エンジンは常に 1本。
    let ensure (store: RowStore) = ret store.Engine

    /// 保存済みの SeqNo（= 次に採番する値 - 1）。
    /// <remarks>
    /// engine の NextSeqNo だけでなく、書込みに成功した SeqNo の高水位
    /// （`RootRuntime.SeqNoHighWater`）と、公開済み Version のファイルが持つ最大 SeqNo も含める。
    /// 失敗した DDL のチャンク flush は Version を進めるが、Manager は進まない。
    /// engine の値だけを見ると、次の commit が既にディスクに書かれた SeqNo を再利用し、
    /// 同じキーの索引エントリや tombstone が新しい書き込みに勝ってしまう。
    /// 同期ストアは Version を公開しないので、高水位がその役目を担う。
    /// </remarks>
    let lastSeqNo (store: RowStore) =
        let next = store.Engine.NextSeqNo
        let own = if next = 0UL then 0UL else next - 1UL

        match store.Host with
        | None -> 0UL
        | Some host ->
            host.Current.Version.Files
            |> Array.fold
                (fun acc files -> files |> Array.fold (fun best (f: FileMetaData) -> max best f.MaxSeqNo) acc)
                0UL
        |> max store.Runtime.SeqNoHighWater
        |> max own

    /// 書き込み後の状態を flush して公開する（GC 境界を明示的に受け取る）。
    let private flushAndPublish (activeSnapshot: uint64) (bumped: IStorageEngine) (host: VersionCoordinator) =
        host.WithInstallGate(fun () ->
            let state = host.Current
            let hinted = bumped.WithHostState state

            hinted.FlushIfNeeded host.AllocateFileNumber
            |> Result.map (fun (flushed, didFlush) ->
                let flushedState = flushed.PublishedState

                host.Publish(fun current ->
                    { current with
                        Version = flushedState.Version
                        ManifestNumber = flushedState.ManifestNumber
                        ActiveSnapshot =
                            if activeSnapshot = 0UL then
                                current.ActiveSnapshot
                            else
                                activeSnapshot
                    })
                |> ignore

                flushed, didFlush))

    /// keyspace 接頭辞を付けた物理 Entry 列にする。
    let private physicalEntriesOf (batches: (string * Entry array) list) =
        batches
        |> List.collect (fun (keyspace, entries) ->
            entries
            |> Array.toList
            |> List.map (fun e ->
                { e with
                    Key = Keyspace.prefixedKey keyspace e.Key
                }))
        |> Array.ofList

    /// 書き込み後の SeqNo を進め、書き込み済み高水位を記録する。
    let private bumpEngineSeqNo (store: RowStore) (physicalEntries: Entry array) (updated: IStorageEngine) =
        let maxSeq = Entry.maxSeqNo physicalEntries
        store.Runtime.AdvanceSeqNoHighWater maxSeq
        updated.WithNextSeqNo(max updated.NextSeqNo (maxSeq + 1UL))

    /// 書き込み後の engine を flush し、必要ならホストへ公開する。
    let private afterWrite (store: RowStore) (activeSnapshot: uint64) (bumped: IStorageEngine) =
        match store.Host with
        | None ->
            match bumped.MaybeFlush() with
            | Ok(flushed, _) -> { store with Engine = flushed }
            | Error _ -> { store with Engine = bumped }
        | Some host ->
            match flushAndPublish activeSnapshot bumped host with
            | Ok(flushed, didFlush) ->
                if didFlush || host.LastCompactionError.IsSome then
                    host.Signal()

                { store with Engine = flushed }
            | Error _ ->
                host.Publish(fun current ->
                    { current with
                        ActiveSnapshot =
                            if activeSnapshot = 0UL then
                                current.ActiveSnapshot
                            else
                                activeSnapshot
                    })
                |> ignore

                { store with Engine = bumped }

    /// Entry を論理 keyspace の接頭辞付きで書き込む。
    /// 複数 keyspace の書き込みも同じ WAL バッチに入るため、途中で分断されない。
    let writeBatchesWithSnapshotWith
        (deferDurability: bool)
        (activeSnapshot: uint64)
        (batches: (string * Entry array) list)
        (store: RowStore)
        =
        let physicalEntries = physicalEntriesOf batches

        if Array.isEmpty physicalEntries then
            ret store
        else
            let engine = store.Engine.WithActiveSnapshot activeSnapshot

            let written =
                if deferDurability then
                    engine.WriteBatchDeferred physicalEntries
                else
                    engine.WriteBatch physicalEntries

            written
            >>= fun updated ->
                let bumped = bumpEngineSeqNo store physicalEntries updated
                ret (afterWrite store activeSnapshot bumped)

    /// GC 境界を指定して書き込み、fsync まで行う。
    let writeBatchesWithSnapshot = writeBatchesWithSnapshotWith false

    /// GC 境界を指定しない書き込み（カタログ・索引 backfill・テスト用）。
    let writeBatches = writeBatchesWithSnapshot 0UL

    /// commit してバッチを Store に書き込む。
    /// 戻り値は (書き込み後の Store, commit 後の Manager)。
    /// Active / Pending のような state フィールドの更新は呼び出し側で行う
    /// （backfillIndex はトランザクションを外さないため触らない）。
    /// GC 境界は「自分の active snapshot」と「同じ DB を開いている他の store の active snapshot」の最小値。
    /// 後者は DB の active snapshot 登録から集約する（`registration` は自分自身の登録で、除外する）。
    /// 書き込みは DB の RootRuntime の共有ロックを取り、DDL の排他と交差しないようにする。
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
                    let own = TransactionManager.activeSnapshot manager

                    match store.Runtime.OldestExcept(root, registration) with
                    | Some other -> min own other
                    | None -> own

                let! next = writeBatchesWithSnapshotWith deferDurability snapshot batches store
                return next, manager
            })

    /// 呼び出し単位のスナップショットを取る。
    /// 返した IDisposable を dispose するまで、この Version のファイルは削除されない。
    /// 読み取り経路も書き込み経路と同じく、background install 後の古い Version を
    /// pin しないように、ここから現行 Version へ rebind して使う。
    let acquireSnapshot (store: RowStore) =
        match store.Host with
        | None ->
            store,
            { new System.IDisposable with
                member _.Dispose() = ()
            }
        | Some host ->
            let state, lease = host.AcquireCall()

            { store with
                Engine = store.Engine.WithHostState state
            },
            lease

    /// keyspace から列マスク付きで読む（SeqNo 制限つき）。
    let getAtMasked (keyspace: string) (key: byte array) (mask: bool array) (visible: uint64 option) (store: RowStore) =
        let store, lease = acquireSnapshot store

        try
            result {
                let! e = ensure store
                let! sst = e.GetAtMasked (Keyspace.prefixedKey keyspace key) mask visible
                return Option.bind _.Value sst
            }
        finally
            lease.Dispose()

    /// 接頭辞の境界で走査を止め、キーから接頭辞を外す 1ステップ。
    let rec private scanWithinPrefixLoop (prefix: byte array) (current: SstScan) =
        match SstScan.next current with
        | Ok None -> ret None
        | Ok(Some(e, rest)) ->
            if not (KeyBuilder.startsWithPrefix e.Key prefix) then
                SstScan.dispose rest
                ret None
            else
                let key = Array.sub e.Key prefix.Length (e.Key.Length - prefix.Length)

                Some(
                    { e with Key = key },
                    SstScan.ofStepWithClose (fun () -> scanWithinPrefixLoop prefix rest) (fun () ->
                        SstScan.dispose rest)
                )
                |> ret
        | Error e -> err e

    /// 接頭辞の境界で走査を止め、返すキーから接頭辞を外す。
    /// 途中で捨てられても下流の走査（SSTable のファイルハンドル）を閉じられるようにする。
    let private scanWithinPrefix (prefix: byte array) (scan: SstScan) =
        SstScan.ofStepWithClose (fun () -> scanWithinPrefixLoop prefix scan) (fun () -> SstScan.dispose scan)

    /// acquireSnapshot の lease を、走査の Dispose まで保持する。
    /// Session の read lease より長く走査を保持しても compaction にファイルを消されない。
    let private withVersionPin (lease: System.IDisposable) =
        function
        | Ok scan -> Ok(SstScan.withResource lease scan)
        | Error e ->
            lease.Dispose()
            Error e

    /// keyspace を prefix で走査する（最新エントリ。値の filter はしない）。
    /// 返すキーは接頭辞を外した論理キー。
    /// 1行要求されるまで SSTable のブロックを読まない。
    let private scanAtRawValues
        (keyspace: string)
        (startKey: byte array)
        (limit: int)
        (visible: uint64 option)
        (needsValues: bool)
        (store: RowStore)
        =
        let prefix = Keyspace.prefix keyspace
        let store, lease = acquireSnapshot store

        result {
            let! e = ensure store

            let! scan =
                e.ScanAtValues (Keyspace.prefixedKey keyspace startKey) limit visible needsValues

            return scanWithinPrefix prefix scan
        }
        |> withVersionPin lease

    /// keyspace を列マスク付きで走査する（必要な列だけ復号する）。
    let scanAtRawMasked
        (keyspace: string)
        (startKey: byte array)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (store: RowStore)
        =
        let prefix = Keyspace.prefix keyspace
        let store, lease = acquireSnapshot store

        result {
            let! e = ensure store

            let! scan =
                e.ScanAtMasked (Keyspace.prefixedKey keyspace startKey) limit mask visible

            return scanWithinPrefix prefix scan
        }
        |> withVersionPin lease
        |> fun scan ->
            match scope with
            | Some scope -> scan |> Result.map (SstScan.scoped scope)
            | None -> scan

    /// keyspace を走査する（制限なし・全列）。
    let scan (keyspace: string) (startKey: byte array) (limit: int) (store: RowStore) =
        scanAtRawValues keyspace startKey limit None true store
        |> Result.map (SstScan.filter (fun e -> e.Value.IsSome))

    /// keyspace をキーだけ走査する（値は復号しない）。
    /// 削除・後始末など、キーしか使わない処理向け。
    let scanKeys (keyspace: string) (startKey: byte array) (limit: int) (store: RowStore) =
        scanAtRawMasked keyspace startKey limit [||] None None store
        |> Result.map (SstScan.filter (fun e -> e.Value.IsSome))

    /// 走査から最大 n 個のキーを集める（末尾再帰）。
    [<TailCall>]
    let rec private takeKeys (n: int) (acc: byte array list) (scan: SstScan) =
        if n <= 0 then
            ret (List.rev acc, scan)
        else
            match SstScan.next scan with
            | Ok None -> ret (List.rev acc, SstScan.Empty)
            | Ok(Some(e, rest)) -> takeKeys (n - 1) (e.Key :: acc) rest
            | Error e ->
                SstScan.dispose scan
                err e

    /// 1チャンクずつ tombstone を書き、次のキーから走査し直す（末尾再帰）。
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
                    let mgr0, txn =
                        TransactionManager.beginTxnWithLimit (System.Int64.MaxValue |> Some) currentMgr

                    match foldOk (fun t key -> ret (Transaction.remove space key t)) txn chunk with
                    | Ok txn2 ->
                        match TransactionManager.commit txn2 mgr0 with
                        | Ok(mgr1, _, batches) ->
                            match writeBatches batches currentStore with
                            | Ok store1 -> clearKeyspaceLoop space (store1, mgr1) lastKey
                            | Error e -> err e
                        | Error e -> err e
                    | Error e -> err e
            | Error e -> err e
        | Error e -> err e

    /// keyspace の全エントリをチャンク単位で tombstone 消去する。
    /// <remarks>
    /// 同じ keyspace を走査しながら書くため、1チャンク書くたびに新しい store で
    /// `lastKey` から走査し直す（走査中に compaction がファイルを消しても安全）。
    /// 呼び出しは起動時の DROP 後始末（`DropCleanupRecovery`）だけ。
    /// その時点には `ExecState` が無いので、自前の `TransactionManager` で commit する。
    /// DDL の文脈で消すときは `Engine.clearSpaceChunksResult`（`commitToStoreWith` 経由）を使う。
    /// 両者は持つ状態（store+mgr / ExecState）が違うため、意図的に分けている。
    /// </remarks>
    let clearKeyspaceChunks (mgr: TransactionManager) (space: string) (store: RowStore) =
        clearKeyspaceLoop space (store, mgr) [||]

    /// format マーカーより前に作られた DB か（データファイルがあるか）。
    let private hasDataFiles (root: string) =
        System.IO.Directory.EnumerateFiles root
        |> Seq.exists (fun path ->
            let name = System.IO.Path.GetFileName path

            name = "CURRENT"
            || name.StartsWith("MANIFEST-", System.StringComparison.Ordinal)
            || name.EndsWith(".sst", System.StringComparison.Ordinal)
            || name.EndsWith(".wal", System.StringComparison.Ordinal))

    /// format マーカーを検証し、新規なら書く。
    /// ファイルは `ProcessLock` が `FileShare.None` で開いたままのストリームを使う
    /// （開き直すと自分のロックに弾かれる）。
    let private ensureFormat (root: string) (format: System.IO.FileStream) =
        result {
            let! text =
                protect (fun () ->
                    format.Position <- 0L
                    use buffer = new System.IO.MemoryStream()
                    format.CopyTo buffer
                    System.Text.Encoding.UTF8.GetString(buffer.ToArray()).Trim())

            if text = FormatVersion then
                return ()
            elif text = "" then
                let! hasData = protect (fun () -> hasDataFiles root)

                if hasData then
                    return!
                        sprintf
                            "データベース %s は旧形式（索引が行全体を保持する v1 以前）です。旧バージョンでエクスポートして作り直してください（%s）"
                            root
                            ProcessLock.FormatFileName
                        |> DbError.corruption
                        |> err
                else
                    do!
                        protect (fun () ->
                            let bytes = System.Text.Encoding.UTF8.GetBytes(FormatVersion + "\n")
                            format.Position <- 0L
                            format.SetLength 0L
                            format.Write(bytes, 0, bytes.Length)
                            format.Flush true)

                    return ()
            else
                return!
                    sprintf "データベース %s の format が不正です（%s）" root ProcessLock.FormatFileName
                    |> DbError.corruption
                    |> err
        }

    /// オープン失敗時に確保済みの engine とロックを解放する。
    let private abandonOpen (engine: StorageEngine) (lease: ProcessLockLease) (e: DbError) =
        protect (fun () -> StorageEngine.close engine |> ignore) |> ignore
        lease.ForceRelease()
        err e

    /// background compaction 用の coordinator を作る（無効なら None）。
    let private createCoordinator
        (root: string)
        (engine: StorageEngine)
        (options: RowStoreOptions)
        (runtime: RootRuntime)
        =
        if not options.BackgroundCompaction then
            None
        else
            new VersionCoordinator(
                root,
                PublishedState.initial engine.Version engine.ManifestNumber,
                engine.Compaction,
                options.DeferDeletes,
                (fun () -> runtime.OldestExcept(root, None)),
                (fun f -> StorageEngine.openScan root f),
                options.ScanHook,
                options.ManifestApplyHook
                |> Option.map (fun hook ->
                    fun manifestNumber version edit ->
                        match hook edit with
                        | Some result -> result
                        | None -> Manifest.logAndApplyWithOutcome root manifestNumber version edit)
            )
            |> Some

    /// ストアの実行時状態（runtime と background coordinator）を作る。
    let private createRuntime (root: string) (engine: StorageEngine) (options: RowStoreOptions) =
        let runtime = RootRuntime()
        runtime, createCoordinator root engine options runtime

    /// DB を開く（新規ならルート直下に 1本の LSM を作る）。
    /// 同じ root が既にこのプロセスで開かれていれば `IoError`。
    let private openStoreCore (takeOver: bool) (options: RowStoreOptions) (root: string) =
        result {
            do! protect (fun () -> System.IO.Directory.CreateDirectory root |> ignore)
            let! token, format = ProcessLock.acquire root takeOver
            let lease = ProcessLockLease(root, token)

            let! () =
                match ensureFormat root format with
                | Ok() -> ret ()
                | Error e ->
                    lease.ForceRelease()
                    err e

            let! engine =
                match StorageEngine.openDatabaseWith options.MemLimitBytes root with
                | Ok engine -> ret engine
                | Error e ->
                    lease.ForceRelease()
                    err e

            let engine =
                let engine =
                    { engine with
                        DeferDeletes = options.DeferDeletes
                    }

                match options.Compaction with
                | Some compaction -> { engine with Compaction = compaction }
                | None -> engine

            let! built =
                match protect (fun () -> createRuntime root engine options) with
                | Ok built -> ret built
                | Error e -> abandonOpen engine lease e

            let runtime, host = built

            return
                {
                    Root = root
                    Engine = DiskStorageEngine engine :> IStorageEngine
                    Lock = Some lease
                    Host = host
                    Runtime = runtime
                }
        }

    /// DB を開く。同じ root が既にこのプロセスで開かれていれば `IoError`。
    /// 既定は同期 compaction。
    let openStore = openStoreCore false RowStoreOptions.Default

    /// background compaction を有効にして開く。
    let openStoreWithBackground = openStoreCore false RowStoreOptions.Background

    /// 既に開いている store を「クラッシュで失った」ことにして開き直す（テスト用）。
    /// 本番経路では使わない（二重に開くと memtable が分かれて古い行を読む）。
    let internal openStoreTakingOver = openStoreCore true RowStoreOptions.Default

    /// background worker を開始する。
    /// オープン直後のカタログ読込・DROP 後始末が終わってから呼ぶ
    /// （worker が先に動くと、リカバリの走査中にファイルが消え得る）。
    let startBackground (store: RowStore) =
        match store.Host with
        | Some host ->
            host.Start()
            host.Signal()
        | None -> ()

    /// テスト用: オプションを指定して開く。
    /// DatabaseHost を介さないため、ここで background worker を開始する。
    let internal openStoreWithOptions (options: RowStoreOptions) (root: string) =
        openStoreCore false options root
        |> Result.map (fun store ->
            startBackground store
            store)

    /// LSM を close し、プロセス間ロックを外す。
    /// ロックの解除は二重 Close でも無害（トークンは一度しか外れない）。
    let close (store: RowStore) =
        let engine =
            match store.Host with
            | None -> store.Engine
            | Some host ->
                host.Shutdown()
                store.Engine.WithHostState host.Current

        let outcome = engine.Close()

        match store.Lock with
        | Some lease -> lease.ForceRelease()
        | None -> ()

        outcome
