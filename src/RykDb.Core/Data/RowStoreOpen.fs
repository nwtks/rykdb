// ===========================================================================
// RowStoreOpen — RowStoreのformat検証・オープン・クローズ。
// 依存: CoordinatorStorage / DbError / Engine / Flush / ProcessLock / PublishedState / RowStoreOptions / StorageEngine
// ===========================================================================

namespace RykDb.Core

module internal RowStoreOpen =
    /// レイアウトのformatマーカーのバージョン。
    /// 索引エントリの値は空で、索引列と主キーはキーから復号する。
    [<Literal>]
    let FormatVersion = "rykdb-prefixed-v2"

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
