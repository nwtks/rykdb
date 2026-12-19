// ===========================================================================
// StorageEngine — LSMツリーを1本公開する層（1DB = ここが1本）。
// 依存: Bytes / CompactionOptions / DbError / FileMetaData / FileNames / Memtable / Recovery / SstReader / StorageEngineOpenOptions / StorageEngineRead / StorageEngineWrite / Version / Wal
//
// 探索は「memtable -> L0（新しい順）-> L1以降（レベル順）」の順。
// 各ステップでBloom filterとVersionSetのkey rangeで枝刈りする。
// 可視性（SeqNo <= snapshot）はgetAtMaskedとEngineScanのvisibleフィルタで判定する。
// ===========================================================================

namespace RykDb.Core

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module internal StorageEngine =
    /// 既定のmemtable上限（64MiB）。
    [<Literal>]
    let private DefaultMemLimitBytes = 64 * 1024 * 1024

    /// バックグラウンドcompaction用の走査。
    /// ファイルの先頭から全件を遅延して読む。
    /// compactionはキー・SeqNo・削除タグしか見ないので、値は復号せずスライスのまま渡す。
    let openScan (dir: string) (f: FileMetaData) = StorageEngineRead.openScan dir f

    /// 列マスク付きのポイントルックアップ。
    let getAtMasked (key: byte array) (mask: bool array) (visible: uint64 option) (engine: StorageEngine) =
        StorageEngineRead.getAtMasked key mask visible engine

    /// 複数キーのポイントルックアップ。
    let getManyMasked (keys: byte array array) (mask: bool array) (visible: uint64 option) (engine: StorageEngine) =
        StorageEngineRead.getManyMasked keys mask visible engine

    /// 範囲ルックアップ（`needsValues = true` なら値を復号し、falseなら空の行を返す）。
    let scanAtValues (startKey: byte array) (limit: int) (visible: uint64 option) (needsValues: bool) =
        StorageEngineRead.scanAtValues startKey limit visible needsValues

    /// 範囲ルックアップ（列マスクに従って必要な列だけ復号する）。
    let scanAtMasked (startKey: byte array) (limit: int) (mask: bool array) =
        StorageEngineRead.scanAtMasked startKey limit mask

    /// 末尾からの逆順ルックアップ（`needsValues = false` なら値を復号しない）。
    let scanDescAtValues
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (visible: uint64 option)
        (needsValues: bool)
        (engine: StorageEngine)
        =
        StorageEngineRead.scanDescAtValues startKey endKey limit visible needsValues engine

    /// 末尾からの逆順ルックアップ（列マスク付き）。
    let scanDescAtMasked
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (engine: StorageEngine)
        =
        StorageEngineRead.scanDescAtMasked startKey endKey limit mask visible engine

    /// バッチをWALへ追記してfsyncまで行う。
    let writeBatch (entries: Entry array) (engine: StorageEngine) =
        StorageEngineWrite.writeBatch entries engine

    /// WALへの追記だけ行い、fsyncはSessionのグループコミットに任せる。
    let writeBatchDeferred (entries: Entry array) (engine: StorageEngine) =
        StorageEngineWrite.writeBatchDeferred entries engine

    /// memtableが上限に達していればflushする
    /// （compactionはしない。background compactionはworkerが行う）。
    /// 上限に達していなければ何もしない。
    /// flush / WAL rotateは同じkeyspaceのwriteBatch / closeと競合させないため、
    /// ディレクトリ単位のGateの内側で行う。
    /// flush自体の失敗は `LastFlushError` に記録し、ResultはOk（未flush）として返す。
    /// WALへの書き込みが成功した時点でcommitは成立しているため、
    /// 呼び出し側の `RowStore` は失敗前のmemtableを保持して次のwriteで再試行する。
    /// background compactionの有効時はRowStoreがこちらを呼び、MANIFEST反映後にworkerを起こす。
    /// 戻り値のboolは「実際にflushしたか」。
    let flushIfNeededWith (allocateFileNumber: unit -> FileNumber) (engine: StorageEngine) =
        StorageEngineWrite.flushIfNeededWith allocateFileNumber engine

    /// memtableが空でなければ、上限に関係なくflushする（明示flush用）。
    /// 失敗しても採番して進めたengineを返し、エラーは別に返す。
    let flushNowWith (allocateFileNumber: unit -> FileNumber) (engine: StorageEngine) =
        StorageEngineWrite.flushNowWith allocateFileNumber engine

    /// memtableが上限に達していればactive memtableを凍結し、background flush待ちへ移す。
    let freezeIfNeeded (engine: StorageEngine) =
        StorageEngineWrite.freezeIfNeeded engine

    /// memtableが上限に達していればflushし、続けてcompactionする（同期版）。
    /// compactionの失敗はflush後のengineと一緒に返す。
    let maybeFlush (engine: StorageEngine) = StorageEngineWrite.maybeFlush engine

    /// 空のengineを組み立てる。
    let private emptyEngine (options: StorageEngineOpenOptions) (dir: string) =
        {
            Dir = dir
            ManifestNumber = 1L<manifestNo>
            Version = Version.Empty
            Mem = Memtable.Empty
            Wal = { FileNumber = 1L; Size = 0L }
            NextSeqNo = 1UL
            NextTxnId = 1UL<txnId>
            MemLimitBytes = DefaultMemLimitBytes
            DeferDeletes = true
            Compaction = CompactionOptions.Defaults
            Compression = options.Compression
            Sync = options.SyncBackend
            Frozen = []
            BackgroundFlush = options.BackgroundFlush
            ActiveSnapshot = 0UL
            Runtime = StorageRuntime(options.BlockCacheBytes)
        }

    /// 起動オプションを復旧済みengineへ適用する。
    let private applyOpenOptions (options: StorageEngineOpenOptions) (engine: StorageEngine) =
        { engine with
            MemLimitBytes =
                match options.MemLimitBytes with
                | Some limit -> limit
                | None -> engine.MemLimitBytes
            Compaction = options.Compaction
            DeferDeletes = options.DeferDeletes
            BackgroundFlush = options.BackgroundFlush
        }

    /// 復旧済みの状態から起動時のエンジンを作る。
    let private engineOfRecovered (options: StorageEngineOpenOptions) (dir: string) (state: RecoveredState) =
        { emptyEngine options dir with
            ManifestNumber = state.ManifestNumber
            Version = state.Version
            Wal = state.Wal
            NextSeqNo = state.NextSeqNo
            NextTxnId = state.NextTxnId
            Mem = state.Mem
        }
        |> applyOpenOptions options

    /// データベースを開く（新規なら作る）。
    /// 参照SSTableが欠けたVersionは、MANIFESTの履歴を遡って復旧する。
    /// 残っているWALはすべて再生する（古いWALの再適用はSeqNoで解決する）。
    let openDatabaseWithOptions (options: StorageEngineOpenOptions) (dir: string) =
        Recovery.recoverWithSync dir options.SyncBackend
        |> Result.map (engineOfRecovered options dir)

    /// データベースを開く（新規なら作る）。
    /// [memLimitBytes] を指定するとmemtableの上限を差し替える。
    let openDatabaseWith (memLimitBytes: int option) (dir: string) =
        openDatabaseWithOptions
            { StorageEngineOpenOptions.Default with
                MemLimitBytes = memLimitBytes
            }
            dir

    /// このハンドルが最新のwriterか（WALサイズが記録と一致するか）。
    let private isLatestWriterOf (engine: StorageEngine) =
        match protect (fun () -> System.IO.FileInfo(Wal.path engine.Dir engine.Wal.FileNumber).Length) with
        | Ok size -> size = engine.Wal.Size
        | Error _ -> false

    /// 凍結memtableとactive memtableをflushしてWALを同期する。
    let private closeCore (engine: StorageEngine) =
        result {
            match StorageEngineWrite.flushAllStep (fun current -> current.Version.NextFileNumber) engine with
            | Error(_, e) -> return! err e
            | Ok(_, Some e) -> return! err e
            | Ok(flushed, None) -> do! Wal.syncWithBackend flushed.Dir flushed.Wal flushed.Sync
        }

    /// データベースを閉じる（memtableをflushしてWALをfsyncする）。
    /// <remarks>
    /// WALは削除しない。削除は次の起動時の復旧検証後に回す
    /// （SSTableやMANIFESTの名前が失われたときの復旧元として残す）。
    /// ハンドルは不変なので、古いハンドルでも `Close` を呼べる。
    /// 古いハンドルのWALは新しいハンドルが既に書き進めているため、
    /// WALの実サイズがハンドルの記録と一致しないときはflushもしない
    /// （古いmemtableをflushすると新しいハンドルの書き込みを消してしまう）。
    /// </remarks>
    let close (engine: StorageEngine) =
        StorageEngineWrite.withRuntimeGate engine (fun () ->
            if isLatestWriterOf engine then closeCore engine else ret ())

    /// エンジンが保持する最大SeqNo。
    let lastSeqNoOf (engine: StorageEngine) =
        let stored =
            Version.allFiles engine.Version
            |> List.fold (fun acc f -> max acc f.MaxSeqNo) 0UL

        let own =
            if engine.NextSeqNo = 0UL then
                0UL
            else
                engine.NextSeqNo - 1UL

        max stored own

    /// ストレージの診断値を集める（ファイル数やサイズはbest effort）。
    let diagnosticsOf (engine: StorageEngine) =
        let walFileCount, walBytes =
            match Wal.walFiles engine.Dir with
            | Ok files ->
                let bytes =
                    match protect (fun () -> files |> List.sumBy (fun p -> System.IO.FileInfo(p).Length)) with
                    | Ok n -> n
                    | Error _ -> 0L

                List.length files, bytes
            | Error _ -> 0, 0L

        let orphanFileCount =
            let quarantine = System.IO.Path.Combine(engine.Dir, Recovery.QuarantineDirName)

            match
                protect (fun () ->
                    if System.IO.Directory.Exists quarantine then
                        System.IO.Directory.GetFiles(quarantine).Length
                    else
                        0)
            with
            | Ok n -> n
            | Error _ -> 0

        let cache = engine.Runtime.Cache

        {
            MemtableBytes = int64 (Memtable.approxBytes engine.Mem)
            MemtableLimitBytes = int64 engine.MemLimitBytes
            WalFileCount = walFileCount
            WalBytes = walBytes
            OrphanFileCount = orphanFileCount
            CacheHits = cache.Hits
            CacheMisses = cache.Misses
            CacheEvictions = cache.Evictions
            CacheBytes = cache.Bytes
            CacheCapacityBytes = cache.CapacityBytes
        }

    /// ファイル番号を付けたエラーに変換する。
    let private withFileNumber (fileNumber: FileNumber) (e: DbError) =
        { e with
            Message = sprintf "SSTable %s: %s" (FileNames.numbered fileNumber + FileMetaData.SstExtension) e.Message
        }

    /// 1ファイルのMANIFESTメタデータと全ブロックを検証する。
    let private verifyFile (engine: StorageEngine) (f: FileMetaData) =
        let inFile = withFileNumber f.FileNumber

        SstReader.openPartial (FileMetaData.path engine.Dir f.FileNumber)
        |> Result.mapError inFile
        >>= fun info ->
            if info.EntryCount <> f.EntryCount then
                DbError.corruption "MANIFESTのEntryCountとファイルが一致しません" |> inFile |> err
            elif info.MaxSeqNo <> f.MaxSeqNo then
                DbError.corruption "MANIFESTのMaxSeqNoとファイルが一致しません" |> inFile |> err
            elif
                Bytes.compare info.MinKey f.Smallest <> 0
                || Bytes.compare info.MaxKey f.Largest <> 0
            then
                DbError.corruption "MANIFESTのキー範囲とファイルが一致しません" |> inFile |> err
            else
                SstReader.verifyBlocks info
                |> Result.mapError inFile
                |> Result.map (fun stats -> stats.BlocksChecked, stats.EntriesChecked)

    /// 現在のVersionが参照するすべてのSSTableを検証する。
    let verifyAll (engine: StorageEngine) =
        Version.allFiles engine.Version
        |> foldOk
            (fun (files, blocks, entries) f ->
                verifyFile engine f
                |> Result.map (fun (b, e) -> files + 1, blocks + b, entries + e))
            (0, 0, 0L)
        |> Result.map (fun (files, blocks, entries) ->
            {
                FilesChecked = files
                BlocksChecked = blocks
                EntriesChecked = entries
            })

    /// MANIFESTに反映済みの状態。
    let publishedStateOf (engine: StorageEngine) =
        {
            Version = engine.Version
            ManifestNumber = engine.ManifestNumber
            ActiveSnapshot = engine.ActiveSnapshot
            LastCommitSeqNo = lastSeqNoOf engine
            LastCompactionError = None
            Frozen = engine.Frozen
            Generation = 0L
        }

    /// coordinatorが公開した状態で差し替える。
    let withHostStateOf (engine: StorageEngine) (state: PublishedState) =
        { engine with
            Version = state.Version
            ManifestNumber = state.ManifestNumber
            ActiveSnapshot = state.ActiveSnapshot
            Frozen = state.Frozen
        }

/// 実ディスクのStorageEngineをIStorageEngineとして公開する。
type internal DiskStorageEngine(engine: StorageEngine) =
    interface IStorageEngine with
        member _.NextSeqNo = engine.NextSeqNo
        member _.LastSeqNo = StorageEngine.lastSeqNoOf engine
        member _.ActiveSnapshot = engine.ActiveSnapshot
        member _.PublishedState = StorageEngine.publishedStateOf engine
        member _.WalState = Some engine.Wal
        member _.LastFlushError = engine.Runtime.LastFlushError
        member _.Diagnostics = StorageEngine.diagnosticsOf engine
        member _.SyncBackend = engine.Sync
        member _.BackgroundFlushEnabled = engine.BackgroundFlush

        member _.SyncWal position =
            Wal.syncWithBackend engine.Dir position engine.Sync

        member _.Verify() = StorageEngine.verifyAll engine

        member _.FlushNow allocateFileNumber =
            StorageEngine.flushNowWith allocateFileNumber engine
            |> Result.map (fun (next, errorOpt) -> DiskStorageEngine next :> IStorageEngine, errorOpt)

        member _.GetAtMasked (key: byte array) (mask: bool array) (visible: uint64 option) =
            StorageEngine.getAtMasked key mask visible engine

        member _.GetManyMasked (keys: byte array array) (mask: bool array) (visible: uint64 option) =
            StorageEngine.getManyMasked keys mask visible engine

        member _.ScanAtValues (startKey: byte array) (limit: int) (visible: uint64 option) (needsValues: bool) =
            StorageEngine.scanAtValues startKey limit visible needsValues engine

        member _.ScanAtMasked (startKey: byte array) (limit: int) (mask: bool array) (visible: uint64 option) =
            StorageEngine.scanAtMasked startKey limit mask visible engine

        member _.ScanDescValues
            (startKey: byte array option)
            (endKey: byte array option)
            (limit: int)
            (visible: uint64 option)
            (needsValues: bool)
            =
            StorageEngine.scanDescAtValues startKey endKey limit visible needsValues engine

        member _.ScanDescMasked
            (startKey: byte array option)
            (endKey: byte array option)
            (limit: int)
            (mask: bool array)
            (visible: uint64 option)
            =
            StorageEngine.scanDescAtMasked startKey endKey limit mask visible engine

        member _.WriteBatch(entries: Entry array) =
            StorageEngine.writeBatch entries engine
            |> Result.map (fun next -> DiskStorageEngine next :> IStorageEngine)

        member _.WriteBatchDeferred(entries: Entry array) =
            StorageEngine.writeBatchDeferred entries engine
            |> Result.map (fun next -> DiskStorageEngine next :> IStorageEngine)

        member _.WithNextSeqNo(nextSeqNo: SeqNo) =
            DiskStorageEngine { engine with NextSeqNo = nextSeqNo } :> IStorageEngine

        member _.WithActiveSnapshot(snapshot: uint64) =
            DiskStorageEngine
                { engine with
                    ActiveSnapshot = snapshot
                }
            :> IStorageEngine

        member _.WithHostState(state: PublishedState) =
            DiskStorageEngine(StorageEngine.withHostStateOf engine state) :> IStorageEngine

        member _.FlushIfNeeded(allocateFileNumber: unit -> FileNumber) =
            StorageEngine.flushIfNeededWith allocateFileNumber engine
            |> Result.map (fun (next, flushed) -> DiskStorageEngine next :> IStorageEngine, flushed)

        member _.FreezeIfNeeded() =
            StorageEngine.freezeIfNeeded engine
            |> Result.map (fun (next, batchOpt) -> DiskStorageEngine next :> IStorageEngine, batchOpt)

        member _.MaybeFlush() =
            StorageEngine.maybeFlush engine
            |> Result.map (fun (next, error) -> DiskStorageEngine next :> IStorageEngine, error)

        member _.Close() = StorageEngine.close engine
