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
            Runtime = StorageRuntime options.BlockCacheBytes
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
        Recovery.recoverWithSyncWithHook dir options.SyncBackend options.RecoveryHook
        |> Result.map (engineOfRecovered options dir)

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
            LastCompactionSucceededTicks = 0L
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
            StorageEngineWrite.flushNowWith allocateFileNumber engine
            |> Result.map (fun (next, errorOpt) -> DiskStorageEngine next :> IStorageEngine, errorOpt)

        member _.GetAtMasked (key: byte array) (mask: Mask) (visible: uint64 option) =
            StorageEngineRead.getAtMasked key mask visible engine

        member _.GetManyMasked (keys: byte array array) (mask: Mask) (visible: uint64 option) =
            StorageEngineRead.getManyMasked keys mask visible engine

        member _.ScanAtValues (startKey: byte array) (limit: int) (visible: uint64 option) (needsValues: bool) =
            StorageEngineRead.scanAtValues startKey limit visible needsValues engine

        member _.ScanAtMasked (startKey: byte array) (limit: int) (mask: Mask) (visible: uint64 option) =
            StorageEngineRead.scanAtMasked startKey limit mask visible engine

        member _.ScanDescValues
            (startKey: byte array option)
            (endKey: byte array option)
            (limit: int)
            (visible: uint64 option)
            (needsValues: bool)
            =
            StorageEngineRead.scanDescAtValues startKey endKey limit visible needsValues engine

        member _.ScanDescMasked
            (startKey: byte array option)
            (endKey: byte array option)
            (limit: int)
            (mask: Mask)
            (visible: uint64 option)
            =
            StorageEngineRead.scanDescAtMasked startKey endKey limit mask visible engine

        member _.WriteBatch(entries: Entry array) =
            StorageEngineWrite.writeBatch entries engine
            |> Result.map (fun next -> DiskStorageEngine next :> IStorageEngine)

        member _.WriteBatchDeferred(entries: Entry array) =
            StorageEngineWrite.writeBatchDeferred entries engine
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
            StorageEngineWrite.flushIfNeededWith allocateFileNumber engine
            |> Result.map (fun (next, flushed) -> DiskStorageEngine next :> IStorageEngine, flushed)

        member _.FreezeIfNeeded() =
            StorageEngineWrite.freezeIfNeeded engine
            |> Result.map (fun (next, batchOpt) -> DiskStorageEngine next :> IStorageEngine, batchOpt)

        member _.Close() = StorageEngine.close engine
