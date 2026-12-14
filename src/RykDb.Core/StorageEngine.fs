// ===========================================================================
// StorageEngine — LSMツリーを1本公開する層（1DB = ここが1本）。
//
// 探索は「memtable -> L0（新しい順）-> L1以降（レベル順）」の順。
// 各ステップでBloom filterとVersionSetのkey rangeで枝刈りする。
// 可視性（SeqNo <= snapshot）はgetAtMaskedとEngineScanのvisibleフィルタで判定する。
// ===========================================================================

namespace RykDb.Core

/// 1つのDBが共有する実行時状態。
/// `StorageEngine` の不変コピー間で参照を共有し、DBの寿命と一緒に回収する。
type internal StorageRuntime() =
    /// flush / compaction / closeを直列化するgate。
    let gate = new System.Threading.SemaphoreSlim(1, 1)

    /// 直近のflush失敗を入れるセルのキー。
    let stateKey = "current"

    /// 直近のflush失敗（成功したらNone）。
    let lastFlushError =
        System.Collections.Concurrent.ConcurrentDictionary<string, DbError option>()

    do lastFlushError.[stateKey] <- None

    member _.Gate = gate

    /// 直近のflushの失敗（成功したらNone）。
    member _.LastFlushError
        with get () = lastFlushError.[stateKey]
        and set (value: DbError option) = lastFlushError.[stateKey] <- value

/// ストレージの診断値（memtable・WAL・検疫）。取得はbest effort。
type internal StorageEngineDiagnostics =
    {
        MemtableBytes: int64
        MemtableLimitBytes: int64
        WalFileCount: int
        WalBytes: int64
        OrphanFileCount: int
    }

/// 全SSTableのブロック検証結果。
type internal StorageVerifyStats =
    {
        FilesChecked: int
        BlocksChecked: int
        EntriesChecked: int64
    }

/// RowStoreが使うStorageEngineの操作面。
/// テストではメモリ実装に差し替えられる。
type internal IStorageEngine =
    /// 次に採番するSeqNo。
    abstract NextSeqNo: SeqNo
    /// エンジンが保存済み（またはメモリ上で保持）する最大SeqNo。
    abstract LastSeqNo: SeqNo
    /// 最古のactive snapshotのSeqNo（GC境界）。0は全版を残す。
    abstract ActiveSnapshot: uint64
    /// MANIFESTに反映済みの状態（background compactionが共有する）。
    abstract PublishedState: PublishedState
    /// 現在のWAL位置。メモリエンジンはNone。
    abstract WalState: WalState option
    /// 直近のflush失敗（成功したらNone）。
    abstract LastFlushError: DbError option
    /// ストレージの診断値（memtable・WAL・検疫）。
    abstract Diagnostics: StorageEngineDiagnostics
    /// WALを指定位置までfsyncする。WALを持たないengineはOk()を返す。
    abstract SyncWal: position: WalState -> Result<unit, DbError>
    /// すべてのSSTableの全データブロックを検証する。
    abstract Verify: unit -> Result<StorageVerifyStats, DbError>
    /// memtableを上限に関係なくflushする。空なら何もしない。
    /// 失敗時も採番済みファイル番号を反映したengineとエラーを返す。
    abstract FlushNow: allocateFileNumber: (unit -> FileNumber) -> Result<IStorageEngine * DbError option, DbError>

    /// 列マスクに従って必要な列だけ復号して1行を引く。
    abstract GetAtMasked:
        key: byte array -> mask: bool array -> visible: uint64 option -> Result<SstEntry option, DbError>

    /// 行の値が必要ないときは `needsValues = false`（値を作らず空の行を返す）。
    abstract ScanAtValues:
        startKey: byte array -> limit: int -> visible: uint64 option -> needsValues: bool -> Result<SstScan, DbError>

    /// 列マスクに従って必要な列だけ復号する。
    abstract ScanAtMasked:
        startKey: byte array -> limit: int -> mask: bool array -> visible: uint64 option -> Result<SstScan, DbError>

    /// 末尾（endKey以下）からキー降順で走査する。
    abstract ScanDescValues:
        startKey: byte array option ->
        endKey: byte array option ->
        limit: int ->
        visible: uint64 option ->
        needsValues: bool ->
            Result<SstScan, DbError>

    /// 末尾からキー降順で、列マスクに従って必要な列だけ復号する。
    abstract ScanDescMasked:
        startKey: byte array option ->
        endKey: byte array option ->
        limit: int ->
        mask: bool array ->
        visible: uint64 option ->
            Result<SstScan, DbError>

    /// WALへ追記してfsyncし、memtableへ反映する。
    abstract WriteBatch: entries: Entry array -> Result<IStorageEngine, DbError>
    /// WAL追記のみ行い、fsyncは呼び出し側に任せる。
    abstract WriteBatchDeferred: entries: Entry array -> Result<IStorageEngine, DbError>
    /// 次SeqNoだけを差し替えたengineを返す。
    abstract WithNextSeqNo: nextSeqNo: SeqNo -> IStorageEngine
    /// active snapshotだけを差し替えたengineを返す。
    abstract WithActiveSnapshot: snapshot: uint64 -> IStorageEngine
    /// coordinatorが公開したVersion / MANIFEST番号 / GC境界で差し替える。
    abstract WithHostState: state: PublishedState -> IStorageEngine
    /// 上限超過時はflushだけを行う（compactionはしない）。
    /// 戻り値のboolは「実際にflushしたか」。
    abstract FlushIfNeeded: allocateFileNumber: (unit -> FileNumber) -> Result<IStorageEngine * bool, DbError>
    /// 上限超過時にflushし、flush後のengineと失敗を返す。
    abstract MaybeFlush: unit -> Result<IStorageEngine * DbError option, DbError>
    /// memtableをflushしてWALをfsyncする。
    abstract Close: unit -> Result<unit, DbError>

/// StorageEngineを開くときの設定。
type internal StorageEngineOpenOptions =
    {
        /// memtableのメモリ上限（Noneは既定値）。
        MemLimitBytes: int option
        /// compactionの設定。
        Compaction: CompactionOptions
        /// compactionの入力をすぐ削除せず、起動時の検証後に回すか。
        DeferDeletes: bool
    }

[<RequireQualifiedAccess>]
module internal StorageEngineOpenOptions =
    let Default =
        {
            MemLimitBytes = None
            Compaction = CompactionOptions.Defaults
            DeferDeletes = true
        }

/// StorageEngineの不変状態。
/// すべての操作は新しい状態を返す。
type internal StorageEngine =
    {
        /// データベースのディレクトリ
        Dir: string
        /// 有効なmanifest番号
        /// （単位 `manifestNo`。SSTableのファイル番号とは取り違えない）。
        ManifestNumber: ManifestNumber
        /// 現在のLSM形状
        Version: Version
        /// 書き込み先memtable
        Mem: Memtable
        /// 現在のWAL
        Wal: WalState
        /// 次に採番するseqNo
        NextSeqNo: SeqNo
        /// 次に採番するtxnId
        NextTxnId: TxnId
        /// memtableのメモリ上限（超えたらflushする）
        MemLimitBytes: int
        /// compactionの入力をすぐ削除せず、起動時の検証後に回すか
        DeferDeletes: bool
        /// コンパクションの設定
        Compaction: CompactionOptions
        /// 最古のactive snapshotのSeqNo。
        /// GCは「これより新しい版」と「これ以下の最新1版」を残す（Compaction.gcGroup）。
        /// 0は「全版を残す」。
        ActiveSnapshot: uint64
        /// DBごとの実行時状態（書き込みGate）。
        Runtime: StorageRuntime
    }

module internal StorageEngine =
    /// 既定のmemtable上限（64MiB）。
    [<Literal>]
    let private DefaultMemLimitBytes = 64 * 1024 * 1024

    /// writeBatch / maybeFlush / closeをDB単位で直列化する（同じWAL / memtableの競合防止）。
    let private withRuntimeGate (engine: StorageEngine) (f: unit -> 'T) =
        engine.Runtime.Gate.Wait()

        try
            f ()
        finally
            engine.Runtime.Gate.Release() |> ignore

    /// バックグラウンドcompaction用の走査。
    /// ファイルの先頭から全件を遅延して読む。
    /// compactionはキー・SeqNo・削除タグしか見ないので、値は復号せずスライスのまま渡す。
    let openScan (dir: string) (f: FileMetaData) =
        FileMetaData.readInfo dir f
        >>= fun info -> ret (SstableReader.rangeScanPartialRaw [||] 0 info)

    /// ファイルの読み取り用メタデータを引く。
    let private readInfoIn (f: FileMetaData) (engine: StorageEngine) = FileMetaData.readInfo engine.Dir f

    /// 1ファイルを列マスク付きでルックアップする。
    let private lookupAtMasked
        (key: byte array)
        (mask: bool array)
        (visible: uint64 option)
        (engine: StorageEngine)
        (f: FileMetaData)
        =
        readInfoIn f engine |> Result.bind (SstableReader.lookupMasked key mask visible)

    /// 列マスク付きポイントルックアップのファイル走査本体。
    [<TailCall>]
    let rec private probeAtMasked
        (key: byte array)
        (mask: bool array)
        (visible: uint64 option)
        (engine: StorageEngine)
        =
        function
        | [] -> ret None
        | f :: rest ->
            match lookupAtMasked key mask visible engine f with
            | Ok(Some e) -> ret (Some e)
            | Ok None -> probeAtMasked key mask visible engine rest
            | Error e -> err e

    /// memtableの行へ列マスクを適用する。
    let private maskedMemEntry (mask: bool array) (e: Entry) =
        SstEntry.make e.Key e.SeqNo (e.Value |> Option.map (SqlValue.maskRow mask))

    /// 列マスク付きのポイントルックアップ。
    let getAtMasked (key: byte array) (mask: bool array) (visible: uint64 option) (engine: StorageEngine) =
        match Memtable.getVisible key visible engine.Mem with
        | Some e -> ret (Some(maskedMemEntry mask e))
        | None ->
            Version.filesForPointLookup key engine.Version
            |> probeAtMasked key mask visible engine

    /// 範囲ルックアップ。
    let private scanAtWith
        (startKey: byte array)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        (engine: StorageEngine)
        =
        EngineScan.scanAtWith engine.Dir engine.Version engine.Mem startKey limit maskOpt visible

    /// 範囲ルックアップ（`needsValues = true` なら値を復号し、falseなら空の行を返す）。
    let scanAtValues (startKey: byte array) (limit: int) (visible: uint64 option) (needsValues: bool) =
        scanAtWith startKey limit (if needsValues then None else Some [||]) visible

    /// 範囲ルックアップ（列マスクに従って必要な列だけ復号する）。
    let scanAtMasked (startKey: byte array) (limit: int) (mask: bool array) = scanAtWith startKey limit (Some mask)

    /// 末尾からの逆順ルックアップ。
    let private scanDescAtWith
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        (engine: StorageEngine)
        =
        EngineScan.scanDescAtWith engine.Dir engine.Version engine.Mem startKey endKey limit maskOpt visible

    /// 末尾からの逆順ルックアップ（`needsValues = false` なら値を復号しない）。
    let scanDescAtValues
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (visible: uint64 option)
        (needsValues: bool)
        (engine: StorageEngine)
        =
        scanDescAtWith startKey endKey limit (if needsValues then None else Some [||]) visible engine

    /// 末尾からの逆順ルックアップ（列マスク付き）。
    let scanDescAtMasked
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (engine: StorageEngine)
        =
        scanDescAtWith startKey endKey limit (Some mask) visible engine

    /// WALへ書く1バッチのレコード。
    let private walRecordsOf (txnId: TxnId) (entries: Entry array) =
        [
            WalRecord.Begin txnId
            WalRecord.Batch(txnId, entries)
            WalRecord.Commit txnId
        ]

    /// WALとmemtableの反映結果を新しいengineにまとめる。
    let private applyBatch (wal: WalState) (txnId: TxnId) (entries: Entry array) (engine: StorageEngine) =
        let mem = Memtable.apply entries engine.Mem
        let nextTxnId = txnId + 1UL<txnId>

        { engine with
            Wal = wal
            Mem = mem
            NextTxnId = nextTxnId
        }

    /// 書き込みバッチ。
    /// まずWAL（Begin/Batch/Commitを1回の書き込みで）へ、
    /// それからmemtableへ反映する。
    let private writeBatchCore (sync: bool) (entries: Entry array) (engine: StorageEngine) =
        withRuntimeGate engine (fun () ->
            result {
                let txnId = engine.NextTxnId
                let records = walRecordsOf txnId entries

                let! wal =
                    if sync then
                        Wal.append engine.Dir records engine.Wal
                    else
                        Wal.appendDeferred engine.Dir records engine.Wal

                return applyBatch wal txnId entries engine
            })

    /// バッチをWALへ追記してfsyncまで行う。
    let writeBatch = writeBatchCore true

    /// WALへの追記だけ行い、fsyncはSessionのグループコミットに任せる。
    let writeBatchDeferred = writeBatchCore false

    /// flushの結果をengineへ反映する。
    let private applyFlushOutcome (engine: StorageEngine) (outcome: Flush.Outcome) =
        match outcome with
        | Flush.Outcome.Nothing -> Ok engine
        | Flush.Outcome.Flushed(version, manifestNumber, wal) ->
            Ok
                { engine with
                    Version = version
                    ManifestNumber = manifestNumber
                    Wal = wal
                    Mem = Memtable.Empty
                }
        | Flush.Outcome.NotFlushed(version, e) -> Error({ engine with Version = version }, e)
        | Flush.Outcome.Uncertain(version, e) -> Error({ engine with Version = version }, e)
        | Flush.Outcome.FlushedWithRotateError(version, manifestNumber, e) ->
            Error(
                { engine with
                    Version = version
                    ManifestNumber = manifestNumber
                },
                e
            )

    /// memtableをL0のSSTableにして書き出す。
    /// memtableが空なら何もしない（WALも切り替えない）。
    /// 失敗時は「次に採番するファイル番号を進めたengine」とエラーを返す。
    let private flushCore (engine: StorageEngine) =
        Flush.flush engine.Dir engine.ManifestNumber engine.Version engine.Mem engine.Wal
        |> applyFlushOutcome engine

    /// flushを実行し、失敗をDBの診断欄へ残す。
    let private flush (engine: StorageEngine) =
        let outcome = flushCore engine

        engine.Runtime.LastFlushError <-
            match outcome with
            | Ok _ -> None
            | Error(_, e) -> Some e

        outcome

    /// memtableがflush上限に達しているか。
    let private shouldFlush (engine: StorageEngine) =
        not (Memtable.isEmpty engine.Mem)
        && Memtable.approxBytes engine.Mem >= engine.MemLimitBytes

    /// 採番したファイル番号をVersionへ反映する。
    let private engineWithFileNumber (fileNumber: FileNumber) (engine: StorageEngine) =
        { engine with
            Version =
                { engine.Version with
                    NextFileNumber = fileNumber
                }
        }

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
        withRuntimeGate engine (fun () ->
            if shouldFlush engine then
                let engine = engineWithFileNumber (allocateFileNumber ()) engine

                flush engine
                |> function
                    | Ok flushed -> ret (flushed, true)
                    | Error(bumped, _) -> ret (bumped, false)
            else
                ret (engine, false))

    /// memtableが空でなければ、上限に関係なくflushする（明示flush用）。
    /// 失敗しても採番して進めたengineを返し、エラーは別に返す。
    let flushNowWith (allocateFileNumber: unit -> FileNumber) (engine: StorageEngine) =
        withRuntimeGate engine (fun () ->
            if Memtable.isEmpty engine.Mem then
                ret (engine, None)
            else
                let engine = engineWithFileNumber (allocateFileNumber ()) engine

                flush engine
                |> function
                    | Ok flushed -> ret (flushed, None)
                    | Error(bumped, e) -> ret (bumped, Some e))

    /// compaction用にファイルの部分読みスキャンを開く。
    let private scanOfFile (engine: StorageEngine) (f: FileMetaData) =
        readInfoIn f engine
        >>= fun info -> ret (SstableReader.rangeScanPartialRaw [||] 0 info)

    /// 追加されたファイルの最大番号の次を返す。
    let private nextFileNumberAfter (version: Version) (result: CompactionResult) =
        match result.Added with
        | [] -> version.NextFileNumber
        | files -> max version.NextFileNumber ((files |> List.map _.FileNumber |> List.max) + 1L)

    /// compaction結果を反映したengineを組み立てる。
    let private buildCompacted
        (version: Version)
        (manifestNumber: ManifestNumber)
        (result: CompactionResult)
        (engine: StorageEngine)
        =
        { engine with
            Version =
                { version with
                    NextFileNumber = nextFileNumberAfter version result
                }
            ManifestNumber = manifestNumber
        }

    /// 入力ファイルの削除を設定に従って行う。
    let private deleteInputsOf (engine: StorageEngine) (compacted: StorageEngine) (result: CompactionResult) =
        if engine.DeferDeletes then
            Ok compacted
        else
            match FileMetaData.deleteObsolete engine.Dir result.Removed with
            | Ok() -> Ok compacted
            | Error e -> Error(compacted, e)

    /// MANIFEST未反映時の差し戻しengine。
    let private fallbackEngineOf (engine: StorageEngine) (result: CompactionResult) =
        { engine with
            Version =
                { engine.Version with
                    NextFileNumber = nextFileNumberAfter engine.Version result
                }
        }

    /// コンパクション結果をMANIFESTへ記録し、入力ファイルを後始末する。
    /// MANIFEST反映の順序とUnknownの再オープン判定は `CompactionInstall` に集約する。
    let private applyCompactionResult (engine: StorageEngine) (compactionResult: CompactionResult) =
        let outcome =
            CompactionInstall.apply
                (Manifest.logAndApplyWithOutcome engine.Dir)
                (fun () -> Manifest.openVerified engine.Dir)
                (fun files -> FileMetaData.deleteObsolete engine.Dir files |> ignore)
                engine.ManifestNumber
                engine.Version
                compactionResult

        match outcome with
        | CompactionInstall.Outcome.Installed(version, manifestNumber) ->
            let compacted = buildCompacted version manifestNumber compactionResult engine
            deleteInputsOf engine compacted compactionResult
        | CompactionInstall.Outcome.NotInstalled e -> Error(fallbackEngineOf engine compactionResult, e)
        | CompactionInstall.Outcome.Unknown(e, Some manifestNumber) ->
            let fallback =
                { fallbackEngineOf engine compactionResult with
                    ManifestNumber = manifestNumber
                }

            Error(fallback, e)
        | CompactionInstall.Outcome.Unknown(e, None) -> Error(fallbackEngineOf engine compactionResult, e)

    /// 1回のLeveled compactionを行う。
    /// 手順:
    ///   1. 対象レベルExceededしているファイルを選ぶ
    ///   2. 入力をストリーミングでマージし、GCで不要な版を落とす
    ///   3. 出力をファイルに書き、MANIFESTに記録する（先にMANIFEST）
    ///   4. 入力ファイルを削除する（MANIFESTの後に）
    /// 3と4の順序が重要: MANIFESTを先に書かないと、
    /// クラッシュ時に「MANIFESTは新しいがファイルは古い」= データ損失になる。
    /// 入力はファイル全体を読まず、ブロック単位で読む（部分読みリーダー）。
    let private compactOnce (engine: StorageEngine) =
        match
            Compaction.compact
                engine.Dir
                engine.Version
                engine.Compaction
                engine.ActiveSnapshot
                engine.Version.NextFileNumber
                (scanOfFile engine)
        with
        | Error e -> Error(engine, e)
        | Ok(compactionResult, _) ->
            if List.isEmpty compactionResult.Added && List.isEmpty compactionResult.Removed then
                Ok engine
            else
                applyCompactionResult engine compactionResult

    /// flushして続けてcompactionする（同期版）。
    let private flushAndCompact (engine: StorageEngine) =
        match flush engine with
        | Error(bumped, e) -> ret (bumped, Some e)
        | Ok flushed ->
            match compactOnce flushed with
            | Ok compacted -> ret (compacted, None)
            | Error(bumped, e) -> ret (bumped, Some e)

    /// memtableが上限に達していればflushし、続けてcompactionする（同期版）。
    /// compactionの失敗はflush後のengineと一緒に返す。
    let maybeFlush (engine: StorageEngine) =
        withRuntimeGate engine (fun () ->
            if shouldFlush engine then
                flushAndCompact engine
            else
                ret (engine, None))

    /// 空のengineを組み立てる。
    let private emptyEngine (dir: string) =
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
            ActiveSnapshot = 0UL
            Runtime = StorageRuntime()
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
        }

    /// 復旧済みの状態から起動時のエンジンを作る。
    let private engineOfRecovered (options: StorageEngineOpenOptions) (dir: string) (state: RecoveredState) =
        { emptyEngine dir with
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
        Recovery.recover dir |> Result.map (engineOfRecovered options dir)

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

    /// flushしてWALを同期する。
    let private closeCore (engine: StorageEngine) =
        result {
            match flush engine with
            | Error(_, e) -> return! err e
            | Ok flushed -> do! Wal.sync flushed.Dir flushed.Wal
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
        withRuntimeGate engine (fun () -> if isLatestWriterOf engine then closeCore engine else ret ())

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

        {
            MemtableBytes = int64 (Memtable.approxBytes engine.Mem)
            MemtableLimitBytes = int64 engine.MemLimitBytes
            WalFileCount = walFileCount
            WalBytes = walBytes
            OrphanFileCount = orphanFileCount
        }

    /// ファイル番号を付けたエラーに変換する。
    let private withFileNumber (fileNumber: FileNumber) (e: DbError) =
        { e with
            Message = sprintf "SSTable %s: %s" (FileNames.numbered fileNumber + FileMetaData.SstExtension) e.Message
        }

    /// 1ファイルのMANIFESTメタデータと全ブロックを検証する。
    let private verifyFile (engine: StorageEngine) (f: FileMetaData) =
        let inFile = withFileNumber f.FileNumber

        SstableReader.openPartial (FileMetaData.path engine.Dir f.FileNumber)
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
                SstableReader.verifyBlocks info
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
            Generation = 0L
        }

    /// coordinatorが公開した状態で差し替える。
    let withHostStateOf (engine: StorageEngine) (state: PublishedState) =
        { engine with
            Version = state.Version
            ManifestNumber = state.ManifestNumber
            ActiveSnapshot = state.ActiveSnapshot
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
        member _.SyncWal position = Wal.sync engine.Dir position
        member _.Verify() = StorageEngine.verifyAll engine

        member _.FlushNow allocateFileNumber =
            StorageEngine.flushNowWith allocateFileNumber engine
            |> Result.map (fun (next, errorOpt) -> DiskStorageEngine next :> IStorageEngine, errorOpt)

        member _.GetAtMasked (key: byte array) (mask: bool array) (visible: uint64 option) =
            StorageEngine.getAtMasked key mask visible engine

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

        member _.MaybeFlush() =
            StorageEngine.maybeFlush engine
            |> Result.map (fun (next, error) -> DiskStorageEngine next :> IStorageEngine, error)

        member _.Close() = StorageEngine.close engine
