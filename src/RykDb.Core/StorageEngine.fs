// ===========================================================================
// StorageEngine — LSMツリーを1本公開する層（1DB = ここが1本）。
//
// 探索は「memtable -> L0（新しい順）-> L1以降（レベル順）」の順。
// 各ステップでBloom filterとVersionSetのkey rangeで枝刈りする。
// 可視性（SeqNo <= snapshot）はgetAtMasked / scanAtWithのvisibleフィルタで判定する。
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
    /// WALを指定位置までfsyncする。WALを持たないengineはOk()を返す。
    abstract SyncWal: position: WalState -> Result<unit, DbError>
    /// 直近のflush失敗（成功したらNone）。
    abstract LastFlushError: DbError option

    /// 列マスクに従って必要な列だけ復号して1行を引く。
    abstract GetAtMasked:
        key: byte array -> mask: bool array -> visible: uint64 option -> Result<SstEntry option, DbError>

    /// 行の値が必要ないときは `needsValues = false`（値を作らず空の行を返す）。
    abstract ScanAtValues:
        startKey: byte array -> limit: int -> visible: uint64 option -> needsValues: bool -> Result<SstScan, DbError>

    /// 列マスクに従って必要な列だけ復号する。
    abstract ScanAtMasked:
        startKey: byte array -> limit: int -> mask: bool array -> visible: uint64 option -> Result<SstScan, DbError>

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

    /// 起動時に残すWALの本数。
    [<Literal>]
    let private WalRetention = 3

    /// 起動時に残すMANIFESTの世代数。
    /// これより古いMANIFESTと、それだけが参照するSSTableは削除する。
    [<Literal>]
    let private ManifestRetention = 4

    /// 参照されていないSSTableを退避するディレクトリ名。
    [<Literal>]
    let private QuarantineDirName = ".orphans"

    /// 孤児を検疫に保持する期間（日）。過ぎたらopen時に削除する。
    [<Literal>]
    let private OrphanRetentionDays = 7

    /// writeBatch / maybeFlush / closeをDB単位で直列化する（同じWAL / memtableの競合防止）。
    let private withRuntimeGate (engine: StorageEngine) (f: unit -> 'T) =
        engine.Runtime.Gate.Wait()

        try
            f ()
        finally
            engine.Runtime.Gate.Release() |> ignore

    /// 読み取り用メタデータを返す。
    /// flush / compactionが作ったファイルは `ReadInfo` を持っている。
    /// MANIFESTから復元したファイル（テストの手組みを含む）は、ここで1回だけ解析する。
    let private readInfoOf (dir: string) (f: FileMetaData) =
        match f.ReadInfo with
        | Some info -> ret info
        | None -> SstableReader.openPartial (FileMetaData.path dir f.FileNumber)

    /// バックグラウンドcompaction用の走査。
    /// ファイルの先頭から全件を遅延して読む。
    /// compactionはキー・SeqNo・削除タグしか見ないので、値は復号せずスライスのまま渡す。
    let openScan (dir: string) (f: FileMetaData) =
        readInfoOf dir f
        >>= fun info -> ret (SstableReader.rangeScanPartialRaw [||] 0 info)

    /// ファイルの読み取り用メタデータを引く。
    let private readInfoIn (f: FileMetaData) (engine: StorageEngine) = readInfoOf engine.Dir f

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

    /// 遅延走査の状態。
    /// `next` を呼ぶたびに、未オープンのファイルを必要な分だけ開き、
    /// マージから可視・最新・非tombstoneの1件を取り出す。
    type private ScanState =
        {
            /// まだ開いていないファイル（最小キー昇順）
            Pending: (int * byte array * FileMetaData) list
            /// 現在のk-way merge
            Merge: SstMerge
            /// 直前に出力したキー（同じキーの古い版を読み飛ばす）
            EmittedKey: byte array option
            /// 出力済みの件数（limit用。tombstoneは数えない）
            Count: int
        }

    /// 走査が持つマージのソースを閉じる。
    let private closeScanState (state: ScanState) = SstMerge.dispose state.Merge

    /// limitに達したか。
    let private limitReachedOf (limit: int) (state: ScanState) = limit > 0 && state.Count >= limit

    /// このファイルを先に開くか（現在の最上位より小さいキー範囲なら待つ）。
    let private shouldOpenPending (bound: byte array) (merge: SstMerge) =
        match SstMerge.top merge with
        | Some top when Bytes.compare bound (SstEntry.key top) > 0 -> false
        | _ -> true

    /// 部分読み走査をマスクに応じて開く。
    let private scanOfPending (startKey: byte array) (maskOpt: bool array option) (info: SstReadInfo) =
        match maskOpt with
        | None -> SstableReader.rangeScanPartial startKey 0 info
        | Some mask when mask.Length = 0 -> SstableReader.rangeScanPartialSkipped startKey 0 info
        | Some mask -> SstableReader.rangeScanPartialMasked mask startKey 0 info

    /// 走査の先頭1件をマージへ登録する。
    let private insertFirstOf (index: int) (merge: SstMerge) (scan: SstScan) =
        match SstScan.next scan with
        | Ok None -> ret merge
        | Ok(Some(e, nxt)) -> ret (SstMerge.insert index e nxt merge)
        | Error e -> err e

    /// 未オープンのファイルを開き、先頭1件をマージへ登録する。
    let private openPending
        (startKey: byte array)
        (maskOpt: bool array option)
        (engine: StorageEngine)
        (index: int)
        (f: FileMetaData)
        (merge: SstMerge)
        =
        readInfoIn f engine
        >>= fun info -> scanOfPending startKey maskOpt info |> ret
        >>= insertFirstOf index merge

    /// 現在の最上位より小さいキー範囲のファイルを先に開く。
    [<TailCall>]
    let rec private prepareScan
        (startKey: byte array)
        (maskOpt: bool array option)
        (engine: StorageEngine)
        (merge: SstMerge)
        =
        function
        | [] -> ret (merge, [])
        | (index, bound, f) :: rest as pending ->
            if shouldOpenPending bound merge then
                match openPending startKey maskOpt engine index f merge with
                | Ok merge' -> prepareScan startKey maskOpt engine merge' rest
                | Error e -> err e
            else
                ret (merge, pending)

    /// 直前の出力と同じキーか。
    let private sameKeyAsEmitted (e: SstEntry) =
        function
        | Some k -> Bytes.compare k (SstEntry.key e) = 0
        | None -> false

    /// snapshotに対して可視かどうかを判定する。
    let private isVisibleEntry (e: SstEntry) =
        function
        | Some s -> SstEntry.seqNo e <= s
        | None -> true

    /// 同じキーか不可視なら読み飛ばす。
    let private shouldSkipOf (visible: uint64 option) (emitted: byte array option) (e: SstEntry) =
        sameKeyAsEmitted e emitted || not (isVisibleEntry e visible)

    /// 読み飛ばした後の状態。
    let private skippedState (remaining: (int * byte array * FileMetaData) list) (merge: SstMerge) (state: ScanState) =
        { state with
            Pending = remaining
            Merge = merge
        }

    /// 値があれば出力件数に数える。
    let private appendedOf (e: SstEntry) = (SstEntry.value e).IsSome

    /// 1件出力した後の状態。
    let private advancedState
        (remaining: (int * byte array * FileMetaData) list)
        (merge: SstMerge)
        (key: byte array)
        (appended: bool)
        (state: ScanState)
        =
        { state with
            Pending = remaining
            Merge = merge
            EmittedKey = Some key
            Count = if appended then state.Count + 1 else state.Count
        }

    /// マージから可視・最新・非tombstoneの1件を取り出す。
    let rec private stepScanState
        (startKey: byte array)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        (engine: StorageEngine)
        (state: ScanState)
        =
        if limitReachedOf limit state then
            closeScanState state
            ret None
        else
            match prepareScan startKey maskOpt engine state.Merge state.Pending with
            | Ok(ready, remaining) ->
                match SstMerge.next ready with
                | Ok None -> ret None
                | Ok(Some(e, merge')) ->
                    if shouldSkipOf visible state.EmittedKey e then
                        skippedState remaining merge' state
                        |> stepScanState startKey limit maskOpt visible engine
                    else
                        let appended = appendedOf e
                        let advanced = advancedState remaining merge' (SstEntry.key e) appended state

                        if appended then
                            Some(
                                e,
                                SstScan.ofState
                                    advanced
                                    (stepScanState startKey limit maskOpt visible engine)
                                    closeScanState
                            )
                            |> ret
                        else
                            stepScanState startKey limit maskOpt visible engine advanced
                | Error e -> err e
            | Error e -> err e

    /// ファイルの走査開始キーを、要求キーとの大きい方に取る。
    let private sourceBound (startKey: byte array) (f: FileMetaData) =
        if Bytes.compare f.Smallest startKey > 0 then
            f.Smallest
        else
            startKey

    /// 開始キー以降のファイルを、開始位置とともに列挙する。
    let private pendingFilesOf (startKey: byte array) (engine: StorageEngine) =
        Version.allFiles engine.Version
        |> List.filter (fun f -> Bytes.compare f.Largest startKey >= 0)
        |> List.map (fun f -> sourceBound startKey f, f)
        |> List.sortWith (fun (a, _) (b, _) -> Bytes.compare a b)
        |> List.mapi (fun i (bound, f) -> i + 1, bound, f)

    /// memtableの行へ列マスクを適用した列挙を作る。
    let private maskedMemSeqOf (startKey: byte array) (maskOpt: bool array option) (engine: StorageEngine) =
        Memtable.rangeScan startKey 0 engine.Mem
        |> Seq.map (fun e ->
            let value =
                match maskOpt with
                | None -> e.Value
                | Some mask -> e.Value |> Option.map (SqlValue.maskRow mask)

            SstEntry.make e.Key e.SeqNo value)

    /// 行の列挙子から遅延走査を作る（終端で列挙子を閉じる）。
    [<TailCall>]
    let rec private pullFromEnumerator (e: System.Collections.Generic.IEnumerator<SstEntry>) =
        if e.MoveNext() then
            SstScan.emit (fun () -> pullFromEnumerator e) e.Current
        else
            (e :> System.IDisposable).Dispose() |> ignore
            SstScan.Empty

    /// 行列をSstScanに変換する。
    let private seqToScan (rows: SstEntry seq) =
        rows.GetEnumerator() |> pullFromEnumerator

    /// 走査の初期状態。
    let private initialScanStateOf (pending: (int * byte array * FileMetaData) list) (merge: SstMerge) =
        {
            Pending = pending
            Merge = merge
            EmittedKey = None
            Count = 0
        }

    /// 範囲ルックアップ。
    /// キー昇順のpull（`SstScan`）を返す。
    /// `SstScan.next` を呼ぶまでSSTableのブロックを読まない。
    /// visibleがSome sのときはSeqNoがs以下の版を返す。
    /// limit > 0のときはlimit件を出力した時点で終端になる。
    /// 破損・欠落は、そのファイル・ブロックが必要になった `next` が `Error` を返す
    /// （呼び出し時点では検出しない。全件を読む演算子は最終結果を返す前に必ずErrorになる）。
    /// ヒープは1回だけ組み、以降は「取り出したソースの続きを戻す」だけにする
    /// （行ごとにソース列から作り直すとO(行数 × ファイル数logファイル数) になる）。
    /// マージとヒープは `SstMerge`（SstScan.fs）に集約する。
    let private scanAtWith
        (startKey: byte array)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        (engine: StorageEngine)
        =
        let pendingFiles = pendingFilesOf startKey engine
        let memSeq = maskedMemSeqOf startKey maskOpt engine

        match SstScan.next (seqToScan memSeq) with
        | Ok None ->
            SstScan.ofState
                (initialScanStateOf pendingFiles SstMerge.Empty)
                (stepScanState startKey limit maskOpt visible engine)
                closeScanState
            |> ret
        | Ok(Some(e, nxt)) ->
            SstScan.ofState
                (initialScanStateOf pendingFiles (SstMerge.insert 0 e nxt SstMerge.Empty))
                (stepScanState startKey limit maskOpt visible engine)
                closeScanState
            |> ret
        | Error e -> err e

    /// 範囲ルックアップ（`needsValues = true` なら値を復号し、falseなら空の行を返す）。
    let scanAtValues (startKey: byte array) (limit: int) (visible: uint64 option) (needsValues: bool) =
        scanAtWith startKey limit (if needsValues then None else Some [||]) visible

    /// 範囲ルックアップ（列マスクに従って必要な列だけ復号する）。
    let scanAtMasked (startKey: byte array) (limit: int) (mask: bool array) = scanAtWith startKey limit (Some mask)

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

    /// ファイル番号の下限を進めたengineを返す。
    let private bumpNextFileNumber (fileNumber: FileNumber) (engine: StorageEngine) =
        { engine with
            Version =
                { engine.Version with
                    NextFileNumber = max engine.Version.NextFileNumber (fileNumber + 1L)
                }
        }

    /// memtableをL0のSSTableとして書き出す。
    let private writeMemtableSstable (engine: StorageEngine) (fileNumber: FileNumber) =
        Memtable.rangeScan [||] 0 engine.Mem
        |> Seq.map (fun e -> SstEntry.make e.Key e.SeqNo e.Value)
        |> FileMetaData.writeSstable
            engine.Dir
            fileNumber
            0
            BloomFilter.DefaultFalsePositiveRate
            (Memtable.count engine.Mem)

    /// WALを同期して次のWALへ切り替える。
    /// 旧WALは削除しない（新しいWALやSSTableの名前が失われたときの復旧元として残す）。
    let private rotateWal (next: WalState) (engine: StorageEngine) =
        result {
            do! Wal.sync engine.Dir engine.Wal
            let! created = Wal.create engine.Dir next.FileNumber
            return { engine with Wal = created }
        }

    /// MANIFEST反映後のVersionを受け取り、WALを切り替えてflush後のengineを作る。
    let private finishFlush (version: Version) (manifestNumber: ManifestNumber) (engine: StorageEngine) =
        result {
            let! rotated = rotateWal (Wal.rotate engine.Wal) engine

            return
                { rotated with
                    Version =
                        { version with
                            NextFileNumber = version.NextFileNumber + 1L
                        }
                    ManifestNumber = manifestNumber
                    Mem = Memtable.Empty
                }
        }

    /// MANIFEST反映後にWAL切り替えが失敗したときのengine。
    let private appliedFlushEngineOf (engine: StorageEngine) (version: Version) (manifestNumber: ManifestNumber) =
        { engine with
            Version =
                { version with
                    NextFileNumber = max version.NextFileNumber (engine.Wal.FileNumber + 1L)
                }
            ManifestNumber = manifestNumber
        }

    /// MANIFESTの反映結果からflushの成否を組み立てる。
    let private flushOutcomeOf (engine: StorageEngine) (bumped: StorageEngine) (meta: FileMetaData) =
        match
            VersionEdit.addFile meta
            |> Manifest.logAndApplyWithOutcome engine.Dir engine.ManifestNumber engine.Version
        with
        | ManifestApplyResult.Applied(version, manifestNumber) ->
            match finishFlush version manifestNumber engine with
            | Ok flushed -> Ok flushed
            | Error e -> Error(appliedFlushEngineOf engine version manifestNumber, e)
        | ManifestApplyResult.NotApplied e ->
            FileMetaData.deleteObsolete engine.Dir [ meta ] |> ignore
            Error(bumped, e)
        | ManifestApplyResult.Unknown e -> Error(bumped, e)

    /// memtableをL0のSSTableにして書き出す。
    /// memtableが空なら何もしない（WALも切り替えない）。
    /// <remarks>
    /// 失敗時は「次に採番するファイル番号を進めたengine」とエラーを返す。
    /// MANIFESTの反映結果が不明な場合でも、同じファイル番号を再利用して
    /// MANIFESTが参照するSSTableを上書きしないため。
    /// </remarks>
    let private flushCore (engine: StorageEngine) =
        if Memtable.isEmpty engine.Mem then
            Ok engine
        else
            let fileNumber = engine.Version.NextFileNumber
            let bumped = bumpNextFileNumber fileNumber engine

            match writeMemtableSstable engine fileNumber with
            | Error e -> Error(bumped, e)
            | Ok meta -> flushOutcomeOf engine bumped meta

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
    let private applyCompactionResult (engine: StorageEngine) (compactionResult: CompactionResult) =
        match
            Manifest.logAndApplyWithOutcome
                engine.Dir
                engine.ManifestNumber
                engine.Version
                {
                    VersionEdit.AddedFiles = compactionResult.Added
                    DeletedFiles = compactionResult.Removed
                }
        with
        | ManifestApplyResult.Applied(version, manifestNumber) ->
            let compacted = buildCompacted version manifestNumber compactionResult engine
            deleteInputsOf engine compacted compactionResult
        | ManifestApplyResult.NotApplied e ->
            FileMetaData.deleteObsolete engine.Dir compactionResult.Added |> ignore
            Error(fallbackEngineOf engine compactionResult, e)
        | ManifestApplyResult.Unknown e -> Error(fallbackEngineOf engine compactionResult, e)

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

    /// Versionが参照するSSTableがすべて存在するか。
    let private filesPresent (dir: string) (version: Version) =
        Version.allFiles version
        |> List.forall (fun f -> System.IO.File.Exists(FileMetaData.path dir f.FileNumber))

    /// Versionが参照するSSTableのうち欠けているもの。
    let private missingFilesOf (dir: string) (version: Version) =
        Version.allFiles version
        |> List.filter (fun f -> not (System.IO.File.Exists(FileMetaData.path dir f.FileNumber)))

    /// MANIFESTが参照するSSTableがすべて存在するか確認する。
    let private ensureFilesPresent (dir: string) (version: Version) =
        let missing = missingFilesOf dir version

        if List.isEmpty missing then
            ret ()
        else
            let names =
                missing
                |> List.map (fun f -> FileMetaData.path dir f.FileNumber)
                |> String.concat ", "

            sprintf "MANIFESTが参照するSSTableが見つかりません: %s" names |> DbError.corruption |> err

    /// MANIFESTを検証付きで開く（新規なら作る）。
    /// 参照SSTableがすべて存在するVersionだけを採用し、欠けたVersionは履歴を遡って復旧する。
    /// MANIFESTを開く経路をStorageEngineへ集約し、外側のモジュールから直接触らせない。
    let openManifest (dir: string) =
        result {
            let! version, manifestNumber = Manifest.openOrCreateWith dir (filesPresent dir)
            do! ensureFilesPresent dir version
            return version, manifestNumber
        }

    /// パスから数値のファイル番号を取り出す。
    let private parseNumber (path: string) =
        match System.Int64.TryParse(System.IO.Path.GetFileNameWithoutExtension path) with
        | true, v -> Some v
        | _ -> None

    /// ディレクトリ内のSSTable番号を列挙する。
    let private sstNumbersOnDisk (dir: string) =
        protect (fun () ->
            System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension)
            |> Array.choose parseNumber)

    /// 参照されていないファイル番号。
    let private orphanNumbersOf (referenced: Set<FileNumber>) (numbers: FileNumber array) =
        numbers |> Array.filter (fun n -> not (Set.contains n referenced))

    /// 現在のVersionと古いMANIFESTが参照するファイル番号。
    let private referencedFileNumbersOf (dir: string) (version: Version) =
        Set.union (Version.allFiles version |> List.map _.FileNumber |> Set.ofList) (Manifest.referencedFileNumbers dir)

    /// 検疫先のパス（同名ならタイムスタンプを付ける）。
    let private quarantineTargetOf (quarantine: string) (name: string) =
        let target = System.IO.Path.Combine(quarantine, name)

        if System.IO.File.Exists target then
            target + "." + string System.DateTime.UtcNow.Ticks
        else
            target

    /// 孤立ファイルを検疫ディレクトリへ移す。
    /// 保持期間は「孤児になった時点」から数えるため、移動時にmtimeを更新する。
    let private moveToQuarantine (dir: string) (quarantine: string) (n: FileNumber) =
        let source = FileMetaData.path dir n
        let name = System.IO.Path.GetFileName source
        let target = quarantineTargetOf quarantine name
        System.IO.File.Move(source, target, true)
        System.IO.File.SetLastWriteTimeUtc(target, System.DateTime.UtcNow)

    /// 参照されていないSSTableを検疫へ移す。
    /// 古いMANIFESTが参照しているファイルは、ロールバックのために残す。
    let private quarantineOrphans (dir: string) (version: Version) =
        result {
            let! numbers = sstNumbersOnDisk dir
            let orphans = orphanNumbersOf (referencedFileNumbersOf dir version) numbers

            do!
                protect (fun () ->
                    if not (Array.isEmpty orphans) then
                        let quarantine = System.IO.Path.Combine(dir, QuarantineDirName)
                        System.IO.Directory.CreateDirectory quarantine |> ignore
                        orphans |> Array.iter (moveToQuarantine dir quarantine))

            return ()
        }

    /// 検疫済みの孤児を保持期間後に削除する（失敗は無視するbest effort）。
    let private sweepOrphans (dir: string) =
        protect (fun () ->
            let quarantine = System.IO.Path.Combine(dir, QuarantineDirName)

            if System.IO.Directory.Exists quarantine then
                let limit = System.DateTime.UtcNow.AddDays(float -OrphanRetentionDays)

                System.IO.Directory.GetFiles(quarantine, "*" + FileMetaData.SstExtension)
                |> Array.iter (fun path ->
                    if System.IO.File.GetLastWriteTimeUtc path < limit then
                        System.IO.File.Delete path))
        |> ignore

    /// SSTableのReadInfoを1つ埋める。
    let private hydrateFile (dir: string) (f: FileMetaData) =
        match f.ReadInfo with
        | Some _ -> ret f
        | None ->
            SstableReader.openPartial (FileMetaData.path dir f.FileNumber)
            |> Result.map (fun info -> { f with ReadInfo = Some info })

    /// 1レベルのReadInfoを埋める。
    let private hydrateLevel (dir: string) (files: FileMetaData array) =
        files |> Array.map (hydrateFile dir) |> all |> Result.map List.toArray

    /// Versionの全レベルのReadInfoを埋める。
    let private hydrateVersion (dir: string) (version: Version) =
        version.Files
        |> Array.map (hydrateLevel dir)
        |> all
        |> Result.map (fun levels ->
            { version with
                Files = List.toArray levels
            })

    /// ディスク上の最大ファイル番号を返す。
    let private maxFileNumberOnDisk (dir: string) =
        result {
            let! ssts = sstNumbersOnDisk dir
            let! wals = Wal.walFiles dir

            return
                wals
                |> List.choose parseNumber
                |> List.toArray
                |> Array.append ssts
                |> Array.fold max 0L
        }

    /// ディスク上のWAL番号（昇順）。
    let private walNumbersOnDisk =
        Wal.walFiles >> Result.map (List.choose parseNumber >> List.sort)

    /// 起動時のMANIFEST・孤児・ReadInfo・ディスク情報を準備する。
    let private prepareOpenOf (dir: string) =
        result {
            let! version, manifestNumber = openManifest dir
            Manifest.collectGarbage dir manifestNumber ManifestRetention
            do! quarantineOrphans dir version
            sweepOrphans dir
            let! version' = hydrateVersion dir version
            let! diskMaxFile = maxFileNumberOnDisk dir
            let! walNumbers = walNumbersOnDisk dir
            return manifestNumber, version', diskMaxFile, walNumbers
        }

    /// ディスク上の最大SeqNoを返す。
    let private maxSeqNoOnDisk =
        Version.allFiles >> List.fold (fun acc f -> max acc f.MaxSeqNo) 0UL

    /// WALの1エントリをmemtableへ畳み込む（復旧済みのSeqNoは再適用しない）。
    let private walFoldStep (diskMax: SeqNo) (current: Memtable, seqNo: SeqNo, fileSeq: SeqNo) (entry: Entry) =
        let current =
            if entry.SeqNo > diskMax then
                Memtable.insert entry current
            else
                current

        current, max seqNo entry.SeqNo, max fileSeq entry.SeqNo

    /// 1本のWALを再生した結果。
    type private WalReplay =
        {
            FileNumber: FileNumber
            /// そのWALに現れた最大SeqNo
            MaxSeq: SeqNo
            GoodSize: int64
        }

    /// 再生結果のレコードを作る。
    let private replayRecordOf (number: FileNumber) (goodSize: int64) (fileMaxSeq: SeqNo) =
        {
            FileNumber = number
            MaxSeq = fileMaxSeq
            GoodSize = goodSize
        }

    /// すべてのWALをファイル番号順に再生し、各WALの最後の完全なフレームまで切り詰める。
    /// 古いWALは、新しいWALやSSTableの名前が失われたときの復旧元として残す。
    /// [diskMax] 以下のSeqNoは復旧済みVersionのSSTableに含まれているので適用しない
    /// （再適用するとmemtableが膨らみ、LIMITが不要なSSTableを開く原因になる）。
    [<TailCall>]
    let rec private replayWals
        (dir: string)
        (diskMax: SeqNo)
        (mem: Memtable)
        (maxSeq: SeqNo)
        (maxTxn: TxnId)
        (replays: WalReplay list)
        =
        function
        | [] -> ret (mem, maxSeq, maxTxn, List.rev replays)
        | number :: rest ->
            match Wal.foldCommitted dir number (walFoldStep diskMax) (mem, maxSeq, 0UL) with
            | Error e -> err e
            | Ok((mem', maxSeq', fileMaxSeq), fileMaxTxn, goodSize) ->
                match Wal.truncateTo dir goodSize { FileNumber = number; Size = goodSize } with
                | Error e -> err e
                | Ok _ ->
                    replayWals
                        dir
                        diskMax
                        mem'
                        maxSeq'
                        (max maxTxn fileMaxTxn)
                        (replayRecordOf number goodSize fileMaxSeq :: replays)
                        rest

    /// 保持するWAL番号（最新のWalRetention本）。
    let private retainedWalNumbersOf =
        List.sortBy _.FileNumber
        >> List.rev
        >> List.truncate WalRetention
        >> List.rev
        >> List.map _.FileNumber
        >> Set.ofList

    /// 回収してよいWALか。
    let private isObsoleteWal (diskMax: SeqNo) (retained: Set<FileNumber>) (replay: WalReplay) =
        not (Set.contains replay.FileNumber retained) && replay.MaxSeq <= diskMax

    /// 復旧に不要になった古いWALを回収する。
    /// 最新のWalRetention本と、SSTableに反映されていないWALは残す。
    let private collectObsoleteWals (dir: string) (diskMax: SeqNo) (replays: WalReplay list) =
        let retained = retainedWalNumbersOf replays

        replays
        |> List.sortBy _.FileNumber
        |> List.filter (isObsoleteWal diskMax retained)
        |> List.iter (fun replay ->
            protect (fun () ->
                let path = Wal.path dir replay.FileNumber

                if System.IO.File.Exists path then
                    System.IO.File.Delete path)
            |> ignore)

    /// 再生結果から現在のWAL状態を作る（無ければ新規作成）。
    let private walStateAfterReplay
        (dir: string)
        (version: Version)
        (diskMaxFile: FileNumber)
        (replays: WalReplay list)
        =
        match List.tryLast replays with
        | Some replay ->
            ret
                {
                    FileNumber = replay.FileNumber
                    Size = replay.GoodSize
                }
        | None -> Wal.create dir (max version.NextFileNumber (diskMaxFile + 1L))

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

    /// 復旧済みの状態から起動時のエンジンを作る。
    let private buildRecovered
        (dir: string)
        (version: Version)
        (manifestNumber: ManifestNumber)
        (walState: WalState)
        (mem: Memtable)
        (walMax: SeqNo)
        (diskMax: SeqNo)
        (diskMaxFile: FileNumber)
        (walMaxTxn: TxnId)
        =
        let nextSeqNo = max walMax diskMax + 1UL
        let nextTxnId = walMaxTxn + 1UL<txnId>

        let bumped =
            { version with
                NextFileNumber = max version.NextFileNumber (diskMaxFile + 1L)
            }

        { emptyEngine dir with
            ManifestNumber = manifestNumber
            Version = bumped
            Wal = walState
            NextSeqNo = nextSeqNo
            NextTxnId = nextTxnId
            Mem = mem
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

    /// 復旧済み状態へ起動オプションを適用したengineを作る。
    let private recoveredEngineWithOptionsOf
        (options: StorageEngineOpenOptions)
        (dir: string)
        (version: Version)
        (manifestNumber: ManifestNumber)
        (walState: WalState)
        (mem: Memtable)
        (walMax: SeqNo)
        (diskMax: SeqNo)
        (diskMaxFile: FileNumber)
        (walMaxTxn: TxnId)
        =
        buildRecovered dir version manifestNumber walState mem walMax diskMax diskMaxFile walMaxTxn
        |> applyOpenOptions options

    /// データベースを開く（新規なら作る）。
    /// 参照SSTableが欠けたVersionは、MANIFESTの履歴を遡って復旧する。
    /// 残っているWALはすべて再生する（古いWALの再適用はSeqNoで解決する）。
    let openDatabaseWithOptions (options: StorageEngineOpenOptions) (dir: string) =
        result {
            let! manifestNumber, version, diskMaxFile, walNumbers = prepareOpenOf dir
            let diskMax = maxSeqNoOnDisk version

            let! mem, walMax, walMaxTxn, replays =
                replayWals dir diskMax Memtable.Empty 0UL 0UL<txnId> [] walNumbers

            collectObsoleteWals dir diskMax replays
            let! walState = walStateAfterReplay dir version diskMaxFile replays

            return
                recoveredEngineWithOptionsOf
                    options
                    dir
                    version
                    manifestNumber
                    walState
                    mem
                    walMax
                    diskMax
                    diskMaxFile
                    walMaxTxn
        }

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

    /// MANIFESTに反映済みの状態。
    let publishedStateOf (engine: StorageEngine) =
        {
            Version = engine.Version
            ManifestNumber = engine.ManifestNumber
            ActiveSnapshot = engine.ActiveSnapshot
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
        member _.SyncWal position = Wal.sync engine.Dir position
        member _.LastFlushError = engine.Runtime.LastFlushError

        member _.GetAtMasked (key: byte array) (mask: bool array) (visible: uint64 option) =
            StorageEngine.getAtMasked key mask visible engine

        member _.ScanAtValues (startKey: byte array) (limit: int) (visible: uint64 option) (needsValues: bool) =
            StorageEngine.scanAtValues startKey limit visible needsValues engine

        member _.ScanAtMasked (startKey: byte array) (limit: int) (mask: bool array) (visible: uint64 option) =
            StorageEngine.scanAtMasked startKey limit mask visible engine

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
