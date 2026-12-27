// ===========================================================================
// Recovery — 起動時にMANIFEST・SSTable・WALからLSMの状態を復元する。
// 依存: FileMetaData / ManifestGC / ManifestOpen / Memtable / SstReader / Version / Wal
//
// 順序: MANIFESTを開く -> MANIFEST GC -> 孤児を検疫 -> 期限切れの孤児を回収
//       -> ReadInfoを復元 -> WALを再生 -> 不要なWALを回収 -> WAL状態を決める。
// `StorageEngine` はここが返す `RecoveredState` からengineを組み立てる。
// ===========================================================================

namespace RykDb.Core

/// 起動時の復旧結果。
type internal RecoveredState =
    {
        /// 有効なMANIFEST番号
        ManifestNumber: ManifestNumber
        /// 復旧したVersion（NextFileNumberはディスク上の最大番号+1へ進めたもの）
        Version: Version
        /// 次のWAL位置
        Wal: WalState
        /// 再生したmemtable
        Mem: Memtable
        /// 次に採番するSeqNo
        NextSeqNo: SeqNo
        /// 次に採番するtxnId
        NextTxnId: TxnId
    }

module internal Recovery =
    /// 起動時に残すWALの本数。
    [<Literal>]
    let private WalRetention = 3

    /// 起動時に残すMANIFESTの世代数。
    [<Literal>]
    let private ManifestRetention = 4

    /// 参照されていないSSTableを退避するディレクトリ名。
    [<Literal>]
    let QuarantineDirName = ".orphans"

    /// 孤児を検疫に保持する期間（日）。過ぎたらopen時に削除する。
    [<Literal>]
    let private OrphanRetentionDays = 7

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
        Set.union
            (Version.allFiles version |> List.map _.FileNumber |> Set.ofList)
            (ManifestGC.referencedFileNumbers dir)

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

    /// 検疫済みの孤児を保持期間後に削除する（失敗は無視するbest effort）。
    /// VACUUMからも呼べるように公開する。
    let collectExpiredOrphans (dir: string) = sweepOrphans dir

    /// SSTableのReadInfoを1つ埋める。
    let private hydrateFile (dir: string) (f: FileMetaData) =
        match f.ReadInfo with
        | Some _ -> ret f
        | None ->
            SstReader.openPartial (FileMetaData.path dir f.FileNumber)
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

    /// テスト用の復旧チェックポイントを通知する。
    let private checkpoint (hook: (string -> unit) option) (name: string) =
        match hook with
        | Some f -> f name
        | None -> ()

    /// すべてのWALをファイル番号順に再生し、各WALの最後の完全なフレームまで切り詰める。
    /// 古いWALは、新しいWALやSSTableの名前が失われたときの復旧元として残す。
    /// [diskMax] 以下のSeqNoは復旧済みVersionのSSTableに含まれているので適用しない
    /// （再適用するとmemtableが膨らみ、LIMITが不要なSSTableを開く原因になる）。
    [<TailCall>]
    let rec private replayWals
        (dir: string)
        (diskMax: SeqNo)
        (hook: (string -> unit) option)
        (mem: Memtable)
        (maxSeq: SeqNo)
        (maxTxn: TxnId)
        (replays: WalReplay list)
        =
        function
        | [] -> ret (mem, maxSeq, maxTxn, List.rev replays)
        | number :: rest ->
            match Wal.foldCommitted dir number (walFoldStep diskMax) (mem, maxSeq, 0UL) with
            | Ok((mem', maxSeq', fileMaxSeq), fileMaxTxn, goodSize) ->
                checkpoint hook (sprintf "wal-replay-read:%d" number)

                match Wal.truncateTo dir goodSize { FileNumber = number; Size = goodSize } with
                | Ok _ ->
                    checkpoint hook (sprintf "wal-replay-truncated:%d" number)

                    replayWals
                        dir
                        diskMax
                        hook
                        mem'
                        maxSeq'
                        (max maxTxn fileMaxTxn)
                        (replayRecordOf number goodSize fileMaxSeq :: replays)
                        rest
                | Error e -> err e
            | Error e -> err e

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
        (sync: IStorageSync)
        =
        match List.tryLast replays with
        | Some replay ->
            ret
                {
                    FileNumber = replay.FileNumber
                    Size = replay.GoodSize
                }
        | None -> Wal.createWithBackend dir (max version.NextFileNumber (diskMaxFile + 1L)) sync

    /// 復旧した部品から起動時の状態を組み立てる。
    let private recoveredStateOf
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

        {
            ManifestNumber = manifestNumber
            Version =
                { version with
                    NextFileNumber = max version.NextFileNumber (diskMaxFile + 1L)
                }
            Wal = walState
            Mem = mem
            NextSeqNo = nextSeqNo
            NextTxnId = nextTxnId
        }

    /// データベースを開くための状態を復旧する（新規なら作る）。
    /// 参照SSTableが欠けたVersionは、MANIFESTの履歴を遡って復旧する。
    /// 残っているWALはすべて再生する（古いWALの再適用はSeqNoで解決する）。
    /// [hook] はテスト用で、復旧の各チェックポイントで呼ばれる（Noneなら何もしない）。
    let recoverWithSyncWithHook (dir: string) (sync: IStorageSync) (hook: (string -> unit) option) =
        result {
            let! version, manifestNumber = ManifestOpen.openVerifiedWithSync dir sync
            checkpoint hook "manifest-open"
            ManifestGC.collectGarbageWithSync dir manifestNumber ManifestRetention sync
            checkpoint hook "manifest-gc"
            do! quarantineOrphans dir version
            checkpoint hook "orphan-quarantine"
            sweepOrphans dir
            checkpoint hook "orphan-sweep"
            let! version' = hydrateVersion dir version
            checkpoint hook "hydrate"
            let! diskMaxFile = maxFileNumberOnDisk dir
            let! walNumbers = walNumbersOnDisk dir
            checkpoint hook "wal-enumerated"
            let diskMax = maxSeqNoOnDisk version'

            let! mem, walMax, walMaxTxn, replays =
                replayWals dir diskMax hook Memtable.Empty 0UL 0UL<txnId> [] walNumbers

            collectObsoleteWals dir diskMax replays
            checkpoint hook "wal-collected"
            let! walState = walStateAfterReplay dir version' diskMaxFile replays sync
            checkpoint hook "wal-state-ready"
            checkpoint hook "before-final-sync"
            do! sync.SyncDirectory dir
            checkpoint hook "after-final-sync"
            return recoveredStateOf version' manifestNumber walState mem walMax diskMax diskMaxFile walMaxTxn
        }
