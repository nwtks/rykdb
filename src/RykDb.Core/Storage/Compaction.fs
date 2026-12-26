// ===========================================================================
// Compaction — Leveled compactionのストリーミングパイプラインと実行入口。
// 依存: CompactionGC / CompactionOutput / CompactionPolicy / FileMetaData / SstEntry / SstMerge / SstScan
//
// L0はキー域が重なる複数ファイル、L1以降は「1ファイル = 1キー域」。
// 1回のcompaction: 入力選択 →
// 入力をブロック単位でストリーミングmerge（`SstMerge`）→
// gc（CompactionGC。同一キーはactive snapshotより新しい版と、そのsnapshotから見える最新1版を残し、それより古い版を捨てる）→
// 出力を次レベル（最下位L6では同じL6）に書き、MANIFESTに記録してから入力を削除する。
// 入力全体はメモリに載せない（ファイルごとの現在ブロック + 出力ファイル1本分だけ）。
// ===========================================================================

namespace RykDb.Core

/// compaction 1回の結果。
type internal CompactionResult =
    {
        /// 新しく作ったファイル
        Added: FileMetaData list
        /// 入力として使った（= もう不要になった）ファイル
        Removed: FileMetaData list
        /// GCで捨てたエントリ数
        DroppedVersions: int
        /// GCで捨てたtombstone数
        DroppedTombstones: int
    }

module internal Compaction =
    /// 何も追加・削除しなかったときのcompaction結果。
    let EmptyResult: CompactionResult =
        {
            Added = []
            Removed = []
            DroppedVersions = 0
            DroppedTombstones = 0
        }

    /// 何も追加・削除しなかったときの内部パイプライン結果。
    let private EmptyCompactResult =
        EmptyResult,
        { FileMetaData.Zero with
            FileNumber = -1L
        }

    /// compactionの結果レコードを組み立てる。
    let private finish
        (plan: CompactionPlan)
        (allInputs: FileMetaData list)
        (added: FileMetaData list)
        (droppedVersions: int)
        (droppedTombstones: int)
        =
        {
            Added = List.rev added
            Removed = allInputs
            DroppedVersions = droppedVersions
            DroppedTombstones = droppedTombstones
        },
        { FileMetaData.Zero with
            Level = plan.OutputLevel
        }

    /// 作成済み出力を捨てて空結果を返す。
    let private abortPump (dir: string) (added: FileMetaData list) =
        CompactionOutput.deleteCompactOutputs dir added
        ret EmptyCompactResult

    /// グループを出力ファイルへ書き出す（末尾再帰）。
    [<TailCall>]
    let rec private pump
        (dir: string)
        (options: CompactionOptions)
        (write: CompactionOutput.WriteOptions)
        (plan: CompactionPlan)
        (activeSnapshot: uint64)
        (supply: CompactionOutput.FileNumberSupply)
        (shouldStop: unit -> bool)
        (allInputs: FileMetaData list)
        (dropTombstones: bool)
        (merge: SstMerge)
        (chunk: SstEntry list)
        (chunkBytes: int64)
        (added: FileMetaData list)
        (droppedVersions: int)
        (droppedTombstones: int)
        =
        if shouldStop () then
            abortPump dir added
        else
            match CompactionGC.nextGroup activeSnapshot shouldStop dropTombstones merge with
            | Ok CompactionGC.NextGroupStopped -> abortPump dir added
            | Ok CompactionGC.NextGroupDone ->
                let fileNumber, _ = CompactionOutput.takeFileNumber supply

                match CompactionOutput.flushAndAdd dir options write plan fileNumber chunk added with
                | Ok added' -> ret (finish plan allInputs added' droppedVersions droppedTombstones)
                | Error e -> err e
            | Ok(CompactionGC.NextGroup(kept, dropped, tombstones, rest)) ->
                let keptBytes = CompactionOutput.keptBytesOf kept
                let chunk' = CompactionOutput.prependKept chunk kept

                if CompactionOutput.shouldSplitChunkOf options chunk chunkBytes keptBytes then
                    let fileNumber, supply = CompactionOutput.takeFileNumber supply

                    match CompactionOutput.flushAndAdd dir options write plan fileNumber chunk added with
                    | Ok added' ->
                        pump
                            dir
                            options
                            write
                            plan
                            activeSnapshot
                            supply
                            shouldStop
                            allInputs
                            dropTombstones
                            rest
                            (List.rev kept)
                            keptBytes
                            added'
                            (droppedVersions + dropped)
                            (droppedTombstones + tombstones)
                    | Error e -> err e
                else
                    pump
                        dir
                        options
                        write
                        plan
                        activeSnapshot
                        supply
                        shouldStop
                        allInputs
                        dropTombstones
                        rest
                        chunk'
                        (chunkBytes + keptBytes)
                        added
                        (droppedVersions + dropped)
                        (droppedTombstones + tombstones)
            | Error e ->
                CompactionOutput.deleteCompactOutputs dir added
                err e

    /// 出力を書き切ってmergeを解放する。
    let private runPump
        (dir: string)
        (options: CompactionOptions)
        (write: CompactionOutput.WriteOptions)
        (plan: CompactionPlan)
        (activeSnapshot: uint64)
        (supply: CompactionOutput.FileNumberSupply)
        (shouldStop: unit -> bool)
        (allInputs: FileMetaData list)
        (merge: SstMerge)
        =
        let dropTombstones = plan.OutputLevel >= options.DropTombstonesBelowLevel

        try
            pump dir options write plan activeSnapshot supply shouldStop allInputs dropTombstones merge [] 0L [] 0 0
        finally
            SstMerge.dispose merge

    /// 開いた走査をすべて閉じる。
    let private disposeScans = List.iter SstScan.dispose

    /// 走査リストを配列へ戻す。
    let private scansToArray = List.rev >> List.toArray

    /// 入力ファイルを走査として開く（停止要求時は閉じてNone）。
    [<TailCall>]
    let rec private openInputs
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (shouldStop: unit -> bool)
        (scans: SstScan list)
        (files: FileMetaData list)
        =
        if shouldStop () then
            disposeScans scans
            ret None
        else
            match files with
            | [] -> ret (Some(scansToArray scans))
            | f :: rest ->
                match openScan f with
                | Ok scan -> openInputs openScan shouldStop (scan :: scans) rest
                | Error e ->
                    disposeScans scans
                    err e

    /// 開いた走査からマージを組み立てる（失敗時は全走査を閉じる）。
    let private openMerge (scans: SstScan array) =
        match SstMerge.ofScans scans with
        | Ok merge -> ret merge
        | Error e ->
            scans |> Array.iter SstScan.dispose
            err e

    /// 開いた走査からマージを作って出力を書き切る。
    let private runOpenedScans
        (dir: string)
        (options: CompactionOptions)
        (write: CompactionOutput.WriteOptions)
        (plan: CompactionPlan)
        (activeSnapshot: uint64)
        (supply: CompactionOutput.FileNumberSupply)
        (shouldStop: unit -> bool)
        (allInputs: FileMetaData list)
        =
        function
        | Some scans ->
            result {
                let! merge = openMerge scans
                return! runPump dir options write plan activeSnapshot supply shouldStop allInputs merge
            }
        | None -> ret EmptyCompactResult

    /// 選択したレベルのcompactionを実行する。
    let private compactPlan
        (dir: string)
        (version: Version)
        (options: CompactionOptions)
        (write: CompactionOutput.WriteOptions)
        (plan: CompactionPlan)
        (activeSnapshot: uint64)
        (supply: CompactionOutput.FileNumberSupply)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (shouldStop: unit -> bool)
        =
        result {
            let! inputs, nextFiles =
                CompactionPolicy.selectInputs version plan.Level options.MaxInputFiles

            let! opened = openInputs openScan shouldStop [] (inputs @ nextFiles)
            return! runOpenedScans dir options write plan activeSnapshot supply shouldStop (inputs @ nextFiles) opened
        }

    /// 1回のLeveled compactionを行う（ストリーミング）。
    /// <remarks>
    /// 入力は全読みしない。各ファイルを `SstScan` で開き、`SstMerge` で1件ずつマージしながら
    /// キー単位でGCし、出力ファイル1本分（`OutputFileTargetBytes` 相当）だけをメモリに持つ。
    /// 出力ファイルはキーの切れ目で切り替えるので、1つのキーの版が複数ファイルに跨らない。
    /// `openScan` はファイルの先頭から読むスキャンを返す（部分読みリーダーを使えばブロック単位で読む）。
    /// MANIFESTの更新と実ファイルの削除は呼び出し側が行う。
    /// </remarks>
    let private runCompact
        (dir: string)
        (version: Version)
        (options: CompactionOptions)
        (write: CompactionOutput.WriteOptions)
        (activeSnapshot: uint64)
        (supply: CompactionOutput.FileNumberSupply)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (shouldStop: unit -> bool)
        =
        match CompactionPolicy.pickCompaction options version with
        | Some plan -> compactPlan dir version options write plan activeSnapshot supply openScan shouldStop
        | None -> ret EmptyCompactResult

    /// 選んだ入力をストリーミングでcompactionする（ジョブ実行用）。
    /// 入力を開いてマージ・GC・書き出しを1回分実行する。
    let runJobInputs
        (dir: string)
        (options: CompactionOptions)
        (activeSnapshot: uint64)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (allocateFileNumber: unit -> FileNumber)
        (shouldStop: unit -> bool)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        (plan: CompactionPlan)
        (inputs: FileMetaData list)
        =
        let write = CompactionOutput.writeOptionsOf compression sync cache

        result {
            let! opened = openInputs openScan shouldStop [] inputs

            let! compacted, _ =
                runOpenedScans
                    dir
                    options
                    write
                    plan
                    activeSnapshot
                    (CompactionOutput.Allocator allocateFileNumber)
                    shouldStop
                    inputs
                    opened

            return compacted
        }

    /// バックグラウンドcompaction（書き出し設定を指定する）。
    /// ファイル番号は [allocateFileNumber] から取得する。
    /// `shouldStop` がtrueを返したら、作成済みの出力を削除し、
    /// 入力の走査を閉じて空の結果を返す（MANIFESTには何も書かない）。
    let compactWithConfig
        (dir: string)
        (version: Version)
        (options: CompactionOptions)
        (activeSnapshot: uint64)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (allocateFileNumber: unit -> FileNumber)
        (shouldStop: unit -> bool)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        =
        let write = CompactionOutput.writeOptionsOf compression sync cache

        runCompact
            dir
            version
            options
            write
            activeSnapshot
            (CompactionOutput.Allocator allocateFileNumber)
            openScan
            shouldStop
        |> Result.map fst

    /// 同期compaction（書き出し設定を指定する）。
    /// ファイル番号は [nextFileNumber] から1ずつ採番する。
    let internal compactSyncWithConfig
        (dir: string)
        (version: Version)
        (options: CompactionOptions)
        (activeSnapshot: uint64)
        (nextFileNumber: FileNumber)
        (openScan: FileMetaData -> Result<SstScan, DbError>)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        =
        let write = CompactionOutput.writeOptionsOf compression sync cache

        runCompact
            dir
            version
            options
            write
            activeSnapshot
            (CompactionOutput.Sequence nextFileNumber)
            openScan
            (fun () -> false)
        |> Result.map fst
