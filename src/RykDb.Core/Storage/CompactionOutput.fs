// ===========================================================================
// CompactionOutput — compaction出力ファイルの採番・チャンク分割・書き出し。
// 依存: CompactionPolicy / FileMetaData / SstEntry
// ===========================================================================

namespace RykDb.Core

module internal CompactionOutput =
    /// 出力ファイル番号の供給方法。
    /// 同期compactionは決まった開始番号から純粋に進め、
    /// バックグラウンドcompactionはホストが持つallocatorから取得する。
    type FileNumberSupply =
        | Sequence of FileNumber
        | Allocator of (unit -> FileNumber)

    /// ファイル番号を採番して供給状態を進める。
    let takeFileNumber =
        function
        | Sequence current -> current, Sequence(current + 1L)
        | Allocator allocate as supply -> allocate (), supply

    /// compaction出力の書き出し設定。
    type WriteOptions =
        {
            Compression: BlockCompression
            Sync: IStorageSync
            Cache: BlockCache option
        }

    /// 書き出し設定を組み立てる。
    let writeOptionsOf (compression: BlockCompression) (sync: IStorageSync) (cache: BlockCache option) =
        {
            Compression = compression
            Sync = sync
            Cache = cache
        }

    /// 作成済みの出力ファイルを削除する。
    let deleteCompactOutputs (dir: string) (files: FileMetaData list) =
        FileMetaData.deleteObsolete dir files |> ignore

    /// 溜めたチャンクを1ファイルとして書き出す。
    let private flushChunk
        (dir: string)
        (options: CompactionOptions)
        (write: WriteOptions)
        (plan: CompactionPlan)
        (fileNumber: FileNumber)
        =
        function
        | [] -> ret None
        | chunk ->
            FileMetaData.writeSstableWithOptions
                dir
                fileNumber
                plan.OutputLevel
                options.BloomFalsePositiveRate
                (List.length chunk)
                write.Compression
                write.Sync
                write.Cache
                (List.rev chunk)
            |> Result.map Some

    /// 書き出したファイルを追加済みリストへ入れる。
    let private appendMeta (added: FileMetaData list) =
        function
        | Some m -> m :: added
        | None -> added

    /// 残す版の概算バイト数。
    let keptBytesOf = List.sumBy (SstEntry.approximateBytes >> int64)

    /// 残す版をチャンクの先頭へ積む。
    let prependKept (chunk: SstEntry list) (kept: SstEntry list) =
        List.fold (fun acc item -> item :: acc) chunk kept

    /// チャンクを切り替えるか。
    let shouldSplitChunkOf (options: CompactionOptions) (chunk: SstEntry list) (chunkBytes: int64) (keptBytes: int64) =
        not (List.isEmpty chunk)
        && chunkBytes + keptBytes > options.OutputFileTargetBytes

    /// チャンクを書き出して追加済みリストを更新する（失敗時は出力を削除）。
    let flushAndAdd
        (dir: string)
        (options: CompactionOptions)
        (write: WriteOptions)
        (plan: CompactionPlan)
        (fileNumber: FileNumber)
        (chunk: SstEntry list)
        (added: FileMetaData list)
        =
        match flushChunk dir options write plan fileNumber chunk with
        | Ok meta -> ret (appendMeta added meta)
        | Error e ->
            deleteCompactOutputs dir added
            err e
