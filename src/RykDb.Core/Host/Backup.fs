// ===========================================================================
// Backup — DBスナップショットのバックアップと検証。
// 依存: DbError / Engine / FileMetaData / IoBuffer / ManifestSnapshot / ProcessLock / RowStore / SstReader / Version
// ===========================================================================

namespace RykDb.Core

/// バックアップの結果。
type BackupReport =
    {
        /// バックアップに含めた確定状態の最後のcommitのSeqNo。
        SnapshotSeqNo: uint64
        /// コピーしたSSTableファイル数。
        FilesCopied: int
        /// コピーしたSSTableの合計バイト数。
        BytesCopied: int64
    }

/// オンラインバックアップとリストア（v1）。
/// バックアップはSSTableをコピーし、独立した単一スナップショットのMANIFESTとCURRENTを作る。
/// リストアは既存のターゲットを拒否し、一時ディレクトリで開いて全ブロックを検証してからrenameする。
module Backup =
    /// バックアップ先・リストア先の一時ディレクトリ名を作る。
    let private tempDirOf (target: string) =
        sprintf "%s.tmp-%s" target (System.Guid.NewGuid().ToString "N")

    /// 一時ディレクトリを消す（失敗は無視）。
    let private deleteTemp (path: string) =
        protect (fun () ->
            if System.IO.Directory.Exists path then
                System.IO.Directory.Delete(path, true))
        |> ignore

    /// ディレクトリやファイルが存在するか。
    let private exists (path: string) =
        System.IO.Directory.Exists path || System.IO.File.Exists path

    /// ファイルをコピーし、サイズと全ブロックを検証する。
    let private copySstable (src: string) (dst: string) (expectedSize: int64) =
        protect (fun () ->
            use input =
                new System.IO.FileStream(
                    src,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.Read,
                    System.IO.FileShare.Read,
                    IoBuffer.Bytes
                )

            use output =
                new System.IO.FileStream(
                    dst,
                    System.IO.FileMode.CreateNew,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.None,
                    IoBuffer.Bytes
                )

            input.CopyTo(output, IoBuffer.Bytes)
            output.Flush true)
        >>= fun () ->
            let actualSize = protect (fun () -> System.IO.FileInfo(dst).Length)

            actualSize
            >>= fun actualSize ->
                if actualSize <> expectedSize then
                    DbError.corruption "バックアップ: コピーしたSSTableのサイズが一致しません" |> err
                else
                    SstReader.openPartial dst
                    >>= fun info -> SstReader.verifyBlocks info |> Result.map (fun _ -> actualSize)

    /// SSTableを先頭から順にコピーし、件数とバイト数を返す。
    [<TailCall>]
    let rec private copyAllSstables
        (root: string)
        (tmp: string)
        (files: FileMetaData list)
        (copied: int)
        (bytes: int64)
        =
        match files with
        | [] -> ret (copied, bytes)
        | f :: rest ->
            match copySstable (FileMetaData.path root f.FileNumber) (FileMetaData.path tmp f.FileNumber) f.Size with
            | Error e -> err e
            | Ok size -> copyAllSstables root tmp rest (copied + 1) (bytes + size)

    /// バックアップディレクトリを組み立てる。
    let private copyBackup
        (root: string)
        (version: Version)
        (snapshotSeqNo: uint64)
        (targetDir: string)
        (sync: IStorageSync)
        =
        let target = System.IO.Path.GetFullPath targetDir

        if exists target then
            sprintf "バックアップ先が既に存在します: %s" target |> DbError.create ErrorKind.IoError |> err
        else
            let tmp = tempDirOf target

            let attempt =
                result {
                    do! protect (fun () -> System.IO.Directory.CreateDirectory tmp |> ignore)
                    let files = Version.allFiles version

                    let! copied, bytes = copyAllSstables root tmp files 0 0L
                    let! _ = ManifestSnapshot.writeSnapshotDatabase tmp version sync
                    ()

                    do!
                        protect (fun () ->
                            let path = System.IO.Path.Combine(tmp, ProcessLock.FormatFileName)
                            let data = System.Text.Encoding.UTF8.GetBytes(RowStoreOpen.FormatVersion + "\n")

                            use fs =
                                new System.IO.FileStream(
                                    path,
                                    System.IO.FileMode.Create,
                                    System.IO.FileAccess.Write,
                                    System.IO.FileShare.None
                                )

                            fs.Write(data, 0, data.Length)
                            fs.Flush true)

                    do! sync.SyncDirectory tmp

                    do!
                        protect (fun () -> System.IO.Directory.Move(tmp, target))
                        |> Result.mapError (fun e ->
                            { e with
                                Message = sprintf "バックアップ先へのrenameに失敗しました: %s" e.Message
                            })

                    return
                        {
                            SnapshotSeqNo = snapshotSeqNo
                            FilesCopied = copied
                            BytesCopied = bytes
                        }
                }

            match attempt with
            | Ok report -> ret report
            | Error e ->
                deleteTemp tmp
                err e

    /// 開いているホストの現在状態をバックアップする。
    /// 呼び出し側（DatabaseHost）がwriteGateとVersion pinを保持する。
    let internal backupHost
        (root: string)
        (version: Version)
        (snapshotSeqNo: uint64)
        (targetDir: string)
        (sync: IStorageSync)
        =
        copyBackup root version snapshotSeqNo targetDir sync

    /// バックアップから新しいDBディレクトリへリストアする。
    /// ターゲットは存在してはならない。一時ディレクトリで開いて全SSTableを検証してからrenameする。
    let restoreFrom (backupDir: string) (targetDir: string) =
        let backup = System.IO.Path.GetFullPath backupDir
        let target = System.IO.Path.GetFullPath targetDir

        if exists target then
            sprintf "リストア先が既に存在します: %s" target |> DbError.create ErrorKind.IoError |> err
        elif not (System.IO.Directory.Exists backup) then
            sprintf "バックアップディレクトリが見つかりません: %s" backup
            |> DbError.create ErrorKind.NotFound
            |> err
        elif not (System.IO.File.Exists(System.IO.Path.Combine(backup, ProcessLock.FormatFileName))) then
            sprintf "バックアップに%sがありません: %s" ProcessLock.FormatFileName backup
            |> DbError.corruption
            |> err
        else
            let tmp = tempDirOf target

            let attempt =
                result {
                    do! protect (fun () -> System.IO.Directory.CreateDirectory tmp |> ignore)
                    let! files = protect (fun () -> System.IO.Directory.GetFiles backup)

                    do!
                        files
                        |> Array.fold
                            (fun acc src ->
                                acc
                                >>= fun () ->
                                    protect (fun () ->
                                        System.IO.File.Copy(
                                            src,
                                            System.IO.Path.Combine(tmp, System.IO.Path.GetFileName src),
                                            false
                                        )))
                            (ret ())

                    let! store = RowStoreOpen.openStore tmp
                    let verified = store.Engine.Verify()
                    let closed = RowStoreOpen.close store

                    match verified with
                    | Error e -> return! err e
                    | Ok _ ->
                        do! closed

                        do!
                            protect (fun () -> System.IO.Directory.Move(tmp, target))
                            |> Result.mapError (fun e ->
                                { e with
                                    Message = sprintf "リストア先へのrenameに失敗しました: %s" e.Message
                                })

                        return ()
                }

            match attempt with
            | Ok() -> ret ()
            | Error e ->
                deleteTemp tmp
                err e
