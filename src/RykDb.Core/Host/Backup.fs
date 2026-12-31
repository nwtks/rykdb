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

/// オンラインバックアップとリストア。
/// バックアップはSSTableをコピーし、独立した単一スナップショットのMANIFESTとCURRENTを作る。
/// リストアは既存のターゲットを拒否し、一時ディレクトリで開いて全ブロックを検証してからrenameする。
module Backup =
    /// バックアップ先・リストア先の一時ディレクトリ名を作る。
    let private tempDirOf (target: string) =
        sprintf "%s.tmp-%s" target (System.Guid.NewGuid().ToString "N")

    /// 一時ディレクトリを作る。
    let private createTempDir (path: string) =
        protect (fun () -> System.IO.Directory.CreateDirectory path |> ignore)

    /// 一時ディレクトリを消す（失敗は無視）。
    let private deleteTemp (path: string) =
        protect (fun () ->
            if System.IO.Directory.Exists path then
                System.IO.Directory.Delete(path, true))
        |> ignore

    /// 一時ディレクトリを本来のターゲットへrenameする。
    let private renameIntoPlace (tmp: string) (target: string) (label: string) =
        protect (fun () -> System.IO.Directory.Move(tmp, target))
        |> Result.mapError (fun e ->
            { e with
                Message = sprintf "%sへのrenameに失敗しました: %s" label e.Message
            })

    /// ディレクトリやファイルが存在するか。
    let private exists (path: string) =
        System.IO.Directory.Exists path || System.IO.File.Exists path

    /// ファイルの内容をコピーしてフラッシュする。
    let private copyFileContents (src: string) (dst: string) =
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

    /// コピーしたSSTableのサイズと全ブロックを検証する。
    let private verifyCopiedSstable (dst: string) (expectedSize: int64) =
        result {
            let! actualSize = protect (fun () -> System.IO.FileInfo(dst).Length)

            if actualSize <> expectedSize then
                return! DbError.corruption "バックアップ: コピーしたSSTableのサイズが一致しません" |> err
            else
                let! info = SstReader.openPartial dst
                let! _ = SstReader.verifyBlocks info
                return actualSize
        }

    /// ファイルをコピーし、サイズと全ブロックを検証する。
    let private copySstable (src: string) (dst: string) (expectedSize: int64) =
        result {
            do! copyFileContents src dst
            return! verifyCopiedSstable dst expectedSize
        }

    /// SSTableを先頭から順にコピーし、件数とバイト数を返す。
    [<TailCall>]
    let rec private copyAllSstables
        (copied: int)
        (bytes: int64)
        (root: string)
        (tmp: string)
        (files: FileMetaData list)
        =
        match files with
        | [] -> ret (copied, bytes)
        | f :: rest ->
            match copySstable (FileMetaData.path root f.FileNumber) (FileMetaData.path tmp f.FileNumber) f.Size with
            | Ok size -> copyAllSstables (copied + 1) (bytes + size) root tmp rest
            | Error e -> err e

    /// 一時ディレクトリへVERSIONファイルを書く。
    let private writeVersionFile (tmp: string) =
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

    /// バックアップ内容を一時ディレクトリへ書き込み、コピー件数とバイト数を返す。
    let private populateBackup (root: string) (version: Version) (tmp: string) (sync: IStorageSync) =
        result {
            do! createTempDir tmp
            let files = Version.allFiles version
            let! copied, bytes = copyAllSstables 0 0L root tmp files
            let! _ = ManifestSnapshot.writeSnapshotDatabase tmp version sync
            do! writeVersionFile tmp
            do! sync.SyncDirectory tmp
            return copied, bytes
        }

    /// バックアップ結果をまとめる。
    let private backupReportOf (snapshotSeqNo: uint64) (copied: int) (bytes: int64) =
        {
            SnapshotSeqNo = snapshotSeqNo
            FilesCopied = copied
            BytesCopied = bytes
        }

    /// 一時ディレクトリへバックアップを書き込み、本来の位置へ配置して結果を返す。
    let private attemptBackup
        (root: string)
        (version: Version)
        (snapshotSeqNo: uint64)
        (tmp: string)
        (target: string)
        (sync: IStorageSync)
        =
        result {
            let! copied, bytes = populateBackup root version tmp sync
            do! renameIntoPlace tmp target "バックアップ先"
            return backupReportOf snapshotSeqNo copied bytes
        }

    /// 開いているホストの現在状態をバックアップする。
    /// 呼び出し側（DatabaseHost）がwriteGateとVersion pinを保持する。
    let internal backupHost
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

            match attemptBackup root version snapshotSeqNo tmp target sync with
            | Ok report -> ret report
            | Error e ->
                deleteTemp tmp
                err e

    /// バックアップ元のファイルを一時ディレクトリへコピーする。
    let private copyBackupFiles (backup: string) (tmp: string) =
        result {
            let! files = protect (fun () -> System.IO.Directory.GetFiles backup)

            return!
                files
                |> Array.fold
                    (fun acc src ->
                        result {
                            do! acc

                            return!
                                protect (fun () ->
                                    System.IO.File.Copy(
                                        src,
                                        System.IO.Path.Combine(tmp, System.IO.Path.GetFileName src),
                                        false
                                    ))
                        })
                    OkUnit
        }

    /// 一時ディレクトリを開いて全SSTableを検証し、閉じる。
    let private verifyRestoredStore (tmp: string) =
        result {
            let! store = RowStoreOpen.openStore tmp
            let verified = store.Engine.Verify()
            let closed = RowStoreOpen.close store

            match verified with
            | Ok _ -> return! closed
            | Error e -> return! err e
        }

    /// 一時ディレクトリへリストア内容を書き込み、検証してから本来の位置へ配置する。
    let private attemptRestore (backup: string) (tmp: string) (target: string) =
        result {
            do! createTempDir tmp
            do! copyBackupFiles backup tmp
            do! verifyRestoredStore tmp
            do! renameIntoPlace tmp target "リストア先"
            return ()
        }

    /// バックアップから新しいDBディレクトリへリストアする。
    /// ターゲットは存在してはならない。
    /// 一時ディレクトリで開いて全SSTableを検証してからrenameする。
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

            match attemptRestore backup tmp target with
            | Ok() -> OkUnit
            | Error e ->
                deleteTemp tmp
                err e
