// ===========================================================================
// StorageSync — ファイル・ディレクトリ同期の抽象化。
// 依存: DbError
// ===========================================================================

namespace RykDb.Core

/// ファイルとディレクトリの同期バックエンド。
/// 既定（ProcessCrash）はBCLのファイルfsyncだけを行い、ディレクトリ同期はしない。
type IStorageSync =
    /// ファイル内容を安定媒体へ書き出す（fsync / F_FULLFSYNC）。
    abstract SyncFile: path: string -> Result<unit, DbError>
    /// ディレクトリエントリを永続化する（未対応ならエラー）。
    abstract SyncDirectory: path: string -> Result<unit, DbError>
    /// ディレクトリ同期をサポートするか（電源断保証に必要）。
    abstract SupportsDirectorySync: bool

/// 既定のBCL同期バックエンド（ディレクトリ同期はしない）。
type BclStorageSync private () =
    static let instance = BclStorageSync()

    static member internal Instance = instance

    interface IStorageSync with
        member _.SyncFile path =
            protect (fun () ->
                use fs =
                    new System.IO.FileStream(
                        path,
                        System.IO.FileMode.Open,
                        System.IO.FileAccess.ReadWrite,
                        System.IO.FileShare.ReadWrite
                    )

                fs.Flush true)

        member _.SyncDirectory _ = ret ()
        member _.SupportsDirectorySync = false

/// CRASH CONSISTENCY: NativeOsのP/Invokeはこのオプトイン実装だけに閉じ込める。
module private NativeOs =
    [<System.Runtime.InteropServices.DllImport("libc", EntryPoint = "open", SetLastError = true)>]
    extern int unixOpen(string path, int flags)

    [<System.Runtime.InteropServices.DllImport("libc", EntryPoint = "close", SetLastError = true)>]
    extern int close(int fd)

    [<System.Runtime.InteropServices.DllImport("libc", EntryPoint = "fsync", SetLastError = true)>]
    extern int fsync(int fd)

    [<System.Runtime.InteropServices.DllImport("libc", EntryPoint = "fcntl", SetLastError = true)>]
    extern int fcntl(int fd, int cmd, int arg)

    [<System.Runtime.InteropServices.DllImport("kernel32.dll",
                                               CharSet = System.Runtime.InteropServices.CharSet.Unicode,
                                               SetLastError = true)>]
    extern System.IntPtr CreateFileW(
        string lpFileName,
        uint dwDesiredAccess,
        uint dwShareMode,
        System.IntPtr lpSecurityAttributes,
        uint dwCreationDisposition,
        uint dwFlagsAndAttributes,
        System.IntPtr hTemplateFile
    )

    [<System.Runtime.InteropServices.DllImport("kernel32.dll", SetLastError = true)>]
    extern bool FlushFileBuffers(System.IntPtr hFile)

    [<System.Runtime.InteropServices.DllImport("kernel32.dll", SetLastError = true)>]
    extern bool CloseHandle(System.IntPtr hObject)

    /// Win32の最後のエラーからIoErrorを作る。
    let lastError (path: string) (operation: string) =
        let code = System.Runtime.InteropServices.Marshal.GetLastWin32Error()
        DbError.create ErrorKind.IoError (sprintf "%s: %s (error %d)" operation path code)

/// OSのネイティブAPIでファイルとディレクトリを同期するオプトイン実装。
/// Linux: fsync(dir)、macOS: F_FULLFSYNC(file) + fsync(dir)、Windows: FlushFileBuffers。
/// 既定では使わない。`SessionOptions.DurabilityProfile.PowerLoss` に渡して使う。
type NativeStorageSync() =
    interface IStorageSync with
        member _.SyncFile path =
            if
                System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform
                    System.Runtime.InteropServices.OSPlatform.OSX
            then
                let fd = NativeOs.unixOpen (path, 0)

                if fd < 0 then
                    err (NativeOs.lastError path "open")
                else
                    let result = NativeOs.fcntl (fd, 51, 0)
                    NativeOs.close fd |> ignore

                    if result < 0 then
                        err (NativeOs.lastError path "fcntl(F_FULLFSYNC)")
                    else
                        ret ()

            else
                (BclStorageSync.Instance :> IStorageSync).SyncFile path

        member _.SyncDirectory path =
            if
                System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform
                    System.Runtime.InteropServices.OSPlatform.Windows
            then
                let handle =
                    NativeOs.CreateFileW(
                        path,
                        0x80000000u ||| 0x40000000u,
                        1u ||| 2u ||| 4u,
                        System.IntPtr.Zero,
                        3u,
                        0x02000000u,
                        System.IntPtr.Zero
                    )

                if handle.ToInt64() = -1L then
                    err (NativeOs.lastError path "CreateFileW")
                else
                    let flushed = NativeOs.FlushFileBuffers handle
                    NativeOs.CloseHandle handle |> ignore

                    if not flushed then
                        err (NativeOs.lastError path "FlushFileBuffers")
                    else
                        ret ()
            elif
                System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform
                    System.Runtime.InteropServices.OSPlatform.Linux
                || System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform
                    System.Runtime.InteropServices.OSPlatform.OSX
            then
                let fd = NativeOs.unixOpen (path, 0)

                if fd < 0 then
                    err (NativeOs.lastError path "open")
                else
                    let result = NativeOs.fsync fd
                    let closeResult = NativeOs.close fd

                    if result <> 0 then
                        err (NativeOs.lastError path "fsync")
                    elif closeResult <> 0 then
                        err (NativeOs.lastError path "close")
                    else
                        ret ()
            else
                err (DbError.create ErrorKind.IoError "NativeStorageSync: 未対応のOSです")

        member _.SupportsDirectorySync =
            System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform
                System.Runtime.InteropServices.OSPlatform.Linux
            || System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform
                System.Runtime.InteropServices.OSPlatform.OSX
            || System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform
                System.Runtime.InteropServices.OSPlatform.Windows

/// クラッシュ時の永続化保証レベル。
[<RequireQualifiedAccess>]
type DurabilityProfile =
    /// BCLだけを使う（ファイルfsync + プロセス間の可視性。ディレクトリ同期なし）。
    | ProcessCrash
    /// 指定した同期バックエンドでファイルとディレクトリを同期する。
    | PowerLoss of sync: IStorageSync

module internal DurabilityProfile =
    /// プロファイルから同期バックエンドを取り出す。
    let syncOf =
        function
        | DurabilityProfile.ProcessCrash -> BclStorageSync.Instance :> IStorageSync
        | DurabilityProfile.PowerLoss sync -> sync
