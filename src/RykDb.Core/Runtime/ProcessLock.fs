// ===========================================================================
// ProcessLock — 同一DBの二重オープンを防ぐプロセスロック。
// 依存: DbError / RootKey
// ===========================================================================

namespace RykDb.Core

/// 同じDBを二重に開かないようにする（`.rykdb.format`）。
/// <remarks>
/// 別プロセスの同時オープンはWAL / MANIFESTを壊すので `FileShare.None` で拒否する。
/// 排他のための専用ファイルは作らず、レイアウトのformatマーカーを開いたままロックを兼ねる。
/// 同じプロセスでも既に開いているrootは二度開けない。
/// `Session.OpenWith` のたびに別の `RowStore`（別memtable / WALビュー）ができ、
/// 一方のcommitが他方から見えない（古い行を読んでしまう）ため。
/// クラッシュ再現テストだけは `takeOver = true` で意図的に二重オープンする。
/// 最後のハンドルをCloseするとファイルロックも解放される。
/// </remarks>
module internal ProcessLock =
    /// rootに置くformatマーカー名。
    /// 開いたまま保持して、レイアウト検証とプロセス間ロックを兼ねる。
    let FormatFileName = ".rykdb.format"

    /// 台帳の更新だけを直列化する（ロック自体はrootごとに1本）。
    let private Gate = new System.Threading.SemaphoreSlim(1, 1)

    /// 正規化したroot -> (トークン -> プロセス内で共有するFileStream)。
    let private Held =
        System.Collections.Concurrent.ConcurrentDictionary<
            string,
            System.Collections.Concurrent.ConcurrentDictionary<obj, System.IO.FileStream>
         >
            System.StringComparer.Ordinal

    /// ロックを取り、解除に使うトークンと、開いたままのformatファイルを返す。
    /// - 別プロセスが開いている → `IoError`
    /// - 同じプロセスが既に開いている → `takeOver` でなければ `IoError`
    let acquire (root: string) (takeOver: bool) =
        Gate.Wait()

        try
            let key = RootKey.normalize root

            let bucket =
                Held.GetOrAdd(
                    key,
                    fun _ -> System.Collections.Concurrent.ConcurrentDictionary<obj, System.IO.FileStream>()
                )

            let token = obj ()

            match bucket |> Seq.tryHead with
            | Some existing when takeOver ->
                bucket.[token] <- existing.Value
                ret (token, existing.Value)
            | Some _ ->
                sprintf "データベース%sは同じプロセスで既に開かれています。Closeしてから開き直してください" key
                |> DbError.create ErrorKind.IoError
                |> err
            | None ->
                let path = System.IO.Path.Combine(key, FormatFileName)

                match
                    protect (fun () ->
                        new System.IO.FileStream(
                            path,
                            System.IO.FileMode.OpenOrCreate,
                            System.IO.FileAccess.ReadWrite,
                            System.IO.FileShare.None
                        ))
                with
                | Ok stream ->
                    bucket.[token] <- stream
                    ret (token, stream)
                | Error _ ->
                    sprintf "データベース%sは別のプロセスが開いています（%s）" key FormatFileName
                    |> DbError.create ErrorKind.IoError
                    |> err
        finally
            Gate.Release() |> ignore

    /// ロックを解除する（二重解除は無害）。
    /// 同じrootを開いている他トークンが残っていればロックは保持したまま。
    let release (root: string) (token: obj) =
        Gate.Wait()

        try
            let key = RootKey.normalize root

            match Held.TryGetValue key with
            | true, bucket ->
                match bucket.TryRemove token with
                | true, stream ->
                    if bucket.IsEmpty then
                        Held.TryRemove key |> ignore
                        protect (fun () -> stream.Dispose()) |> ignore
                | _ -> ()
            | _ -> ()
        finally
            Gate.Release() |> ignore

/// プロセスロックを保持する1本分の寿命。
/// <remarks>
/// ロックの解放は `ForceRelease` だけ（`RowStoreOpen.close` とエラー経路が呼ぶ）。
/// 二重解放は `ProcessLock.release` の台帳で無害になる。
/// DBを開閉する所有者は `DatabaseHost` 1つなので、接続ごとの所有者トークンは持たない。
/// </remarks>
type internal ProcessLockLease internal (root: string, token: obj) =
    /// 強制的にロックを解放する（RowStoreを直接閉じるテスト・エラー経路用）。
    member _.ForceRelease() = ProcessLock.release root token
