// ===========================================================================
// DropCleanup — DROP後のkeyspace後始末を再開するためのジャーナル。
// 依存: Catalog / Keyspace / RowStore
// ===========================================================================

namespace RykDb.Core

/// DROP後のkeyspace後始末を再開するためのジャーナル。
/// カタログ削除前にこれを書き、後始末が完了したら消す。
/// 起動時にカタログに存在しないkeyspaceだけを掃除する。
module internal DropCleanup =
    /// ジャーナルのファイル名。
    [<Literal>]
    let private FileName = ".drop-cleanup"

    /// 書き込み途中のファイルに付ける接尾辞。
    [<Literal>]
    let private TmpSuffix = ".tmp"

    /// ジャーナルのパス。
    let private path (root: string) = System.IO.Path.Combine(root, FileName)

    /// 未完了の後始末対象keyspaceを読む。
    let pending (root: string) =
        if System.String.IsNullOrEmpty root then
            ret []
        else
            protect (fun () ->
                let p = path root

                if not (System.IO.File.Exists p) then
                    []
                else
                    System.IO.File.ReadAllLines p
                    |> Array.filter (fun line -> line.Trim() <> "")
                    |> Array.map (fun line ->
                        System.Convert.FromBase64String line |> System.Text.Encoding.UTF8.GetString)
                    |> Array.toList)

    /// 後始末対象を書く（カタログ削除より前）。
    let private write (root: string) (spaces: string list) =
        if System.String.IsNullOrEmpty root then
            ret ()
        elif List.isEmpty spaces then
            ret ()
        else
            protect (fun () ->
                let p = path root
                let tmp = p + TmpSuffix

                let text =
                    spaces
                    |> List.map (fun space -> System.Convert.ToBase64String(System.Text.Encoding.UTF8.GetBytes space))
                    |> String.concat "\n"

                let data = System.Text.Encoding.UTF8.GetBytes(text + "\n")

                use fs =
                    new System.IO.FileStream(
                        tmp,
                        System.IO.FileMode.Create,
                        System.IO.FileAccess.Write,
                        System.IO.FileShare.None
                    )

                fs.Write(data, 0, data.Length)
                fs.Flush true
                fs.Close()
                System.IO.File.Move(tmp, p, true))

    /// 既存の未完了対象を残したまま、新しい後始末対象を追加する。
    let add (root: string) (spaces: string list) =
        pending root >>= fun existing -> write root (List.distinct (existing @ spaces))

    /// 後始末が完了したらジャーナルを消す。
    let private clear (root: string) =
        if System.String.IsNullOrEmpty root then
            ret ()
        else
            protect (fun () ->
                let p = path root
                let tmp = p + TmpSuffix

                if System.IO.File.Exists p then
                    System.IO.File.Delete p

                if System.IO.File.Exists tmp then
                    System.IO.File.Delete tmp)

    /// 完了した対象だけをジャーナルから外す（別の未完了のDROPを残す）。
    /// 空になったらジャーナル自体を消す。
    let remove (root: string) (spaces: string list) =
        if System.String.IsNullOrEmpty root || List.isEmpty spaces then
            ret ()
        else
            pending root
            >>= fun existing ->
                let drop = Set.ofList spaces
                let kept = existing |> List.filter (fun space -> not (Set.contains space drop))
                if List.isEmpty kept then clear root else write root kept

/// 中断したDROPのkeyspace後始末をopen時に再開する。
module internal DropCleanupRecovery =
    /// カタログに存在しないkeyspaceだけを対象にする。
    let private shouldClean (catalog: Catalog) (space: string) =
        match Keyspace.tryTableName space with
        | Some name -> Catalog.findTable name catalog |> Option.isNone
        | None ->
            match Keyspace.tryIndexName space with
            | Some name -> Catalog.findIndex name catalog |> Option.isNone
            | None -> false

    /// ジャーナルに残ったkeyspaceを順に掃除し、途中までの状態と未完了件数を返す。
    /// 失敗しても、そこまでに書いたtombstoneを含む状態を返す（SeqNoを巻き戻さない）。
    [<TailCall>]
    let rec private clear (current: RowStore * TransactionManager) =
        function
        | [] -> ret (current, 0)
        | space :: tail as remaining ->
            match RowStoreScan.clearKeyspaceChunks (snd current) space (fst current) with
            | Ok next -> clear next tail
            | Error _ -> ret (current, List.length remaining)

    /// 未完了の後始末を再開する（起動時に呼ぶ）。
    /// <remarks>
    /// 後始末の失敗でopenを止めない。
    /// 対象は既にカタログから消えたkeyspaceで、読めなくても他のデータは使える。
    /// 失敗したら失敗分だけジャーナルに残し、次のopenで再試行する。
    /// カタログに現れたkeyspace（CREATE INDEXのジャーナルの取り消し）と
    /// 完了したkeyspaceは、その場でジャーナルから外す。
    /// ジャーナル自体を読めないときだけErrorを返す（呼び出し側は無視してよい）。
    /// </remarks>
    let recover (store: RowStore) (mgr: TransactionManager) (catalog: Catalog) =
        DropCleanup.pending store.Root
        >>= fun spaces ->
            let targets = spaces |> List.filter (shouldClean catalog)
            let settled = spaces |> List.filter (fun space -> not (shouldClean catalog space))

            clear (store, mgr) targets
            >>= fun (ready, remaining) ->
                let processed = List.length targets - remaining
                let finished = settled @ (targets |> List.take processed)

                if not (List.isEmpty finished) then
                    DropCleanup.remove store.Root finished |> ignore

                ret ready
