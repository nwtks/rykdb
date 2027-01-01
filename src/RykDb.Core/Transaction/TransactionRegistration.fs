// ===========================================================================
// TransactionRegistration — snapshot登録とリースの生存管理。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// 同じDBを指すroot表記の揺れ（相対・絶対・末尾の /）を吸収する。
module internal RootKey =
    /// 正規化済みのroot（プロセス内で開いたDBの数だけ増える）。
    let private cache =
        System.Collections.Concurrent.ConcurrentDictionary<string, string> System.StringComparer.Ordinal

    /// rootを絶対パスへ正規化する（失敗すれば元の文字列）。
    let private normalizePath (root: string) =
        match protect (fun () -> System.IO.Path.GetFullPath root) with
        | Ok full -> System.IO.Path.TrimEndingDirectorySeparator full
        | Error _ -> root

    /// rootの表記揺れ（相対・絶対・末尾の /）を吸収する。
    /// 登録・解除のたびに`Path.GetFullPath`を呼ばないよう、結果を覚える。
    let normalize (root: string) =
        if System.String.IsNullOrEmpty root then
            ""
        else
            match cache.TryGetValue root with
            | true, key -> key
            | _ ->
                let key = normalizePath root
                cache.TryAdd(root, key) |> ignore
                key

/// snapshot登録の種別。
[<RequireQualifiedAccess>]
type internal ActiveRegistrationKind =
    /// BEGINからCOMMIT / ROLLBACKまで続く明示transaction。
    | Transaction
    /// 読み取り専用の明示transaction（`BEGIN READ ONLY`）。
    /// 書き込みもcommitもしないのでDDLを拒否しない。
    | ReadOnlyTransaction
    /// 文の実行中（読み取り・暗黙transaction）だけ存在する登録。
    | Statement

/// 進行中transactionのsnapshot登録1件。
type internal ActiveRegistration
    internal (root: string, kind: ActiveRegistrationKind, unregister: ActiveRegistration -> unit) =
    /// 生存しているリースのトークン。
    let handles = System.Collections.Concurrent.ConcurrentDictionary<obj, byte>()

    /// 正規化済みのroot。
    member _.Root = root

    /// 登録の種別（DDLの可否判定に使う）。
    member _.Kind = kind

    /// リースの生存を登録し、解除に使うトークンを返す。
    member _.Attach() =
        let token = obj ()
        handles.[token] <- 0uy
        token

    /// リースの解除。
    /// 戻り値は「これが最後の1本だった」かどうか。
    member _.Detach(token: obj) =
        handles.TryRemove token |> ignore
        handles.IsEmpty

    /// 登録を解除する（登録先のレジストリを保持している）。
    member this.Unregister() = unregister this

/// DBごとのactive transactionのsnapshotを集約する。
type internal SnapshotRegistry() =
    /// 正規化したroot -> (登録 -> snapshot)。
    /// 空になったbucketも残す（削除との競合で登録が消えるのを避ける。
    /// 数はプロセス内で開いたDBの数だけ）。
    let byRoot =
        System.Collections.Concurrent.ConcurrentDictionary<
            string,
            System.Collections.Concurrent.ConcurrentDictionary<ActiveRegistration, uint64>
         >
            System.StringComparer.Ordinal

    /// 正規化済みkeyのbucketを取る。
    let snapshotBucket (key: string) =
        byRoot.GetOrAdd(key, fun _ -> System.Collections.Concurrent.ConcurrentDictionary<ActiveRegistration, uint64>())

    /// 登録が指定された自身のものか。
    let isSelf
        (pair: System.Collections.Generic.KeyValuePair<ActiveRegistration, uint64>)
        (registration: ActiveRegistration option)
        =
        registration
        |> Option.exists (fun reg -> System.Object.ReferenceEquals(reg, pair.Key))

    /// 登録列から最古のsnapshotを求める（自身は除外）。
    let foldOldest
        (inner: System.Collections.Concurrent.ConcurrentDictionary<ActiveRegistration, uint64>)
        (registration: ActiveRegistration option)
        =
        inner
        |> Seq.fold
            (fun acc pair ->
                if isSelf pair registration then
                    acc
                else
                    match acc with
                    | Some current -> Some(min current pair.Value)
                    | None -> Some pair.Value)
            None

    /// snapshotを登録し、解除に使う登録を返す。
    member this.Register(root: string, snapshot: uint64, kind: ActiveRegistrationKind) =
        let key = RootKey.normalize root
        let registration = ActiveRegistration(key, kind, fun reg -> this.Unregister reg)
        (snapshotBucket key).[registration] <- snapshot
        registration

    /// 登録を解除する（commit成功・rollback・Close・最後の接続のGC）。
    /// 解除し忘れても「版を余分に残す」側にしか倒れない（安全側）。
    member _.Unregister(registration: ActiveRegistration) =
        match byRoot.TryGetValue registration.Root with
        | true, inner -> inner.TryRemove registration |> ignore
        | _ -> ()

    /// そのrootでactiveなsnapshotの最小値。
    /// registrationに自分の登録を渡すと、これからcommitするtransaction自身を除外できる。
    member _.OldestExcept(root: string, registration: ActiveRegistration option) =
        match RootKey.normalize root |> byRoot.TryGetValue with
        | true, inner -> foldOldest inner registration
        | _ -> None

    /// そのrootに明示transactionの登録が残っているか（DDLの可否判定）。
    /// registrationに自分の登録を渡すと除外できる。
    member _.TransactionExists(root: string, registration: ActiveRegistration option) =
        match RootKey.normalize root |> byRoot.TryGetValue with
        | true, inner ->
            inner
            |> Seq.exists (fun pair ->
                not (isSelf pair registration)
                && pair.Key.Kind = ActiveRegistrationKind.Transaction)
        | _ -> false

    /// そのrootの登録数（診断・テスト用）。
    member _.Count(root: string) =
        match RootKey.normalize root |> byRoot.TryGetValue with
        | true, inner -> inner.Count
        | _ -> 0

/// 進行中transactionの登録の生存に結び付いたリース。
type internal RegistrationLease(registration: ActiveRegistration, ?onAbandon: unit -> unit) =
    /// このリースの生存トークン。
    let token = registration.Attach()

    /// トークンを外し、最後の1本なら登録も解除する。
    let detachToken () =
        if registration.Detach token then
            registration.Unregister()
            true
        else
            false

    /// 登録そのもの（`ExecState.ActiveRegistration` へ渡す）。
    member _.Registration = registration

    /// このリースの登録を外す。
    /// 最後の1本ならregistryからも消える。
    /// 二重呼び出しは無害。
    member _.Release() = detachToken () |> ignore

    override _.Finalize() =
        protect (fun () ->
            if detachToken () then
                onAbandon |> Option.iter (fun signal -> signal ()))
        |> ignore
