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
/// <remarks>
/// GCの境界（`OldestExcept`）にはすべての登録を使う。
/// 一方、DDLの実行可否は文を跨いで残る書き込み可能な明示transactionだけで判定する（`TransactionExists`）。
/// 読み取り専用transactionは書き込まないのでDDLを拒否しない（長いレポートがDDLを止めない）。
/// 文の実行中の登録は `RootRuntime` の共有ロックを保持しているので、
/// DDLの排他（書き込みロック）はその完了を待てる。
/// </remarks>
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
/// <remarks>
/// 1つの登録に対して、それを参照するリース（`RegistrationLease`）が複数存在しうる。
/// リースが1つでも残っていればtransactionは利用中なので、そのsnapshotの登録を維持する。
/// リースごとに生存トークンを付け、最後のトークンがGCで回収されたときに登録を解除する。
/// 登録を解除しないと、使われていないsnapshotが残り、同じrootのDDLが `ConflictError` で拒否され続ける。
/// トークンは `obj()` の参照等価。
/// </remarks>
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
/// <remarks>
/// GCの境界は「最古のactive snapshot」なので、
/// 同じrootに複数のstore / 接続があり、その1つで長いtransactionを走らせている場合も、
/// そのsnapshotを考慮しないとcompactionがまだ必要な版を捨ててしまう
/// （`TransactionManager` は接続側の状態だけでは分からない）。
/// 複数プロセスからの同時アクセスは非対応なので、DBごとの表で十分。
/// 永続化もしない（再オープン後のtransactionは存在しない）。
/// </remarks>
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
        match registration with
        | Some reg -> System.Object.ReferenceEquals(reg, pair.Key)
        | None -> false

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
    /// <remarks>
    /// bucketを削除しないのでgateは不要である（登録・解除はConcurrentDictionaryで競合しない）。
    /// 列挙中に見落とした登録は自分より新しいsnapshotなので、GC境界は古い側（安全側）に倒れる。
    /// </remarks>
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
        let key = RootKey.normalize root

        match byRoot.TryGetValue key with
        | true, inner -> foldOldest inner registration
        | _ -> None

    /// そのrootに明示transactionの登録が残っているか（DDLの可否判定）。
    /// registrationに自分の登録を渡すと除外できる。
    /// <remarks>
    /// GC境界の `OldestExcept` と違い、文の実行中だけの登録（読み取り・暗黙transaction）と
    /// 読み取り専用transaction（`ReadOnlyTransaction`）は数えない。
    /// それらは書き込まないか `RootRuntime` の共有ロックを保持しているので、
    /// DDLが完了を待つか、読み取りはDDLと交差しない。
    /// 文を跨いで残る書き込み可能な明示transactionだけは待つと止まるため、拒否する対象にする。
    /// </remarks>
    member _.TransactionExists(root: string, registration: ActiveRegistration option) =
        let key = RootKey.normalize root

        match byRoot.TryGetValue key with
        | true, inner ->
            inner
            |> Seq.exists (fun pair ->
                not (isSelf pair registration)
                && pair.Key.Kind = ActiveRegistrationKind.Transaction)
        | _ -> false

    /// そのrootの登録数（診断・テスト用）。
    member _.Count(root: string) =
        let key = RootKey.normalize root

        match byRoot.TryGetValue key with
        | true, inner -> inner.Count
        | _ -> 0

/// 進行中transactionの登録の生存に結び付いたリース。
/// <remarks>
/// `TxnState.Lease` が持ち、接続（`Session`）がCloseされずに捨てられても、
/// GCされた時点で（その登録のリースが最後の1本なら）登録を外す。
/// finalizerが走るのは「その接続がもう使えない」状態なので、
/// まだcommitできるtransactionを誤って解放することはない。
/// 明示的に終わらせた場合は登録が先に外れているので何もしない（解除は冪等）。
/// 未解放のままGCされた場合は、二度とcommitできないtransactionが
/// `TransactionManager.Active` に残るため、`onAbandon` で通知する。
/// 通知側（`DatabaseHost`）はロックを取らずにキューへ積み、次の書き込みで回収する。
/// </remarks>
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
