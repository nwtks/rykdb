// ===========================================================================
// Transaction — 接続ローカルのtransaction（snapshot・バッファ・予約・savepoint）。
//
// 1. 採番: コミット済みの論理時計を1つに並ばせる（「DBの時刻」）
// 2. 可視性: snapshot = SeqNo <= Sの書き込みだけ見える。
//    StorageEngine.getAtMasked / scanAtWithがSeqNoで絞るので実装はフィルタ1つだけ
// 3. 競合検出: 同じキーに書いたら後からcommitした方を失敗させる
//    （first-committer-wins）
//
// 書き込みはバッファに貯め、commit時に一度だけengineへ流す
// （read-your-writes・abort残留なし・commit order一意）。
// keyspace単位の並列性はRowStoreが持つ。
// 依存: Bytes / ConflictKeys / DbError / Entry / SqlName / SqlValue / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// 読み取りの可視性境界。
/// これより大きいSeqNoの書き込みは見えない。
type internal Snapshot = { SeqNo: SeqNo }

module internal Snapshot =
    /// このsnapshotから見えるSeqNoか（Optionで「制限なし」を表す）。
    let toVisible (snap: Snapshot) = Some snap.SeqNo

/// SAVEPOINT時点のtransaction状態。
/// 読み取り足跡とsavepoint自身は含めない
/// （読み取りはROLLBACK TO後も「観測した」ままにする）。
type internal SavepointState =
    {
        Buffers: Map<string, Map<byte array, SqlValue array option>>
        ApproxBytes: int64
        Reservations: Map<string, int>
        AdvisoryKeys: Set<string>
        ReadDependencies: Set<string>
        ReadScopes: Set<string>
        ReadRanges: ReadRange list
    }

/// 書き込み中のtransaction。
/// commitまでDBから見えない。
type internal Transaction =
    {
        TxnId: TxnId
        /// transaction開始時点の可視性境界
        Snapshot: Snapshot
        /// keyspace -> (キー -> 値)。
        /// 同一キーは最後の書き込みが勝つ。
        Buffers: Map<string, Map<byte array, SqlValue array option>>
        /// バッファの概算バイト数。
        ApproxBytes: int64
        /// UNIQUE索引値の論理予約キー → 参照カウント。
        /// 物理エントリは書かない。
        /// txn内で値が消えたら解放し、最終状態に残る値だけをcommitの競合検査へ入れる。
        Reservations: Map<string, int>
        /// 競合検査をしない「助言」の書き込みキー（統計の鮮度など）。
        /// 物理エントリはcommitで書くが、write-write競合の判定と `LastCommitted` には入れない
        /// （commitは `WriteGate` で直列なので、統計は最新カタログから畳み込めば正しい）。
        AdvisoryKeys: Set<string>
        /// 外部キー検査が読んだ親キー（`conflictKey`）。
        /// commit時に、snapshotより後に同じキーへの書き込みが無いことを検査する。
        ReadDependencies: Set<string>
        /// 外部キー検査が走査した子テーブルのkeyspace。
        /// 親DELETEの子走査のように範囲全体を読んだことを表す。
        ReadScopes: Set<string>
        /// 外部キー検査が読んだ範囲（キー範囲指定・索引前置など）。
        ReadRanges: ReadRange list
        /// 分離レベル。
        Isolation: IsolationLevel
        /// SERIALIZABLEの読み取り足跡（SnapshotではNone）。
        Reads: ReadTracker option
        /// SAVEPOINTのスタック（新しい順）。
        Savepoints: (string * SavepointState) list
        /// このtransactionが保持できるバッファの上限。
        LimitBytes: int64
    }

module internal Transaction =
    /// 既定のtransactionバッファ上限（256MiB）。
    [<Literal>]
    let DefaultLimitBytes = 256L * 1024L * 1024L

    /// UNIQUE予約キーのkeyspace接頭辞。
    [<Literal>]
    let private ReservationKeyspacePrefix = "@unique:"

    /// string 1件のヒープ上の上乗せ（オブジェクトヘッダ + 文字列ヘッダ）。
    [<Literal>]
    let private StringOverheadBytes = 48L

    /// Mapノード1件のヒープ上の概算。
    [<Literal>]
    let private MapNodeOverheadBytes = 24L

    /// 書き込み可能なtransactionを作る。
    let createWithIsolation (isolation: IsolationLevel) (txnId: TxnId) (snap: Snapshot) =
        {
            TxnId = txnId
            Snapshot = snap
            Buffers = Map.empty
            ApproxBytes = 0L
            Reservations = Map.empty
            AdvisoryKeys = Set.empty
            ReadDependencies = Set.empty
            ReadScopes = Set.empty
            ReadRanges = []
            Isolation = isolation
            Reads =
                if isolation = IsolationLevel.Serializable then
                    Some(ReadTracker())
                else
                    None
            Savepoints = []
            LimitBytes = DefaultLimitBytes
        }

    /// 書き込み可能なtransactionを作る（既定はSnapshot Isolation）。
    let create (txnId: TxnId) (snap: Snapshot) =
        createWithIsolation IsolationLevel.Snapshot txnId snap

    /// transactionのバッファ1スロット（Mapノード・キー配列・行・値を含む）のヒープ上の概算サイズ。
    /// `Entry.managedBytes` はTreapノードの分も数えるので使わない（バッファはMap）。
    let private slotBytes (keyspace: string) (key: byte array) (slot: SqlValue array option) =
        let rowBytes =
            match slot with
            | Some values -> ValueCodec.managedRowBytes values
            | None -> 0

        int64 keyspace.Length
        + StringOverheadBytes
        + MapNodeOverheadBytes
        + int64 key.Length
        + int64 rowBytes

    /// 文字列をキーに持つMap / Setの1件あたりのヒープ概算サイズ。
    let private stringKeyBytes (key: string) =
        int64 key.Length * 2L + StringOverheadBytes

    /// キーと行を複製して所有権を移す。
    let private copySlot (key: byte array) (slot: SqlValue array option) =
        Array.copy key, slot |> Option.map SqlValue.copyRow

    /// keyspaceのバッファ（無ければ空）。
    let private bufferOf (keyspace: string) (txn: Transaction) =
        txn.Buffers |> Map.tryFind keyspace |> Option.defaultValue Map.empty

    /// 既存スロットのバイト数（無ければ0）。
    let private oldBytesOf (keyspace: string) (key: byte array) (inner: Map<byte array, SqlValue array option>) =
        inner
        |> Map.tryFind key
        |> Option.map (slotBytes keyspace key)
        |> Option.defaultValue 0L

    /// スロット更新後のtransaction。
    let private applySlot
        (keyspace: string)
        (key: byte array)
        (slot: SqlValue array option)
        (oldBytes: int64)
        (txn: Transaction)
        =
        let inner = bufferOf keyspace txn

        { txn with
            Buffers = Map.add keyspace (Map.add key slot inner) txn.Buffers
            ApproxBytes = txn.ApproxBytes - oldBytes + slotBytes keyspace key slot
        }

    /// 所有権を移す。
    /// キーはMapの順序の根拠、行はread-your-writesが返す値なので、
    /// 呼び出し側が後から配列を書き換えるとバッファが壊れる。
    /// そこでここで複製する。
    let private setSlot
        (keyspace: string)
        (givenKey: byte array)
        (givenSlot: SqlValue array option)
        (txn: Transaction)
        =
        let key, slot = copySlot givenKey givenSlot
        let oldBytes = oldBytesOf keyspace key (bufferOf keyspace txn)
        applySlot keyspace key slot oldBytes txn

    /// 値を書き込む（バッファに積む）。
    let put (keyspace: string) (key: byte array) (value: SqlValue array) = setSlot keyspace key (Some value)

    /// 削除を書き込む（バッファに積む）。
    let remove (keyspace: string) (key: byte array) = setSlot keyspace key None

    /// バッファが上限を超えているか。
    let isOverLimit (txn: Transaction) = txn.ApproxBytes > txn.LimitBytes

    /// 上限超過時のエラー。
    let overLimitError (txn: Transaction) =
        sprintf "transactionのバッファが上限（%dバイト）を超えました" txn.LimitBytes |> DbError.capacity

    /// 上限内ならtransactionを返し、超えていればCapacityError。
    let checkLimit (txn: Transaction) =
        if isOverLimit txn then
            err (overLimitError txn)
        else
            ret txn

    /// txnがこのキーへ書いた内容。
    /// 外側のNoneは未書き込み、内側のNoneは削除を表す。
    let tryFind (keyspace: string) (key: byte array) (txn: Transaction) =
        txn.Buffers |> Map.tryFind keyspace |> Option.bind (Map.tryFind key)

    /// txnがkeyspaceに書いた全スロット（LSMのキー昇順）。
    /// Mapの構造比較はbyte[]を長さ優先で並べるため、ストア走査と同じ `Bytes.compare` で並べ直す。
    let slotsOf (keyspace: string) (txn: Transaction) =
        txn.Buffers
        |> Map.tryFind keyspace
        |> Option.map (Map.toList >> List.sortWith (fun (a, _) (b, _) -> Bytes.compare a b))
        |> Option.defaultValue []

    /// 「(keyspace, キー)」を競合検出用の文字列1本に畳む。
    /// Mapのキーはbyte[]でも構造比較で並ぶので、文字列化は一意性を保てる。
    let conflictKey (keyspace: string) (key: byte array) = ConflictKeys.ofKey keyspace key

    /// 外部キー検査が読んだ親キーを記録する。
    /// 同じキーを複数回読んでも1件だけを計上する。
    let addReadDependency (keyspace: string) (key: byte array) (txn: Transaction) =
        let k = conflictKey keyspace key

        if Set.contains k txn.ReadDependencies then
            txn
        else
            { txn with
                ReadDependencies = Set.add k txn.ReadDependencies
                ApproxBytes = txn.ApproxBytes + stringKeyBytes k
            }

    let private boundEquals (a: KeyBound) (b: KeyBound) =
        match a, b with
        | KeyBound.Unbounded, KeyBound.Unbounded -> true
        | KeyBound.Inclusive x, KeyBound.Inclusive y
        | KeyBound.Exclusive x, KeyBound.Exclusive y -> Bytes.compare x y = 0
        | _ -> false

    /// 2つの範囲が同じか。
    let rangeEquals (a: ReadRange) (b: ReadRange) =
        System.String.Equals(a.Keyspace, b.Keyspace, System.StringComparison.Ordinal)
        && boundEquals a.Lower b.Lower
        && boundEquals a.Upper b.Upper

    let private boundBytes =
        function
        | KeyBound.Unbounded -> 0L
        | KeyBound.Inclusive b
        | KeyBound.Exclusive b -> int64 b.Length

    let private rangeBytes (range: ReadRange) =
        stringKeyBytes range.Keyspace
        + MapNodeOverheadBytes
        + boundBytes range.Lower
        + boundBytes range.Upper

    /// 外部キー検査が走査した子テーブルのkeyspaceを記録する。
    /// 同じkeyspaceを複数回走査しても1件だけを計上する。
    let addReadScope (keyspace: string) (txn: Transaction) =
        if Set.contains keyspace txn.ReadScopes then
            txn
        else
            { txn with
                ReadScopes = Set.add keyspace txn.ReadScopes
                ApproxBytes = txn.ApproxBytes + stringKeyBytes keyspace
            }

    /// 外部キー検査が読んだキー範囲を記録する。
    let addReadRange (range: ReadRange) (txn: Transaction) =
        if txn.ReadRanges |> List.exists (fun r -> rangeEquals r range) then
            txn
        else
            { txn with
                ReadRanges = range :: txn.ReadRanges
                ApproxBytes = txn.ApproxBytes + rangeBytes range
            }

    /// SERIALIZABLEの点読みを記録する（Snapshotでは何もしない）。
    let recordReadKey (keyspace: string) (key: byte array) (txn: Transaction) =
        match txn.Reads with
        | Some reads -> reads.AddKey keyspace key
        | None -> ()

    /// SERIALIZABLEの範囲読みを記録する（Snapshotでは何もしない）。
    let recordReadScope (keyspace: string) (txn: Transaction) =
        match txn.Reads with
        | Some reads -> reads.AddScope keyspace
        | None -> ()

    /// SERIALIZABLEの範囲読みを記録する（Snapshotでは何もしない）。
    let recordReadRange (range: ReadRange) (txn: Transaction) =
        match txn.Reads with
        | Some reads -> reads.AddRange range
        | None -> ()

    /// commit時に検証する読み取りキー（外部キー依存 + SERIALIZABLEの点読み）。
    let readKeys (txn: Transaction) =
        match txn.Reads with
        | None -> txn.ReadDependencies
        | Some reads ->
            let set = System.Collections.Generic.HashSet<string>(txn.ReadDependencies)
            set.UnionWith reads.Keys
            Set.ofSeq set

    /// commit時に検証する読み取りkeyspace（外部キー依存 + SERIALIZABLEの範囲読み）。
    let readScopes (txn: Transaction) =
        match txn.Reads with
        | None -> txn.ReadScopes
        | Some reads ->
            let set = System.Collections.Generic.HashSet<string>(txn.ReadScopes)
            set.UnionWith reads.Scopes
            Set.ofSeq set

    /// commit時に検証する読み取り範囲（外部キー依存 + SERIALIZABLEの範囲読み）。
    let readRanges (txn: Transaction) =
        match txn.Reads with
        | None -> txn.ReadRanges
        | Some reads -> txn.ReadRanges @ (reads.Ranges |> Seq.toList)

    /// SAVEPOINT時点の状態を作る。
    let private savepointStateOf (txn: Transaction) =
        {
            Buffers = txn.Buffers
            ApproxBytes = txn.ApproxBytes
            Reservations = txn.Reservations
            AdvisoryKeys = txn.AdvisoryKeys
            ReadDependencies = txn.ReadDependencies
            ReadScopes = txn.ReadScopes
            ReadRanges = txn.ReadRanges
        }

    /// SAVEPOINTを積む（同名は新しい方が優先される）。
    let savepoint (name: string) (txn: Transaction) =
        { txn with
            Savepoints = (name, savepointStateOf txn) :: txn.Savepoints
        }

    /// 名前でsavepointの位置を探す（新しい順）。
    let private findSavepoint (name: string) (txn: Transaction) =
        txn.Savepoints
        |> List.tryFindIndex (fun (candidate, _) -> SqlName.equal candidate name)

    /// セーブポイント名が存在しないエラー。
    let private missingSavepointError (name: string) =
        DbError.name (sprintf "セーブポイント '%s' が存在しません" name) |> err

    /// SAVEPOINTまでロールバックする。
    /// バッファ・予約・外部キー依存を戻し、より新しいsavepointを捨てる。
    /// 読み取り足跡（SERIALIZABLE）は観測済みなので戻さない。
    let rollbackTo (name: string) (txn: Transaction) =
        match findSavepoint name txn with
        | None -> missingSavepointError name
        | Some index ->
            let _, state = txn.Savepoints.[index]

            ret
                { txn with
                    Buffers = state.Buffers
                    ApproxBytes = state.ApproxBytes
                    Reservations = state.Reservations
                    AdvisoryKeys = state.AdvisoryKeys
                    ReadDependencies = state.ReadDependencies
                    ReadScopes = state.ReadScopes
                    ReadRanges = state.ReadRanges
                    Savepoints = List.skip index txn.Savepoints
                }

    /// SAVEPOINTを解放する（そのsavepointと後から作ったものを捨てる）。
    let releaseSavepoint (name: string) (txn: Transaction) =
        match findSavepoint name txn with
        | None -> missingSavepointError name
        | Some index ->
            ret
                { txn with
                    Savepoints = List.skip (index + 1) txn.Savepoints
                }

    /// 助言キーを登録したtransaction（既存ならそのまま）。
    let private addAdvisoryKey (advisoryKey: string) (txn: Transaction) =
        if Set.contains advisoryKey txn.AdvisoryKeys then
            txn
        else
            { txn with
                AdvisoryKeys = Set.add advisoryKey txn.AdvisoryKeys
                ApproxBytes = txn.ApproxBytes + stringKeyBytes advisoryKey
            }

    /// 競合検査をしない値を書き込む（統計の鮮度などの助言情報）。
    /// 物理エントリはcommitで書くが、`writeKeys` と `LastCommitted` には入れない。
    /// 同じキーを何度書いても `AdvisoryKeys` は1件分だけを計上する。
    let putAdvisory (keyspace: string) (key: byte array) (value: SqlValue array) (txn: Transaction) =
        addAdvisoryKey (conflictKey keyspace key) (put keyspace key value txn)

    /// 競合キー文字列からkeyspace部分を取り出す。
    let private keyspaceOfConflictKey (key: string) =
        match key.LastIndexOf ':' with
        | -1 -> key
        | i -> key.Substring(0, i)

    /// 競合メッセージ用に `conflictKey` を人が読める形へ縮める。
    /// <remarks>
    /// `conflictKey` は `keyspace + ":" + base64` で、base64は `:` を含まないため、
    /// 最後の `:` より前がkeyspaceである。
    /// UNIQUEの予約は `@unique:<索引名>` をkeyspaceに持つので `UNIQUE <索引名>` と表示する。
    /// </remarks>
    let describeConflictKey (key: string) =
        let space = keyspaceOfConflictKey key

        if space.StartsWith(ReservationKeyspacePrefix, System.StringComparison.Ordinal) then
            "UNIQUE " + space.Substring ReservationKeyspacePrefix.Length
        else
            space

    /// UNIQUE索引値の論理予約キー。
    let private uniqueReservationKey (indexName: string) (key: byte array) =
        conflictKey (ReservationKeyspacePrefix + indexName) key

    /// UNIQUE予約1件のヒープ上の概算サイズ。
    let private reservationBytes (reservation: string) = stringKeyBytes reservation

    /// 予約の参照カウント（無ければ0）。
    let private reservationCountOf (reservation: string) (txn: Transaction) =
        txn.Reservations |> Map.tryFind reservation |> Option.defaultValue 0

    /// 予約を1件増やしたtransaction。
    let private reserveSlot (reservation: string) (txn: Transaction) =
        let count = reservationCountOf reservation txn

        { txn with
            Reservations = Map.add reservation (count + 1) txn.Reservations
            ApproxBytes = txn.ApproxBytes + if count = 0 then reservationBytes reservation else 0L
        }

    /// UNIQUE索引値の予約を記録する（同じ値は参照カウントでまとめる）。
    let reserveUnique (indexName: string) (key: byte array) (txn: Transaction) =
        reserveSlot (uniqueReservationKey indexName key) txn

    /// 予約を1件解放したtransaction（存在しなければそのまま）。
    let private releaseReservation (reservation: string) (txn: Transaction) =
        match txn.Reservations |> Map.tryFind reservation with
        | None -> txn
        | Some 1 ->
            { txn with
                Reservations = Map.remove reservation txn.Reservations
                ApproxBytes = txn.ApproxBytes - reservationBytes reservation
            }
        | Some count ->
            { txn with
                Reservations = Map.add reservation (count - 1) txn.Reservations
            }

    /// UNIQUE索引値の予約を1件解放する。
    /// 存在しない予約は無視する（コミット済み行の旧値を解放する場合など）。
    let releaseUnique (indexName: string) (key: byte array) (txn: Transaction) =
        releaseReservation (uniqueReservationKey indexName key) txn

    /// バッファの物理キーを競合キー文字列へ変換する（助言は除外）。
    let private physicalKeys (txn: Transaction) =
        txn.Buffers
        |> Map.toList
        |> Seq.collect (fun (ks, m) ->
            m
            |> Map.keys
            |> Seq.map (conflictKey ks)
            |> Seq.filter (fun k -> not (Set.contains k txn.AdvisoryKeys)))
        |> Set.ofSeq

    /// 競合検出用に「(keyspace, キー)」を文字列1本に畳んだ集合。
    /// 助言の書き込み（`AdvisoryKeys`）は競合しても正しさに影響しないので含めない。
    let writeKeys (txn: Transaction) =
        Set.union (physicalKeys txn) (txn.Reservations |> Map.keys |> Set.ofSeq)

    /// キーと値の組へSeqNoを割り当ててEntryにする。
    [<TailCall>]
    let rec private numberEntries (seqNo: SeqNo) (acc: Entry list) =
        function
        | [] -> List.rev acc
        | (k, v) :: tail ->
            let e =
                match v with
                | Some values -> Entry.put k seqNo values
                | None -> Entry.delete k seqNo

            numberEntries (seqNo + 1UL) (e :: acc) tail

    /// keyspaceごとに連続したSeqNoを割り当てる。
    [<TailCall>]
    let rec private numberEntriesByKeyspace (seqNo: SeqNo) (acc: ('a * Entry array) list) =
        function
        | [] -> List.rev acc, seqNo
        | (ks, entries) :: rest ->
            let made = numberEntries seqNo [] entries |> Array.ofList
            numberEntriesByKeyspace (seqNo + uint64 entries.Length) ((ks, made) :: acc) rest

    /// バッファをkeyspaceごとに「SeqNo昇順で採番済みのEntry配列」に変換する。
    /// 採番はnextSeqNoから1つずつ採番する。
    /// 決定的な順序にするためkeyspace名 → キーの昇順で採番する
    /// （同じtransactionは常に同じSeqNo割当になる）。
    let toEntries (nextSeqNo: SeqNo) (txn: Transaction) =
        txn.Buffers
        |> Map.toList
        |> List.map (fun (ks, m) -> ks, m |> Map.toList)
        |> numberEntriesByKeyspace nextSeqNo []
