// ===========================================================================
// Transactions — MVCCのsnapshot・採番・write-write競合検出。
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
// ===========================================================================

namespace RykDb.Core

/// 競合検出用のキー文字列。
module internal ConflictKeys =
    /// 「(keyspace, キー)」を1本の文字列に畳む。
    let ofKey (keyspace: string) (key: byte array) =
        keyspace + ":" + System.Convert.ToBase64String key

/// keyspace内のキー履歴（byte[]キー → SeqNo）。
/// 永続Treapで範囲走査をO(log n + 範囲内キー数)にする。
type internal KeyHistory =
    {
        Key: byte array
        SeqNo: SeqNo
        Priority: uint64
        Left: KeyHistory option
        Right: KeyHistory option
    }

module internal KeyHistory =
    /// キーから決定的な優先度を導く。
    let private priorityOf (key: byte array) = Hashing.mix (Hashing.hashBytes key)

    /// 左の脊柱をスタックへ積む（根が手前）。
    [<TailCall>]
    let rec private pushLeft (stack: KeyHistory list) =
        function
        | None -> stack
        | Some n -> pushLeft (n :: stack) n.Left

    /// lower以上の最小ノードへの経路をスタックへ積む。
    [<TailCall>]
    let rec private descendLower (lower: byte array) (stack: KeyHistory list) =
        function
        | None -> stack
        | Some n ->
            if Bytes.compare n.Key lower < 0 then
                descendLower lower stack n.Right
            else
                descendLower lower (n :: stack) n.Left

    /// 範囲を昇順に走査する。
    [<TailCall>]
    let rec private scanFrom
        (upperOk: byte array -> bool)
        (lowerOk: byte array -> bool)
        (acc: (byte array * SeqNo) list)
        =
        function
        | [] -> List.rev acc
        | n :: rest ->
            if not (upperOk n.Key) then
                List.rev acc
            else
                let acc' = if lowerOk n.Key then (n.Key, n.SeqNo) :: acc else acc
                scanFrom upperOk lowerOk acc' (pushLeft rest n.Right)

    /// 下限境界を満たすか（lowerは(境界キー, 排他か)、Noneは無境界）。
    let private lowerOk (lower: byte array option * bool) (key: byte array) =
        match fst lower with
        | None -> true
        | Some l ->
            let c = Bytes.compare key l
            if snd lower then c > 0 else c >= 0

    /// 上限境界を満たすか（upperは(境界キー, 排他か)、Noneは無境界）。
    let private upperOk (upper: byte array option * bool) (key: byte array) =
        match fst upper with
        | None -> true
        | Some u ->
            let c = Bytes.compare key u
            if snd upper then c < 0 else c <= 0

    /// 範囲内の(キー, SeqNo)を昇順で返す。
    /// lower/upperは(境界キー, 排他か)。Noneは無境界。
    let rangeScan (lower: byte array option * bool) (upper: byte array option * bool) (root: KeyHistory option) =
        let stack =
            match fst lower with
            | None -> pushLeft [] root
            | Some l -> descendLower l [] root

        scanFrom (upperOk upper) (lowerOk lower) [] stack

    /// 探索経路を巻き戻して部分木を組み直す（既存キーのSeqNoは除外して返す）。
    [<TailCall>]
    let rec private unwind
        (left: KeyHistory option)
        (right: KeyHistory option)
        (stack: KeyHistory list)
        (key: byte array)
        (oldSeq: SeqNo option)
        =
        match stack with
        | [] -> left, right, oldSeq
        | r :: rest ->
            if Bytes.compare r.Key key < 0 then
                unwind (Some { r with Right = left }) right rest key oldSeq
            else
                unwind left (Some { r with Left = right }) rest key oldSeq

    /// キーで木を分け、既存キーのSeqNoを取り除く。
    [<TailCall>]
    let rec private down (node: KeyHistory option) (stack: KeyHistory list) (key: byte array) (oldSeq: SeqNo option) =
        match node with
        | None -> unwind None None stack key oldSeq
        | Some r ->
            let c = Bytes.compare r.Key key

            if c = 0 then
                let newest =
                    match oldSeq with
                    | Some o -> max o r.SeqNo
                    | None -> r.SeqNo

                unwind r.Left r.Right stack key (Some newest)
            elif c < 0 then
                down r.Right (r :: stack) key oldSeq
            else
                down r.Left (r :: stack) key oldSeq

    [<TailCall>]
    let rec private rebuild (stack: (KeyHistory * bool) list) (node: KeyHistory option) =
        match stack with
        | [] -> node
        | (r, wentLeft) :: rest ->
            let rebuilt =
                if wentLeft then
                    Some { r with Left = node }
                else
                    Some { r with Right = node }

            rebuild rest rebuilt

    [<TailCall>]
    let rec private descend (key: byte array) (seq: SeqNo) (p: uint64) (stack: (KeyHistory * bool) list) =
        function
        | None ->
            Some
                {
                    Key = key
                    SeqNo = seq
                    Priority = p
                    Left = None
                    Right = None
                }
            |> rebuild stack
        | Some r ->
            let c = Bytes.compare key r.Key

            if c = 0 then
                (if r.SeqNo >= seq then
                     Some r
                 else
                     Some { r with SeqNo = seq })
                |> rebuild stack
            elif p > r.Priority then
                let left, right, old = down (Some r) [] key None

                let seq' =
                    match old with
                    | Some o -> max o seq
                    | None -> seq

                Some
                    {
                        Key = key
                        SeqNo = seq'
                        Priority = p
                        Left = left
                        Right = right
                    }
                |> rebuild stack
            elif c < 0 then
                descend key seq p ((r, true) :: stack) r.Left
            else
                descend key seq p ((r, false) :: stack) r.Right

    /// 1キーを挿入した新しい根を返す（既存より新しいSeqNoだけ残す）。
    let add (key: byte array) (seq: SeqNo) (root: KeyHistory option) =
        descend key seq (priorityOf key) [] root

    /// 境界より古いSeqNoを捨てた木を返す。
    let filterSeq (threshold: SeqNo) (root: KeyHistory option) =
        rangeScan (None, false) (None, false) root
        |> List.filter (fun (_, s) -> s >= threshold)
        |> List.fold (fun acc (k, s) -> add k s acc) None

/// 読み取りの可視性境界。
/// これより大きいSeqNoの書き込みは見えない。
type internal Snapshot = { SeqNo: SeqNo }

module internal Snapshot =
    /// このsnapshotから見えるSeqNoか（Optionで「制限なし」を表す）。
    let toVisible (snap: Snapshot) = Some snap.SeqNo

/// 範囲読み取りの境界。
/// キーはkeyspace接頭辞を除いた論理キーで比較する。
[<RequireQualifiedAccess>]
type internal KeyBound =
    | Unbounded
    | Inclusive of byte array
    | Exclusive of byte array

/// SERIALIZABLE / 外部キー検査が読んだ範囲。
type internal ReadRange =
    {
        Keyspace: string
        Lower: KeyBound
        Upper: KeyBound
    }

/// SERIALIZABLEの読み取り足跡。
/// transactionのコピー間で共有するmutableな作業領域で、
/// commit時に `ReadDependencies` / `ReadScopes` / `ReadRanges` と合わせて検証する。
[<Sealed>]
type internal ReadTracker() =
    let keys = System.Collections.Generic.HashSet<string> System.StringComparer.Ordinal

    let scopes =
        System.Collections.Generic.HashSet<string> System.StringComparer.Ordinal

    let ranges = System.Collections.Generic.List<ReadRange>()

    /// 記録したキー。
    member _.Keys = keys :> seq<string>

    /// 記録したkeyspace。
    member _.Scopes = scopes :> seq<string>

    /// 記録した範囲。
    member _.Ranges = ranges :> seq<ReadRange>

    /// 点読みしたキーを記録する。
    member _.AddKey (keyspace: string) (key: byte array) =
        keys.Add(ConflictKeys.ofKey keyspace key) |> ignore

    /// 範囲読みしたkeyspaceを記録する。
    member _.AddScope(keyspace: string) = scopes.Add keyspace |> ignore

    /// 範囲読みした範囲を記録する。
    member _.AddRange(range: ReadRange) = ranges.Add range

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
        /// （commitは `writeGate` で直列なので、統計は最新カタログから畳み込めば正しい）。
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

/// transaction managerの診断用スナップショット（テスト・診断用。挙動には影響しない）。
/// <remarks>
/// 放棄されたtransactionが `Active` に残ると `OldestActiveSnapshot` が下がり、
/// `LastCommittedKeys` が以後のcommitのキーを保持し続ける。
/// その状態を外から観測できるようにする。
/// </remarks>
type internal TransactionStatus =
    {
        NextSeqNo: SeqNo
        LastCommitSeqNo: SeqNo
        ActiveCount: int
        OldestActiveSnapshot: uint64
        LastCommittedKeys: int
        LastWriteKeyspaces: int
        /// 直近のcommitで範囲競合検査が走査したキー数。
        RangeConflictScannedKeys: int
        ConflictFloor: SeqNo
        HistoryGcThreshold: SeqNo
    }

/// transactionを管理し、commit orderの一意性とwrite-write競合を保証する。
type internal TransactionManager =
    {
        /// 次に採番するSeqNo
        NextSeqNo: SeqNo
        /// 次に採番するTxnId
        NextTxnId: TxnId
        /// commit済みtransactionが最後に書いた (keyspace:キー) -> SeqNo。
        /// 競合判定では、active transactionのsnapshotより後に書かれた版だけを参照する。
        /// そのため、最古のactive snapshotより前の履歴はcommitごとに削除できる。
        /// active transactionがなければ履歴は不要なので、commit直後に空になる。
        LastCommitted: Map<string, SeqNo>
        /// `LastCommitted` をkeyspaceで分けた順序付き副索引。
        /// SERIALIZABLEの範囲競合検査は、範囲を持つkeyspaceのキーだけをTreapで走査する。
        /// 点読みの競合検査は元の `LastCommitted` を使う（内容は同じ）。
        RangeHistory: Map<string, KeyHistory option>
        /// 直近のcommitで範囲競合検査が走査したキー数（診断用）。
        LastRangeConflictScanKeys: int
        /// アクティブなtransaction（TxnId -> 開始時の状態）。
        /// 書き込みは `Transaction` 側の不変更新で行い、ここには開始時の値を置く。
        Active: Map<TxnId, Transaction>
        /// 最後にcommitされたSeqNo（=「DBの現在時刻」）
        LastCommitSeqNo: SeqNo
        /// 1transactionのバッファ上限（バイト）。
        MaxTransactionBytes: int64
        /// activeなtransactionのsnapshotの多重集合（SeqNo -> 件数）。
        /// 最古のactive snapshotをO(log n)で求めるために `Active` と一緒に更新する。
        ActiveSnapshotCounts: Map<SeqNo, int>
        /// 競合検査に使う履歴を破棄した境界（0は未設定）。
        /// これより古いsnapshotのtransactionは、破棄済みの履歴と競合し得るので
        /// 書き込みをcommitできない（`ConflictError`）。
        ConflictFloor: SeqNo
        /// `LastCommitted` を最後に切り詰めたGC境界。
        /// 境界が変わらない間は全件filterを省略できる。
        HistoryGcThreshold: SeqNo
        /// keyspaceごとの最後の書き込みSeqNo。
        /// 外部キー検査が子テーブル全体を走査した場合の競合検証に使う。
        LastWriteByKeyspace: Map<string, SeqNo>
        /// `LastCommitted` に保持するキー数の上限。
        /// 超えたら今回のcommitのキーだけを残し、`ConflictFloor` を進める。
        MaxLastCommittedKeys: int
    }

module internal TransactionManager =
    /// `LastCommitted` に保持するキー数の既定上限。
    [<Literal>]
    let DefaultMaxLastCommittedKeys = 65_536

    /// 初期状態のmanagerを作る。
    let create () =
        {
            NextSeqNo = 1UL
            NextTxnId = 1UL<txnId>
            LastCommitted = Map.empty
            RangeHistory = Map.empty
            LastRangeConflictScanKeys = 0
            Active = Map.empty
            LastCommitSeqNo = 0UL
            MaxTransactionBytes = Transaction.DefaultLimitBytes
            ActiveSnapshotCounts = Map.empty
            ConflictFloor = 0UL
            HistoryGcThreshold = 0UL
            LastWriteByKeyspace = Map.empty
            MaxLastCommittedKeys = DefaultMaxLastCommittedKeys
        }

    /// snapshotの多重集合に1件加える。
    let private addSnapshotCount (snapshot: SeqNo) (counts: Map<SeqNo, int>) =
        counts
        |> Map.change snapshot (function
            | Some n -> Some(n + 1)
            | None -> Some 1)

    /// snapshotの多重集合から1件減らす（0なら削除）。
    let private removeSnapshotCount (snapshot: SeqNo) (counts: Map<SeqNo, int>) =
        counts
        |> Map.change snapshot (function
            | Some n when n > 1 -> Some(n - 1)
            | _ -> None)

    /// 高水位の次に採番すべきSeqNo（上限なら据え置き）。
    let private nextSeqAfter (lastSeq: SeqNo) =
        if lastSeq = System.UInt64.MaxValue then
            lastSeq
        else
            lastSeq + 1UL

    /// 高水位に合わせたmanagerの状態。
    let private highWaterState (lastSeq: SeqNo) (manager: TransactionManager) =
        let next = nextSeqAfter lastSeq

        { manager with
            NextSeqNo = max manager.NextSeqNo next
            LastCommitSeqNo = max manager.LastCommitSeqNo lastSeq
        }

    /// engineの高水位（最後に採番されたSeqNo）にManagerを合わせる。
    /// <remarks>
    /// 失敗したDDLの後始末のように、Managerを経由せずengineへ書かれたSeqNoがあっても
    /// 次の採番がそれを巻き戻さないようにする
    /// （巻き戻すと同じキーに同じSeqNoの版ができ、可視性とGCが曖昧になる）。
    /// </remarks>
    let synchronize (lastSeq: SeqNo) (manager: TransactionManager) = highWaterState lastSeq manager

    /// managerの現在時刻からsnapshotを作る。
    let private snapshotOfManager (manager: TransactionManager) =
        {
            Snapshot.SeqNo = manager.LastCommitSeqNo
        }

    /// TxnIdを1つ進めたmanager。
    let private consumeTxnId (manager: TransactionManager) =
        { manager with
            NextTxnId = manager.NextTxnId + 1UL<txnId>
        }

    /// transactionをactiveとsnapshot多重集合へ登録したmanager。
    let private registerTxn (txn: Transaction) (manager: TransactionManager) =
        { consumeTxnId manager with
            Active = Map.add txn.TxnId txn manager.Active
            ActiveSnapshotCounts = addSnapshotCount txn.Snapshot.SeqNo manager.ActiveSnapshotCounts
        }

    /// 上限を適用したtransaction。
    let private txnWithLimitAndIsolation
        (isolation: IsolationLevel)
        (limit: int64 option)
        (manager: TransactionManager)
        =
        let snap = snapshotOfManager manager

        { Transaction.createWithIsolation isolation manager.NextTxnId snap with
            LimitBytes = Option.defaultValue manager.MaxTransactionBytes limit
        }

    /// 指定した上限と分離レベルでtransactionを始める。
    let private beginTxnWithLimitAndIsolation
        (isolation: IsolationLevel)
        (limit: int64 option)
        (manager: TransactionManager)
        =
        let txn = txnWithLimitAndIsolation isolation limit manager
        registerTxn txn manager, txn

    /// TxnIdが枯渇していればエラー。
    let private txnIdExhaustedError () =
        DbError.capacity "Transaction IDが上限（UInt64.MaxValue）に達したため、新しいtransactionを開始できません"
        |> err

    /// TxnIdが枯渇していればエラー。
    let private checkTxnIdAvailable (manager: TransactionManager) =
        if uint64 manager.NextTxnId = System.UInt64.MaxValue then
            txnIdExhaustedError ()
        else
            ret ()

    /// TxnIdの飽和を検査してtransactionを始める。
    /// <remarks>
    /// `TxnId` は `Active` のキーなので、`UInt64.MaxValue` から回り込むと
    /// 進行中のtransactionと衝突し得る。本番経路はこちらを使う。
    /// </remarks>
    let beginTxnCheckedWithLimitAndIsolation
        (isolation: IsolationLevel)
        (limit: int64 option)
        (manager: TransactionManager)
        =
        checkTxnIdAvailable manager
        |> Result.map (fun () -> beginTxnWithLimitAndIsolation isolation limit manager)

    /// TxnIdの飽和を検査して指定した分離レベルでtransactionを始める。
    let beginTxnCheckedWithIsolation (isolation: IsolationLevel) (manager: TransactionManager) =
        beginTxnCheckedWithLimitAndIsolation isolation None manager

    /// TxnIdの飽和を検査してtransactionを始める（Snapshot Isolation）。
    let beginTxnCheckedWithLimit (limit: int64 option) (manager: TransactionManager) =
        beginTxnCheckedWithLimitAndIsolation IsolationLevel.Snapshot limit manager

    /// TxnIdの飽和を検査してtransactionを始める（Snapshot Isolation）。
    let beginTxnChecked = beginTxnCheckedWithLimit None

    /// 読み取り専用transactionを始める（`BEGIN READ ONLY`）。
    /// <remarks>
    /// `Active` には入れない（書き込みもしないのでcommitの競合検査・採番の対象外）。
    /// repeatable readはsnapshot登録が保つ（`ActiveRegistrationKind.ReadOnlyTransaction`）。
    /// TxnIdだけは消費する（診断とリースの識別用）。
    /// </remarks>
    let private beginReadOnlyWithIsolation (isolation: IsolationLevel) (manager: TransactionManager) =
        let snap = snapshotOfManager manager
        let txn = Transaction.createWithIsolation isolation manager.NextTxnId snap
        consumeTxnId manager, txn

    /// TxnIdの飽和を検査して読み取り専用transactionを始める。
    let beginReadOnlyCheckedWithIsolation (isolation: IsolationLevel) (manager: TransactionManager) =
        checkTxnIdAvailable manager
        |> Result.map (fun () -> beginReadOnlyWithIsolation isolation manager)

    /// TxnIdの飽和を検査して読み取り専用transactionを始める（Snapshot Isolation）。
    let beginReadOnlyChecked (manager: TransactionManager) =
        beginReadOnlyCheckedWithIsolation IsolationLevel.Snapshot manager

    /// 多重集合に記録された最古のsnapshot（activeが無ければNone）。
    let private oldestCountedSnapshot (manager: TransactionManager) =
        if Map.isEmpty manager.ActiveSnapshotCounts then
            None
        else
            Some(fst (Map.minKeyValue manager.ActiveSnapshotCounts))

    /// GCの境界になる最古のactive snapshot。
    /// activeなtransactionが無ければ「次のcommitで採番されるSeqNo」を返す
    /// （現在の最後のcommitまでは誰も見ないので、古い版を捨てられる）。
    let activeSnapshot (manager: TransactionManager) =
        match oldestCountedSnapshot manager with
        | Some oldest -> oldest
        | None when manager.LastCommitSeqNo = System.UInt64.MaxValue -> manager.LastCommitSeqNo
        | None -> manager.LastCommitSeqNo + 1UL

    /// 診断用のスナップショット（テスト・診断用。挙動には影響しない）。
    /// <remarks>
    /// `OldestActiveSnapshot` はGC境界に使う値（`activeSnapshot` と同じ）。
    /// 放棄されたtransactionが `Active` に残っていると
    /// `LastCommittedKeys` が以後のcommitのキーを保持し続けるため、
    /// その状態を外から観測できるようにする。
    /// </remarks>
    let internal status (manager: TransactionManager) =
        {
            NextSeqNo = manager.NextSeqNo
            LastCommitSeqNo = manager.LastCommitSeqNo
            ActiveCount = manager.Active.Count
            OldestActiveSnapshot = activeSnapshot manager
            LastCommittedKeys = manager.LastCommitted.Count
            LastWriteKeyspaces = manager.LastWriteByKeyspace.Count
            RangeConflictScannedKeys = manager.LastRangeConflictScanKeys
            ConflictFloor = manager.ConflictFloor
            HistoryGcThreshold = manager.HistoryGcThreshold
        }

    /// 履歴のSeqNoがsnapshotより後か。
    let private isConflictAfter (snapSeq: 'a) (seq: 'a) = seq > snapSeq

    /// snapshotより後に同じキーへ書かれた履歴を競合キーとして列挙する。
    let private findWriteConflicts (lastCommitted: Map<string, 'a>) (snapSeq: 'a) (txn: Transaction) =
        if Map.isEmpty lastCommitted then
            []
        else
            Transaction.writeKeys txn
            |> Set.toList
            |> List.filter (fun k ->
                match lastCommitted |> Map.tryFind k with
                | Some seq -> isConflictAfter snapSeq seq
                | None -> false)

    /// 競合キー文字列からkeyspaceとbase64キー部分に分ける。
    let private splitConflictKey (key: string) =
        match key.LastIndexOf ':' with
        | -1 -> None
        | i -> Some(key.Substring(0, i), key.Substring(i + 1))

    /// 読み取り範囲の境界を(KeyHistory.rangeScan用の境界キー, 排他か)へ変換する。
    let private boundOf =
        function
        | KeyBound.Unbounded -> None, false
        | KeyBound.Inclusive b -> Some b, false
        | KeyBound.Exclusive b -> Some b, true

    /// snapshotより後に、txnが読んだ範囲内のキーへ書かれた競合を列挙する。
    /// 戻り値は(競合キー, 走査したキー数)。
    /// keyspace別履歴を使い、範囲を持つkeyspaceのキーだけを走査する。
    let private findRangeConflicts (manager: TransactionManager) (txn: Transaction) =
        let ranges = Transaction.readRanges txn

        if List.isEmpty ranges then
            [], 0
        else
            let byKeyspace = ranges |> List.groupBy (fun r -> r.Keyspace) |> Map.ofList

            let targets =
                byKeyspace
                |> Map.toList
                |> List.choose (fun (keyspace, ranges) ->
                    manager.RangeHistory
                    |> Map.tryFind keyspace
                    |> Option.bind id
                    |> Option.map (fun tree -> keyspace, Some tree, ranges))

            let results =
                targets
                |> List.map (fun (keyspace, tree, ranges) ->
                    ranges
                    |> List.map (fun range ->
                        let entries = KeyHistory.rangeScan (boundOf range.Lower) (boundOf range.Upper) tree

                        let conflicts =
                            entries
                            |> List.choose (fun (key, seq) ->
                                if isConflictAfter txn.Snapshot.SeqNo seq then
                                    Some(Transaction.conflictKey keyspace key)
                                else
                                    None)

                        conflicts, entries.Length))

            let scanned = results |> List.sumBy (List.sumBy snd)
            let conflicts = results |> List.collect (List.collect fst)
            conflicts, scanned

    /// snapshotより後に、txnが読んだキーまたはkeyspaceへ書かれた競合を列挙する。
    /// 戻り値は(競合キー, 範囲検査で走査したキー数)。
    let private findReadConflicts (manager: TransactionManager) (txn: Transaction) =
        if Set.isEmpty (Transaction.writeKeys txn) then
            [], 0
        else
            let keyConflicts =
                Transaction.readKeys txn
                |> Set.filter (fun k ->
                    match manager.LastCommitted |> Map.tryFind k with
                    | Some seq -> isConflictAfter txn.Snapshot.SeqNo seq
                    | None -> false)

            let scopeConflicts =
                Transaction.readScopes txn
                |> Set.filter (fun ks ->
                    match manager.LastWriteByKeyspace |> Map.tryFind ks with
                    | Some seq -> isConflictAfter txn.Snapshot.SeqNo seq
                    | None -> false)

            let rangeConflicts, scanned = findRangeConflicts manager txn

            Set.unionMany [ keyConflicts; scopeConflicts; Set.ofList rangeConflicts ]
            |> Set.toList
            |> fun conflicts -> conflicts, scanned

    /// 既存より新しいSeqNoだけを履歴へ記録する。
    let private keepNewestSeqOf (seq: SeqNo) (acc: Map<string, SeqNo>) (k: string) =
        match acc |> Map.tryFind k with
        | Some old when old >= seq -> acc
        | _ -> Map.add k seq acc

    /// フラット履歴とkeyspace別順序履歴の組。
    type private HistoryPair = Map<string, SeqNo> * Map<string, KeyHistory option>

    /// 1エントリのSeqNoを両方の履歴へ記録する（助言は除外）。
    let private recordEntrySeqBoth (ks: string) (txn: Transaction) ((flat, byKs): HistoryPair) (e: Entry) =
        let k = Transaction.conflictKey ks e.Key

        if Set.contains k txn.AdvisoryKeys then
            flat, byKs
        else
            let byKs' =
                byKs
                |> Map.change ks (function
                    | Some tree -> Some(KeyHistory.add e.Key e.SeqNo tree)
                    | None -> Some(KeyHistory.add e.Key e.SeqNo None))

            keepNewestSeqOf e.SeqNo flat k, byKs'

    /// 1予約のSeqNoを両方の履歴へ記録する。
    let private recordReservationSeqBoth (commitSeq: SeqNo) ((flat, byKs): HistoryPair) (k: string) =
        let ks, encoded =
            match splitConflictKey k with
            | Some pair -> pair
            | None -> k, ""

        let byKs' =
            let decoded =
                try
                    Some(System.Convert.FromBase64String encoded)
                with _ ->
                    None

            match decoded with
            | Some keyBytes ->
                byKs
                |> Map.change ks (function
                    | Some tree -> Some(KeyHistory.add keyBytes commitSeq tree)
                    | None -> Some(KeyHistory.add keyBytes commitSeq None))
            | None -> byKs

        keepNewestSeqOf commitSeq flat k, byKs'

    /// 今回のcommitのキーを両方の履歴へ記録する（UNIQUE予約を含む）。
    /// 助言の書き込み（`AdvisoryKeys`）は履歴に残さない（競合判定に使わないため）。
    let private updateHistoryBoth
        ((flat, byKs): HistoryPair)
        (commitSeq: SeqNo)
        (batches: (string * Entry array) list)
        (txn: Transaction)
        =
        let flat', byKs' =
            batches
            |> List.fold (fun acc (ks, entries) -> entries |> Array.fold (recordEntrySeqBoth ks txn) acc) (flat, byKs)

        txn.Reservations
        |> Map.fold (fun acc k _ -> recordReservationSeqBoth commitSeq acc k) (flat', byKs')

    /// バッファに積まれたエントリ数。
    let private bufferedEntryCount (txn: Transaction) =
        txn.Buffers |> Map.fold (fun acc _ entries -> acc + uint64 entries.Count) 0UL

    /// commitに必要なSeqNoの個数（予約だけなら1）。
    let private neededSeqNo (txn: Transaction) =
        let entries = bufferedEntryCount txn

        if Map.isEmpty txn.Reservations then
            entries
        else
            max entries 1UL

    /// commitで割り当てるSeqNoが `UInt64` の上限を超えるか。
    /// 予約だけのcommitも1つSeqNoを使う。
    let private seqNoOverflow (manager: TransactionManager) (txn: Transaction) =
        let needed = neededSeqNo txn

        manager.LastCommitSeqNo = System.UInt64.MaxValue
        || needed > System.UInt64.MaxValue - manager.NextSeqNo

    /// transactionが存在しないエラー。
    let private missingTxnError (txn: Transaction) =
        sprintf "Transaction %dが存在しません" txn.TxnId |> DbError.internalError |> err

    /// バッファ上限超過エラー。
    let private overLimitCommitError (txn: Transaction) = err (Transaction.overLimitError txn)

    /// SeqNo枯渇エラー。
    let private seqNoOverflowError () =
        err (DbError.capacity "SeqNoが上限（UInt64.MaxValue）に達したため、これ以上commitできません")

    /// commitの前提（transactionの存在・上限・SeqNo枯渇）を検査する。
    let private checkCommitPreconditions (txn: Transaction) (manager: TransactionManager) =
        if not (Map.containsKey txn.TxnId manager.Active) then
            missingTxnError txn
        elif Transaction.isOverLimit txn then
            overLimitCommitError txn
        elif seqNoOverflow manager txn then
            seqNoOverflowError ()
        else
            ret ()

    /// 古いsnapshotによる競合エラー。
    let private staleSnapshotError (txn: Transaction) =
        sprintf "Transaction %dのsnapshotは競合履歴の保持上限を超えて古いため、commitできません（新しいtransactionでやり直してください）" txn.TxnId
        |> DbError.conflict
        |> err

    /// 競合キーの例示文字列（先頭3件）。
    let private conflictExamples (conflicting: string list) =
        let examples =
            conflicting
            |> List.truncate 3
            |> List.map Transaction.describeConflictKey
            |> String.concat ", "

        examples + if conflicting.Length > 3 then ", ..." else ""

    /// write-write競合エラー（先頭3件を例示する）。
    let private conflictError (txn: Transaction) (conflicting: string list) =
        sprintf
            "Transaction %dが key %d件とwrite-write競合しました（例: %s）"
            txn.TxnId
            conflicting.Length
            (conflictExamples conflicting)
        |> DbError.conflict
        |> err

    /// 競合キーを人が読める形へ縮める（keyspace単体なら接頭辞を付ける）。
    let private describeReadConflictKey (key: string) =
        if key.IndexOf ':' >= 0 then
            Transaction.describeConflictKey key
        else
            "keyspace " + key

    /// 外部キー検査の読み取り依存と、後続commitが競合したエラー。
    let private integrityConflictError (txn: Transaction) (conflicting: string list) =
        let examples =
            conflicting
            |> List.truncate 3
            |> List.map describeReadConflictKey
            |> String.concat ", "

        let examples = examples + if conflicting.Length > 3 then ", ..." else ""

        let label =
            if txn.Isolation = IsolationLevel.Serializable then
                "直列化の競合"
            else
                "外部キー整合性の競合"

        sprintf "Transaction %dが%sを検出しました（例: %s）" txn.TxnId label examples
        |> DbError.conflict
        |> err

    /// 競合履歴を保持できないほどsnapshotが古いか。
    let private isStaleSnapshot (txn: Transaction) (manager: TransactionManager) =
        txn.Snapshot.SeqNo < manager.ConflictFloor
        && not (Set.isEmpty (Transaction.writeKeys txn))

    /// write-write競合、読み取り依存の競合、履歴を保持できない古いsnapshotを検査する。
    let private checkCommitConflicts (txn: Transaction) (manager: TransactionManager) =
        let conflicting = findWriteConflicts manager.LastCommitted txn.Snapshot.SeqNo txn
        let readConflicting, scanned = findReadConflicts manager txn

        if isStaleSnapshot txn manager then
            staleSnapshotError txn
        elif not (List.isEmpty conflicting) then
            conflictError txn conflicting
        elif not (List.isEmpty readConflicting) then
            integrityConflictError txn readConflicting
        else
            ret scanned

    /// このcommitに割り当てるSeqNo。
    /// <remarks>
    /// 予約のみのcommitは物理エントリを持たない（`allocatedNext`が進まない）が、
    /// 1つSeqNoを消費する。
    /// 採番が進まないと、同じsnapshotの別transactionが後から予約しても
    /// `LastCommitted`のSeqNoが「snapshotより後」にならず、同時予約を検出できない。
    /// </remarks>
    let private allocateCommitSeq (txn: Transaction) (manager: TransactionManager) (allocatedNext: SeqNo) =
        if Map.isEmpty txn.Reservations then
            allocatedNext - 1UL
        else
            max (allocatedNext - 1UL) (manager.LastCommitSeqNo + 1UL)

    /// transactionをactiveとsnapshot多重集合から外す。
    let private removeFromActiveOf (txn: Transaction) (manager: TransactionManager) =
        { manager with
            Active = Map.remove txn.TxnId manager.Active
            ActiveSnapshotCounts = removeSnapshotCount txn.Snapshot.SeqNo manager.ActiveSnapshotCounts
        }

    /// 境界より古い履歴を両方から捨てたもの。
    let private filterOldHistoryBoth ((flat, byKs): HistoryPair) (gcThreshold: SeqNo) =
        let flat' = flat |> Map.filter (fun _ seq -> seq >= gcThreshold)

        let byKs' =
            byKs
            |> Map.map (fun _ tree -> KeyHistory.filterSeq gcThreshold tree)
            |> Map.filter (fun _ tree -> tree.IsSome)

        flat', byKs'

    /// 今回分の履歴を両方へ記録する（基底の履歴を受け取る）。
    let private historyWithOf
        (txn: Transaction)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        (baseHistory: HistoryPair)
        =
        updateHistoryBoth baseHistory commitSeq batches txn

    /// 今回のcommitより後に必要な履歴だけを残す。
    /// `HistoryGcThreshold` が変わらない間は、前回のfilterで境界より古いキーが
    /// 残っていないため全件filterを省略する。
    let private boundedHistory
        (txn: Transaction)
        (manager: TransactionManager)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        (gcThreshold: SeqNo)
        =
        if gcThreshold > commitSeq then
            (Map.empty, Map.empty), gcThreshold
        elif gcThreshold <= manager.HistoryGcThreshold then
            historyWithOf txn batches commitSeq (manager.LastCommitted, manager.RangeHistory),
            manager.HistoryGcThreshold
        else
            let updated =
                historyWithOf txn batches commitSeq (manager.LastCommitted, manager.RangeHistory)

            filterOldHistoryBoth updated gcThreshold, gcThreshold

    /// 上限超過時に今回分だけ残した履歴とConflictFloor。
    let private capHistory
        (txn: Transaction)
        (manager: TransactionManager)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        =
        historyWithOf txn batches commitSeq (Map.empty, Map.empty), max manager.ConflictFloor commitSeq

    /// 今回のcommit後のGC境界。
    let private gcThresholdOf (manager: TransactionManager) (commitSeq: SeqNo) =
        activeSnapshot
            { manager with
                LastCommitSeqNo = commitSeq
            }

    /// keyspaceごとの最終書き込みSeqNoを今回分で更新する。
    let private keyspacesOf
        (manager: TransactionManager)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        (gcThreshold: SeqNo)
        =
        if gcThreshold > commitSeq then
            Map.empty
        else
            batches
            |> List.fold (fun acc (ks, _) -> Map.add ks commitSeq acc) manager.LastWriteByKeyspace
            |> Map.filter (fun _ seq -> seq >= gcThreshold)

    /// 今回のcommitの履歴・ConflictFloor・適用したGC境界・keyspace履歴。
    let private historyOf
        (txn: Transaction)
        (manager: TransactionManager)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        (gcThreshold: SeqNo)
        =
        let unbounded, thresholdAfter =
            boundedHistory txn manager batches commitSeq gcThreshold

        if (fst unbounded).Count > manager.MaxLastCommittedKeys then
            let capped, conflictFloor = capHistory txn manager batches commitSeq
            capped, conflictFloor, commitSeq
        else
            unbounded, manager.ConflictFloor, thresholdAfter

    /// commit後のmanagerを組み立てる。
    let private stagedManagerOf
        (txn: Transaction)
        (manager: TransactionManager)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        (gcThreshold: SeqNo)
        =
        let (lastCommitted, rangeHistory), conflictFloor, historyGc =
            historyOf txn manager batches commitSeq gcThreshold

        let lastWriteByKeyspace = keyspacesOf manager batches commitSeq historyGc

        { manager with
            NextSeqNo = commitSeq + 1UL
            LastCommitted = lastCommitted
            RangeHistory = rangeHistory
            LastWriteByKeyspace = lastWriteByKeyspace
            LastCommitSeqNo = commitSeq
            ConflictFloor = conflictFloor
            HistoryGcThreshold = historyGc
        }

    /// 検査済みのcommitを適用して(manager, commitSeq, batches)を返す。
    let private commitStaged (txn: Transaction) (manager: TransactionManager) (rangeScanKeys: int) =
        let batches, allocatedNext = Transaction.toEntries manager.NextSeqNo txn
        let commitSeq = allocateCommitSeq txn manager allocatedNext
        let staged = removeFromActiveOf txn manager
        let gcThreshold = gcThresholdOf staged commitSeq
        let updated = stagedManagerOf txn staged batches commitSeq gcThreshold

        ret (
            { updated with
                LastRangeConflictScanKeys = rangeScanKeys
            },
            commitSeq,
            batches
        )

    /// commitする。
    /// 1. transaction開始時のsnapshotより後に、同じキーへのcommitがあれば競合とする。
    /// 2. 競合がなければSeqNoを割り当て、今回の書き込みを `LastCommitted` に記録する。
    /// 3. active transactionのうち最も古いsnapshotを境界に、不要になった履歴を削除する。
    ///    各transactionが競合を検出するには、自分のsnapshotより後の履歴だけあればよい。
    ///    active transactionがなければ、今回の履歴も不要なので直ちに削除する。
    ///    履歴を残し続けると、書き込まれたすべてのキーがメモリに蓄積する。
    /// 返り値のEntry配列をStorageEngineに渡すと、書き込みがDBに反映される。
    let commit (txn: Transaction) (manager: TransactionManager) =
        checkCommitPreconditions txn manager
        >>= fun () -> checkCommitConflicts txn manager
        >>= fun scanned -> commitStaged txn manager scanned

    /// TxnIdをactiveから外したmanager（存在しなければそのまま）。
    let private withoutTxnId (txnId: TxnId) (manager: TransactionManager) =
        match Map.tryFind txnId manager.Active with
        | Some txn -> removeFromActiveOf txn manager
        | None -> manager

    /// TxnIdだけでactiveから外す。
    /// <remarks>
    /// 接続がCloseされずに捨てられた場合、finalizerはTxnIdしか分からない
    /// （`Transaction` は接続側にあり、もう触れない）。
    /// 存在しないTxnIdは何もしない（既にcommit / abort済みでも安全）。
    /// </remarks>
    let abortId (txnId: TxnId) (manager: TransactionManager) = withoutTxnId txnId manager

    /// transactionを破棄する（abort）。
    /// バッファは捨てられるのでDBには何も残らない。
    let abort (txn: Transaction) (manager: TransactionManager) = abortId txn.TxnId manager
