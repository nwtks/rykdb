// ===========================================================================
// Transactions — MVCC の snapshot・採番・write-write 競合検出。
//
// 1. 採番: コミット済みの論理時計を 1つに並ばせる（「DB の時刻」）
// 2. 可視性: snapshot = SeqNo <= S の書き込みだけ見える。
//    StorageEngine.getAtMasked / scanAtWith が SeqNo で絞るので実装はフィルタ 1つだけ
// 3. 競合検出: 同じキーに書いたら後から commit した方を失敗させる
//    （first-committer-wins）
//
// 書き込みはバッファに貯め、commit 時に一度だけ engine へ流す
// （read-your-writes・abort 残留なし・commit order 一意）。
// keyspace 単位の並列性は RowStore が持つ。
// ===========================================================================

namespace RykDb.Core

/// 読み取りの可視性境界。
/// これより大きい SeqNo の書き込みは見えない。
type internal Snapshot = { SeqNo: SeqNo }

module internal Snapshot =
    /// この snapshot から見える SeqNo か（Option で「制限なし」を表す）。
    let toVisible (snap: Snapshot) = Some snap.SeqNo

/// 書き込み中の transaction。
/// commit まで DB から見えない。
type internal Transaction =
    {
        TxnId: TxnId
        /// transaction 開始時点の可視性境界
        Snapshot: Snapshot
        /// keyspace -> (キー -> 値)。
        /// 同一キーは最後の書き込みが勝つ。
        Buffers: Map<string, Map<byte array, SqlValue array option>>
        /// バッファの概算バイト数。
        ApproxBytes: int64
        /// UNIQUE 索引値の論理予約キー → 参照カウント。
        /// 物理エントリは書かない。
        /// txn 内で値が消えたら解放し、最終状態に残る値だけを commit の競合検査へ入れる。
        Reservations: Map<string, int>
        /// 競合検査をしない「助言」の書き込みキー（統計の鮮度など）。
        /// 物理エントリは commit で書くが、write-write 競合の判定と `LastCommitted` には入れない
        /// （commit は `writeGate` で直列なので、統計は最新カタログから畳み込めば正しい）。
        AdvisoryKeys: Set<string>
        /// この transaction が保持できるバッファの上限。
        LimitBytes: int64
    }

module internal Transaction =
    /// 既定の transaction バッファ上限（256MiB）。
    [<Literal>]
    let DefaultLimitBytes = 256L * 1024L * 1024L

    /// UNIQUE 予約キーの keyspace 接頭辞。
    [<Literal>]
    let private ReservationKeyspacePrefix = "@unique:"

    /// 書き込み可能な transaction を作る。
    let create (txnId: TxnId) (snap: Snapshot) =
        {
            TxnId = txnId
            Snapshot = snap
            Buffers = Map.empty
            ApproxBytes = 0L
            Reservations = Map.empty
            AdvisoryKeys = Set.empty
            LimitBytes = DefaultLimitBytes
        }

    /// transaction のバッファ 1スロット（Map ノード・キー配列・行・値を含む）のヒープ上の概算サイズ。
    /// `Entry.managedBytes` は Treap ノードの分も数えるので使わない（バッファは Map）。
    let private slotBytes (keyspace: string) (key: byte array) (slot: SqlValue array option) =
        let rowBytes =
            match slot with
            | Some values -> ValueCodec.managedRowBytes values
            | None -> 0

        int64 keyspace.Length + 48L + 24L + int64 key.Length + int64 rowBytes

    /// 文字列をキーに持つ Map / Set の 1件あたりのヒープ概算サイズ。
    let private stringKeyBytes (key: string) = int64 key.Length * 2L + 48L

    /// 所有権を移す。
    /// キーは Map の順序の根拠、行は read-your-writes が返す値なので、
    /// 呼び出し側が後から配列を書き換えるとバッファが壊れる。
    /// そこでここで複製する。
    let private setSlot
        (keyspace: string)
        (givenKey: byte array)
        (givenSlot: SqlValue array option)
        (txn: Transaction)
        =
        let key = Array.copy givenKey
        let slot = givenSlot |> Option.map SqlValue.copyRow

        let inner =
            match Map.tryFind keyspace txn.Buffers with
            | Some m -> m
            | None -> Map.empty

        let oldBytes =
            inner
            |> Map.tryFind key
            |> Option.map (slotBytes keyspace key)
            |> Option.defaultValue 0L

        { txn with
            Buffers = Map.add keyspace (Map.add key slot inner) txn.Buffers
            ApproxBytes = txn.ApproxBytes - oldBytes + slotBytes keyspace key slot
        }

    /// 値を書き込む（バッファに積む）。
    let put (keyspace: string) (key: byte array) (value: SqlValue array) = setSlot keyspace key (Some value)

    /// 削除を書き込む（バッファに積む）。
    let remove (keyspace: string) (key: byte array) = setSlot keyspace key None

    /// バッファが上限を超えているか。
    let isOverLimit (txn: Transaction) = txn.ApproxBytes > txn.LimitBytes

    /// 上限超過時のエラー。
    let overLimitError (txn: Transaction) =
        sprintf "transaction の書き込みバッファが上限（%d バイト）を超えました" txn.LimitBytes
        |> DbError.capacity

    /// 上限内なら transaction を返し、超えていれば CapacityError。
    let checkLimit (txn: Transaction) =
        if isOverLimit txn then
            err (overLimitError txn)
        else
            ret txn

    /// txn がこのキーへ書いた内容。
    /// 外側の None は未書き込み、内側の None は削除を表す。
    let tryFind (keyspace: string) (key: byte array) (txn: Transaction) =
        txn.Buffers |> Map.tryFind keyspace |> Option.bind (Map.tryFind key)

    /// txn が keyspace に書いた全スロット（LSM のキー昇順）。
    /// Map の構造比較は byte[] を長さ優先で並べるため、ストア走査と同じ `Bytes.compare` で並べ直す。
    let slotsOf (keyspace: string) (txn: Transaction) =
        txn.Buffers
        |> Map.tryFind keyspace
        |> Option.map (Map.toList >> List.sortWith (fun (a, _) (b, _) -> Bytes.compare a b))
        |> Option.defaultValue []

    /// 「(keyspace, キー)」を競合検出用の文字列 1本に畳む。
    /// Map のキーは byte[] でも構造比較で並ぶので、文字列化は一意性を保てる。
    let conflictKey (keyspace: string) (key: byte array) =
        keyspace + ":" + System.Convert.ToBase64String key

    /// 競合検査をしない値を書き込む（統計の鮮度などの助言情報）。
    /// 物理エントリは commit で書くが、`writeKeys` と `LastCommitted` には入れない。
    /// 同じキーを何度書いても `AdvisoryKeys` は 1件分だけを計上する。
    let putAdvisory (keyspace: string) (key: byte array) (value: SqlValue array) (txn: Transaction) =
        let updated = put keyspace key value txn
        let advisoryKey = conflictKey keyspace key

        if Set.contains advisoryKey txn.AdvisoryKeys then
            updated
        else
            { updated with
                AdvisoryKeys = Set.add advisoryKey updated.AdvisoryKeys
                ApproxBytes = updated.ApproxBytes + stringKeyBytes advisoryKey
            }

    /// 競合メッセージ用に `conflictKey` を人が読める形へ縮める。
    /// <remarks>
    /// `conflictKey` は `keyspace + ":" + base64` で、base64 は `:` を含まないため、
    /// 最後の `:` より前が keyspace である。
    /// UNIQUE の予約は `@unique:<索引名>` を keyspace に持つので `UNIQUE <索引名>` と表示する。
    /// </remarks>
    let describeConflictKey (key: string) =
        let space =
            match key.LastIndexOf ':' with
            | -1 -> key
            | i -> key.Substring(0, i)

        if space.StartsWith(ReservationKeyspacePrefix, System.StringComparison.Ordinal) then
            "UNIQUE " + space.Substring ReservationKeyspacePrefix.Length
        else
            space

    /// UNIQUE 索引値の論理予約キー。
    let private uniqueReservationKey (indexName: string) (key: byte array) =
        conflictKey (ReservationKeyspacePrefix + indexName) key

    /// UNIQUE 予約 1件のヒープ上の概算サイズ。
    let private reservationBytes (reservation: string) = stringKeyBytes reservation

    /// UNIQUE 索引値の予約を記録する（同じ値は参照カウントでまとめる）。
    let reserveUnique (indexName: string) (key: byte array) (txn: Transaction) =
        let reservation = uniqueReservationKey indexName key
        let count = txn.Reservations |> Map.tryFind reservation |> Option.defaultValue 0

        { txn with
            Reservations = Map.add reservation (count + 1) txn.Reservations
            ApproxBytes = txn.ApproxBytes + if count = 0 then reservationBytes reservation else 0L
        }

    /// UNIQUE 索引値の予約を 1件解放する。
    /// 存在しない予約は無視する（コミット済み行の旧値を解放する場合など）。
    let releaseUnique (indexName: string) (key: byte array) (txn: Transaction) =
        let reservation = uniqueReservationKey indexName key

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

    /// 競合検出用に「(keyspace, キー)」を文字列 1本に畳んだ集合。
    /// 助言の書き込み（`AdvisoryKeys`）は競合しても正しさに影響しないので含めない。
    let writeKeys (txn: Transaction) =
        let physical =
            txn.Buffers
            |> Map.toList
            |> Seq.collect (fun (ks, m) ->
                m
                |> Map.keys
                |> Seq.map (conflictKey ks)
                |> Seq.filter (fun k -> not (Set.contains k txn.AdvisoryKeys)))
            |> Set.ofSeq

        Set.union physical (txn.Reservations |> Map.keys |> Set.ofSeq)

    /// キーと値の組へ SeqNo を割り当てて Entry にする。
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

    /// keyspace ごとに連続した SeqNo を割り当てる。
    [<TailCall>]
    let rec private numberEntriesByKeyspace (seqNo: SeqNo) (acc: ('a * Entry array) list) =
        function
        | [] -> List.rev acc, seqNo
        | (ks, entries) :: rest ->
            let made = numberEntries seqNo [] entries |> Array.ofList
            numberEntriesByKeyspace (seqNo + uint64 entries.Length) ((ks, made) :: acc) rest

    /// バッファを keyspace ごとに「SeqNo 昇順で採番済みの Entry 配列」に変換する。
    /// 採番は nextSeqNo から 1つずつ採番する。
    /// 決定的な順序にするため keyspace 名 → キーの昇順で採番する
    /// （同じ transaction は常に同じ SeqNo 割当になる）。
    let toEntries (nextSeqNo: SeqNo) (txn: Transaction) =
        txn.Buffers
        |> Map.toList
        |> List.map (fun (ks, m) -> ks, m |> Map.toList)
        |> numberEntriesByKeyspace nextSeqNo []

/// transaction manager の診断用スナップショット（テスト・診断用。挙動には影響しない）。
/// <remarks>
/// 放棄された transaction が `Active` に残ると `OldestActiveSnapshot` が下がり、
/// `LastCommittedKeys` が以後の commit のキーを保持し続ける。
/// その状態を外から観測できるようにする。
/// </remarks>
type internal TransactionStatus =
    {
        NextSeqNo: SeqNo
        LastCommitSeqNo: SeqNo
        ActiveCount: int
        OldestActiveSnapshot: uint64
        LastCommittedKeys: int
        ConflictFloor: SeqNo
    }

/// transaction を管理し、commit order の一意性と write-write 競合を保証する。
type internal TransactionManager =
    {
        /// 次に採番する SeqNo
        NextSeqNo: SeqNo
        /// 次に採番する TxnId
        NextTxnId: TxnId
        /// commit 済み transaction が最後に書いた (keyspace:キー) -> SeqNo。
        /// 競合判定では、active transaction の snapshot より後に書かれた版だけを参照する。
        /// そのため、最古の active snapshot より前の履歴は commit ごとに削除できる。
        /// active transaction がなければ履歴は不要なので、commit 直後に空になる。
        LastCommitted: Map<string, SeqNo>
        /// アクティブな transaction（TxnId -> 開始時の状態）。
        /// 書き込みは `Transaction` 側の不変更新で行い、ここには開始時の値を置く。
        Active: Map<TxnId, Transaction>
        /// 最後に commit された SeqNo（=「DB の現在時刻」）
        LastCommitSeqNo: SeqNo
        /// 1 transaction のバッファ上限（バイト）。
        MaxTransactionBytes: int64
        /// active な transaction の snapshot の多重集合（SeqNo -> 件数）。
        /// 最古の active snapshot を O(log n) で求めるために `Active` と一緒に更新する。
        ActiveSnapshotCounts: Map<SeqNo, int>
        /// 競合検査に使う履歴を破棄した境界（0 は未設定）。
        /// これより古い snapshot の transaction は、破棄済みの履歴と競合し得るので
        /// 書き込みを commit できない（`ConflictError`）。
        ConflictFloor: SeqNo
        /// `LastCommitted` に保持するキー数の上限。
        /// 超えたら今回の commit のキーだけを残し、`ConflictFloor` を進める。
        MaxLastCommittedKeys: int
    }

module internal TransactionManager =
    /// `LastCommitted` に保持するキー数の既定上限。
    [<Literal>]
    let DefaultMaxLastCommittedKeys = 65_536

    /// 初期状態の manager を作る。
    let create () =
        {
            NextSeqNo = 1UL
            NextTxnId = 1UL<txnId>
            LastCommitted = Map.empty
            Active = Map.empty
            LastCommitSeqNo = 0UL
            MaxTransactionBytes = Transaction.DefaultLimitBytes
            ActiveSnapshotCounts = Map.empty
            ConflictFloor = 0UL
            MaxLastCommittedKeys = DefaultMaxLastCommittedKeys
        }

    /// snapshot の多重集合に 1件加える。
    let private addSnapshotCount (snapshot: SeqNo) (counts: Map<SeqNo, int>) =
        counts
        |> Map.change snapshot (function
            | Some n -> Some(n + 1)
            | None -> Some 1)

    /// snapshot の多重集合から 1件減らす（0 なら削除）。
    let private removeSnapshotCount (snapshot: SeqNo) (counts: Map<SeqNo, int>) =
        counts
        |> Map.change snapshot (function
            | Some n when n > 1 -> Some(n - 1)
            | _ -> None)

    /// engine の高水位（最後に採番された SeqNo）に Manager を合わせる。
    /// <remarks>
    /// 失敗した DDL の後始末のように、Manager を経由せず engine へ書かれた SeqNo があっても
    /// 次の採番がそれを巻き戻さないようにする
    /// （巻き戻すと同じキーに同じ SeqNo の版ができ、可視性と GC が曖昧になる）。
    /// </remarks>
    let synchronize (lastSeq: SeqNo) (manager: TransactionManager) =
        let next =
            if lastSeq = System.UInt64.MaxValue then
                lastSeq
            else
                lastSeq + 1UL

        { manager with
            NextSeqNo = max manager.NextSeqNo next
            LastCommitSeqNo = max manager.LastCommitSeqNo lastSeq
        }

    /// 指定した上限で transaction を始める。
    let beginTxnWithLimit (limit: int64 option) (manager: TransactionManager) =
        let snap =
            {
                Snapshot.SeqNo = manager.LastCommitSeqNo
            }

        let txn =
            { Transaction.create manager.NextTxnId snap with
                LimitBytes = Option.defaultValue manager.MaxTransactionBytes limit
            }

        let updated =
            { manager with
                NextTxnId = manager.NextTxnId + 1UL<txnId>
                Active = Map.add manager.NextTxnId txn manager.Active
                ActiveSnapshotCounts = addSnapshotCount snap.SeqNo manager.ActiveSnapshotCounts
            }

        updated, txn

    /// 現在の「DB の時刻」で transaction を始める。
    let beginTxn = beginTxnWithLimit None

    /// 読み取り専用 transaction を始める（`BEGIN READ ONLY`）。
    /// <remarks>
    /// `Active` には入れない（書き込みもしないので commit の競合検査・採番の対象外）。
    /// repeatable read は snapshot 登録が保つ（`ActiveRegistrationKind.ReadOnlyTransaction`）。
    /// TxnId だけは消費する（診断とリースの識別用）。
    /// </remarks>
    let beginReadOnly (manager: TransactionManager) =
        let snap =
            {
                Snapshot.SeqNo = manager.LastCommitSeqNo
            }

        let txn = Transaction.create manager.NextTxnId snap

        { manager with
            NextTxnId = manager.NextTxnId + 1UL<txnId>
        },
        txn

    /// GC の境界になる最古の active snapshot。
    /// active な transaction が無ければ「次の commit で採番される SeqNo」を返す
    /// （現在の最後の commit までは誰も見ないので、古い版を捨てられる）。
    let activeSnapshot (manager: TransactionManager) =
        if not (Map.isEmpty manager.ActiveSnapshotCounts) then
            let oldest, _ = Map.minKeyValue manager.ActiveSnapshotCounts
            oldest
        else if manager.LastCommitSeqNo = System.UInt64.MaxValue then
            manager.LastCommitSeqNo
        else
            manager.LastCommitSeqNo + 1UL

    /// 診断用のスナップショット（テスト・診断用。挙動には影響しない）。
    /// <remarks>
    /// `OldestActiveSnapshot` は GC 境界に使う値（`activeSnapshot` と同じ）。
    /// 放棄された transaction が `Active` に残っていると
    /// `LastCommittedKeys` が以後の commit のキーを保持し続けるため、
    /// その状態を外から観測できるようにする。
    /// </remarks>
    let internal status (manager: TransactionManager) =
        {
            NextSeqNo = manager.NextSeqNo
            LastCommitSeqNo = manager.LastCommitSeqNo
            ActiveCount = manager.Active.Count
            OldestActiveSnapshot = activeSnapshot manager
            LastCommittedKeys = manager.LastCommitted.Count
            ConflictFloor = manager.ConflictFloor
        }

    /// snapshot より後に同じキーへ書かれた履歴を競合キーとして列挙する。
    let private findWriteConflicts (lastCommitted: Map<string, 'a>) (snapSeq: 'a) (txn: Transaction) =
        if Map.isEmpty lastCommitted then
            []
        else
            Transaction.writeKeys txn
            |> Set.toList
            |> List.filter (fun k ->
                match lastCommitted |> Map.tryFind k with
                | Some seq -> seq > snapSeq
                | None -> false)

    /// 今回の commit のキーを履歴へ記録する（UNIQUE 予約を含む）。
    /// 助言の書き込み（`AdvisoryKeys`）は履歴に残さない（競合判定に使わないため）。
    let private updateLastCommittedWith
        (lastCommitted: Map<string, SeqNo>)
        (commitSeq: SeqNo)
        (batches: (string * Entry array) list)
        (txn: Transaction)
        =
        let physical =
            batches
            |> List.fold
                (fun acc (ks, entries) ->
                    entries
                    |> Array.fold
                        (fun acc e ->
                            let k = Transaction.conflictKey ks e.Key

                            if Set.contains k txn.AdvisoryKeys then
                                acc
                            else
                                match acc |> Map.tryFind k with
                                | Some old when old >= e.SeqNo -> acc
                                | _ -> Map.add k e.SeqNo acc)
                        acc)
                lastCommitted

        txn.Reservations
        |> Map.fold
            (fun acc k _ ->
                match acc |> Map.tryFind k with
                | Some old when old >= commitSeq -> acc
                | _ -> Map.add k commitSeq acc)
            physical

    /// バッファに積まれたエントリ数。
    let private bufferedEntryCount (txn: Transaction) =
        txn.Buffers |> Map.fold (fun acc _ entries -> acc + uint64 entries.Count) 0UL

    /// commit で割り当てる SeqNo が `UInt64` の上限を超えるか。
    /// 予約だけの commit も 1つ SeqNo を使う。
    let private seqNoOverflow (manager: TransactionManager) (txn: Transaction) =
        let entries = bufferedEntryCount txn

        let needed =
            if Map.isEmpty txn.Reservations then
                entries
            else
                max entries 1UL

        manager.LastCommitSeqNo = System.UInt64.MaxValue
        || needed > System.UInt64.MaxValue - manager.NextSeqNo

    /// commit の前提（transaction の存在・上限・SeqNo 枯渇）を検査する。
    let private checkCommitPreconditions (txn: Transaction) (manager: TransactionManager) =
        if not (Map.containsKey txn.TxnId manager.Active) then
            err (sprintf "Transaction %d が存在しません" txn.TxnId |> DbError.internalError)
        elif Transaction.isOverLimit txn then
            err (Transaction.overLimitError txn)
        elif seqNoOverflow manager txn then
            err (DbError.capacity "SeqNo が上限（UInt64.MaxValue）に達したため、これ以上 commit できません")
        else
            ret ()

    /// write-write 競合と、競合履歴を保持できないほど古い snapshot を検査する。
    let private checkCommitConflicts (txn: Transaction) (manager: TransactionManager) =
        let conflicting = findWriteConflicts manager.LastCommitted txn.Snapshot.SeqNo txn

        let staleSnapshot =
            txn.Snapshot.SeqNo < manager.ConflictFloor
            && not (Set.isEmpty (Transaction.writeKeys txn))

        if staleSnapshot then
            sprintf "Transaction %d の snapshot は競合履歴の保持上限を超えて古いため、commit できません（新しい transaction でやり直してください）" txn.TxnId
            |> DbError.conflict
            |> err
        elif not (List.isEmpty conflicting) then
            let examples =
                conflicting
                |> List.truncate 3
                |> List.map Transaction.describeConflictKey
                |> String.concat ", "

            let more = if conflicting.Length > 3 then ", ..." else ""

            sprintf "Transaction %d が key %d 件と write-write 競合しました（例: %s%s）" txn.TxnId conflicting.Length examples more
            |> DbError.conflict
            |> err
        else
            ret ()

    /// この commit に割り当てる SeqNo。
    let private allocateCommitSeq (txn: Transaction) (manager: TransactionManager) (allocatedNext: SeqNo) =
        if Map.isEmpty txn.Reservations then
            allocatedNext - 1UL
        else
            max (allocatedNext - 1UL) (manager.LastCommitSeqNo + 1UL)

    /// commit した transaction を active から外した manager。
    let private withoutActive (txn: Transaction) (manager: TransactionManager) =
        { manager with
            Active = Map.remove txn.TxnId manager.Active
            ActiveSnapshotCounts = removeSnapshotCount txn.Snapshot.SeqNo manager.ActiveSnapshotCounts
        }

    /// 今回の commit より後に必要な履歴だけを残す。
    let private boundedHistory
        (txn: Transaction)
        (manager: TransactionManager)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        (gcThreshold: SeqNo)
        =
        if gcThreshold > commitSeq then
            Map.empty
        else
            updateLastCommittedWith manager.LastCommitted commitSeq batches txn
            |> Map.filter (fun _ seq -> seq >= gcThreshold)

    /// 履歴が上限を超えたら今回分だけ残し、`ConflictFloor` を commitSeq へ進める。
    let private cappedHistory
        (txn: Transaction)
        (manager: TransactionManager)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        (unbounded: Map<string, SeqNo>)
        =
        if unbounded.Count > manager.MaxLastCommittedKeys then
            updateLastCommittedWith Map.empty commitSeq batches txn, max manager.ConflictFloor commitSeq
        else
            unbounded, manager.ConflictFloor

    /// commit する。
    /// 1. transaction 開始時の snapshot より後に、同じキーへの commit があれば競合とする。
    /// 2. 競合がなければ SeqNo を割り当て、今回の書き込みを `LastCommitted` に記録する。
    /// 3. active transaction のうち最も古い snapshot を境界に、不要になった履歴を削除する。
    ///    各 transaction が競合を検出するには、自分の snapshot より後の履歴だけあればよい。
    ///    active transaction がなければ、今回の履歴も不要なので直ちに削除する。
    ///    履歴を残し続けると、書き込まれたすべてのキーがメモリに蓄積する。
    /// 返り値の Entry 配列を StorageEngine に渡すと、書き込みが DB に反映される。
    let commit (txn: Transaction) (manager: TransactionManager) =
        checkCommitPreconditions txn manager
        >>= fun () ->
            checkCommitConflicts txn manager
            >>= fun () ->
                let batches, allocatedNext = Transaction.toEntries manager.NextSeqNo txn
                let commitSeq = allocateCommitSeq txn manager allocatedNext
                let staged = withoutActive txn manager

                let gcThreshold =
                    activeSnapshot
                        { staged with
                            LastCommitSeqNo = commitSeq
                        }

                let unbounded = boundedHistory txn manager batches commitSeq gcThreshold

                let lastCommitted, conflictFloor =
                    cappedHistory txn manager batches commitSeq unbounded

                let updated =
                    { staged with
                        NextSeqNo = commitSeq + 1UL
                        LastCommitted = lastCommitted
                        LastCommitSeqNo = commitSeq
                        ConflictFloor = conflictFloor
                    }

                ret (updated, commitSeq, batches)

    /// TxnId だけで active から外す。
    /// <remarks>
    /// 接続が Close されずに捨てられた場合、finalizer は TxnId しか分からない
    /// （`Transaction` は接続側にあり、もう触れない）。
    /// 存在しない TxnId は何もしない（既に commit / abort 済みでも安全）。
    /// </remarks>
    let abortId (txnId: TxnId) (manager: TransactionManager) =
        match Map.tryFind txnId manager.Active with
        | Some txn ->
            { manager with
                Active = Map.remove txnId manager.Active
                ActiveSnapshotCounts = removeSnapshotCount txn.Snapshot.SeqNo manager.ActiveSnapshotCounts
            }
        | None -> manager

    /// transaction を破棄する（abort）。
    /// バッファは捨てられるので DB には何も残らない。
    let abort (txn: Transaction) (manager: TransactionManager) = abortId txn.TxnId manager

/// 同じ DB を指す root 表記の揺れ（相対・絶対・末尾の /）を吸収する。
module internal RootKey =
    /// 正規化済みのroot（プロセス内で開いたDBの数だけ増える）。
    let private cache =
        System.Collections.Concurrent.ConcurrentDictionary<string, string> System.StringComparer.Ordinal

    /// root の表記揺れ（相対・絶対・末尾の /）を吸収する。
    /// 登録・解除のたびに`Path.GetFullPath`を呼ばないよう、結果を覚える。
    let normalize (root: string) =
        if System.String.IsNullOrEmpty root then
            ""
        else
            match cache.TryGetValue root with
            | true, key -> key
            | _ ->
                let key =
                    match protect (fun () -> System.IO.Path.GetFullPath root) with
                    | Ok full -> System.IO.Path.TrimEndingDirectorySeparator full
                    | Error _ -> root

                cache.TryAdd(root, key) |> ignore
                key

/// snapshot 登録の種別。
/// <remarks>
/// GC の境界（`OldestExcept`）にはすべての登録を使う。
/// 一方、DDL の実行可否は文を跨いで残る書き込み可能な明示 transaction だけで判定する（`TransactionExists`）。
/// 読み取り専用 transaction は書き込まないので DDL を拒否しない（長いレポートが DDL を止めない）。
/// 文の実行中の登録は `RootRuntime` の共有ロックを保持しているので、
/// DDL の排他（書き込みロック）はその完了を待てる。
/// </remarks>
[<RequireQualifiedAccess>]
type internal ActiveRegistrationKind =
    /// BEGIN から COMMIT / ROLLBACK まで続く明示 transaction。
    | Transaction
    /// 読み取り専用の明示 transaction（`BEGIN READ ONLY`）。
    /// 書き込みも commit もしないので DDL を拒否しない。
    | ReadOnlyTransaction
    /// 文の実行中（読み取り・暗黙 transaction）だけ存在する登録。
    | Statement

/// 進行中 transaction の snapshot 登録 1件。
/// <remarks>
/// 1つの登録に対して、それを参照するリース（`RegistrationLease`）が複数存在しうる。
/// リースが1つでも残っていれば transaction は利用中なので、その snapshot の登録を維持する。
/// リースごとに生存トークンを付け、最後のトークンが GC で回収されたときに登録を解除する。
/// 登録を解除しないと、使われていない snapshot が残り、同じ root の DDL が `ConflictError` で拒否され続ける。
/// トークンは `obj()` の参照等価。
/// Core は `mutable` / `ref` を 0件に保つ規約なので、連番カウンタではなく参照等価のオブジェクトを鍵にする。
/// </remarks>
type internal ActiveRegistration
    internal (root: string, kind: ActiveRegistrationKind, unregister: ActiveRegistration -> unit) =
    /// 生存しているリースのトークン。
    let handles = System.Collections.Concurrent.ConcurrentDictionary<obj, byte>()

    /// 正規化済みの root。
    member _.Root = root

    /// 登録の種別（DDL の可否判定に使う）。
    member _.Kind = kind

    /// リースの生存を登録し、解除に使うトークンを返す。
    member _.Attach() =
        let token = obj ()
        handles.[token] <- 0uy
        token

    /// リースの解除。
    /// 戻り値は「これが最後の 1本だった」かどうか。
    member _.Detach(token: obj) =
        handles.TryRemove token |> ignore
        handles.IsEmpty

    /// 登録を解除する（登録先のレジストリを保持している）。
    member this.Unregister() = unregister this

/// DB ごとの active transaction の snapshot を集約する。
/// <remarks>
/// GC の境界は「最古の active snapshot」なので、
/// 同じ root に複数の store / 接続があり、その 1つで長い transaction を走らせている場合も、
/// その snapshot を考慮しないと compaction がまだ必要な版を捨ててしまう
/// （`TransactionManager` は接続側の状態だけでは分からない）。
/// 複数プロセスからの同時アクセスは非対応なので、DB ごとの表で十分。
/// 永続化もしない（再オープン後の transaction は存在しない）。
/// </remarks>
type private SnapshotRegistry() =
    /// 正規化した root -> (登録 -> snapshot)。
    /// 空になった bucket も残す（削除との競合で登録が消えるのを避ける。
    /// 数はプロセス内で開いたDBの数だけ）。
    let byRoot =
        System.Collections.Concurrent.ConcurrentDictionary<
            string,
            System.Collections.Concurrent.ConcurrentDictionary<ActiveRegistration, uint64>
         >
            System.StringComparer.Ordinal

    /// 正規化済み key の bucket を取る。
    let snapshotBucket (key: string) =
        byRoot.GetOrAdd(key, fun _ -> System.Collections.Concurrent.ConcurrentDictionary<ActiveRegistration, uint64>())

    /// snapshot を登録し、解除に使う登録を返す。
    /// <remarks>
    /// bucket を削除しないので gate は不要である（登録・解除は ConcurrentDictionary で競合しない）。
    /// 列挙中に見落とした登録は自分より新しい snapshot なので、GC 境界は古い側（安全側）に倒れる。
    /// </remarks>
    member this.Register(root: string, snapshot: uint64, kind: ActiveRegistrationKind) =
        let key = RootKey.normalize root
        let registration = ActiveRegistration(key, kind, fun reg -> this.Unregister reg)
        (snapshotBucket key).[registration] <- snapshot
        registration

    /// 登録を解除する（commit 成功・rollback・Close・最後の接続の GC）。
    /// 解除し忘れても「版を余分に残す」側にしか倒れない（安全側）。
    member _.Unregister(registration: ActiveRegistration) =
        match byRoot.TryGetValue registration.Root with
        | true, inner -> inner.TryRemove registration |> ignore
        | _ -> ()

    /// その root で active な snapshot の最小値。
    /// registration に自分の登録を渡すと、これから commit する transaction 自身を除外できる。
    member _.OldestExcept(root: string, registration: ActiveRegistration option) =
        let key = RootKey.normalize root

        match byRoot.TryGetValue key with
        | true, inner ->
            inner
            |> Seq.fold
                (fun acc pair ->
                    let isSelf =
                        match registration with
                        | Some reg -> System.Object.ReferenceEquals(reg, pair.Key)
                        | None -> false

                    if isSelf then
                        acc
                    else
                        match acc with
                        | Some current -> Some(min current pair.Value)
                        | None -> Some pair.Value)
                None
        | _ -> None

    /// その root に明示 transaction の登録が残っているか（DDL の可否判定）。
    /// registration に自分の登録を渡すと除外できる。
    /// <remarks>
    /// GC 境界の `OldestExcept` と違い、文の実行中だけの登録（読み取り・暗黙 transaction）
    /// と読み取り専用 transaction（`ReadOnlyTransaction`）は数えない。
    /// それらは書き込まないか `RootRuntime` の共有ロックを保持しているので、
    /// DDL が完了を待つか、読み取りは DDL と交差しない。
    /// 文を跨いで残る書き込み可能な明示 transaction だけは待つと止まるため、拒否する対象にする。
    /// </remarks>
    member _.TransactionExists(root: string, registration: ActiveRegistration option) =
        let key = RootKey.normalize root

        match byRoot.TryGetValue key with
        | true, inner ->
            inner
            |> Seq.exists (fun pair ->
                let isSelf =
                    match registration with
                    | Some reg -> System.Object.ReferenceEquals(reg, pair.Key)
                    | None -> false

                not isSelf && pair.Key.Kind = ActiveRegistrationKind.Transaction)
        | _ -> false

    /// その root の登録数（診断・テスト用）。
    member _.Count(root: string) =
        let key = RootKey.normalize root

        match byRoot.TryGetValue key with
        | true, inner -> inner.Count
        | _ -> 0

/// 進行中 transaction の登録の生存に結び付いたリース。
/// <remarks>
/// `TxnState.Lease` が持ち、接続（`Session`）が Close されずに捨てられても、
/// GC された時点で（その登録のリースが最後の 1本なら）登録を外す。
/// finalizer が走るのは「その接続がもう使えない」状態なので、
/// まだ commit できる transaction を誤って解放することはない。
/// 明示的に終わらせた場合は登録が先に外れているので何もしない（解除は冪等）。
/// 未解放のまま GC された場合は、二度と commit できない transaction が
/// `TransactionManager.Active` に残るため、`onAbandon` で通知する。
/// 通知側（`DatabaseHost`）はロックを取らずにキューへ積み、次の書き込みで回収する。
/// </remarks>
type internal RegistrationLease(registration: ActiveRegistration, ?onAbandon: unit -> unit) =
    /// このリースの生存トークン。
    let token = registration.Attach()

    /// リースのトークンを外し、最後の 1本なら登録も解除する。
    let releaseLease () =
        if registration.Detach token then
            registration.Unregister()
            true
        else
            false

    /// 登録そのもの（`ExecState.ActiveRegistration` へ渡す）。
    member _.Registration = registration

    /// このリースの登録を外す。
    /// 最後の 1本なら registry からも消える。二重呼び出しは無害。
    member _.Release() = releaseLease () |> ignore

    override _.Finalize() =
        protect (fun () ->
            if releaseLease () then
                onAbandon |> Option.iter (fun signal -> signal ()))
        |> ignore

/// DB ごとの RootRuntime と active snapshot 登録。
/// `RowStore` が所有し、Session 間で共有する。
type internal RootRuntime() =
    /// DDL（排他）と文の実行（共有）を分けるロック。
    let gate =
        new System.Threading.ReaderWriterLockSlim(System.Threading.LockRecursionPolicy.SupportsRecursion)

    /// 進行中 transaction の snapshot 登録。
    let snapshots = SnapshotRegistry()

    /// 書込みに成功した SeqNo の高水位。
    /// 失敗した DDL で `ExecState` が捨てられても、flush 済みの SeqNo を再利用しないために残す。
    /// 同期ストアは Version を公開しないため、これが唯一の記録になる。
    let mutable seqNoHighWater = 0UL

    let rec advanceSeqNoHighWaterLoop (seq: uint64) (current: uint64) =
        if seq > current then
            let seen =
                System.Threading.Interlocked.CompareExchange(&seqNoHighWater, seq, current)

            if seen <> current then
                advanceSeqNoHighWaterLoop seq seen

    /// 書込みに成功した SeqNo の高水位。
    member _.SeqNoHighWater = System.Threading.Volatile.Read(&seqNoHighWater)

    /// SeqNo の高水位を後退させずに進める。
    member _.AdvanceSeqNoHighWater(seq: uint64) =
        advanceSeqNoHighWaterLoop seq (System.Threading.Volatile.Read(&seqNoHighWater))

    /// 書き込み系（文の実行と commit）の共有ロック。
    /// 既にこのスレッドがロックを持っていれば何もしない
    /// （DDL の内部 commit・入れ子の commit）。
    member _.WithShared(f: unit -> 'r) =
        if gate.IsReadLockHeld || gate.IsWriteLockHeld then
            f ()
        else
            gate.EnterReadLock()

            try
                f ()
            finally
                gate.ExitReadLock()

    /// DDL の排他ロック。
    /// 書き込み中の文があれば終わるまで待つ。
    member _.WithExclusive(f: unit -> 'r) =
        if gate.IsWriteLockHeld then
            f ()
        else
            gate.EnterWriteLock()

            try
                f ()
            finally
                gate.ExitWriteLock()

    member _.Register(root: string, snapshot: uint64, kind: ActiveRegistrationKind) =
        snapshots.Register(root, snapshot, kind)

    member _.Unregister(registration: ActiveRegistration) = snapshots.Unregister registration

    member _.OldestExcept(root: string, registration: ActiveRegistration option) =
        snapshots.OldestExcept(root, registration)

    /// その root の active snapshot 登録数（診断・テスト用）。
    member _.SnapshotCount(root: string) = snapshots.Count root

    /// 文を跨ぐ明示 transaction の登録が残っているか（DDL の可否判定）。
    member _.TransactionExists(root: string, registration: ActiveRegistration option) =
        snapshots.TransactionExists(root, registration)
