// ===========================================================================
// TransactionManager — commit順序・write-write競合検出・履歴GC。
// ===========================================================================

namespace RykDb.Core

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
