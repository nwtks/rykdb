// ===========================================================================
// TransactionHistory — commit履歴の更新・GC・上限超過時の破棄。
// 依存: KeyHistory / Transaction / TransactionTypes
// ===========================================================================

namespace RykDb.Core

module internal TransactionHistory =
    /// commit履歴の現在値（managerから渡す）。
    type HistoryState =
        {
            LastCommitted: Map<string, SeqNo>
            RangeHistory: Map<string, KeyHistory option>
            ConflictFloor: SeqNo
            HistoryGcThreshold: SeqNo
        }

    /// 競合キー文字列からkeyspaceとbase64キー部分に分ける。
    let private splitConflictKey (key: string) =
        match key.LastIndexOf ':' with
        | -1 -> None
        | i -> Some(key.Substring(0, i), key.Substring(i + 1))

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

    /// 境界より古い履歴を両方から捨てたもの。
    let private filterOldHistoryBoth ((flat, byKs): HistoryPair) (gcThreshold: SeqNo) =
        let flat' = flat |> Map.filter (fun _ seq -> seq >= gcThreshold)

        let byKs' =
            byKs
            |> Map.map (fun _ tree -> KeyHistory.filterSeq gcThreshold tree)
            |> Map.filter (fun _ tree -> tree.IsSome)

        flat', byKs'

    /// 今回のcommitのキーを両方の履歴へ記録する（UNIQUE予約を含む）。
    /// 助言の書き込み（`AdvisoryKeys`）は履歴に残さない（競合判定に使わないため）。
    let private historyWithOf
        (txn: Transaction)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        ((flat, byKs): HistoryPair)
        =
        let flat', byKs' =
            batches
            |> List.fold (fun acc (ks, entries) -> entries |> Array.fold (recordEntrySeqBoth ks txn) acc) (flat, byKs)

        txn.Reservations
        |> Map.fold (fun acc k _ -> recordReservationSeqBoth commitSeq acc k) (flat', byKs')

    /// 今回のcommitより後に必要な履歴だけを残す。
    /// `HistoryGcThreshold` が変わらない間は、前回のfilterで境界より古いキーが
    /// 残っていないため全件filterを省略する。
    let private boundedHistory
        (txn: Transaction)
        (state: HistoryState)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        (gcThreshold: SeqNo)
        =
        if gcThreshold > commitSeq then
            (Map.empty, Map.empty), gcThreshold
        elif gcThreshold <= state.HistoryGcThreshold then
            historyWithOf txn batches commitSeq (state.LastCommitted, state.RangeHistory), state.HistoryGcThreshold
        else
            let updated =
                historyWithOf txn batches commitSeq (state.LastCommitted, state.RangeHistory)

            filterOldHistoryBoth updated gcThreshold, gcThreshold

    /// 上限超過時に今回分だけ残した履歴とConflictFloor。
    let private capHistory
        (txn: Transaction)
        (state: HistoryState)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        =
        historyWithOf txn batches commitSeq (Map.empty, Map.empty), max state.ConflictFloor commitSeq

    /// 今回のcommit後の履歴・ConflictFloor・適用したGC境界。
    let updateAfterCommit
        (txn: Transaction)
        (batches: (string * Entry array) list)
        (commitSeq: SeqNo)
        (gcThreshold: SeqNo)
        (state: HistoryState)
        (maxLastCommittedKeys: int)
        =
        let unbounded, thresholdAfter =
            boundedHistory txn state batches commitSeq gcThreshold

        if (fst unbounded).Count > maxLastCommittedKeys then
            let capped, conflictFloor = capHistory txn state batches commitSeq

            {
                LastCommitted = fst capped
                RangeHistory = snd capped
                ConflictFloor = conflictFloor
                HistoryGcThreshold = commitSeq
            }
        else
            {
                LastCommitted = fst unbounded
                RangeHistory = snd unbounded
                ConflictFloor = state.ConflictFloor
                HistoryGcThreshold = thresholdAfter
            }
