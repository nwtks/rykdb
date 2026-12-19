// ===========================================================================
// TransactionConflict — commit時の競合検出（write-write / 範囲 / 読み取り依存・SERIALIZABLE）とエラー生成。
// 依存: DbError / KeyHistory / Snapshot / Transaction
// ===========================================================================

namespace RykDb.Core

module internal TransactionConflict =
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

    /// 読み取り範囲の境界を(KeyHistory.rangeScan用の境界キー, 排他か)へ変換する。
    let private boundOf =
        function
        | KeyBound.Unbounded -> None, false
        | KeyBound.Inclusive b -> Some b, false
        | KeyBound.Exclusive b -> Some b, true

    /// snapshotより後に、txnが読んだ範囲内のキーへ書かれた競合を列挙する。
    /// 戻り値は(競合キー, 走査したキー数)。
    /// keyspace別履歴を使い、範囲を持つkeyspaceのキーだけを走査する。
    let private findRangeConflicts (rangeHistory: Map<string, KeyHistory option>) (txn: Transaction) =
        let ranges = Transaction.readRanges txn

        if List.isEmpty ranges then
            [], 0
        else
            let byKeyspace = ranges |> List.groupBy (fun r -> r.Keyspace) |> Map.ofList

            let targets =
                byKeyspace
                |> Map.toList
                |> List.choose (fun (keyspace, ranges) ->
                    rangeHistory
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
    let private findReadConflicts
        (lastCommitted: Map<string, SeqNo>)
        (lastWriteByKeyspace: Map<string, SeqNo>)
        (rangeHistory: Map<string, KeyHistory option>)
        (txn: Transaction)
        =
        if Set.isEmpty (Transaction.writeKeys txn) then
            [], 0
        else
            let keyConflicts =
                Transaction.readKeys txn
                |> Set.filter (fun k ->
                    match lastCommitted |> Map.tryFind k with
                    | Some seq -> isConflictAfter txn.Snapshot.SeqNo seq
                    | None -> false)

            let scopeConflicts =
                Transaction.readScopes txn
                |> Set.filter (fun ks ->
                    match lastWriteByKeyspace |> Map.tryFind ks with
                    | Some seq -> isConflictAfter txn.Snapshot.SeqNo seq
                    | None -> false)

            let rangeConflicts, scanned = findRangeConflicts rangeHistory txn

            Set.unionMany [ keyConflicts; scopeConflicts; Set.ofList rangeConflicts ]
            |> Set.toList
            |> fun conflicts -> conflicts, scanned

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
    let private isStaleSnapshot (conflictFloor: SeqNo) (txn: Transaction) =
        txn.Snapshot.SeqNo < conflictFloor
        && not (Set.isEmpty (Transaction.writeKeys txn))

    /// write-write競合、読み取り依存の競合、履歴を保持できない古いsnapshotを検査する。
    let checkCommitConflicts
        (lastCommitted: Map<string, SeqNo>)
        (rangeHistory: Map<string, KeyHistory option>)
        (lastWriteByKeyspace: Map<string, SeqNo>)
        (conflictFloor: SeqNo)
        (txn: Transaction)
        =
        let conflicting = findWriteConflicts lastCommitted txn.Snapshot.SeqNo txn

        let readConflicting, scanned =
            findReadConflicts lastCommitted lastWriteByKeyspace rangeHistory txn

        if isStaleSnapshot conflictFloor txn then
            staleSnapshotError txn
        elif not (List.isEmpty conflicting) then
            conflictError txn conflicting
        elif not (List.isEmpty readConflicting) then
            integrityConflictError txn readConflicting
        else
            ret scanned
