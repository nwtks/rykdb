// ===========================================================================
// ScanMethod — 統計/規則ベースの走査方法選択と公開入口。
// 依存: Catalog / Expr / Logical / ScanBounds / ScanMethodCandidates / ScanMethodImplication / ScanMethodStats
// ===========================================================================

namespace RykDb.Core

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module internal ScanMethod =
    /// 索引引きの行数見積りに掛ける係数。
    /// 非被覆索引はヒット行ごとに主キーlookupが必要なので、
    /// 行数が表の1/4を超えるなら全走査を優先する（保守的な既定値）。
    [<Literal>]
    let private IndexLookupCostFactor = 4.0

    /// 同点時の走査方法の優先順位（等値 → 範囲 → 全走査）。
    let private scanMethodRank =
        function
        | ScanMethod.PkLookup _ -> 0
        | ScanMethod.PkPrefixScan _ -> 1
        | ScanMethod.PkInLookup _ -> 1
        | ScanMethod.PkPrefixInLookup _ -> 1
        | ScanMethod.IndexLookup _ -> 1
        | ScanMethod.IndexInLookup _ -> 1
        | ScanMethod.RangeScan _
        | ScanMethod.RangeScanDesc _
        | ScanMethod.PkPrefixRangeScan _
        | ScanMethod.IndexRangeScan _
        | ScanMethod.IndexRangeScanDesc _ -> 2
        | ScanMethod.SeqScan -> 3

    /// 統計選択で比較する走査方法の候補を列挙する。
    let private candidateMethodsOf
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        =
        [
            for indexDef, values in ScanMethodCandidates.indexEqualityCandidates b catalog predicates tn do
                yield ScanMethod.IndexLookup(indexDef.IndexName, Array.ofList values)

            for method in ScanMethodCandidates.indexRangeCandidates b catalog predicates tn do
                yield method

            for method in ScanMethodCandidates.inLookupCandidates b catalog predicates tn pkNames do
                yield method

            match ScanBounds.pkPrefixOf b predicates tn pkNames with
            | Some method -> yield method
            | None -> ()

            match ScanBounds.pkPrefixRangeOf b predicates tn pkNames with
            | Some method -> yield method
            | None -> ()

            match ScanMethodCandidates.pkPrefixInOf b predicates tn pkNames with
            | Some method -> yield method
            | None -> ()

            match pkNames with
            | [ pk ] ->
                match ScanBounds.pkRangeOf b predicates tn pk with
                | Some method -> yield method
                | None -> ()
            | _ -> ()
        ]

    /// 推定行数と同点時の優先順で最良の候補を選ぶ。
    let private bestMethodOf
        (statsOf: string -> TableStats option)
        (catalog: Catalog)
        (stats: TableStats)
        (b: TableBinding)
        (predicates: Expr list)
        (candidates: ScanMethod list)
        =
        candidates
        |> List.map (fun method -> method, ScanMethodStats.scanRowsOfStats statsOf catalog stats b predicates method)
        |> List.sortBy (fun (method, rows) -> rows, scanMethodRank method)
        |> List.tryHead

    /// 統計に基づく走査方法の選択。
    let private chooseScanMethodWithStats
        (statsOf: string -> TableStats option)
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        (stats: TableStats)
        =
        match ScanBounds.pkLookupOf b predicates tn pkNames with
        | Some m -> ret m
        | None ->
            let candidates = candidateMethodsOf b catalog predicates tn pkNames
            let best = bestMethodOf statsOf catalog stats b predicates candidates

            match best with
            | Some(method, rows) when rows <= 1.0 || rows * IndexLookupCostFactor < float stats.RowCount -> ret method
            | _ -> ret ScanMethod.SeqScan

    /// IN引き・主キー範囲・索引/全走査の順に選ぶ規則ベースの末尾。
    let private legacyIndexOrRangeOf
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        =
        match ScanMethodCandidates.inLookupCandidates b catalog predicates tn pkNames with
        | method :: _ -> ret method
        | [] ->
            match pkNames with
            | [ pk ] ->
                match ScanBounds.pkRangeOf b predicates tn pk with
                | Some m -> ret m
                | None -> ret (ScanMethodCandidates.indexOrSeqOf b catalog predicates tn)
            | _ -> ret (ScanMethodCandidates.indexOrSeqOf b catalog predicates tn)

    /// 統計が無いときの従来の規則ベース選択。
    let private chooseScanMethodLegacy (b: TableBinding) (catalog: Catalog) (predicates: Expr list) =
        let tn = ScanBounds.refName b
        let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)

        match ScanBounds.pkLookupOf b predicates tn pkNames with
        | Some m -> ret m
        | None ->
            match ScanMethodCandidates.pkPrefixInOf b predicates tn pkNames with
            | Some m -> ret m
            | None ->
                match ScanBounds.pkPrefixRangeOf b predicates tn pkNames with
                | Some m -> ret m
                | None ->
                    match ScanBounds.pkPrefixOf b predicates tn pkNames with
                    | Some m -> ret m
                    | None -> legacyIndexOrRangeOf b catalog predicates tn pkNames

    /// WHEREから等価条件を探して走査方法を決める。
    /// 統計があるときは索引候補の推定行数と表の行数を比較し、
    /// 索引が十分に絞れない場合は全走査を選ぶ。
    let chooseScanMethod
        (statsOf: string -> TableStats option)
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        =
        let tn = ScanBounds.refName b
        let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)

        match statsOf tn with
        | Some stats when stats.RowCount > 0L -> chooseScanMethodWithStats statsOf b catalog predicates tn pkNames stats
        | _ -> chooseScanMethodLegacy b catalog predicates
