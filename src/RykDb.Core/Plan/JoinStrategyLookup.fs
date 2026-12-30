// ===========================================================================
// JoinStrategyLookup — 結合の右側を引く主キー・索引の選択と候補収集。
// 依存: JoinLookup / JoinLookupCandidate / Logical / Schema / SqlName / TableSchema / TableStats
// ===========================================================================

namespace RykDb.Core

module internal JoinStrategyLookup =
    /// 結合キーと候補列が同じ集合か（大文字小文字を無視）。
    let private joinLookupCovers (keyNames: string list) (cols: string list) =
        List.length cols = List.length keyNames
        && cols |> List.forall (fun c -> keyNames |> List.exists (SqlName.equal c))
        && keyNames |> List.forall (fun k -> cols |> List.exists (SqlName.equal k))

    /// キー長に対応するprefix NDVを返す（欠けていれば最大値）。
    let private joinLookupNdvOf (keyNames: string list) (c: JoinLookupCandidate) =
        c.PrefixNDV
        |> List.tryItem (List.length keyNames - 1)
        |> Option.defaultValue System.Int64.MaxValue

    /// 索引候補をprefix NDV最小で選ぶ。
    let private indexLookupFor (candidates: JoinLookupCandidate list) (keyNames: string list) =
        candidates
        |> List.choose (fun c ->
            let prefix = List.truncate (List.length keyNames) c.Columns

            if joinLookupCovers keyNames prefix then
                Some(joinLookupNdvOf keyNames c, c.Lookup, prefix)
            else
                None)
        |> List.sortBy (fun (ndv, _, _) -> ndv)
        |> List.tryPick (fun (_, lookup, cols) -> Some(lookup, cols))

    /// 主キー候補を選ぶ。
    let private primaryLookupFor (candidates: JoinLookupCandidate list) (keyNames: string list) =
        candidates
        |> List.tryFind (fun c -> c.Lookup = JoinLookup.PrimaryKey && joinLookupCovers keyNames c.Columns)
        |> Option.map (fun pk -> pk.Lookup, pk.Columns)

    /// 右を引く方法を選ぶ（主キー優先・索引はprefix NDV最小）。
    /// 計画側の `JoinOrderCost.bestIndexFor` と実行側の `chooseJoinAlgorithmWith` が同じ判定を使う。
    let joinLookupFor (candidates: JoinLookupCandidate list) (keyNames: string list) =
        match primaryLookupFor candidates keyNames with
        | Some pk -> Some pk
        | None -> indexLookupFor candidates keyNames

    /// 主キー候補を作る。
    let private pkCandidateOf (rightTable: TableSchema) =
        let pkNames =
            rightTable.PrimaryKey |> List.map (fun i -> rightTable.Columns.[i].Name)

        if List.isEmpty pkNames then
            []
        else
            [
                {
                    Lookup = JoinLookup.PrimaryKey
                    Columns = pkNames
                    PrefixNDV = []
                }
            ]

    /// 索引候補のprefix NDVを統計から引く。
    let private prefixNdvOf (statsOf: string -> TableStats option) (rightName: string) (idx: IndexSchema) =
        statsOf rightName
        |> Option.bind (fun stats -> stats.Indexes |> List.tryFind (fun i -> SqlName.equal i.Name idx.Name))
        |> Option.map _.PrefixNDV
        |> Option.defaultValue []

    /// 索引候補を作る。
    let private indexCandidatesOf (statsOf: string -> TableStats option) (rightName: string) (rightTable: TableSchema) =
        rightTable.Indexes
        |> List.map (fun idx ->
            {
                Lookup = JoinLookup.Index idx.Name
                Columns = idx.Columns
                PrefixNDV = prefixNdvOf statsOf rightName idx
            })

    /// 主キーと索引の候補を集める。
    let lookupCandidatesOf (statsOf: string -> TableStats option) (rightName: string) (rightTable: TableSchema) =
        pkCandidateOf rightTable @ indexCandidatesOf statsOf rightName rightTable
