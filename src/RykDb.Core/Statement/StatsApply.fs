// ===========================================================================
// StatsApply — ANALYZE結果のカタログへの適用（DDL後の整合を保つ）。
// 依存: Catalog / ExecState
// ===========================================================================

namespace RykDb.Core

module internal StatsApply =
    /// テーブルの列名が収集時と一致するか（大文字小文字は区別しない）。
    let private sameColumns (stats: TableStats) (defn: TableDefinition) =
        let current = defn.Columns |> List.map _.Name.ToLowerInvariant()
        let analyzed = stats.Columns |> List.map _.Name.ToLowerInvariant()
        current = analyzed

    /// 収集開始時点の統計の増分を返す（無ければ0）。
    let private changesAtCollect (table: string) (c: Catalog) =
        Catalog.findStats table c |> Option.map _.Changes |> Option.defaultValue 0L

    /// 収集開始後の変更行数を求める（現在値が前回より小さければ現在値）。
    let private changesSinceCollectOf (table: string) (baseline: Catalog) (current: Catalog) =
        let now = changesAtCollect table current
        let before = changesAtCollect table baseline
        if now < before then now else now - before

    /// 現在のカタログに適用できる統計だけを残す。
    let private applicableStatsOf (baseline: Catalog) (stats: TableStats list) (state: ExecState) =
        stats
        |> List.choose (fun s ->
            match Catalog.findTable s.Table state.Catalog with
            | Some defn when sameColumns s defn ->
                let liveIndexes =
                    Catalog.indexesOf s.Table state.Catalog |> List.map _.IndexName |> Set.ofList

                Some
                    { s with
                        Changes = changesSinceCollectOf s.Table baseline state.Catalog
                        Indexes = s.Indexes |> List.filter (fun i -> Set.contains i.Name liveIndexes)
                    }
            | _ -> None)

    /// 適用可能な統計をカタログへ畳み込む。
    let private catalogWithStats (stats: TableStats list) (catalog: Catalog) =
        stats |> List.fold (fun c s -> Catalog.addStats s c) catalog

    /// 収集済みの統計を最新のカタログへ適用して保存する（短いwriteGateの内側で実行する）。
    /// <remarks>
    /// 収集のあいだにDDLが入り得る。テーブルが消えた場合と、
    /// 列が変わった場合（ALTER）は、その統計を破棄する
    /// （古い列名の統計を残すと、最適化が誤った列を参照する）。
    /// `Changes` は収集開始後のcommit分だけを残す
    /// （`baseline` は収集を始めた時点のカタログ。収集前の古い行数は0に戻る）。
    /// </remarks>
    let apply (baseline: Catalog) (stats: TableStats list) (state: ExecState) =
        let applicable = applicableStatsOf baseline stats state
        let nextCatalog = catalogWithStats applicable state.Catalog

        ExecState.saved nextCatalog state
        |> Result.map (ExecState.clearStatsDeltas (applicable |> List.map _.Table))
