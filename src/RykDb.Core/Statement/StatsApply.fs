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

    /// 現行のテーブル定義に合わせて統計1件を調整する（適用できなければNone）。
    let private applicableStatsOfTable (baseline: Catalog) (state: ExecState) (s: TableStats) =
        match Catalog.findTable s.Table state.Catalog with
        | Some defn when sameColumns s defn ->
            let liveIndexes =
                Catalog.indexesOf s.Table state.Catalog |> List.map _.IndexName |> Set.ofList

            Some
                { s with
                    Changes = changesSinceCollectOf s.Table baseline state.Catalog
                    Indexes = s.Indexes |> List.filter (fun i -> Set.contains i.Name liveIndexes)
                }
        | _ -> None

    /// 現在のカタログに適用できる統計だけを残す。
    let private applicableStatsOf (baseline: Catalog) (stats: TableStats list) (state: ExecState) =
        stats |> List.choose (applicableStatsOfTable baseline state)

    /// 適用可能な統計をカタログへ畳み込む。
    let private catalogWithStats (stats: TableStats list) (catalog: Catalog) =
        stats |> List.fold (fun c s -> Catalog.addStats s c) catalog

    /// 収集済みの統計を最新のカタログへ適用して保存する（短いwriteGateの内側で実行する）。
    let apply (baseline: Catalog) (stats: TableStats list) (state: ExecState) =
        result {
            let applicable = applicableStatsOf baseline stats state
            let nextCatalog = catalogWithStats applicable state.Catalog
            let! next = ExecState.saved nextCatalog state
            return ExecState.clearStatsDeltas (applicable |> List.map _.Table) next
        }
