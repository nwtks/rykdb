// ===========================================================================
// ScanMethodStats — 統計に基づく走査方法候補の行数見積り。
// 依存: Catalog / CostRows / CostRowsScan / Logical / Predicate / ScanBounds
// ===========================================================================

namespace RykDb.Core

module internal ScanMethodStats =
    /// テーブル統計の列統計を引く。
    let private columnStatsOf (stats: TableStats) (name: string) =
        stats.Columns |> List.tryFind (fun c -> SqlName.equal c.Name name)

    /// MCVに載っている単一値の実測行数。
    let private mcvRowsOf (stats: TableStats) (indexDef: IndexDefinition) (values: SqlValue array) =
        if values.Length = 1 then
            indexDef.Columns
            |> List.tryHead
            |> Option.bind (columnStatsOf stats)
            |> Option.bind (fun column ->
                column.Mcv
                |> List.tryFind (fun (value, _) -> value = SqlLiteral.toSqlLiteral values.[0])
                |> Option.map (snd >> float))
        else
            None

    /// 索引prefix NDVからの推定行数。
    let private ndvRowsOf (stats: TableStats) (indexDef: IndexDefinition) (values: SqlValue array) (rows: float) =
        stats.Indexes
        |> List.tryFind (fun i -> SqlName.equal i.Name indexDef.IndexName)
        |> Option.bind (fun i -> i.PrefixNDV |> List.tryItem (values.Length - 1))
        |> Option.filter (fun ndv -> ndv > 0L)
        |> Option.map (fun ndv -> rows / float ndv)

    /// 索引の等値引きの推定行数（MCV → 索引prefix NDV → 既定値の順）。
    let private indexLookupRowsOfStats (stats: TableStats) (indexDef: IndexDefinition) (values: SqlValue array) =
        let rows = float stats.RowCount

        if rows <= 0.0 || values.Length = 0 then
            rows
        else
            let mcvRows = mcvRowsOf stats indexDef values
            let ndvRows = ndvRowsOf stats indexDef values rows
            let estimate = mcvRows |> Option.orElse ndvRows |> Option.defaultValue (rows / 10.0)
            max 1.0 (min rows estimate)

    /// 述語全体を適用した後の推定行数。
    let private filteredRowsOf (statsOf: string -> TableStats option) (b: TableBinding) (predicates: Expr list) =
        let rows =
            statsOf (ScanBounds.refName b)
            |> Option.map (fun s -> float s.RowCount)
            |> Option.defaultValue 0.0

        match Predicate.joinConjuncts predicates with
        | None -> rows
        | Some predicate ->
            CostRows.estimateRowsWith
                statsOf
                (Logical.Filter(predicate, Logical.Scan(ScanBounds.refName b, ScanMethod.SeqScan)))

    /// 走査方法1つの推定行数。
    let scanRowsOfStats
        (statsOf: string -> TableStats option)
        (catalog: Catalog)
        (stats: TableStats)
        (b: TableBinding)
        (predicates: Expr list)
        =
        function
        | ScanMethod.PkLookup _ -> 1.0
        | ScanMethod.PkPrefixScan(columns, _) -> CostRowsScan.pkPrefixRowsOf (float stats.RowCount) stats columns
        | ScanMethod.PkPrefixRangeScan _
        | ScanMethod.PkPrefixInLookup _ -> filteredRowsOf statsOf b predicates
        | ScanMethod.PkInLookup keys ->
            if stats.RowCount <= 0L then
                0.0
            else
                min (float stats.RowCount) (max 1.0 (float keys.Length))
        | ScanMethod.IndexInLookup(indexName, keys) ->
            match Catalog.findIndex indexName catalog with
            | Some indexDef ->
                keys
                |> Array.sumBy (fun values -> indexLookupRowsOfStats stats indexDef values)
                |> min (float stats.RowCount)
            | None ->
                if stats.RowCount <= 0L then
                    0.0
                else
                    max 1.0 (float stats.RowCount / 10.0)
        | ScanMethod.IndexLookup(indexName, values) ->
            match Catalog.findIndex indexName catalog with
            | Some indexDef -> indexLookupRowsOfStats stats indexDef values
            | None ->
                if stats.RowCount <= 0L then
                    0.0
                else
                    max 1.0 (float stats.RowCount / 10.0)
        | ScanMethod.RangeScan _
        | ScanMethod.RangeScanDesc _
        | ScanMethod.IndexRangeScan _
        | ScanMethod.IndexRangeScanDesc _ -> filteredRowsOf statsOf b predicates
        | ScanMethod.SeqScan -> float stats.RowCount
