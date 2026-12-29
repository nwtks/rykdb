// ===========================================================================
// CostRowsContext — 行数見積りで使う統計取得関数の文脈切り替え。
// 依存: ExecContext / Logical / PlannedQuery / TableStats
// ===========================================================================

namespace RykDb.Core

module internal CostRowsContext =
    /// 実行に影響しないラッパを剥がして走査元テーブルを探す（末尾再帰）。
    [<TailCall>]
    let rec private baseScanTableOf =
        function
        | Logical.Scan(name, _) -> Some name
        | Logical.Project(_, child)
        | Logical.Filter(_, child)
        | Logical.Sort(_, child)
        | Logical.Distinct child
        | Logical.Having(_, _, _, child)
        | Logical.Limit(_, _, child) -> baseScanTableOf child
        | _ -> None

    /// 派生テーブルの列の統計。
    /// 内側の別名（例: `d`）はどの文脈にも登録されないため、
    /// 派生計画の走査元テーブルの統計で代用する（射影が同名の列なら一致する）。
    let private derivedStatsOf (plan: PlannedQuery) (name: string) =
        match ExecContext.statsOf name plan.Context with
        | Some stats -> Some stats
        | None ->
            match baseScanTableOf plan.Tree with
            | Some baseName -> ExecContext.statsOf baseName plan.Context
            | None -> None

    /// ONを評価する統計取得関数（内側Derivedの文脈をfallbackに）。
    /// ONは外側の列と内側の列を参照するが、内側の別名は右部分木の文脈でしか
    /// 解決できないため、外側で見つからなければ内側の統計へ回す。
    let statsOfWithDerived (statsOf: string -> TableStats option) =
        function
        | Logical.Derived plan ->
            fun name ->
                match statsOf name with
                | Some stats -> Some stats
                | None -> derivedStatsOf plan name
        | _ -> statsOf

    /// 実行文脈から統計取得関数を作る。
    let statsOfContext (ctx: ExecContext) (name: string) = ExecContext.statsOf name ctx
