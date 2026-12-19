// ===========================================================================
// JoinBuildTypes — 結合計画で共有する型と小さな補助。
// 依存: CostModel / JoinBuild / ScanPlanner
// ===========================================================================

namespace RykDb.Core

/// 結合順に従って結合を積むときの静的な入力。
type internal JoinOrderInput =
    {
        Bindings: SourceBinding list
        Scans: Logical array
        JoinPredicates: (Set<string> * Expr) array
        OnPredicates: (int * Set<string> * Expr) list
        UnmovableOns: (int * Expr) list
        ByName: Map<string, int>
    }

/// INNER JOIN区間の結合順解析に必要な入力（`buildSteps` の再帰で不変）。
type internal SegmentInput =
    {
        Ctx: ExecContext
        Bindings: SourceBinding list
        Scans: Logical array
        Estimates: float array
        Estimate: Logical -> float
        StatsOf: string -> TableStats option
        EdgeSelectivity: Expr -> float option
        JoinPredicates: (Set<string> * Expr) array
    }

/// INNER JOIN区間の結合順を決める材料（区間全体で1回だけ計算する）。
type internal SegmentPlan =
    {
        Edges: JoinOrderEdge list
        OnPredicates: (int * Set<string> * Expr) list
        UnmovableOns: (int * Expr) list
        CanReorder: bool
        WorkMemBytes: float
    }

module internal JoinBuildTypes =
    /// 束縛の参照名（小文字）。
    let nameOfBinding (bindings: SourceBinding list) (i: int) = JoinBuild.lowerName bindings.[i]

    /// 結合順を並べ替えてよいJoinか。
    /// `CROSS JOIN` は `ON TRUE` のINNERと同じなのでINNERと一緒に扱う。
    let isReorderableJoin =
        function
        | JoinKind.Inner
        | JoinKind.Cross -> true
        | JoinKind.Left -> false

    /// 区間に含まれるFROM位置（先頭 + INNER JOIN）。
    let allTablesOf (inner: (int * JoinClause) list) = 0 :: (inner |> List.map fst)

    /// FROM位置を別名（小文字）で引ける表へ変換する。
    let allByNameOf (input: SegmentInput) (allTables: int list) =
        allTables
        |> List.map (fun i -> JoinBuild.lowerName input.Bindings.[i], i)
        |> Map.ofList

    /// コスト見積もり用のJoinItemを並べる。
    let allItemsOf (input: SegmentInput) (allTables: int list) =
        allTables
        |> List.map (fun i -> JoinBuild.joinItem input.StatsOf i input.Scans.[i] input.Estimates.[i] input.Bindings.[i])

    /// スキーマから走査順を求める。
    let scanOrderOf (schema: TableSchema) (acc: Logical) =
        ScanPlanner.scanOrder (fun _ -> Some schema) acc

    /// 初期スキーマの行バイト数。
    let initialRowBytesOf (accSchema: Schema) =
        CostModel.rowBytesOfTypes (accSchema.Columns |> Seq.map _.DataType)
