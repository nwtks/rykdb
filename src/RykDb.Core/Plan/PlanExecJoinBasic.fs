// ===========================================================================
// PlanExecJoinBasic — 入れ子ループ・ハッシュ・マージ結合の実行。
// 依存: DbError / ExecContext / JoinPlan / OpsJoinHash / OpsJoinMerge / OpsJoinNested
// ===========================================================================

namespace RykDb.Core

module internal PlanExecJoinBasic =
    /// 入れ子ループ結合を実行する。
    let private execNestedLoopJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        let args =
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                RightSchema = frame.RightSchema
                Right = right
                On = frame.On
            }

        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> OpsJoinNested.innerJoin args
        | JoinKind.Left -> OpsJoinNested.leftJoin args

    /// 左をbuildするINNERハッシュ結合。
    let private innerHashBuildLeft (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinHash.innerJoinHashBuildLeft
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                LeftExprs = keys.LeftExprs
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                RightExprs = keys.RightExprs
                FloatKeys = keys.FloatKeys
                Residual = keys.Residual
            }

    /// 右をbuildするINNERハッシュ結合。
    let private innerHashBuildRight (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinHash.innerJoinHash
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                LeftExprs = keys.LeftExprs
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                RightExprs = keys.RightExprs
                FloatKeys = keys.FloatKeys
                Residual = keys.Residual
            }

    /// INNERハッシュ結合をbuild側で振り分ける。
    let private execInnerHashJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        match frame.BuildSide with
        | HashBuildLeft -> innerHashBuildLeft ctx frame keys left right
        | HashBuildRight -> innerHashBuildRight ctx frame keys left right

    /// LEFTハッシュ結合を実行する（常に右をbuildする）。
    let private execLeftHashJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinHash.leftJoinHash
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                LeftExprs = keys.LeftExprs
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                RightExprs = keys.RightExprs
                FloatKeys = keys.FloatKeys
                Residual = keys.Residual
            }

    /// 結合キーが確定したハッシュ結合をINNER/LEFT別に実行する。
    let private hashJoinOfKeys (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> execInnerHashJoin ctx frame keys left right
        | JoinKind.Left -> execLeftHashJoin ctx frame keys left right

    /// ハッシュ結合を実行する（結合キーの確認と種類別の振り分け）。
    let private execHashJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Keys with
        | Some keys -> hashJoinOfKeys ctx frame keys left right
        | None -> DbError.internalError "ハッシュ結合に結合キーがありません" |> err

    /// INNERマージ結合を実行する。
    let private execInnerMergeJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinMerge.innerJoinMerge
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                Residual = keys.Residual
            }

    /// LEFTマージ結合を実行する。
    let private execLeftMergeJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinMerge.leftJoinMerge
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                Residual = keys.Residual
            }

    /// 結合キーが確定したマージ結合をINNER/LEFT別に実行する。
    let private mergeJoinOfKeys (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> execInnerMergeJoin ctx frame keys left right
        | JoinKind.Left -> execLeftMergeJoin ctx frame keys left right

    /// マージ結合を実行する（結合キーの確認と種類別の振り分け）。
    let private execMergeJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Keys with
        | Some keys -> mergeJoinOfKeys ctx frame keys left right
        | None -> DbError.internalError "マージ結合に結合キーがありません" |> err

    /// 結合アルゴリズムを選んで実行する。
    let execJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Algorithm with
        | JoinAlgorithm.NestedLoop -> execNestedLoopJoin ctx frame left right
        | JoinAlgorithm.HashJoin -> execHashJoin ctx frame left right
        | JoinAlgorithm.IndexNestedLoop _ -> DbError.internalError "index nested loopはJoinIndexLeftFrameで実行します" |> err
        | JoinAlgorithm.MergeJoin -> execMergeJoin ctx frame left right
