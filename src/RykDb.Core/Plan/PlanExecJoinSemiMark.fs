// ===========================================================================
// PlanExecJoinSemiMark — セミ・アンチ結合とマーク結合の実行。
// 依存: DbError / ExecAccess / ExecContext / Expr / JoinPlan / OpsJoinMarkHash / OpsJoinMarkKeyed / OpsJoinMarkNested / OpsJoinSemiAnti / PlanExecJoinIndexed / PlanExecScan / Schema / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal PlanExecJoinSemiMark =
    /// 索引引きで右へ要求する列マスク（走査のマスク + residualの参照列）。
    let private semiRightMask (ctx: ExecContext) (frame: SemiAntiFrame) (keys: JoinKeys) =
        PlanExecJoinIndexed.lookupRightMask ctx frame.RightSchema frame.RightScan keys.Residual

    /// 索引引きの結果をセミ/アンチ結合へ渡す。
    let private semiJoinWithLookup
        (frame: SemiAntiFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookup: Row -> Result<Op, DbError>)
        =
        OpsJoinSemiAnti.semiJoinIndexed
            {
                IsAnti = frame.IsAnti
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = frame.LeftKeyIndices
                RightSchema = frame.RightSchema
                Residual = keys.Residual
                LookupRows = lookup
            }

    /// 主キー引きのセミ/アンチ結合。
    let private execSemiAntiByPrimaryKey
        (ctx: ExecContext)
        (frame: SemiAntiFrame)
        (left: Op)
        (keys: JoinKeys)
        (rightCtx: ExecContext)
        (rightName: string)
        =
        let mask = semiRightMask ctx frame keys

        semiJoinWithLookup frame left keys (fun keyValues ->
            ExecAccess.byPrimaryKeyMasked rightCtx rightName keyValues mask)

    /// 索引引きのセミ/アンチ結合。
    let private execSemiAntiByIndex
        (ctx: ExecContext)
        (frame: SemiAntiFrame)
        (left: Op)
        (keys: JoinKeys)
        (rightCtx: ExecContext)
        (rightName: string)
        (indexName: string)
        =
        let mask = semiRightMask ctx frame keys

        ExecAccess.indexAccessMasks rightCtx rightName indexName mask
        >>= fun (scanMask, fetchMask) ->
            semiJoinWithLookup
                frame
                left
                keys
                (PlanExecScan.lookupIndexRows rightCtx rightName indexName scanMask fetchMask)

    /// ハッシュセミ/アンチ結合。
    let private execSemiAntiHash (ctx: ExecContext) (frame: SemiAntiFrame) (left: Op) (right: Op) (keys: JoinKeys) =
        OpsJoinSemiAnti.semiJoinHash
            {
                Budget = ctx.Budget
                IsAnti = frame.IsAnti
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                On = frame.On
                Residual = keys.Residual
            }

    /// 結合キーが確定したセミ/アンチ結合をアルゴリズム別に実行する。
    let private semiAntiJoinOfKeys
        (ctx: ExecContext)
        (frame: SemiAntiFrame)
        (left: Op)
        (right: Op)
        (rightCtx: ExecContext)
        (keys: JoinKeys)
        =
        match frame.Algorithm, frame.RightName with
        | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey, Some rightName ->
            execSemiAntiByPrimaryKey ctx frame left keys rightCtx rightName
        | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index indexName), Some rightName ->
            execSemiAntiByIndex ctx frame left keys rightCtx rightName indexName
        | JoinAlgorithm.HashJoin, _ -> execSemiAntiHash ctx frame left right keys
        | _ ->
            OpsJoinSemiAnti.semiJoin
                {
                    Budget = ctx.Budget
                    IsAnti = frame.IsAnti
                    LeftSchema = frame.LeftSchema
                    Left = left
                    RightSchema = frame.RightSchema
                    Right = right
                    On = frame.On
                }

    /// セミ/アンチ結合を実行する（結合キーの確認とアルゴリズム別の振り分け）。
    let execSemiAntiJoin (ctx: ExecContext) (frame: SemiAntiFrame) (left: Op) (right: Op) =
        let rightCtx = defaultArg frame.RightContext ctx

        match frame.Keys with
        | Some keys -> semiAntiJoinOfKeys ctx frame left right rightCtx keys
        | None ->
            OpsJoinSemiAnti.semiJoin
                {
                    Budget = ctx.Budget
                    IsAnti = frame.IsAnti
                    LeftSchema = frame.LeftSchema
                    Left = left
                    RightSchema = frame.RightSchema
                    Right = right
                    On = frame.On
                }

    /// ハッシュマーク結合を実行する。
    let private execMarkHash (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) (keys: JoinKeys) =
        OpsJoinMarkHash.markJoinHash
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                WhereOn = frame.WhereOn
                Residual = keys.Residual
                KeyOn = frame.KeyOn
                NullKey = frame.NullKey
            }

    /// INキー引きのマーク結合を実行する。
    let private execMarkKeyed
        (ctx: ExecContext)
        (frame: MarkJoinFrame)
        (left: Op)
        (right: Op)
        (inKeys: JoinKeys)
        (keyOn: Expr)
        (nullKey: Expr)
        =
        OpsJoinMarkKeyed.markJoinKeyed
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = inKeys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = inKeys.RightIndices
                WhereOn = frame.WhereOn
                KeyOn = keyOn
                NullKey = nullKey
            }

    /// 入れ子ループのマーク結合を実行する。
    let private execMarkNested (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        OpsJoinMarkNested.markJoin
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                RightSchema = frame.RightSchema
                Right = right
                WhereOn = frame.WhereOn
                KeyOn = frame.KeyOn
                NullKey = frame.NullKey
            }

    /// 結合キーが無い場合のマーク結合をINキー引き／入れ子ループへ振り分ける。
    let private markJoinKeyedOrNested (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        match frame.InKeys, frame.KeyOn, frame.NullKey with
        | Some inKeys, Some keyOn, Some nullKey -> execMarkKeyed ctx frame left right inKeys keyOn nullKey
        | _ -> execMarkNested ctx frame left right

    /// 結合キーが確定したマーク結合をアルゴリズム別に実行する。
    let private markJoinOfKeys (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) (keys: JoinKeys) =
        match frame.Algorithm with
        | JoinAlgorithm.HashJoin -> execMarkHash ctx frame left right keys
        | _ -> execMarkNested ctx frame left right

    /// マーク結合を実行する（結合キーの確認とアルゴリズム別の振り分け）。
    let execMarkJoin (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        match frame.Keys with
        | Some keys -> markJoinOfKeys ctx frame left right keys
        | None -> markJoinKeyedOrNested ctx frame left right
