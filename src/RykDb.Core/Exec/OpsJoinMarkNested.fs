// ===========================================================================
// OpsJoinMarkNested — 入れ子ループ版マーク結合と退避時のブロック走査入口。
// 依存: EvalPrepare / Expr / JoinKeyCodec / Op / OpsJoinMarkBlock / OpsJoinMarkTypes / Schema / SpillSpool
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinMarkNested =
    /// 左ブロック1行分のマーカーを求める素材。
    type private MarkProbe =
        {
            WhereResolve: Prepared
            WhereOn: Expr
            KeyResolve: Prepared option
            KeyOn: Expr option
            NullResolve: Prepared option
            NullKey: Expr option
            RightRows: Row array
        }

    /// 右の1行を読んで、左1行の一致 / NULLフラグを更新する（配列版の走査）。
    [<TailCall>]
    let rec private markScanRow (probe: MarkProbe) (lrow: Row) (i: int) (matched: bool) (hasUnknown: bool) =
        if matched then
            DbOk(true, hasUnknown)
        elif i >= probe.RightRows.Length then
            DbOk(matched, hasUnknown)
        else
            match
                OpsJoinMarkBlock.classifyMarkRow
                    probe.WhereResolve
                    probe.WhereOn
                    probe.KeyResolve
                    probe.KeyOn
                    probe.NullResolve
                    probe.NullKey
                    lrow
                    probe.RightRows.[i]
            with
            | DbOk OpsJoinMarkBlock.MarkMiss -> markScanRow probe lrow (i + 1) matched hasUnknown
            | DbOk OpsJoinMarkBlock.MarkMatched -> markScanRow probe lrow (i + 1) true hasUnknown
            | DbOk OpsJoinMarkBlock.MarkUnknown -> markScanRow probe lrow (i + 1) matched true
            | DbErr e -> DbErr e

    /// マーク結合の本体の1ステップ（右はメモリ上の配列、`Op.ofState` 用）。
    let rec private markJoinStep (probeObj: obj) (curObj: obj) =
        let probe = unbox<MarkProbe> probeObj
        let cur = unbox<Op> curObj

        match Op.next cur with
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpRow(lrow, lnext) ->
            match markScanRow probe lrow 0 false false with
            | DbOk(matched, hasUnknown) ->
                OpStep.OpRow(
                    Array.append lrow [| OpsJoinMarkBlock.markValue matched hasUnknown |],
                    Op.ofState probeObj (box lnext) markJoinStep
                )
            | DbErr e -> OpStep.OpError e

    /// マーク結合の本体（右はメモリ上の配列）。
    let private markJoinRows (probe: MarkProbe) (cur: Op) =
        Op.ofState (box probe) (box cur) markJoinStep

    /// マーク結合で使う3つの評価器をまとめて準備する。
    let private markResolves (ctx: MarkNestedContext) =
        let joined = Schema.concat ctx.LeftSchema ctx.RightSchema
        let whereResolve = EvalPrepare.prepare joined [ ctx.WhereOn ]
        let keyResolve = ctx.KeyOn |> Option.map (fun p -> EvalPrepare.prepare joined [ p ])

        let nullResolve =
            ctx.NullKey |> Option.map (fun p -> EvalPrepare.prepare joined [ p ])

        whereResolve, keyResolve, nullResolve

    /// メモリ版の走査素材を組み立てる。
    let private markProbeOf (ctx: MarkNestedContext) (rightRows: Row array) =
        let whereResolve, keyResolve, nullResolve = markResolves ctx

        {
            WhereResolve = whereResolve
            WhereOn = ctx.WhereOn
            KeyResolve = keyResolve
            KeyOn = ctx.KeyOn
            NullResolve = nullResolve
            NullKey = ctx.NullKey
            RightRows = rightRows
        }

    /// メモリに収まった右で入れ子ループを回す。
    let private markNestedMemory (ctx: MarkNestedContext) (rightRows: Row array) =
        ret (markJoinRows (markProbeOf ctx rightRows) ctx.Left)

    /// 退避した右をブロック読み込みする。
    let private markNestedSpilled (ctx: MarkNestedContext) (spool: RowSpool) =
        let whereResolve, keyResolve, nullResolve = markResolves ctx

        let run =
            OpsJoinMarkBlock.markBlockRunOf
                ctx.Budget
                spool
                whereResolve
                ctx.WhereOn
                keyResolve
                ctx.KeyOn
                nullResolve
                ctx.NullKey

        ret (OpsJoinMarkBlock.markBlockOp run ctx.Left)

    /// マーク結合（入れ子ループ。右が退避したらブロック単位で流す）。
    let markJoin (ctx: MarkNestedContext) =
        let exprs = ctx.WhereOn :: (Option.toList ctx.KeyOn @ Option.toList ctx.NullKey)

        JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema exprs
        >>= fun () ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> markNestedMemory ctx rightRows
                | spool -> markNestedSpilled ctx spool
