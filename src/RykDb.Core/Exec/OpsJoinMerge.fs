// ===========================================================================
// OpsJoinMerge — マージ結合のメインループと一致グループの交叉結合。
// 依存: DbError / EvalPrepare / JoinKeyCodec / Op / OpsJoinMergeSpool / Schema / SpillSpool
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinMerge =
    /// 右を外側・左を内側に流すときの固定設定。
    type private MergeRightOuterConfig =
        {
            Run: MergeJoinRun
            LSpool: RowSpool
            RSpool: RowSpool
            LNext: OpsJoinMergeSpool.MergeSide
            RNext: OpsJoinMergeSpool.MergeSide
            LeftRows: Row array
            Matched: bool array
        }

    /// 右を外側・左を内側に流すときの状態。
    type private MergeRightOuterState =
        | RightRows of Op
        | LeftRow of Row * Op * int
        | UnmatchedLeft of int

    /// 左を外側・右を内側に流すときの固定設定（右がメモリ上の配列）。
    type private MergeLeftOuterConfig =
        {
            Run: MergeJoinRun
            LSpool: RowSpool
            RSpool: RowSpool
            LNext: OpsJoinMergeSpool.MergeSide
            RNext: OpsJoinMergeSpool.MergeSide
            RightRows: Row array
        }

    /// 左を外側・右を内側に流すときの状態。
    type private MergeLeftOuterState =
        | LeftRows of Op
        | RightRow of Row * Op * int * bool

    /// 両側退避で左をブロック単位に溜めるときの固定設定。
    type private MergeBlockedConfig =
        {
            Run: MergeJoinRun
            LSpool: RowSpool
            RSpool: RowSpool
            LNext: OpsJoinMergeSpool.MergeSide
            RNext: OpsJoinMergeSpool.MergeSide
            BlockSize: int
        }

    /// 両側退避のブロック処理の状態。
    type private MergeBlockedState =
        | BlockLoadLeft of Op * Row list
        | BlockOpenRight of Op * Row array * bool array
        | BlockRightRow of Op * Row array * bool array * Op
        | BlockLeftInBlock of Op * Row array * bool array * Row * Op * int
        | BlockUnmatched of Op * Row array * bool array * int

    /// マージ結合のメインループ。
    let rec private mergeJoinLoop
        (run: MergeJoinRun)
        (lside: OpsJoinMergeSpool.MergeSide)
        (rside: OpsJoinMergeSpool.MergeSide)
        =
        match lside, rside with
        | OpsJoinMergeSpool.MergeStart _, _ ->
            OpsJoinMergeSpool.advanceMergeSide (fun lnext -> mergeJoinLoop run lnext rside) lside
        | _, OpsJoinMergeSpool.MergeStart _ ->
            OpsJoinMergeSpool.advanceMergeSide (fun rnext -> mergeJoinLoop run lside rnext) rside
        | OpsJoinMergeSpool.MergeDone, _ -> OpsJoinMergeSpool.mergeDrainOp rside
        | _, OpsJoinMergeSpool.MergeDone ->
            if not run.IsLeft then
                OpsJoinMergeSpool.mergeDrainOp lside
            else
                match lside with
                | OpsJoinMergeSpool.MergeAt(lrow, _) ->
                    OpsJoinMergeSpool.advanceMergeLeft
                        true
                        (OpsJoinMergeSpool.mergeJoinPaddedOf run)
                        (fun lnext _ -> mergeJoinLoop run lnext OpsJoinMergeSpool.MergeDone)
                        lside
                        OpsJoinMergeSpool.MergeDone
                        lrow
                | _ -> Op.Empty
        | OpsJoinMergeSpool.MergeAt(lrow, _), OpsJoinMergeSpool.MergeAt(rrow, _) ->
            OpsJoinMergeSpool.stepMerge
                run
                (OpsJoinMergeSpool.mergeJoinPaddedOf run)
                (mergeJoinEmitGroup run)
                (mergeJoinLoop run)
                lside
                rside
                lrow
                rrow

    /// マージ結合で一致したグループを出力する。
    and private mergeJoinEmitGroup
        (run: MergeJoinRun)
        (lspool: RowSpool)
        (rspool: RowSpool)
        (lnext: OpsJoinMergeSpool.MergeSide)
        (rnext: OpsJoinMergeSpool.MergeSide)
        =
        match lspool, rspool with
        | RowSpool.Memory leftRows, RowSpool.Disk _ ->
            match SpillSpool.reopenKeep run.Context.Budget.Scope rspool with
            | Ok rrows ->
                let matched =
                    if run.IsLeft then
                        Array.create leftRows.Length false
                    else
                        [||]

                let config =
                    {
                        Run = run
                        LSpool = lspool
                        RSpool = rspool
                        LNext = lnext
                        RNext = rnext
                        LeftRows = leftRows
                        Matched = matched
                    }

                Op.ofState (box config) (box (RightRows rrows)) mergeJoinRightOuterStep
            | Error e -> OpsJoinMergeSpool.errorOpOf e
        | _, RowSpool.Memory rightRows ->
            match SpillSpool.reopenKeep run.Context.Budget.Scope lspool with
            | Ok lrows ->
                let config =
                    {
                        Run = run
                        LSpool = lspool
                        RSpool = rspool
                        LNext = lnext
                        RNext = rnext
                        RightRows = rightRows
                    }

                Op.ofState (box config) (box (LeftRows lrows)) mergeJoinLeftOuterStep
            | Error e -> OpsJoinMergeSpool.errorOpOf e
        | RowSpool.Disk _, RowSpool.Disk _ ->
            match SpillSpool.loadSpoolLimited run.Context.Budget.Work rspool with
            | Ok(Some rightRows) ->
                match SpillSpool.reopenKeep run.Context.Budget.Scope lspool with
                | Ok lrows ->
                    let config =
                        {
                            Run = run
                            LSpool = lspool
                            RSpool = rspool
                            LNext = lnext
                            RNext = rnext
                            RightRows = rightRows
                        }

                    Op.ofState (box config) (box (LeftRows lrows)) mergeJoinLeftOuterStep
                | Error e -> OpsJoinMergeSpool.errorOpOf e
            | Ok None ->
                match SpillSpool.reopenKeep run.Context.Budget.Scope lspool with
                | Ok lrows ->
                    let config =
                        {
                            Run = run
                            LSpool = lspool
                            RSpool = rspool
                            LNext = lnext
                            RNext = rnext
                            BlockSize = 64
                        }

                    Op.ofState (box config) (box (BlockLoadLeft(lrows, []))) mergeJoinBlockedStep
                | Error e -> OpsJoinMergeSpool.errorOpOf e
            | Error e -> OpsJoinMergeSpool.errorOpOf e

    /// 右を外側に1回流し、メモリ上の左行を内側で突き合わせるステップ本体。
    /// `LEFT` では一致しなかった左行を最後にNULL拡張する。
    and private mergeJoinRightOuterStep (configObj: obj) (stateObj: obj) =
        let config = unbox<MergeRightOuterConfig> configObj
        let state = unbox<MergeRightOuterState> stateObj
        let run = config.Run

        let resume s =
            Op.ofState configObj (box s) mergeJoinRightOuterStep

        match state with
        | RightRows rrows ->
            match Op.next rrows with
            | OpStep.OpError e ->
                OpsJoinMergeSpool.forgetSpoolsOf run config.LSpool config.RSpool
                OpStep.OpError e
            | OpStep.OpDone ->
                OpsJoinMergeSpool.forgetSpoolsOf run config.LSpool config.RSpool

                if run.IsLeft then
                    Op.next (resume (UnmatchedLeft 0))
                else
                    Op.next (mergeJoinLoop run config.LNext config.RNext)
            | OpStep.OpRow(rrow, rrest) -> Op.next (resume (LeftRow(rrow, rrest, 0)))
        | LeftRow(rrow, rrest, i) ->
            if i >= config.LeftRows.Length then
                Op.next (resume (RightRows rrest))
            else
                match OpsJoinMergeSpool.mergeJoinPairOf run config.LeftRows.[i] rrow with
                | DbOk(Some joined) ->
                    if run.IsLeft then
                        config.Matched.[i] <- true

                    OpStep.OpRow(joined, resume (LeftRow(rrow, rrest, i + 1)))
                | DbOk None -> mergeJoinRightOuterStep configObj (box (LeftRow(rrow, rrest, i + 1)))
                | DbErr e -> OpStep.OpError e
        | UnmatchedLeft i ->
            if i >= config.LeftRows.Length then
                Op.next (mergeJoinLoop run config.LNext config.RNext)
            elif config.Matched.[i] then
                mergeJoinRightOuterStep configObj (box (UnmatchedLeft(i + 1)))
            else
                OpStep.OpRow(OpsJoinMergeSpool.mergeJoinPaddedOf run config.LeftRows.[i], resume (UnmatchedLeft(i + 1)))

    /// 左を1回流し、右の配列を内側で突き合わせるステップ本体。
    and private mergeJoinLeftOuterStep (configObj: obj) (stateObj: obj) =
        let config = unbox<MergeLeftOuterConfig> configObj
        let state = unbox<MergeLeftOuterState> stateObj
        let run = config.Run

        let resume s =
            Op.ofState configObj (box s) mergeJoinLeftOuterStep

        match state with
        | LeftRows lrows ->
            match Op.next lrows with
            | OpStep.OpError e ->
                OpsJoinMergeSpool.forgetSpoolsOf run config.LSpool config.RSpool
                OpStep.OpError e
            | OpStep.OpDone ->
                OpsJoinMergeSpool.forgetSpoolsOf run config.LSpool config.RSpool
                Op.next (mergeJoinLoop run config.LNext config.RNext)
            | OpStep.OpRow(lrow, lrest) -> Op.next (resume (RightRow(lrow, lrest, 0, false)))
        | RightRow(lrow, lrest, j, rmatched) ->
            if j >= config.RightRows.Length then
                if run.IsLeft && not rmatched then
                    OpStep.OpRow(OpsJoinMergeSpool.mergeJoinPaddedOf run lrow, resume (LeftRows lrest))
                else
                    mergeJoinLeftOuterStep configObj (box (LeftRows lrest))
            else
                match OpsJoinMergeSpool.mergeJoinPairOf run lrow config.RightRows.[j] with
                | DbOk(Some joined) -> OpStep.OpRow(joined, resume (RightRow(lrow, lrest, j + 1, true)))
                | DbOk None -> mergeJoinLeftOuterStep configObj (box (RightRow(lrow, lrest, j + 1, rmatched)))
                | DbErr e -> OpStep.OpError e

    /// 両側が退避したとき、左をブロックに溜め右をブロックごとに1回流すステップ本体。
    /// I/OはO((左行数 / ブロック行数) × 右行数)に減る。
    /// 出力順は右行優先で、`LEFT` の未一致左行はブロック末尾でNULL拡張する。
    and private mergeJoinBlockedStep (configObj: obj) (stateObj: obj) =
        let config = unbox<MergeBlockedConfig> configObj
        let state = unbox<MergeBlockedState> stateObj
        let run = config.Run

        let resume s =
            Op.ofState configObj (box s) mergeJoinBlockedStep

        let blockOf acc =
            let lblock = List.rev acc |> List.toArray

            let matched =
                if run.IsLeft then
                    Array.create lblock.Length false
                else
                    [||]

            lblock, matched

        match state with
        | BlockLoadLeft(lrows, acc) ->
            if acc.Length >= config.BlockSize then
                let lblock, matched = blockOf acc
                Op.next (resume (BlockOpenRight(lrows, lblock, matched)))
            else
                match Op.next lrows with
                | OpStep.OpError e ->
                    OpsJoinMergeSpool.forgetSpoolsOf run config.LSpool config.RSpool
                    OpStep.OpError e
                | OpStep.OpDone ->
                    if List.isEmpty acc then
                        OpsJoinMergeSpool.forgetSpoolsOf run config.LSpool config.RSpool
                        Op.next (mergeJoinLoop run config.LNext config.RNext)
                    else
                        let lblock, matched = blockOf acc
                        Op.next (resume (BlockOpenRight(lrows, lblock, matched)))
                | OpStep.OpRow(lrow, lrest) -> mergeJoinBlockedStep configObj (box (BlockLoadLeft(lrest, lrow :: acc)))
        | BlockOpenRight(lrows, lblock, matched) ->
            match SpillSpool.reopenKeep run.Context.Budget.Scope config.RSpool with
            | Ok rrows -> Op.next (resume (BlockRightRow(lrows, lblock, matched, rrows)))
            | Error e ->
                OpsJoinMergeSpool.forgetSpoolsOf run config.LSpool config.RSpool
                OpStep.OpError e
        | BlockRightRow(lrows, lblock, matched, rrows) ->
            match Op.next rrows with
            | OpStep.OpError e ->
                OpsJoinMergeSpool.forgetSpoolsOf run config.LSpool config.RSpool
                OpStep.OpError e
            | OpStep.OpDone -> Op.next (resume (BlockUnmatched(lrows, lblock, matched, 0)))
            | OpStep.OpRow(rrow, rrest) -> Op.next (resume (BlockLeftInBlock(lrows, lblock, matched, rrow, rrest, 0)))
        | BlockLeftInBlock(lrows, lblock, matched, rrow, rrest, i) ->
            if i >= lblock.Length then
                Op.next (resume (BlockRightRow(lrows, lblock, matched, rrest)))
            else
                match OpsJoinMergeSpool.mergeJoinPairOf run lblock.[i] rrow with
                | DbOk(Some joined) ->
                    if run.IsLeft then
                        matched.[i] <- true

                    OpStep.OpRow(joined, resume (BlockLeftInBlock(lrows, lblock, matched, rrow, rrest, i + 1)))
                | DbOk None ->
                    mergeJoinBlockedStep configObj (box (BlockLeftInBlock(lrows, lblock, matched, rrow, rrest, i + 1)))
                | DbErr e -> OpStep.OpError e
        | BlockUnmatched(lrows, lblock, matched, i) ->
            if i >= lblock.Length then
                Op.next (resume (BlockLoadLeft(lrows, [])))
            elif run.IsLeft && not matched.[i] then
                OpStep.OpRow(
                    OpsJoinMergeSpool.mergeJoinPaddedOf run lblock.[i],
                    resume (BlockUnmatched(lrows, lblock, matched, i + 1))
                )
            else
                mergeJoinBlockedStep configObj (box (BlockUnmatched(lrows, lblock, matched, i + 1)))

    /// 残差述語を評価するための準備を作る。
    let private resolveOf (leftSchema: Schema) (rightSchema: Schema) (residual: Expr option) =
        EvalPrepare.prepare (Schema.concat leftSchema rightSchema) (JoinKeyCodec.residualExprs residual)

    /// マージ結合。両入力は結合キーで昇順に並んでいる必要がある
    /// （`JoinStrategy.chooseJoinAlgorithmWith` が走査の並び順を確認して選ぶ）。
    /// 右側をmaterializeせず、両側を1行ずつ流す。
    /// <remarks>
    /// `Op.compute` の継続内で `loop` / `emitGroup` を呼ぶので、1行ごとに1段だけ進む。
    /// </remarks>
    let mergeJoinWith (isLeft: bool) (ctx: MergeJoinContext) =
        let run =
            {
                IsLeft = isLeft
                Context = ctx
                RightWidth = ctx.RightSchema.Columns.Length
                Resolve = resolveOf ctx.LeftSchema ctx.RightSchema ctx.Residual
            }

        mergeJoinLoop run (OpsJoinMergeSpool.MergeStart ctx.Left) (OpsJoinMergeSpool.MergeStart ctx.Right)

    /// 残差を検査してマージ結合を組み立てる。
    let private checkedMergeJoinWithOf (isLeft: bool) (ctx: MergeJoinContext) =
        JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual
        |> Result.map (fun () -> mergeJoinWith isLeft ctx)

    /// INNER JOIN（マージ結合）。両入力は結合キーで昇順であること。
    let innerJoinMerge = checkedMergeJoinWithOf false

    /// LEFT JOIN（マージ結合）。両入力は結合キーで昇順であること。
    let leftJoinMerge = checkedMergeJoinWithOf true
