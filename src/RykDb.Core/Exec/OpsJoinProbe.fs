// ===========================================================================
// OpsJoinProbe — ハッシュ結合と索引入れ子ループで共有するprobe状態機械。
// 依存: EvalPrepare / JoinKeyCodec / Op / OpsJoinHashTypes / Schema
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinProbe =
    /// 左行を右幅までNULLで埋める。
    let private joinPadded (rightWidth: int) (lrow: Row) =
        JoinKeyCodec.padWithNulls lrow rightWidth

    /// バッチlookupの結果を左行へ対応付ける（NULLキーや結果不足は空Op）。
    [<TailCall>]
    let rec private attachProbeBatchRows (acc: (Row * Op) list) (entries: (Row * 'Key option) list) (ops: Op list) =
        match entries, ops with
        | [], _ -> List.rev acc
        | (lrow, Some _) :: rest, [] -> attachProbeBatchRows ((lrow, Op.Empty) :: acc) rest []
        | (lrow, Some _) :: rest, op :: restOps -> attachProbeBatchRows ((lrow, op) :: acc) rest restOps
        | (lrow, None) :: rest, _ -> attachProbeBatchRows ((lrow, Op.Empty) :: acc) rest ops

    /// 左行からルックアップキーを作る（NULLキーはNone）。
    let private probeKey (ctx: JoinProbeContext<'Key>) (lrow: Row) =
        match ctx.LeftKeyMaybeNull with
        | Some keyOf -> keyOf lrow
        | None ->
            if JoinKeyCodec.hasNullKey lrow ctx.LeftKeys then
                ret None
            else
                ctx.KeyFor lrow |> Result.map Some

    /// 右側probeの不変設定。
    type private JoinProbeConfig<'Key> =
        {
            Context: JoinProbeContext<'Key>
            RightWidth: int
            Resolve: Prepared
        }

    /// 右側probeの状態。
    /// `Emit` の `next` は継続Opではなくこの状態そのものなので、行ごとにクロージャを作らない。
    /// バッチのキーは `obj` で保持する（`'Key` を使わない `Probe` ケースで型引数が消去され、
    /// `unbox` が失敗するのを避けるため）。
    type private JoinProbeState =
        /// 左行を1件ずつ引く（バッチlookupなし）。
        | Probe of Op
        /// 1左行に対する右候補を評価する。
        | Emit of Row * JoinProbeState * Op * bool
        /// バッチlookup用に左行を集める（キーは `obj`）。
        | Batch of int * (Row * obj option) list * Op
        /// 集めたブロックを1回のバッチlookupで引く。
        | Flush of (Row * obj option) list * Op
        /// バッチの残り左行へ進む。
        | BatchContinue of (Row * Op) list * JoinProbeState

    /// 右側probeのステップ本体。
    /// 1行ごとに `Op.pull` / `Op.compute` のクロージャを作らず、状態を差し替えて末尾再帰で進む。
    [<TailCall>]
    let rec private joinProbeStep<'Key> (configObj: obj) (stateObj: obj) =
        let config = unbox<JoinProbeConfig<'Key>> configObj
        let state = unbox<JoinProbeState> stateObj
        let ctx = config.Context
        let rightWidth = config.RightWidth
        let resolve = config.Resolve

        let resume s =
            Op.ofState configObj (box s) joinProbeStep<'Key>

        match state with
        | Probe cur ->
            match Op.next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(lrow, lnext) ->
                match probeKey ctx lrow with
                | Ok(Some key) ->
                    match ctx.LookupRows key with
                    | Ok rows -> joinProbeStep<'Key> configObj (box (Emit(lrow, Probe lnext, rows, false)))
                    | Error e -> OpStep.OpError e
                | Ok None ->
                    if ctx.IsLeft then
                        OpStep.OpRow(joinPadded rightWidth lrow, resume (Probe lnext))
                    else
                        joinProbeStep<'Key> configObj (box (Probe lnext))
                | Error e -> OpStep.OpError e
        | Emit(lrow, next, rows, matched) ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                if ctx.IsLeft && not matched then
                    OpStep.OpRow(joinPadded rightWidth lrow, resume next)
                else
                    joinProbeStep<'Key> configObj (box next)
            | OpStep.OpRow(rrow, rest) ->
                match JoinKeyCodec.residualMatches resolve lrow rrow ctx.Residual with
                | DbOk true -> OpStep.OpRow(Array.append lrow rrow, resume (Emit(lrow, next, rest, true)))
                | DbOk false -> joinProbeStep<'Key> configObj (box (Emit(lrow, next, rest, matched)))
                | DbErr e -> OpStep.OpError e
        | Batch(remaining, acc, cur) ->
            if remaining <= 0 then
                joinProbeStep<'Key> configObj (box (Flush(acc, cur)))
            else
                match Op.next cur with
                | OpStep.OpDone -> joinProbeStep<'Key> configObj (box (Flush(acc, cur)))
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpRow(lrow, lnext) ->
                    match probeKey ctx lrow with
                    | Ok key ->
                        joinProbeStep<'Key>
                            configObj
                            (box (Batch(remaining - 1, (lrow, Option.map box key) :: acc, lnext)))
                    | Error e -> OpStep.OpError e
        | Flush(acc, cur) ->
            let entries = acc |> List.rev
            let keys = entries |> List.choose snd |> List.map unbox<'Key> |> List.toArray

            match ctx.LookupBatch.Value keys with
            | Ok ops ->
                match attachProbeBatchRows [] entries (ops |> Array.toList) with
                | [] -> joinProbeStep<'Key> configObj (box (Probe cur))
                | (lrow, rows) :: rest ->
                    joinProbeStep<'Key> configObj (box (Emit(lrow, BatchContinue(rest, Probe cur), rows, false)))
            | Error e -> OpStep.OpError e
        | BatchContinue(pending, finalNext) ->
            match pending with
            | [] -> joinProbeStep<'Key> configObj (box finalNext)
            | (lrow, rows) :: rest ->
                joinProbeStep<'Key> configObj (box (Emit(lrow, BatchContinue(rest, finalNext), rows, false)))

    /// ハッシュ結合 / インデックス入れ子ループの共通ループ。
    /// `keyFor` は左行からルックアップ用のキーを作る
    /// （ハッシュ結合は符号化したバイト列、インデックス探索は索引列の値）。
    /// lookupRowsは左キーから右の行を返す（空のOpでもよい）。
    /// <remarks>
    /// 状態機械は `Op.ofState` のステップ関数として1行ずつ進むので、スタックは積み上がらない。
    /// </remarks>
    let joinProbe (ctx: JoinProbeContext<'Key>) =
        let rightWidth = ctx.RightSchema.Columns.Length

        let resolve =
            EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (JoinKeyCodec.residualExprs ctx.Residual)

        let config =
            {
                Context = ctx
                RightWidth = rightWidth
                Resolve = resolve
            }

        let initial =
            match ctx.LookupBatch with
            | Some _ -> Batch(ctx.BatchSize, [], ctx.Left)
            | None -> Probe ctx.Left

        Op.ofState (box config) (box initial) joinProbeStep<'Key>
