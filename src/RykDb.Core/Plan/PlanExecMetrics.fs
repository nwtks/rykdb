// ===========================================================================
// PlanExecMetrics — EXPLAIN ANALYZE向けの出力行数と実測時間の計測。
// 依存: ExecContext / Logical / Op
// ===========================================================================

namespace RykDb.Core

module internal PlanExecMetrics =
    /// ノードの出力行数を1増やす。
    let private bumpRowCount (counts: System.Collections.Generic.Dictionary<obj, int64>) (key: obj) =
        let current =
            match counts.TryGetValue key with
            | true, n -> n
            | false, _ -> 0L

        counts.[key] <- current + 1L

    /// ノードの実測時間を加算する。
    let private bumpRowTime (times: System.Collections.Generic.Dictionary<obj, int64>) (key: obj) (ticks: int64) =
        let current =
            match times.TryGetValue key with
            | true, n -> n
            | false, _ -> 0L

        times.[key] <- current + ticks

    /// 時間計測の設定（呼び出し中は不変）。
    type private TimeOutputConfig =
        {
            Times: System.Collections.Generic.Dictionary<obj, int64>
            Key: obj
        }

    /// ノードの `Op.next` 1回分の時間を積む共有ステップ。
    /// <remarks>
    /// 継続として自分自身を `Op.ofState` に渡すため `[<TailCall>]` は付けられない。
    /// </remarks>
    let rec private timeOutputStep (configObj: obj) (curObj: obj) =
        let config = unbox<TimeOutputConfig> configObj
        let cur = unbox<Op> curObj
        let start = System.Diagnostics.Stopwatch.GetTimestamp()
        let step = Op.next cur
        bumpRowTime config.Times config.Key (System.Diagnostics.Stopwatch.GetTimestamp() - start)

        match step with
        | OpStep.OpRow(row, next) -> OpStep.OpRow(row, Op.ofState configObj (box next) timeOutputStep)
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpError e -> OpStep.OpError e

    /// ノードの `Op.next` 1回分の時間を積むOpで包む。
    /// 親の時間は子の時間を含む（包括時間）。
    let private timeOutput (times: System.Collections.Generic.Dictionary<obj, int64>) (key: obj) (op: Op) =
        let config = { Times = times; Key = key }
        Op.ofState (box config) (box op) timeOutputStep

    /// EXPLAIN ANALYZE用に、ノードの出力行数と実測時間を数える。
    /// 計測しない設定（`RowCounts = None`）ではOpをそのまま返す。
    let countOutput (ctx: ExecContext) (node: Logical) (op: Op) =
        match ctx.RowCounts with
        | Some counts ->
            let key = box node

            let counted =
                Op.map
                    (fun row ->
                        bumpRowCount counts key
                        DbOk row)
                    op

            match ctx.RowTimes with
            | Some times -> timeOutput times key counted
            | None -> counted
        | None -> op
