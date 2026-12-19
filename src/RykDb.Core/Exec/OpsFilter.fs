// ===========================================================================
// OpsFilter — 述語フィルタ。
// 依存: Eval / EvalPrepare / Op
// ===========================================================================

namespace RykDb.Core

module internal OpsFilter =
    /// 述語で弾く。
    /// 列参照が解決できなければ、行を評価する前にNameErrorを返す
    /// （入力が0行でも未知の列・関数名はエラー）。
    let filter (schema: Schema) (predicate: Expr) (src: Op) =
        let resolve = EvalPrepare.prepare schema [ predicate ]

        EvalPrepare.checkPrepared resolve
        |> Result.map (fun () -> Op.filter (fun row -> Eval.matchesWithV resolve row predicate) src)
