// ===========================================================================
// OpsFilter — 述語フィルタ。
// ===========================================================================

namespace RykDb.Core

module internal OpsFilter =
    /// 述語で弾く。
    /// 列参照が解決できなければ、行を評価する前に NameError を返す
    /// （入力が 0 行でも未知の列・関数名はエラー）。
    let filter (schema: Schema) (predicate: Expr) (src: Op) =
        let resolve = Eval.prepare schema [ predicate ]

        match Eval.checkPrepared resolve with
        | Error e -> err e
        | Ok() -> ret (Op.filter (fun row -> Eval.matchesWithV resolve row predicate) src)
