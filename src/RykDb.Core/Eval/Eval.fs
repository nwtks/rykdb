// ===========================================================================
// Eval — 式評価の公開入口（式・WHERE・JOINの判定）。
// 依存: DbError / EvalCompile / EvalPrepare / EvalValue / Expr / Schema / TruthValue
// ===========================================================================

namespace RykDb.Core

/// 式評価の公開入口。
/// NULLの伝播と3値論理はSQL標準に合わせる。
module internal Eval =
    /// 計画時に作った評価準備で式を評価する（内部ホットパス用）。
    /// 集約呼び出しはここでエラーになる。
    /// 評価器は `EvalCompile.evaluatorOf` が式ごとに1回だけ組み、`Prepared` のキャッシュで使い回す。
    let evalWithV (resolve: Prepared) (row: Row) (e: Expr) =
        EvalCompile.evaluatorOf resolve e (Single row)

    /// 単一行の式の評価器を返す（行ループでは1回だけ作って使う）。
    let evalFn (resolve: Prepared) (e: Expr) (row: Row) =
        let compiled = EvalCompile.evaluatorOf resolve e
        compiled (Single row)

    /// 評価準備で式を評価する（公開境界用）。
    let evalWith (resolve: Prepared) (row: Row) (e: Expr) =
        evalWithV resolve row e |> DbResult.toResult

    /// 式を評価する（評価準備を都度作る簡易版）。
    /// 行ごとに呼ぶホットパスでは `prepare` を1回だけ作って `evalWithV` に渡すこと。
    let eval (schema: Schema) (row: Row) (e: Expr) =
        evalWith (EvalPrepare.prepare schema []) row e

    /// 評価結果をWHEREの真偽へ変換する（UNKNOWNは偽）。
    /// 真偽の解釈は `truthOfValue` に一本化する。
    let private asMatchV =
        function
        | DbOk v -> DbOk(EvalValue.truthOfValue v = TruthValue.True)
        | DbErr e -> DbErr e

    /// WHEREの判定（内部ホットパス用）。
    /// UNKNOWNは偽（SQL標準）。
    let matchesWithV (resolve: Prepared) (row: Row) (predicate: Expr) =
        evalWithV resolve row predicate |> asMatchV

    /// WHERE判定の評価器を返す（行ループでは1回だけ作って使う）。
    let matchFn (resolve: Prepared) (predicate: Expr) (row: Row) =
        let compiled = EvalCompile.evaluatorOf resolve predicate
        compiled (Single row) |> asMatchV

    /// JOINのON句（およびresidual）の判定（内部ホットパス用）。
    /// 左右の行を連結せずに、左の列の後ろに右の列が並んでいるものとして評価する。
    /// resolveは `Schema.concat leftSchema rightSchema` とON句の式から作る。
    let matchesJoinedV (resolve: Prepared) (left: Row) (right: Row) (predicate: Expr) =
        EvalCompile.evaluatorOf resolve predicate (Joined(left, right)) |> asMatchV
