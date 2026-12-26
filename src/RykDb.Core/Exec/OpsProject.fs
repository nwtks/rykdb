// ===========================================================================
// OpsProject — 射影。
// 依存: AggExpr / Eval / EvalPrepare / Op / SelectProjection
// ===========================================================================

namespace RykDb.Core

module internal OpsProject =
    /// 射影式の評価結果を一時配列へ詰める再帰本体。
    [<TailCall>]
    let rec private projectFill (resolve: Prepared) (row: Row) (values: Row) (i: int) =
        function
        | [] -> DbOk values
        | e :: tail ->
            match Eval.evalWithV resolve row e with
            | DbErr er -> DbErr er
            | DbOk v ->
                values.[i] <- v
                projectFill resolve row values (i + 1) tail

    /// 射影式を1行分まとめて評価する。
    let private projectEvalItems (resolve: Prepared) (exprs: Expr list) (row: Row) =
        let values = Array.zeroCreate<SqlValue> exprs.Length
        projectFill resolve row values 0 exprs

    /// 射影式に含まれる集約呼び出しを取り出す。
    let private aggCallsOf = List.map _.Expression >> AggExpr.aggCalls

    /// 射影。
    /// `SELECT` の項目順に値を並べる。
    /// `*` / `t.*` は `expandSchema`（論理的な入力スキーマ = FROM順）で展開する。
    /// 行の評価は `evalSchema`（実行時の実際のレイアウト）で解決する。
    /// JOINの並べ替えで両者がずれても、`*` の列順は論理スキーマのまま保たれる。
    /// `groupBy` は「射影の入力が集約結果」のときのGROUP BY式。
    /// `SELECT age, COUNT(*) ... GROUP BY age` の `age` を
    /// 「集約後の行の先頭」にある値へ読み替えるために使う。
    /// 置換は計画時に1回だけ行い、行ごとには組み直さない。
    /// 列参照が解決できなければ、行を評価する前にNameErrorを返す
    /// （集約後はGROUP BY列と集約呼び出しを置き換えた後の式で検査する）。
    let project (expandSchema: Schema) (evalSchema: Schema) (groupBy: Expr list) (items: SelectItem list) (src: Op) =
        if List.isEmpty items then
            ret src
        else
            let projection = SelectProjection.create expandSchema items
            let allExprs = projection.Expressions
            let foundAggs = aggCallsOf projection.SelectItems

            if List.isEmpty foundAggs && List.isEmpty groupBy then
                let resolve = EvalPrepare.prepare evalSchema allExprs

                EvalPrepare.checkPrepared resolve
                |> Result.map (fun () -> Op.map (projectEvalItems resolve allExprs) src)
            else
                AggExpr.prepareAggExprs groupBy foundAggs allExprs
                |> Result.map (fun (resolveAgg, slotExprs) -> Op.map (projectEvalItems resolveAgg slotExprs) src)
