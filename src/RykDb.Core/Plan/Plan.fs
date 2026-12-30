// ===========================================================================
// Plan — SELECTの計画・実行の入口とDML式のサブクエリ解決。
// 依存: DbError / ExecContext / Expr / PlanExec / PlanResolve / Schema
// ===========================================================================

namespace RykDb.Core

module internal Plan =
    /// 計画を実行して(ヘッダ, Op)を返す。
    /// 継続は受け取らない。
    let private executePlan (plan: PlannedQuery) =
        PlanExec.exec plan.Context plan.Tree plan.Input
        |> Result.map (fun op -> plan.Header, op)

    /// サブクエリを解決してから論理木を組んで実行する（CPS）。
    let private planSelectCWith
        (k: (Schema * Op) -> Result<'r, DbError>)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        PlanResolve.planCoreCWith (fun plan -> executePlan plan >>= fun result -> k result) runner outer ctx stmt

    /// 相関サブクエリを外側行ごとに再計画して実行する。
    /// 外側参照を値へ置換した文を渡すので、ここから先は通常のサブクエリ解決と同じ経路を通る。
    /// <remarks>
    /// 入れ子の相関サブクエリも同じ手順で実行するため、自分自身をrunnerとして
    /// 計画関数 `planSelectCWith` に渡す必要があり `let rec` にしている。
    /// 実際の再帰呼び出しは `Run` の末尾位置で起きるので、外側行が増えてもフレームは積み上がらない。
    /// </remarks>
    let rec private runSubquery (outer: OuterScope list) (ctx: ExecContext) (stmt: SelectStatement) =
        planSelectCWith ret runSubquery outer ctx stmt

    /// 外側スコープなしでSELECTを計画・実行する（CPS）。
    let private planSelectC (k: (Schema * Op) -> Result<'r, DbError>) (stmt: SelectStatement) (ctx: ExecContext) =
        planSelectCWith k runSubquery [] ctx stmt

    /// 計画のヘッダから列名を取り出す。
    let private selectColumnNames (schema: Schema) = schema.Columns |> Array.map _.Name

    /// SELECT文を計画・実行して、結果（列名 + 未消費のOp）を返す。
    /// 行の配列化は呼び出し側（Engine）で行う。
    let runSelect = planSelectC (fun (schema, op) -> ret (selectColumnNames schema, op))

    /// EXPLAIN用にSELECTの論理計画だけを組み立てる（実行はしない）。
    /// サブクエリは計画時に解決するため、実際に評価されるものがある
    /// （通常のSELECTと同じ計画経路を通る）。
    let explainSelect (stmt: SelectStatement) (ctx: ExecContext) =
        PlanResolve.planCoreCWith ret runSubquery [] ctx stmt

    /// DML式評価用の外側スコープを作る。
    let private dmlScopes (schema: Schema) =
        [
            {
                Schema = schema
                Row = None
                Stable = false
            }
        ]

    /// DML（INSERT / UPDATE / DELETE）の式に含まれるサブクエリを解決する。
    /// `schema` は行ごとに評価するときの対象行のスキーマ
    /// （INSERTのように行がない文は `Schema.empty`）。
    let resolveDmlExprWith (schema: Schema) (ctx: ExecContext) (e: Expr) =
        PlanResolve.resolveExprC ret runSubquery (dmlScopes schema) ctx e

    /// DMLの式に含まれるサブクエリを解決する（対象行のスキーマなし）。
    let resolveDmlExpr = resolveDmlExprWith Schema.Empty
