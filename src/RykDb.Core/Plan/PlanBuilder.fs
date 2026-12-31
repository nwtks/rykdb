// ===========================================================================
// PlanBuilder — 論理代数の組み立て（公開入口）。
// 依存: DbError / JoinBuild / JoinBuildPlan / PlanBuilderPredicates / PlanBuilderSelect
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilder =
    /// FROMなしのJOINを検査する。
    let private validateFromOf (stmt: SelectStatement) =
        if stmt.From.IsNone && not (List.isEmpty stmt.Joins) then
            DbError.create ErrorKind.SyntaxError "JOINにはFROMが必要です" |> err
        else
            OkUnit

    /// WHEREを修飾して連言へ分解する。
    let private qualifiedPredicatesOf (allSchema: Schema) (stmt: SelectStatement) =
        match stmt.Where with
        | Some w -> Binder.qualify allSchema w |> Result.map Predicate.splitConjuncts
        | None -> ret []

    /// SELECT文を論理代数に変換する。
    /// `derived` は計画済みの派生テーブル（別名の小文字 -> 計画）。
    let buildLogicalWith (ctx: ExecContext) (stmt: SelectStatement) (derived: Map<string, PlannedQuery>) =
        result {
            let! bindings = JoinBuild.bindTables ctx derived stmt
            let! () = validateFromOf stmt
            let allSchema = JoinBuild.concatSchemas bindings
            let! () = JoinBuild.validateStars stmt allSchema
            let! predicates = qualifiedPredicatesOf allSchema stmt
            let setup = PlanBuilderPredicates.bindingSetupOf ctx bindings predicates stmt
            let! scans', estimates = PlanBuilderPredicates.scansAndEstimatesOf ctx setup bindings

            let! joined, usedJoinPredicates =
                JoinBuildPlan.joinTree setup.StatsOf ctx stmt scans' estimates setup.JoinPredicates bindings

            let remaining =
                PlanBuilderPredicates.remainingPredicatesOf setup bindings usedJoinPredicates

            return! PlanBuilderSelect.finalTreeOf ctx stmt allSchema remaining joined
        }
