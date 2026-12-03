// ===========================================================================
// PlanBuilder — 論理代数の組み立て（公開入口）。
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilder =
    /// FROMなしのJOINを検査する。
    let private validateFromOf (stmt: SelectStatement) =
        if stmt.From.IsNone && not (List.isEmpty stmt.Joins) then
            err (DbError.create ErrorKind.SyntaxError "JOIN には FROM が必要です")
        else
            ret ()

    /// SELECT文を論理代数に変換する。
    /// `derived` は計画済みの派生テーブル（別名の小文字 -> 計画）。
    let buildLogicalWith (ctx: ExecContext) (stmt: SelectStatement) (derived: Map<string, PlannedQuery>) =
        result {
            let! bindings = JoinPlanning.bindTables ctx derived stmt
            let! () = validateFromOf stmt
            let allSchema = JoinPlanning.concatSchemas bindings
            let! () = JoinPlanning.validateStars stmt allSchema
            let! predicates = PlanBuilderPredicates.qualifiedPredicatesOf allSchema stmt
            let setup = PlanBuilderPredicates.bindingSetupOf ctx bindings predicates stmt
            let! scans', estimates = PlanBuilderPredicates.scansAndEstimatesOf ctx setup bindings

            let! joined, usedJoinPredicates =
                PlanBuilderJoin.joinTree ctx stmt scans' estimates setup.StatsOf setup.JoinPredicates bindings

            let remaining =
                PlanBuilderPredicates.remainingPredicatesOf setup bindings usedJoinPredicates

            return! PlanBuilderSelect.finalTreeOf ctx stmt allSchema remaining joined
        }
