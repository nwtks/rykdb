// ===========================================================================
// OpsJoinSemiTypes — セミ / アンチ結合の共有文脈型とセミ/アンチ判定。
// 依存: DbError / Expr / MemoryBudget / Op / Schema
// ===========================================================================

namespace RykDb.Core

/// 入れ子ループ版セミ/アンチ結合の共通引数。
type internal SemiJoinContext =
    {
        Budget: MemoryBudget
        IsAnti: bool
        LeftSchema: Schema
        Left: Op
        RightSchema: Schema
        Right: Op
        On: Expr
    }

/// ハッシュ版セミ/アンチ結合の共通引数。
type internal SemiHashContext =
    {
        Budget: MemoryBudget
        IsAnti: bool
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        On: Expr
        Residual: Expr option
    }

/// 索引セミ/アンチ結合の共通引数。
type internal SemiIndexedContext =
    {
        IsAnti: bool
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Residual: Expr option
        LookupRows: Row -> Result<Op, DbError>
    }

module internal OpsJoinSemiTypes =
    /// セミは一致行を、アンチは未一致行を残す。
    let keepOf (isAnti: bool) (matched: bool) = if isAnti then not matched else matched
