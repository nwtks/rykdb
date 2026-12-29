// ===========================================================================
// OpsJoinMarkTypes — マーク結合の各経路で共有する引数型とハッシュ表型。
// 依存: Expr / MemoryBudget / Op / Row / Schema
// ===========================================================================

namespace RykDb.Core

/// 入れ子ループ版マーク結合の共通引数。
type internal MarkNestedContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        RightSchema: Schema
        Right: Op
        WhereOn: Expr
        KeyOn: Expr option
        NullKey: Expr option
    }

/// ハッシュ版マーク結合の共通引数。
type internal MarkHashContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        WhereOn: Expr
        Residual: Expr option
        KeyOn: Expr option
        NullKey: Expr option
    }

/// キー引きマーク結合の共通引数。
type internal MarkKeyedContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        WhereOn: Expr
        KeyOn: Expr
        NullKey: Expr
    }

/// マーク結合のハッシュ表（キー → 一致行）。
type internal MarkHashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>
