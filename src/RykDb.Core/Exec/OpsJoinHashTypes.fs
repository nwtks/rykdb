// ===========================================================================
// OpsJoinHashTypes — ハッシュ結合・probeの共有型（引数・実行状態・パーティション結果）。
// 依存: DbError / Expr / JoinKeyCodec / MemoryBudget / Op / Row / Schema / SpillTypes
// ===========================================================================

namespace RykDb.Core

/// ハッシュprobe / 索引入れ子ループで共通の走査引数。
type internal JoinProbeContext<'Key> =
    {
        IsLeft: bool
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Residual: Expr option
        KeyFor: Row -> Result<'Key, DbError>
        LookupRows: 'Key -> Result<Op, DbError>
        /// バッチ版のlookup（指定時は左行をブロック単位でまとめて引く）。
        LookupBatch: ('Key array -> Result<Op array, DbError>) option
        /// 1バッチの左行数（0ならLookupRowsを1件ずつ呼ぶ）。
        BatchSize: int
        /// 式キーのprobe用（Noneなら `LeftKeys` と `KeyFor` を使う）。
        LeftKeyMaybeNull: (Row -> Result<'Key option, DbError>) option
    }

/// ハッシュ結合の共通引数。
type internal HashJoinContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        LeftExprs: Expr option array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        RightExprs: Expr option array
        FloatKeys: bool array
        Residual: Expr option
    }

/// ハッシュ結合の実行中にモジュール間で回す値。
type internal HashJoinRun =
    {
        IsLeft: bool
        Context: HashJoinContext
        LeftKey: JoinKeyPlan
        RightKey: JoinKeyPlan
        Spools: System.Collections.Generic.List<RowSpool>
        Stamp: string
    }

/// パーティション1組の処理結果。
type internal HashJoinStep =
    /// ハッシュ結合のOpを作れた。
    | HashJoinEmit of Op
    /// 再分割したパーティション（深さ, salt, 左, 右）。
    | HashJoinSplit of (int * uint64 * RowSpool * RowSpool) list
    /// 深さ上限に達したのでマージ結合へフォールバックした。
    | HashJoinMergeFallback of Op
    /// 式キーのためマージ結合できず入れ子ループへフォールバックした。
    | HashJoinNestedFallback of Op
