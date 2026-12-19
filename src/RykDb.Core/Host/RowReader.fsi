// ===========================================================================
// RowReader — SELECT結果を1行ずつ読むリーダーのシグネチャ。
// 依存: DbError / LoadedRow / Op / SqlValue
// ===========================================================================

namespace RykDb.Core

/// SELECT結果を1行ずつ読むリーダー。
type RowReader =
    internal new: columns: string array * op: Op * release: (unit -> unit) -> RowReader
    /// 列名。
    member Columns: string array
    /// 次の行を読む（終端は `Ok None`）。
    member TryRead: unit -> Result<LoadedRow option, DbError>
    interface System.IDisposable
