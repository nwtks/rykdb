// ===========================================================================
// LoadedRow — 結果境界で復号済みであることを型で保証する行。
// 依存: SqlValue
// ===========================================================================

namespace RykDb.Core

/// 行（1行分の`SqlValue`配列）。メモリ上は配列のまま持ち回る。
type Row = SqlValue array

/// 復号済みの行。
/// `SqlValue.Unloaded` を含まないことが構築時に保証される。
/// <remarks>
/// ケースは非公開で、構築は `LoadedRow.create` だけ。
/// 結果の境界はこの型を経由するので、復号していない行が公開APIへ漏れる経路は型で塞がれている。
/// `toArray` の配列は内部で共有する（書き換えないこと）。
/// </remarks>
[<Struct>]
type LoadedRow =
    private
    | LoadedRow of Row

    /// 列数。
    member this.Length =
        match this with
        | LoadedRow row -> row.Length

    /// 列の値。
    member this.Item
        with get index =
            match this with
            | LoadedRow row -> row.[index]

    /// 内部配列を取り出す（コピーしない）。
    member this.toArray =
        match this with
        | LoadedRow row -> row

module internal LoadedRow =
    /// 復号済みであることを検査して行を作る。
    /// `SqlValue.Unloaded` が混ざっていれば `InternalError`。
    let create = SqlValue.ensureLoaded >> Result.map LoadedRow
