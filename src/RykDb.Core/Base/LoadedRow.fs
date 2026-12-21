// ===========================================================================
// LoadedRow — 結果境界で復号済みであることを型で保証する行。
// 依存: SqlValue
// ===========================================================================

namespace RykDb.Core

/// 列マスク。位置ごとに復号して保持する列（true）と読み飛ばす列（false）を表す。
/// 走査・復号・DMLで必要列を渡すときは `bool array` ではなくこの型を使う。
type Mask = bool array

/// 行（1行分の`SqlValue`配列）。メモリ上は配列のまま持ち回る。
type Row = SqlValue array

module internal Row =
    /// 行を結果として返すときに内部の配列と切り離す（Blobも複製する）。
    /// 結果の境界（`StatementResult` / `RowReader`）は必ずここを通る。
    let inline copyRow (row: Row) =
        Array.map
            (function
            | SqlValue.Blob b -> SqlValue.Blob(Array.copy b)
            | other -> other)
            row

    /// 行の不要列を `Unloaded` に置き換える（復号済みの行にマスクを適用する）。
    let inline maskRow (mask: Mask) (row: Row) =
        if mask.Length = 0 then
            [||]
        elif row.Length = 0 then
            Array.create mask.Length SqlValue.Unloaded
        else
            Array.mapi
                (fun i v ->
                    if i < mask.Length && not mask.[i] then
                        SqlValue.Unloaded
                    else
                        v)
                row

    /// 復号していない列の最初の位置を探す。
    [<TailCall>]
    let rec private firstUnloaded (i: int) (row: Row) =
        if i >= row.Length then
            None
        else
            match row.[i] with
            | SqlValue.Unloaded -> Some i
            | _ -> firstUnloaded (i + 1) row

    /// 未復号列の最初の位置を探す（無ければNone）。
    let firstUnloadedOf (row: Row) = firstUnloaded 0 row

    /// 列マスクのプレースホルダが結果に漏れていないか検査する。
    /// 結果の境界では `LoadedRow.create` がこれを呼ぶ（直接呼ぶのはそこだけ）。
    let ensureLoaded (row: Row) =
        match firstUnloadedOf row with
        | None -> ret row
        | Some i -> sprintf "復号していない列がクエリ結果に含まれています（列位置: %d）" i |> DbError.internalError |> err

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
    let inline create (row: Row) =
        Row.ensureLoaded row |> Result.map LoadedRow

    /// 復号済みなら `ValueSome`、未復号列があれば `ValueNone`。
    /// 行ごとに `Result` を作らないホットパス用。
    let inline tryCreate (row: Row) =
        match Row.firstUnloadedOf row with
        | None -> ValueSome(LoadedRow row)
        | Some _ -> ValueNone
