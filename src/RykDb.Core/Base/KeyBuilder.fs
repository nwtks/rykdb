// ===========================================================================
// KeyBuilder — 複合キーの符号化と接頭辞判定。
// 依存: Bytes / DbError / OrderPreserving / SqlValue / Writer
// ===========================================================================

namespace RykDb.Core

/// 複合キーのビルダ。
/// フィールドを順に足して1本のバイト列キーにする。
module internal KeyBuilder =
    /// 値の並びを1本のキーに符号化する。
    /// `SqlValue.Unloaded` が混ざっている場合は `InternalError`。
    let inline ofValues (values: SqlValue seq) =
        values
        |> foldOk (fun w v -> OrderPreserving.writeValue v w) Writer.Empty
        |> Result.map Writer.toArray

    /// 省略可能な値の並びを符号化する（`None` はそのまま `None`）。
    let inline ofOptionalValues (values: SqlValue array option) =
        match values with
        | Some vs -> ofValues vs |> Result.map Some
        | None -> ret None

    /// 索引キー（索引列 + 主キー列）。
    /// 主キーは行を一意に特定するために末尾へ追加する。
    let inline ofIndexAndPrimary (indexCols: SqlValue seq) (primaryCols: SqlValue seq) =
        foldOk (fun w v -> OrderPreserving.writeValue v w) Writer.Empty indexCols
        >>= fun withIndex ->
            foldOk (fun w v -> OrderPreserving.writeValue v w) withIndex primaryCols
            |> Result.map Writer.toArray

    /// プレフィックス一致を先頭から辿る。
    [<TailCall>]
    let rec private matchPrefix (i: int) (key: byte array) (prefix: byte array) =
        if i >= prefix.Length then
            true
        elif key.[i] = prefix.[i] then
            matchPrefix (i + 1) key prefix
        else
            false

    /// バイト列keyがprefixで始まるか。
    let startsWithPrefix (key: byte array) (prefix: byte array) =
        if key.Length < prefix.Length then
            false
        else
            matchPrefix 0 key prefix

    /// 索引の等値検索で使う接頭辞範囲 `[prefix, prefix ++ 0xFF)` の上限。
    let inline equalityPrefixUpper (prefix: byte array) = Array.append prefix [| 0xFFuy |]

    /// キーが等値接頭辞の範囲 `[prefix, upper)` に入るか。
    /// `upper` は `equalityPrefixUpper prefix` で作る。
    let inline inEqualityPrefix (prefix: byte array) (upper: byte array) (key: byte array) =
        Bytes.compare key prefix >= 0 && Bytes.compare key upper < 0
