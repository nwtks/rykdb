// ===========================================================================
// RowKey — 主キー・索引キーの符号化。
// 依存: DbResult / KeyBuilder / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal RowKey =
    /// 主キーのLSMへ入れるキー。
    let primary (schema: TableSchema) (row: Row) =
        TableSchema.primaryKeyOf schema row |> KeyBuilder.ofValues

    /// 主キーのLSMへ入れるキー（内部ホットパス用）。
    let primaryV (schema: TableSchema) (row: Row) = primary schema row |> DbResult.ofResult

    /// 索引の列値を取り出す（索引列の定義順）。
    /// 索引列はCREATE INDEXで検証済みだが、壊れたカタログを黙って落とさず `NameError` にする。
    let private indexValues (schema: TableSchema) (index: IndexSchema) (row: Row) =
        index.Columns
        |> List.map (TableSchema.requireIndexOf schema)
        |> all
        |> Result.map (List.map (fun i -> row.[i]))

    /// 索引のLSMへ入れるキー（索引列 + 主キー列）。
    let indexKey (schema: TableSchema) (index: IndexSchema) (row: Row) =
        indexValues schema index row
        >>= fun values -> TableSchema.primaryKeyOf schema row |> KeyBuilder.ofIndexAndPrimary values
