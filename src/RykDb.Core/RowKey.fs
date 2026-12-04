// ===========================================================================
// RowKey — 主キー・索引キーの符号化。
// ===========================================================================

namespace RykDb.Core

module internal RowKey =
    /// 索引の列値を取り出す（索引列の定義順）。
    /// 索引列はCREATE INDEXで検証済みだが、壊れたカタログを黙って落とさず `NameError` にする。
    let indexValues (schema: TableSchema) (index: IndexSchema) (row: SqlValue array) =
        index.Columns
        |> List.map (TableSchema.requireIndexOf schema)
        |> all
        |> Result.map (fun positions -> positions |> List.map (fun i -> row.[i]))

    /// 主キーのLSMへ入れるキー（内部ホットパス用）。
    let primaryV (schema: TableSchema) (row: SqlValue array) =
        KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row) |> DbResult.ofResult

    /// 主キーのLSMへ入れるキー。
    let primary (schema: TableSchema) (row: SqlValue array) =
        primaryV schema row |> DbResult.toResult

    /// 索引のLSMへ入れるキー（索引列 + 主キー列、内部ホットパス用）。
    let indexKeyV (schema: TableSchema) (index: IndexSchema) (row: SqlValue array) =
        match indexValues schema index row with
        | Error e -> DbErr e
        | Ok values ->
            KeyBuilder.ofIndexAndPrimary values (TableSchema.primaryKeyOf schema row)
            |> DbResult.ofResult

    /// 索引のLSMへ入れるキー（索引列 + 主キー列）。
    let indexKey (schema: TableSchema) (index: IndexSchema) (row: SqlValue array) =
        indexKeyV schema index row |> DbResult.toResult
