// ===========================================================================
// ForeignKeyCheckChild — 子行（INSERT / UPDATE）の外部キー検査。
// 依存: Catalog / DbError / ForeignKeyShared / KeyBuilder / RowPrimary / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal ForeignKeyCheckChild =
    /// 参照先テーブルのschemaを引く。
    let private parentSchemaOf (catalog: Catalog) (table: string) =
        match Catalog.findTable table catalog with
        | Some defn -> Catalog.toTableSchema defn
        | None -> sprintf "参照先テーブル%sが存在しません" table |> DbError.name |> err

    /// 1つの外部キー定義から子行の検査を準備する。
    let private childCheckOf (catalog: Catalog) (schema: TableSchema) (fk: ForeignKeyDefinition) =
        result {
            let! childPositions =
                fk.Columns |> List.map (TableSchema.requireIndexOf schema) |> all

            let! parent = parentSchemaOf catalog fk.ParentTable

            return
                {
                    Definition = fk
                    ChildPositions = childPositions
                    Parent = parent
                    ProbeMask = Array.create parent.Columns.Length false
                }
        }

    /// 子行（INSERT / UPDATE）の外部キー検査を準備する。
    /// カタログに無い（単体テストの）スキーマは検査なし。
    /// 親テーブルや列が欠けたカタログは、行を読む前に `NameError` にする（fail fast）。
    let prepareChildChecks (catalog: Catalog) (schema: TableSchema) =
        match Catalog.findTable schema.Name catalog with
        | Some defn -> defn.ForeignKeys |> List.map (childCheckOf catalog schema) |> all
        | None -> ret []

    /// 子行の外部キー違反エラー。
    let private childViolationOf (schema: TableSchema) (fk: ForeignKeyDefinition) =
        sprintf
            "外部キー制約に違反: %s(%s)が参照する%s(%s)の行がありません"
            schema.Name
            (System.String.Join(", ", fk.Columns))
            fk.ParentTable
            (System.String.Join(", ", fk.ParentColumns))
        |> DbError.constraintViolation

    /// 準備済みの検査1つで子行を検査し、読んだ親キーをtxnへ記録する。
    let private checkChildOne
        (store: RowStore)
        (visible: uint64 option)
        (txn: Transaction)
        (schema: TableSchema)
        (check: ChildCheck)
        (row: Row)
        =
        result {
            let! values = ForeignKeyShared.valuesAt check.ChildPositions row

            if values |> Array.exists SqlValue.isNull then
                return txn
            else
                let! key = KeyBuilder.ofValues values

                let! found =
                    RowPrimary.getByPrimaryKeyBytesWithTxnMask store check.Parent key check.ProbeMask visible txn

                if found.IsSome then
                    return Transaction.addReadDependency check.Parent.Storage key txn
                else
                    return! childViolationOf schema check.Definition |> err
        }

    /// 準備済みの検査で1行を検査する。
    /// 外部キー列にNULLを含む行は参照しない（MATCH SIMPLE）。
    /// 返り値のtransactionには、読んだ親キーが `ReadDependencies` として積まれる。
    let checkChildRow
        (store: RowStore)
        (visible: uint64 option)
        (txn: Transaction)
        (schema: TableSchema)
        (checks: ChildCheck list)
        (row: Row)
        =
        checks
        |> List.fold
            (fun acc check ->
                result {
                    let! current = acc
                    return! checkChildOne store visible current schema check row
                })
            (ret txn)
