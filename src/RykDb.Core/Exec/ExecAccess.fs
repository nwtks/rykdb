// ===========================================================================
// ExecAccess — 実行文脈と列マスクを使った主キー・索引アクセス。
// 依存: DbError / ExecContext / KeyBuilder / Op / RowAccess / RowIndex / RowPrimary / SqlValue / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal ExecAccess =
    /// テーブルを全走査する（列マスク付き）。
    let tableMasked (ctx: ExecContext) (table: string) (limit: int) (mask: Mask) =
        result {
            let! schema = ExecContext.schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyWithTxnMask ctx.Store schema limit mask ctx.Visible (Some ctx.Scope) ctx.Txn
        }

    /// 主キーの前置一致（複合主キーの先頭からの等値）を走査する（列マスク付き）。
    let pkPrefixMasked (ctx: ExecContext) (table: string) (prefix: SqlValue array) (limit: int) (mask: Mask) =
        result {
            let! schema = ExecContext.schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyPrefixWithTxnMask
                    ctx.Store
                    schema
                    prefix
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 主キーをキー降順で走査する（列マスク付き）。
    let pkDescMasked
        (ctx: ExecContext)
        (table: string)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = ExecContext.schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyDescWithTxnMask
                    ctx.Store
                    schema
                    lower
                    upper
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 主キーの範囲走査（列マスク付き）。
    let rangeScanMasked
        (ctx: ExecContext)
        (table: string)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = ExecContext.schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyRangeWithTxnMask
                    ctx.Store
                    schema
                    startKey
                    endKey
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 主キーの前置範囲走査（列マスク付き）。
    /// 等値前置の後ろの1列に対する包含範囲。厳密な比較は Filter が行う。
    let pkPrefixRangeMasked
        (ctx: ExecContext)
        (table: string)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = ExecContext.schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyPrefixRangeWithTxnMask
                    ctx.Store
                    schema
                    startKey
                    endKey
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 索引名から索引定義を引く（無ければNameError）。
    let private indexByNameOf (table: string) (schema: TableSchema) (indexName: string) =
        match schema.Indexes |> List.tryFind (fun i -> i.Name = indexName) with
        | Some idx -> ret idx
        | None -> sprintf "テーブル%sに索引%sがありません" table indexName |> DbError.name |> err

    /// 索引で一致する全行を引く（列マスク付き）。
    let byIndexMasked
        (ctx: ExecContext)
        (table: string)
        (indexName: string)
        (keyValues: SqlValue array)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = ExecContext.schemaOf table ctx
            let! idx = indexByNameOf table schema indexName

            return!
                RowIndex.scanByIndexPrefixWithTxnMask
                    ctx.Store
                    schema
                    idx
                    keyValues
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 索引の値が範囲 [lower, upper] に入る行を引く（列マスク付き）。
    /// 索引をキー降順で全件走査する（列マスク付き）。
    let byIndexDescMasked
        (ctx: ExecContext)
        (table: string)
        (indexName: string)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = ExecContext.schemaOf table ctx
            let! idx = indexByNameOf table schema indexName

            return!
                RowIndex.scanByIndexDescWithTxnMask
                    ctx.Store
                    schema
                    idx
                    lower
                    upper
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 索引の範囲走査を列マスク付きで開く。
    let byIndexRangeMasked
        (ctx: ExecContext)
        (table: string)
        (indexName: string)
        (lower: SqlValue array)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = ExecContext.schemaOf table ctx
            let! idx = indexByNameOf table schema indexName

            return!
                RowIndex.scanByIndexRangeWithTxnMask
                    ctx.Store
                    schema
                    idx
                    lower
                    upper
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 索引スキャン用のmaskを計算する。
    /// 返り値は (スキャンmask, 本体からfetchする列のmask)。
    let indexAccessMasks (ctx: ExecContext) (table: string) (indexName: string) (mask: Mask) =
        result {
            let! schema = ExecContext.schemaOf table ctx
            let! idx = indexByNameOf table schema indexName
            return! RowAccess.indexAccessMasks schema idx mask
        }

    /// 1行をOpにする。
    let private rowOpOf =
        function
        | Some row -> Op.ofRow row
        | None -> Op.Empty

    /// 主キーで1行を列マスク付きで引く。
    let byPrimaryKeyMasked (ctx: ExecContext) (table: string) (key: SqlValue array) (mask: Mask) =
        result {
            let! schema = ExecContext.schemaOf table ctx

            let! row =
                RowPrimary.getByPrimaryKeyWithTxnMask ctx.Store schema key mask ctx.Visible ctx.Txn

            return rowOpOf row
        }

    /// 複数の主キーを1回のsnapshot leaseでまとめて引き、Opの配列を返す。
    /// 順序は入力のキー順（見つからないキーは空Op）。
    let byPrimaryKeyManyMasked (ctx: ExecContext) (table: string) (keys: SqlValue array array) (mask: Mask) =
        result {
            let! schema = ExecContext.schemaOf table ctx
            let! encoded = keys |> Array.map KeyBuilder.ofValues |> all

            let! rows =
                RowPrimary.getManyByPrimaryKeyBytesWithTxnMask
                    ctx.Store
                    schema
                    (encoded |> List.toArray)
                    mask
                    ctx.Visible
                    ctx.Txn

            return rows |> Array.map rowOpOf
        }
