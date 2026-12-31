// ===========================================================================
// InsertUnique — 主キー・UNIQUE制約の重複検査と行の書き込み。
// 依存: Catalog / DbError / DmlWriteGuards / ForeignKey / KeyBuilder / Op / RowAccess / RowIndex / RowPrimary / Schema / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal InsertUnique =
    /// 索引アクセスから検査対象の値を取り出す。
    let uniqueValuesOf (row: Row) (access: IndexAccess) =
        access.Columns |> List.map (fun i -> row.[i]) |> List.toArray

    /// UNIQUE索引だけを抽出する。
    let uniqueAccesses = List.filter (fun (a: IndexAccess) -> a.Index.Unique)

    /// 文の開始時にガードを作る
    /// （UNIQUE索引ごとのスロットはここで1回だけ変換する）。
    let uniqueGuardOf (accesses: IndexAccess list) (ctx: ExecContext) =
        let unique = uniqueAccesses accesses

        {
            BaseSlots = DmlWriteGuards.baseSlotsOf ctx (unique |> List.map _.Index)
            Added = unique |> List.map (fun a -> a.Index.Name, Map.empty) |> Map.ofList
        }

    /// 主キーの重複を検査する（存在確認だけなので全列falseのマスク）。
    let private checkPrimaryKey (schema: TableSchema) (pkBytes: byte array) (txn: Transaction) (ctx: ExecContext) =
        result {
            let existsMask = Array.create schema.Columns.Length false

            let! existing =
                RowPrimary.getByPrimaryKeyBytesWithTxnMask ctx.Store schema pkBytes existsMask ctx.Visible txn

            match existing with
            | Some _ -> return! sprintf "PRIMARY KEY制約に違反: %s" schema.Name |> DbError.constraintViolation |> err
            | None -> return ()
        }

    /// 文内で確定したキーとの重複を検査する。
    /// `Some true` はスキャンが必要、`Some false` は確定済み、`None` はエラー。
    let private checkAddedKey
        (idx: IndexSchema)
        (key: byte array)
        (pk: SqlValue array)
        (added: Map<string, Map<byte array, SqlValue array>>)
        =
        match Map.tryFind key added.[idx.Name] with
        | Some existingPk when not (Array.forall2 (=) existingPk pk) -> None
        | Some _ -> Some false
        | None -> Some true

    /// 索引スキャンで既存行の主キーを検査する（重複が無ければtrue）。
    let private checkUniqueScan
        (schema: TableSchema)
        (ctx: ExecContext)
        (idx: IndexSchema)
        (values: SqlValue array)
        (pkMask: Mask)
        (pk: SqlValue array)
        (slots: (byte array * Row option) list)
        =
        result {
            let! scan =
                RowIndex.scanByIndexPrefixWithSlots
                    ctx.Store
                    schema
                    idx
                    values
                    1
                    pkMask
                    ctx.Visible
                    (Some ctx.Scope)
                    slots

            match Op.next scan with
            | OpStep.OpError e -> return! err e
            | OpStep.OpDone -> return true
            | OpStep.OpRow(existing, _) -> return Array.forall2 (=) (TableSchema.primaryKeyOf schema existing) pk
        }

    /// UNIQUE制約違反のエラーを作る。
    let private uniqueViolation (idx: IndexSchema) =
        sprintf "UNIQUE制約に違反: %s" idx.Name |> DbError.constraintViolation |> err

    /// キーを確定して `added` へ記録する（競合していればエラー）。
    let private rememberUniqueKey
        (idx: IndexSchema)
        (key: byte array)
        (pk: SqlValue array)
        (added: Map<string, Map<byte array, SqlValue array>>)
        (noConflict: bool)
        =
        if noConflict then
            added |> Map.add idx.Name (Map.add key pk added.[idx.Name]) |> ret
        else
            uniqueViolation idx

    /// 確定キーの重複を検査して `added` へ記録する。
    let private checkAndRememberKey
        (schema: TableSchema)
        (ctx: ExecContext)
        (guard: UniqueGuard)
        (added: Map<string, Map<byte array, SqlValue array>>)
        (pkMask: Mask)
        (pk: SqlValue array)
        (idx: IndexSchema)
        (values: SqlValue array)
        (key: byte array)
        =
        result {
            match checkAddedKey idx key pk added with
            | Some true ->
                let! noConflict =
                    checkUniqueScan schema ctx idx values pkMask pk guard.BaseSlots.[idx.Name]

                return! rememberUniqueKey idx key pk added noConflict
            | Some false -> return added
            | None -> return! uniqueViolation idx
        }

    /// 1つのUNIQUE索引について重複を検査し、更新済みの `added` を返す。
    /// NULLを含む行は検査しない（SQLのUNIQUEはNULLを許す）。
    let private checkOneUniqueIndex
        (schema: TableSchema)
        (row: Row)
        (guard: UniqueGuard)
        (ctx: ExecContext)
        (added: Map<string, Map<byte array, SqlValue array>>)
        (pkMask: Mask)
        (pk: SqlValue array)
        (access: IndexAccess)
        =
        result {
            let idx = access.Index
            let values = uniqueValuesOf row access

            if values |> Array.exists SqlValue.isNull then
                return added
            else
                let! key = KeyBuilder.ofValues values
                return! checkAndRememberKey schema ctx guard added pkMask pk idx values key
        }

    /// UNIQUE索引の重複を検査する本体。
    /// `added` は文内で確定したキー → PK（不変Mapをアキュムレータとして引き回す）。
    [<TailCall>]
    let rec private checkUniqueIndexes
        (schema: TableSchema)
        (row: Row)
        (guard: UniqueGuard)
        (ctx: ExecContext)
        (added: Map<string, Map<byte array, SqlValue array>>)
        (pkMask: Mask)
        (pk: SqlValue array)
        (pkBytes: byte array)
        =
        function
        | [] -> ret (pkBytes, added)
        | access :: rest ->
            match checkOneUniqueIndex schema row guard ctx added pkMask pk access with
            | Ok added -> checkUniqueIndexes schema row guard ctx added pkMask pk pkBytes rest
            | Error e -> err e

    /// 主キーとUNIQUE索引の重複を検査し、確定した主キーのバイト列と更新済みガードを返す。
    /// 主キーは同じ文の先行行も含む累積のtransactionで検査する
    /// （`UniqueGuard` はUNIQUE索引だけを追跡し、主キーは見ない）。
    let checkUnique
        (schema: TableSchema)
        (row: Row)
        (guard: UniqueGuard)
        (accesses: IndexAccess list)
        (txn: Transaction)
        (ctx: ExecContext)
        =
        result {
            let pkMask = DmlWriteGuards.primaryKeyMask schema
            let pk = TableSchema.primaryKeyOf schema row
            let! pkBytes = KeyBuilder.ofValues pk
            do! checkPrimaryKey schema pkBytes txn ctx

            let! checkedPkBytes, added =
                checkUniqueIndexes schema row guard ctx guard.Added pkMask pk pkBytes (uniqueAccesses accesses)

            return checkedPkBytes, { guard with Added = added }
        }

    /// 準備済み索引アクセスで1行をtransactionに積む（ホットパス用）。
    let private insertWithKeyPrepared
        (key: byte array)
        (txn: Transaction)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (row: Row)
        =
        result {
            do! TableSchema.validateRow schema row
            let next = Transaction.put (RowAccess.tableSpace schema) key row txn
            return! DmlWriteGuards.applyAndCheckOf next accesses None (Some row)
        }

    /// 行を書き込み、その後の状態で子の外部キーを検査する。
    let insertWithKeyAndFk
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (txn: Transaction)
        (pkBytes: byte array)
        (row: Row)
        =
        result {
            let checksExprs =
                Catalog.findTable schema.Name ctx.Catalog
                |> Option.map (fun defn -> defn.Checks)
                |> Option.defaultValue []

            do! DmlWriteGuards.checkConstraints checksExprs (Schema.ofTable schema.Name None schema) row
            let! next = insertWithKeyPrepared pkBytes txn schema accesses row
            return! ForeignKeyCheckChild.checkChildRow ctx.Store ctx.Visible next schema checks row
        }
