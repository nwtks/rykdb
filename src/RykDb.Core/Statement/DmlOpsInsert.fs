// ===========================================================================
// DmlOpsInsert — INSERT / INSERT ... SELECTの実装。
// ===========================================================================

namespace RykDb.Core

module internal DmlOpsInsert =
    /// UNIQUE制約違反のエラーを作る。
    let private uniqueViolation (idx: IndexSchema) =
        err (sprintf "UNIQUE制約に違反: %s" idx.Name |> DbError.constraintViolation)

    /// 列リストの重複を検査する。
    let private checkDuplicateInsertColumns (names: string list) =
        match SqlName.duplicate names with
        | Some name -> err (DbError.name (sprintf "INSERTの列%sが重複しています" name))
        | None -> ret ()

    /// 列リストを列位置へ解決する。
    let private resolveInsertPositions (schema: TableSchema) (names: string list) =
        names |> List.map (TableSchema.requireIndexOf schema) |> all

    /// 列リストを列位置へ解決する。
    /// 列リストが無ければテーブル定義の順に並べる。
    let private insertTargets (schema: TableSchema) =
        function
        | None -> schema.Columns |> List.mapi (fun i _ -> i) |> ret
        | Some names ->
            result {
                do! checkDuplicateInsertColumns names
                return! resolveInsertPositions schema names
            }

    /// UNIQUE索引だけを抽出する。
    let private uniqueAccesses = List.filter (fun (a: IndexAccess) -> a.Index.Unique)

    /// 文の開始時にガードを作る
    /// （UNIQUE索引ごとのスロットはここで1回だけ変換する）。
    let private uniqueGuardOf (accesses: IndexAccess list) (ctx: ExecContext) =
        let unique = uniqueAccesses accesses

        {
            BaseSlots = DmlWriteGuards.baseSlotsOf ctx (unique |> List.map _.Index)
            Added = unique |> List.map (fun a -> a.Index.Name, Map.empty) |> Map.ofList
        }

    /// INSERTの索引アクセス・FK検査・UNIQUEガードを準備する。
    let private prepareInsert (schema: TableSchema) (ctx: ExecContext) =
        result {
            let! accesses = RowDml.prepareIndexAccess schema
            let! checks = ForeignKey.prepareChildChecks ctx.Catalog schema
            return accesses, checks, uniqueGuardOf accesses ctx
        }

    /// 列の既定値（DEFAULTが無ければNULL）。
    let private evalDefaultValue (schema: TableSchema) (i: int) =
        let col = schema.Columns.[i]

        match col.Constraint.Default with
        | Some d ->
            result {
                let! value = Eval.eval Schema.Empty [||] d
                let! coerced = SqlValue.coerce col.DataType value
                do! TableSchema.checkTypeArguments col coerced
                return coerced
            }
        | None -> ret SqlValue.Null

    /// IDENTITY列の次の値を求める。
    /// 既存行の最大値 + 増分を使う（再オープン後も単調）。
    let private nextIdentityValue
        (ctx: ExecContext)
        (txn: Transaction)
        (schema: TableSchema)
        (i: int)
        (spec: IdentitySpec)
        =
        let mask = Array.create schema.Columns.Length false
        mask.[i] <- true

        RowDml.scanByPrimaryKeyWithTxnMask ctx.Store schema -1 mask ctx.Visible (Some ctx.Scope) txn
        >>= Op.toArrayLimited -1L -1L
        |> Result.map (fun rows ->
            let maxValue =
                rows
                |> Array.choose (fun row ->
                    match row.[i] with
                    | SqlValue.Int v -> Some v
                    | _ -> None)
                |> Array.fold max System.Int64.MinValue

            if maxValue = System.Int64.MinValue then
                spec.Seed
            else
                maxValue + spec.Increment)

    /// 省略された列を埋める既定値の並び。
    /// 値が指定された列の位置は `assembleRow` が上書きするのでNULLを置く。
    /// 指定された列のDEFAULTを評価しないのは、壊れたDEFAULTを持つ列へ明示値を入れるときに
    /// エラーにしないため。
    let private defaultValuesOf (schema: TableSchema) (supplied: Set<int>) =
        schema.Columns
        |> List.mapi (fun i _ ->
            if Set.contains i supplied then
                ret SqlValue.Null
            else
                evalDefaultValue schema i)
        |> all
        |> Result.map List.toArray

    /// IDENTITY列を現在のtxnの状態から採番して行へ反映する。
    let private fillIdentityValues
        (ctx: ExecContext)
        (txn: Transaction)
        (schema: TableSchema)
        (supplied: Set<int>)
        (row: Row)
        =
        schema.Columns
        |> List.mapi (fun i col ->
            match col.Constraint.Identity with
            | Some _ when Set.contains i supplied -> ret row.[i]
            | Some spec -> nextIdentityValue ctx txn schema i spec |> Result.map SqlValue.Int
            | None -> ret row.[i])
        |> all
        |> Result.map List.toArray

    /// INSERTの列位置・既定値・索引アクセス・FK検査を準備する。
    let private prepareInsertValues (schema: TableSchema) (columns: string list option) (ctx: ExecContext) =
        result {
            let! idxs = insertTargets schema columns
            let! accesses, checks, guard = prepareInsert schema ctx
            let! defaults = defaultValuesOf schema (Set.ofList idxs)
            return idxs, defaults, accesses, checks, guard
        }

    /// 主キーの重複を検査する（存在確認だけなので全列falseのマスク）。
    let private checkPrimaryKey (schema: TableSchema) (pkBytes: byte array) (txn: Transaction) (ctx: ExecContext) =
        let existsMask = Array.create schema.Columns.Length false

        match RowDml.getByPrimaryKeyBytesWithTxnMask ctx.Store schema pkBytes existsMask ctx.Visible txn with
        | Ok(Some _) -> err (sprintf "PRIMARY KEY制約に違反: %s" schema.Name |> DbError.constraintViolation)
        | Ok None -> ret ()
        | Error e -> err e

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
        (pkMask: bool array)
        (pk: SqlValue array)
        (slots: (byte array * Row option) list)
        =
        result {
            let! scan =
                RowDml.scanByIndexPrefixWithSlots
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

    /// キーを確定して `added` へ記録する（競合していればエラー）。
    let private rememberUniqueKey
        (idx: IndexSchema)
        (key: byte array)
        (pk: SqlValue array)
        (added: Map<string, Map<byte array, SqlValue array>>)
        (noConflict: bool)
        =
        if noConflict then
            ret (added |> Map.add idx.Name (Map.add key pk added.[idx.Name]))
        else
            err (sprintf "UNIQUE制約に違反: %s" idx.Name |> DbError.constraintViolation)

    /// 索引アクセスから検査対象の値を取り出す。
    let private uniqueValuesOf (row: Row) (access: IndexAccess) =
        access.Columns |> List.map (fun i -> row.[i]) |> List.toArray

    /// ON CONFLICTが扱う衝突元。
    type private ConflictSource =
        | ConflictPk
        | ConflictIndex of IndexSchema

    /// 列名リストの一致（大文字小文字を無視）。
    let private sameColumnNames (a: string list) (b: string list) =
        a.Length = b.Length && List.forall2 SqlName.equal a b

    /// ON CONFLICTの対象が衝突元に一致するか。
    let private conflictTargetMatches (schema: TableSchema) (target: string list option) (source: ConflictSource) =
        match target with
        | None -> true
        | Some cols ->
            match source with
            | ConflictPk -> sameColumnNames cols (TableSchema.primaryKeyColumns schema |> List.ofArray)
            | ConflictIndex idx -> sameColumnNames cols idx.Columns

    /// ON CONFLICTの対象列を検証する（行を処理する前に呼ぶ）。
    let private validateConflictTarget (schema: TableSchema) (conflict: ConflictClause) =
        match conflict.Target with
        | None -> ret ()
        | Some cols ->
            result {
                do!
                    match SqlName.duplicate cols with
                    | Some name -> err (DbError.name (sprintf "ON CONFLICTの列%sが重複しています" name))
                    | None -> ret ()

                do! cols |> List.map (TableSchema.requireIndexOf schema) |> all |> Result.map ignore

                let matchesPk =
                    sameColumnNames cols (TableSchema.primaryKeyColumns schema |> List.ofArray)

                let matchesUnique =
                    schema.Indexes
                    |> List.exists (fun idx -> idx.Unique && sameColumnNames cols idx.Columns)

                if matchesPk || matchesUnique then
                    return ()
                else
                    return!
                        sprintf "ON CONFLICTの対象（%s）に一致する主キーまたはUNIQUE制約がありません" (System.String.Join(", ", cols))
                        |> DbError.constraintViolation
                        |> err
            }

    /// 衝突した制約の違反エラー。
    let private conflictViolation (schema: TableSchema) =
        function
        | ConflictPk -> sprintf "PRIMARY KEY制約に違反: %s" schema.Name |> DbError.constraintViolation
        | ConflictIndex idx -> sprintf "UNIQUE制約に違反: %s" idx.Name |> DbError.constraintViolation

    /// Opから先頭 limit 行を取る（limitを超える行は読まない）。
    [<TailCall>]
    let rec private takeOpRows (limit: int) (acc: Row list) (op: Op) =
        if limit <= 0 then
            ret (List.rev acc)
        else
            match Op.next op with
            | OpStep.OpError e -> err e
            | OpStep.OpDone -> ret (List.rev acc)
            | OpStep.OpRow(row, next) -> takeOpRows (limit - 1) (row :: acc) next

    /// 索引prefixに一致する行を最大 limit 件読む（txnの書き込みを含む）。
    let private indexRowsByPrefix
        (ctx: ExecContext)
        (schema: TableSchema)
        (idx: IndexSchema)
        (values: SqlValue array)
        (limit: int)
        (txn: Transaction)
        =
        result {
            let! scan =
                RowDml.scanByIndexPrefixWithTxnMask
                    ctx.Store
                    schema
                    idx
                    values
                    limit
                    (Array.create schema.Columns.Length true)
                    ctx.Visible
                    (Some ctx.Scope)
                    txn

            return! takeOpRows limit [] scan
        }

    /// UNIQUE索引の衝突行を探す（最初に一致したもの）。
    [<TailCall>]
    let rec private findUniqueConflict
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (txn: Transaction)
        (row: Row)
        =
        match accesses with
        | [] -> ret None
        | access :: rest ->
            let values = uniqueValuesOf row access

            if values |> Array.exists SqlValue.isNull then
                findUniqueConflict ctx schema rest txn row
            else
                match indexRowsByPrefix ctx schema access.Index values 1 txn with
                | Error e -> err e
                | Ok [] -> findUniqueConflict ctx schema rest txn row
                | Ok(existing :: _) -> ret (Some(ConflictIndex access.Index, existing))

    /// 確定キーの重複を検査して `added` へ記録する。
    let private checkAndRememberKey
        (schema: TableSchema)
        (ctx: ExecContext)
        (guard: UniqueGuard)
        (added: Map<string, Map<byte array, SqlValue array>>)
        (pkMask: bool array)
        (pk: SqlValue array)
        (idx: IndexSchema)
        (values: SqlValue array)
        (key: byte array)
        =
        match checkAddedKey idx key pk added with
        | None -> uniqueViolation idx
        | Some false -> ret added
        | Some true ->
            checkUniqueScan schema ctx idx values pkMask pk guard.BaseSlots.[idx.Name]
            >>= rememberUniqueKey idx key pk added

    /// 1つのUNIQUE索引について重複を検査し、更新済みの `added` を返す。
    /// NULLを含む行は検査しない（SQLのUNIQUEはNULLを許す）。
    let private checkOneUniqueIndex
        (schema: TableSchema)
        (row: Row)
        (guard: UniqueGuard)
        (ctx: ExecContext)
        (added: Map<string, Map<byte array, SqlValue array>>)
        (pkMask: bool array)
        (pk: SqlValue array)
        (access: IndexAccess)
        =
        let idx = access.Index
        let values = uniqueValuesOf row access

        if values |> Array.exists SqlValue.isNull then
            ret added
        else
            KeyBuilder.ofValues values
            >>= checkAndRememberKey schema ctx guard added pkMask pk idx values

    /// UNIQUE索引の重複を検査する本体。
    /// `added` は文内で確定したキー → PK（不変Mapをアキュムレータとして引き回す）。
    [<TailCall>]
    let rec private checkUniqueIndexes
        (schema: TableSchema)
        (row: Row)
        (guard: UniqueGuard)
        (ctx: ExecContext)
        (added: Map<string, Map<byte array, SqlValue array>>)
        (pkMask: bool array)
        (pk: SqlValue array)
        (pkBytes: byte array)
        =
        function
        | [] -> ret (pkBytes, added)
        | access :: rest ->
            match checkOneUniqueIndex schema row guard ctx added pkMask pk access with
            | Error e -> err e
            | Ok added -> checkUniqueIndexes schema row guard ctx added pkMask pk pkBytes rest

    /// 主キーとUNIQUE索引の重複を検査し、確定した主キーのバイト列と更新済みガードを返す。
    /// 主キーは同じ文の先行行も含む累積のtransactionで検査する
    /// （`UniqueGuard` はUNIQUE索引だけを追跡し、主キーは見ない）。
    let private checkUnique
        (schema: TableSchema)
        (row: Row)
        (guard: UniqueGuard)
        (accesses: IndexAccess list)
        (txn: Transaction)
        (ctx: ExecContext)
        =
        let pkMask = DmlWriteGuards.primaryKeyMask schema
        let pk = TableSchema.primaryKeyOf schema row

        KeyBuilder.ofValues pk
        >>= fun pkBytes ->
            checkPrimaryKey schema pkBytes txn ctx
            >>= fun () ->
                checkUniqueIndexes schema row guard ctx guard.Added pkMask pk pkBytes (uniqueAccesses accesses)
                |> Result.map (fun (pkBytes, added) -> pkBytes, { guard with Added = added })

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
            let next = Transaction.put (RowDml.tableSpace schema) key row txn
            return! DmlWriteGuards.applyAndCheckOf next accesses None (Some row)
        }

    /// 行を書き込み、その後の状態で子の外部キーを検査する。
    let private insertWithKeyAndFk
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
            return! ForeignKey.checkChildRow ctx.Store ctx.Visible next schema checks row
        }

    /// `excluded.列` を挿入予定行の値へ置き換える。
    let private substituteExcluded (schema: TableSchema) (excludedRow: Row) (e: Expr) =
        Expr.rewrite
            (fun node ->
                match node with
                | Expr.Column c when
                    (match c.Qualifier with
                     | Some q -> SqlName.equal q "excluded"
                     | None -> false)
                    ->
                    match TableSchema.indexOf schema c.Name with
                    | Some i -> Expr.Value excludedRow.[i]
                    | None -> node
                | _ -> node)
            e

    /// DO UPDATEの代入列を検証し、位置へ解決する。
    let private conflictAssignmentTargets (schema: TableSchema) (assignments: (string * Expr) list) =
        result {
            do!
                match assignments |> List.map fst |> SqlName.duplicate with
                | Some name -> sprintf "ON CONFLICT DO UPDATEの列%sが重複しています" name |> DbError.name |> err
                | None -> ret ()

            return!
                assignments
                |> List.map (fun (name, _) -> TableSchema.requireIndexOf schema name)
                |> all
        }

    /// DO UPDATEの値式を1つ評価し、列型と型引数へ検査する。
    let private evalConflictValue (schema: TableSchema) (prepared: Prepared) (existing: Row) (i: int) (e: Expr) =
        result {
            let! value = Eval.evalWith prepared existing e
            let col = schema.Columns.[i]
            let! coerced = SqlValue.coerce col.DataType value
            do! TableSchema.checkTypeArguments col coerced
            return coerced
        }

    /// DO UPDATE後の行が他の行とUNIQUEで競合しないか検査する。
    let private checkConflictUpdateUnique
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (newRow: Row)
        (txn: Transaction)
        =
        let newPk = TableSchema.primaryKeyOf schema newRow

        uniqueAccesses accesses
        |> List.map (fun access ->
            let values = uniqueValuesOf newRow access

            if values |> Array.exists SqlValue.isNull then
                ret ()
            else
                result {
                    let! rows = indexRowsByPrefix ctx schema access.Index values 2 txn

                    let conflict =
                        rows
                        |> List.exists (fun other ->
                            not (Array.forall2 (=) (TableSchema.primaryKeyOf schema other) newPk))

                    if conflict then
                        return! err (DbError.constraintViolation (sprintf "UNIQUE制約に違反: %s" access.Index.Name))
                    else
                        return ()
                })
        |> all
        |> Result.map ignore

    /// ON CONFLICT DO UPDATEの1行を既存行へ適用する。
    let private applyConflictUpdate
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (assignments: (string * Expr) list)
        (existing: Row)
        (excludedRow: Row)
        (txn: Transaction)
        =
        result {
            let! targets = conflictAssignmentTargets schema assignments

            let! substituted =
                assignments
                |> List.map (fun (_, e) -> substituteExcluded schema excludedRow e)
                |> all

            let targetSchema = Schema.ofTable schema.Name None schema
            let prepared = EvalPrepare.prepare targetSchema substituted
            do! EvalPrepare.checkPrepared prepared

            let! filled =
                List.zip targets substituted
                |> List.map (fun (i, e) -> evalConflictValue schema prepared existing i e |> Result.map (fun v -> i, v))
                |> all

            let newRow = DmlWriteGuards.scatter existing.Length filled (fun i -> existing.[i])
            do! TableSchema.validateRow schema newRow

            let changedPk =
                not (
                    Array.forall2
                        (=)
                        (TableSchema.primaryKeyOf schema existing)
                        (TableSchema.primaryKeyOf schema newRow)
                )

            if changedPk then
                return!
                    sprintf "テーブル%sの主キー列は更新できません（DELETE + INSERTを使ってください）" schema.Name
                    |> DbError.constraintViolation
                    |> err
            else
                let checksExprs =
                    Catalog.findTable schema.Name ctx.Catalog
                    |> Option.map (fun defn -> defn.Checks)
                    |> Option.defaultValue []

                do! DmlWriteGuards.checkConstraints checksExprs targetSchema newRow
                do! checkConflictUpdateUnique ctx schema accesses newRow txn
                let! key = RowKey.primary schema newRow
                let afterMain = Transaction.put (RowDml.tableSpace schema) key newRow txn

                let! afterIdx =
                    DmlWriteGuards.applyAndCheckOf afterMain accesses (Some existing) (Some newRow)

                return! ForeignKey.checkChildRow ctx.Store ctx.Visible afterIdx schema checks newRow
        }

    /// 衝突した行にON CONFLICTの動作を適用する。
    let private handleConflict
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (source: ConflictSource)
        (existing: Row)
        (txn: Transaction)
        (excludedRow: Row)
        =
        if not (conflictTargetMatches schema conflict.Target source) then
            conflictViolation schema source |> err
        else
            match conflict.Action with
            | ConflictAction.DoNothing -> ret (txn, 0)
            | ConflictAction.DoUpdate assignments ->
                applyConflictUpdate ctx schema accesses checks assignments existing excludedRow txn
                |> Result.map (fun next -> next, 1)

    /// ON CONFLICT付きで1行を挿入する（衝突すればDO NOTHING / DO UPDATE）。
    let private insertRowConflict
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (txn: Transaction)
        (row: Row)
        =
        result {
            let! pkBytes = KeyBuilder.ofValues (TableSchema.primaryKeyOf schema row)
            let fullMask = Array.create schema.Columns.Length true

            let! existingPk =
                match RowDml.getByPrimaryKeyBytesWithTxnMask ctx.Store schema pkBytes fullMask ctx.Visible txn with
                | Ok v -> ret v
                | Error e -> err e

            match existingPk with
            | Some existing -> return! handleConflict ctx schema accesses checks conflict ConflictPk existing txn row
            | None ->
                match findUniqueConflict ctx schema (uniqueAccesses accesses) txn row with
                | Error e -> return! err e
                | Ok(Some(source, existing)) ->
                    return! handleConflict ctx schema accesses checks conflict source existing txn row
                | Ok None ->
                    let! next = insertWithKeyAndFk ctx schema accesses checks txn pkBytes row
                    return next, 1
        }

    /// 1行を制約検査してtransactionへ積む。
    /// 外部キーの検査は `insert` / `insertSelect` が文単位で準備したものを使う。
    /// <remarks>
    /// 外部キーは行を積んだ後の状態で検査する。
    /// 先に検査すると、自分自身を参照する行（例 `(1, 1)`）を入れられない。
    /// 失敗したら文全体がErrorになり、バッファごと捨てられるので残留しない。
    /// </remarks>
    let private insertRow
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (txn: Transaction)
        (guard: UniqueGuard)
        (row: Row)
        =
        checkUnique schema row guard accesses txn ctx
        >>= fun (pkBytes, guard') ->
            insertWithKeyAndFk ctx schema accesses checks txn pkBytes row
            |> Result.map (fun next -> next, guard')

    /// `INSERT ... DEFAULT VALUES` の1行を挿入する。
    let private insertDefaultRow
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        (ctx: ExecContext)
        =
        result {
            let! row = defaultValuesOf schema Set.empty
            let! row = fillIdentityValues ctx ctx.Txn schema Set.empty row
            let! txn, _ = insertRow ctx schema accesses checks ctx.Txn guard row
            return txn, 1
        }

    /// INSERTの列数と値の数の不一致を表すエラーを作る。
    let private insertWidthMismatchOf (expected: int) (provided: int) =
        sprintf "INSERTの列数(%d)と値の数(%d)が合いません" expected provided
        |> DbError.create ErrorKind.SyntaxError

    /// 列位置・値配列からINSERTの列数不一致エラーを作る。
    let private insertWidthMismatch (idxs: int list) (values: SqlValue array) =
        insertWidthMismatchOf (List.length idxs) values.Length

    /// 提供値を列の型へ強制して(位置, 値)の対を集める。
    [<TailCall>]
    let rec private assembleGather
        (schema: TableSchema)
        (idxs: int list)
        (values: SqlValue array)
        (acc: (int * SqlValue) list)
        (vs: SqlValue list)
        (ixs: int list)
        =
        match vs, ixs with
        | [], [] -> ret acc
        | v :: rest, i :: restIdx ->
            let col = schema.Columns.[i]

            match SqlValue.coerce col.DataType v with
            | Ok coerced ->
                match TableSchema.checkTypeArguments col coerced with
                | Ok() -> assembleGather schema idxs values ((i, coerced) :: acc) rest restIdx
                | Error e -> err e
            | Error e -> err e
        | _ -> err (insertWidthMismatch idxs values)

    /// 提供された値（`idxs` の順）を列の型へ強制し、省略列を `defaults` で埋めて列順の行にする。
    let private assembleRow (schema: TableSchema) (idxs: int list) (defaults: SqlValue array) (values: SqlValue array) =
        if values.Length <> List.length idxs then
            err (insertWidthMismatch idxs values)
        else
            assembleGather schema idxs values [] (List.ofArray values) idxs
            |> Result.map (fun filled -> DmlWriteGuards.scatter schema.Columns.Length filled (fun i -> defaults.[i]))

    /// INSERTの値式を1つずつ評価して列順の配列へ集める再帰本体。
    [<TailCall>]
    let rec private insertGather
        (schema: TableSchema)
        (idxs: int list)
        (values: Expr list)
        (evalConstant: Expr -> Result<SqlValue, DbError>)
        (acc: SqlValue list)
        (vs: Expr list)
        (ixs: int list)
        =
        match vs, ixs with
        | [], [] -> ret (List.rev acc |> List.toArray)
        | v :: rest, i :: restIdx ->
            let evaluated =
                match v with
                | Expr.Default -> evalDefaultValue schema i
                | _ -> evalConstant v

            match evaluated with
            | Ok value -> insertGather schema idxs values evalConstant (value :: acc) rest restIdx
            | Error e -> err e
        | _ -> err (insertWidthMismatchOf (List.length idxs) (List.length values))

    /// INSERTの値式を評価して列順の配列にする。
    let private insertEvalValues
        (schema: TableSchema)
        (idxs: int list)
        (values: Expr list)
        (evalConstant: Expr -> Result<SqlValue, DbError>)
        =
        if List.length values <> List.length idxs then
            err (insertWidthMismatchOf (List.length idxs) (List.length values))
        else
            insertGather schema idxs values evalConstant [] values idxs

    /// INSERTの1行を評価・組立・挿入する。
    let private insertOneRow
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        (values: Expr list)
        (evalConstant: Expr -> Result<SqlValue, DbError>)
        (txn: Transaction)
        (ctx: ExecContext)
        =
        result {
            let! provided = insertEvalValues schema idxs values evalConstant
            let! row = assembleRow schema idxs defaults provided
            let! row = fillIdentityValues ctx txn schema (Set.ofList idxs) row
            let! txn2, guard2 = insertRow ctx schema accesses checks txn guard row
            return txn2, guard2
        }

    /// INSERTの複数行を順に挿入する。
    let private insertRows
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        (rows: Expr list list)
        (ctx: ExecContext)
        =
        let evalConstant = Eval.eval Schema.Empty [||]

        rows
        |> foldOk
            (fun (txnAcc, guardAcc, count) values ->
                insertOneRow schema idxs defaults accesses checks guardAcc values evalConstant txnAcc ctx
                |> Result.map (fun (txn2, guard2) -> txn2, guard2, count + 1))
            (ctx.Txn, guard, 0)
        |> Result.map (fun (txn, _, count) -> txn, count)

    /// ON CONFLICT付きでINSERTの複数行を衝突処理しながら挿入する。
    let private insertRowsConflict
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (rows: Expr list list)
        (ctx: ExecContext)
        =
        let evalConstant = Eval.eval Schema.Empty [||]

        rows
        |> foldOk
            (fun (txnAcc, count) values ->
                result {
                    let! provided = insertEvalValues schema idxs values evalConstant
                    let! row = assembleRow schema idxs defaults provided
                    let! row = fillIdentityValues ctx txnAcc schema (Set.ofList idxs) row
                    let! txn2, added = insertRowConflict ctx schema accesses checks conflict txnAcc row
                    return txn2, count + added
                })
            (ctx.Txn, 0)

    /// ON CONFLICT付きのINSERT（VALUES）。
    /// 列リスト省略時は表の列順。
    let insertWithConflict
        (schema: TableSchema)
        (columns: string list option)
        (conflict: ConflictClause option)
        (rows: Expr list list)
        (ctx: ExecContext)
        =
        result {
            let! idxs, defaults, accesses, checks, guard = prepareInsertValues schema columns ctx

            match conflict with
            | None ->
                match columns, rows with
                | None, [ [] ] -> return! insertDefaultRow schema accesses checks guard ctx
                | _ -> return! insertRows schema idxs defaults accesses checks guard rows ctx
            | Some conflict ->
                do! validateConflictTarget schema conflict

                let! () =
                    match conflict.Action with
                    | ConflictAction.DoNothing -> ret ()
                    | ConflictAction.DoUpdate assignments ->
                        conflictAssignmentTargets schema assignments |> Result.map ignore

                match columns, rows with
                | None, [ [] ] ->
                    let! row = defaultValuesOf schema Set.empty
                    let! row = fillIdentityValues ctx ctx.Txn schema Set.empty row
                    return! insertRowConflict ctx schema accesses checks conflict ctx.Txn row
                | _ -> return! insertRowsConflict schema idxs defaults accesses checks conflict rows ctx
        }

    /// 選択結果の列数がINSERTの列数と合うことを検査する。
    let private checkInsertSelectWidth (idxs: int list) (sourceWidth: int) =
        if sourceWidth <> List.length idxs then
            err (insertWidthMismatchOf (List.length idxs) sourceWidth)
        else
            ret ()

    /// INSERT ... SELECTの1行を組立・挿入する。
    let private insertSelectOne
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (txn: Transaction)
        (guard: UniqueGuard)
        (row: Row)
        (ctx: ExecContext)
        =
        result {
            let! row = assembleRow schema idxs defaults row
            let! row = fillIdentityValues ctx txn schema (Set.ofList idxs) row
            return! insertRow ctx schema accesses checks txn guard row
        }

    /// INSERT ... SELECTの選択結果を1行ずつ挿入する再帰本体。
    [<TailCall>]
    let rec private insertSelectLoop
        (schema: TableSchema)
        (ctx: ExecContext)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (cur: Op)
        (txn: Transaction)
        (guard: UniqueGuard)
        (count: int)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (txn, count)
        | OpStep.OpRow(row, nxt) ->
            match insertSelectOne schema idxs defaults accesses checks txn guard row ctx with
            | Ok(next, guard') -> insertSelectLoop schema ctx idxs defaults accesses checks nxt next guard' (count + 1)
            | Error e -> err e

    /// ON CONFLICT付きでINSERT ... SELECTの1行を挿入する再帰本体。
    [<TailCall>]
    let rec private insertSelectLoopConflict
        (schema: TableSchema)
        (ctx: ExecContext)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (conflict: ConflictClause)
        (cur: Op)
        (txn: Transaction)
        (count: int)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (txn, count)
        | OpStep.OpRow(row, nxt) ->
            let inserted =
                result {
                    let! assembled = assembleRow schema idxs defaults row
                    let! assembled = fillIdentityValues ctx txn schema (Set.ofList idxs) assembled

                    let! txn2, added =
                        insertRowConflict ctx schema accesses checks conflict txn assembled

                    return txn2, added
                }

            match inserted with
            | Error e -> err e
            | Ok(next, added) ->
                insertSelectLoopConflict schema ctx idxs defaults accesses checks conflict nxt next (count + added)

    /// INSERT ... SELECT。
    /// 選択結果のOpを行ごとに変換して挿入する。
    /// 選択結果の列数は、行を1つも消費する前に検査する
    /// （0行のときに列数不一致が黙って成功しないようにするため）。
    let insertSelectWithConflict
        (schema: TableSchema)
        (columns: string list option)
        (conflict: ConflictClause option)
        (sourceWidth: int)
        (source: Op)
        (ctx: ExecContext)
        =
        result {
            let! idxs, defaults, accesses, checks, guard = prepareInsertValues schema columns ctx
            do! checkInsertSelectWidth idxs sourceWidth

            match conflict with
            | None -> return! insertSelectLoop schema ctx idxs defaults accesses checks source ctx.Txn guard 0
            | Some conflict ->
                do! validateConflictTarget schema conflict

                let! () =
                    match conflict.Action with
                    | ConflictAction.DoNothing -> ret ()
                    | ConflictAction.DoUpdate assignments ->
                        conflictAssignmentTargets schema assignments |> Result.map ignore

                return! insertSelectLoopConflict schema ctx idxs defaults accesses checks conflict source ctx.Txn 0
        }
