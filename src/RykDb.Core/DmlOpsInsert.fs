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
            BaseSlots = DmlOpsShared.baseSlotsOf ctx (unique |> List.map _.Index)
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
        let pkMask = DmlOpsShared.primaryKeyMask schema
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
            return! DmlOpsShared.applyAndCheckOf next accesses None (Some row)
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

            do! DmlOpsShared.checkConstraints checksExprs (Schema.ofTable schema.Name None schema) row
            let! next = insertWithKeyPrepared pkBytes txn schema accesses row
            return! ForeignKey.checkChildRow ctx.Store ctx.Visible next schema checks row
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
            |> Result.map (fun filled -> DmlOpsShared.scatter schema.Columns.Length filled (fun i -> defaults.[i]))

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

    /// INSERT（VALUES）。
    /// 列リスト省略時は表の列順。
    let insert (schema: TableSchema) (columns: string list option) (rows: Expr list list) (ctx: ExecContext) =
        result {
            let! idxs, defaults, accesses, checks, guard = prepareInsertValues schema columns ctx

            match columns, rows with
            | None, [ [] ] -> return! insertDefaultRow schema accesses checks guard ctx
            | _ -> return! insertRows schema idxs defaults accesses checks guard rows ctx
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

    /// INSERT ... SELECT。
    /// 選択結果のOpを行ごとに変換して挿入する。
    /// 選択結果の列数は、行を1つも消費する前に検査する
    /// （0行のときに列数不一致が黙って成功しないようにするため）。
    let insertSelect
        (schema: TableSchema)
        (columns: string list option)
        (sourceWidth: int)
        (source: Op)
        (ctx: ExecContext)
        =
        result {
            let! idxs, defaults, accesses, checks, guard = prepareInsertValues schema columns ctx
            do! checkInsertSelectWidth idxs sourceWidth
            return! insertSelectLoop schema ctx idxs defaults accesses checks source ctx.Txn guard 0
        }
