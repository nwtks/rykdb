// ===========================================================================
// DmlOpsInsert — INSERT / INSERT ... SELECT の実装。
// ===========================================================================

namespace RykDb.Core

module internal DmlOpsInsert =
    /// 文の開始時にガードを作る
    /// （UNIQUE索引ごとのスロットはここで1回だけ変換する）。
    let private uniqueGuardOf (ctx: ExecContext) (accesses: Dml.IndexAccess list) =
        let unique = accesses |> List.filter _.Index.Unique

        {
            BaseSlots = DmlOpsShared.baseSlotsOf ctx (unique |> List.map _.Index)
            Added = unique |> List.map (fun a -> a.Index.Name, Map.empty) |> Map.ofList
        }

    /// 列リストを列位置へ解決する。
    /// 列リストが無ければテーブル定義の順に並べる。
    let private insertTargets (schema: TableSchema) =
        function
        | None -> schema.Columns |> List.mapi (fun i _ -> i) |> ret
        | Some names ->
            match SqlName.duplicate names with
            | Some name -> err (DbError.name (sprintf "INSERT の列 %s が重複しています" name))
            | None -> names |> List.map (TableSchema.requireIndexOf schema) |> all

    /// 列の既定値（DEFAULTが無ければNULL）。
    let private evalDefaultValue (schema: TableSchema) (i: int) =
        let col = schema.Columns.[i]

        match col.Constraint.Default with
        | Some d ->
            Eval.eval Schema.Empty [||] d
            >>= fun value -> SqlValue.coerce col.DataType value
        | None -> ret SqlValue.Null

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

    /// INSERTの列数と値の数の不一致を表すエラーを作る。
    let private insertWidthMismatchOf (expected: int) (provided: int) =
        sprintf "INSERT の列数(%d)と値の数(%d)が合いません" expected provided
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
            match SqlValue.coerce schema.Columns.[i].DataType v with
            | Ok coerced -> assembleGather schema idxs values ((i, coerced) :: acc) rest restIdx
            | Error e -> err e
        | _ -> err (insertWidthMismatch idxs values)

    /// 提供された値（`idxs` の順）を列の型へ強制し、省略列を `defaults` で埋めて列順の行にする。
    let private assembleRow (schema: TableSchema) (idxs: int list) (defaults: SqlValue array) (values: SqlValue array) =
        if values.Length <> List.length idxs then
            err (insertWidthMismatch idxs values)
        else
            assembleGather schema idxs values [] (List.ofArray values) idxs
            |> Result.map (fun filled -> DmlOpsShared.scatter schema.Columns.Length filled (fun i -> defaults.[i]))

    /// 索引スキャンで既存行の主キーを検査する（重複が無ければtrue）。
    let private checkUniqueScan
        (ctx: ExecContext)
        (schema: TableSchema)
        (idx: IndexSchema)
        (values: SqlValue array)
        (pkMask: bool array)
        (pk: SqlValue array)
        (slots: (byte array * SqlValue array option) list)
        =
        result {
            let! scan =
                Dml.scanByIndexPrefixWithSlots ctx.Store schema idx values 1 pkMask ctx.Visible (Some ctx.Scope) slots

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
            err (sprintf "UNIQUE 制約に違反: %s" idx.Name |> DbError.constraintViolation)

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

    /// UNIQUE制約違反のエラーを作る。
    let private uniqueViolation (idx: IndexSchema) =
        err (sprintf "UNIQUE 制約に違反: %s" idx.Name |> DbError.constraintViolation)

    /// 1つのUNIQUE索引について重複を検査し、更新済みの `added` を返す。
    /// NULLを含む行は検査しない（SQLのUNIQUEはNULLを許す）。
    let private checkOneUniqueIndex
        (ctx: ExecContext)
        (schema: TableSchema)
        (row: SqlValue array)
        (pkMask: bool array)
        (pk: SqlValue array)
        (guard: UniqueGuard)
        (added: Map<string, Map<byte array, SqlValue array>>)
        (access: Dml.IndexAccess)
        =
        let idx = access.Index
        let values = access.Columns |> List.map (fun i -> row.[i]) |> List.toArray

        if values |> Array.exists SqlValue.isNull then
            ret added
        else
            KeyBuilder.ofValues values
            >>= fun key ->
                match checkAddedKey idx key pk added with
                | None -> uniqueViolation idx
                | Some false -> ret added
                | Some true ->
                    checkUniqueScan ctx schema idx values pkMask pk guard.BaseSlots.[idx.Name]
                    >>= rememberUniqueKey idx key pk added

    /// UNIQUE索引の重複を検査する本体。
    /// `added` は文内で確定したキー → PK（不変Mapをアキュムレータとして引き回す）。
    [<TailCall>]
    let rec private checkUniqueIndexes
        (ctx: ExecContext)
        (schema: TableSchema)
        (row: SqlValue array)
        (pkMask: bool array)
        (pk: SqlValue array)
        (pkBytes: byte array)
        (guard: UniqueGuard)
        (added: Map<string, Map<byte array, SqlValue array>>)
        =
        function
        | [] -> ret (pkBytes, added)
        | access :: rest ->
            match checkOneUniqueIndex ctx schema row pkMask pk guard added access with
            | Error e -> err e
            | Ok added -> checkUniqueIndexes ctx schema row pkMask pk pkBytes guard added rest

    /// 主キーの重複を検査する（存在確認だけなので全列falseのマスク）。
    let private checkPrimaryKey (ctx: ExecContext) (schema: TableSchema) (txn: Transaction) (pkBytes: byte array) =
        let existsMask = Array.create schema.Columns.Length false

        match Dml.getByPrimaryKeyBytesWithTxnMask ctx.Store schema pkBytes existsMask ctx.Visible txn with
        | Ok(Some _) -> err (sprintf "PRIMARY KEY 制約に違反: %s" schema.Name |> DbError.constraintViolation)
        | Ok None -> ret ()
        | Error e -> err e

    /// UNIQUE索引だけを抽出する。
    let private uniqueAccesses (accesses: Dml.IndexAccess list) =
        accesses |> List.filter (fun a -> a.Index.Unique)

    /// 主キーとUNIQUE索引の重複を検査し、確定した主キーのバイト列と更新済みガードを返す。
    /// 主キーは同じ文の先行行も含む累積のtransactionで検査する
    /// （`UniqueGuard` はUNIQUE索引だけを追跡し、主キーは見ない）。
    let private checkUnique
        (ctx: ExecContext)
        (schema: TableSchema)
        (txn: Transaction)
        (accesses: Dml.IndexAccess list)
        (row: SqlValue array)
        (guard: UniqueGuard)
        =
        let pkMask = DmlOpsShared.primaryKeyMask schema
        let pk = TableSchema.primaryKeyOf schema row

        KeyBuilder.ofValues pk
        >>= fun pkBytes ->
            checkPrimaryKey ctx schema txn pkBytes
            >>= fun () ->
                checkUniqueIndexes ctx schema row pkMask pk pkBytes guard guard.Added (uniqueAccesses accesses)
                |> Result.map (fun (pkBytes, added) -> pkBytes, { guard with Added = added })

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
        (accesses: Dml.IndexAccess list)
        (checks: ChildCheck list)
        (txn: Transaction)
        (guard: UniqueGuard)
        (row: SqlValue array)
        =
        checkUnique ctx schema txn accesses row guard
        >>= fun (pkBytes, guard') ->
            Dml.insertWithKeyPrepared pkBytes txn schema accesses row
            >>= fun next ->
                ForeignKey.checkChildRow ctx.Store ctx.Visible next schema checks row
                |> Result.map (fun () -> next, guard')

    /// INSERTの値式を1つずつ評価して列順の配列へ集める再帰本体。
    [<TailCall>]
    let rec private insertGather
        (schema: TableSchema)
        (evalConstant: Expr -> Result<SqlValue, DbError>)
        (idxs: int list)
        (values: Expr list)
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
            | Ok value -> insertGather schema evalConstant idxs values (value :: acc) rest restIdx
            | Error e -> err e
        | _ -> err (insertWidthMismatchOf (List.length idxs) (List.length values))

    /// INSERTの値式を評価して列順の配列にする。
    let private insertEvalValues
        (schema: TableSchema)
        (evalConstant: Expr -> Result<SqlValue, DbError>)
        (idxs: int list)
        (values: Expr list)
        =
        if List.length values <> List.length idxs then
            err (insertWidthMismatchOf (List.length idxs) (List.length values))
        else
            insertGather schema evalConstant idxs values [] values idxs

    /// `INSERT ... DEFAULT VALUES` の1行を挿入する。
    let private insertDefaultRow
        (ctx: ExecContext)
        (schema: TableSchema)
        (accesses: Dml.IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        =
        result {
            let! row =
                schema.Columns
                |> List.mapi (fun i _ -> evalDefaultValue schema i)
                |> all
                |> Result.map List.toArray

            let! txn, _ = insertRow ctx schema accesses checks ctx.Txn guard row
            return txn, 1
        }

    /// INSERTの1行を評価・組立・挿入する。
    let private insertOneRow
        (ctx: ExecContext)
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: Dml.IndexAccess list)
        (checks: ChildCheck list)
        (evalConstant: Expr -> Result<SqlValue, DbError>)
        (txn: Transaction)
        (guard: UniqueGuard)
        (values: Expr list)
        =
        result {
            let! provided = insertEvalValues schema evalConstant idxs values
            let! row = assembleRow schema idxs defaults provided
            let! txn2, guard2 = insertRow ctx schema accesses checks txn guard row
            return txn2, guard2
        }

    /// INSERTの複数行を順に挿入する。
    let private insertRows
        (ctx: ExecContext)
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: Dml.IndexAccess list)
        (checks: ChildCheck list)
        (guard: UniqueGuard)
        (rows: Expr list list)
        =
        let evalConstant = Eval.eval Schema.Empty [||]

        rows
        |> foldOk
            (fun (txnAcc, guardAcc, count) values ->
                insertOneRow ctx schema idxs defaults accesses checks evalConstant txnAcc guardAcc values
                |> Result.map (fun (txn2, guard2) -> txn2, guard2, count + 1))
            (ctx.Txn, guard, 0)
        |> Result.map (fun (txn, _, count) -> txn, count)

    /// INSERTの索引アクセス・FK 検査・UNIQUE ガードを準備する。
    let private prepareInsert (ctx: ExecContext) (schema: TableSchema) =
        result {
            let! accesses = Dml.prepareIndexAccess schema
            let! checks = ForeignKey.prepareChildChecks ctx.Catalog schema
            return accesses, checks, uniqueGuardOf ctx accesses
        }

    /// INSERT（VALUES）。
    /// 列リスト省略時は表の列順。
    let insert (ctx: ExecContext) (schema: TableSchema) (columns: string list option) (rows: Expr list list) =
        result {
            let! idxs = insertTargets schema columns
            let! accesses, checks, guard = prepareInsert ctx schema

            match columns, rows with
            | None, [ [] ] -> return! insertDefaultRow ctx schema accesses checks guard
            | _ ->
                let! defaults = defaultValuesOf schema (Set.ofList idxs)
                return! insertRows ctx schema idxs defaults accesses checks guard rows
        }

    /// INSERT ... SELECTの1行を組立・挿入する。
    let private insertSelectOne
        (ctx: ExecContext)
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: Dml.IndexAccess list)
        (checks: ChildCheck list)
        (txn: Transaction)
        (guard: UniqueGuard)
        (row: SqlValue array)
        =
        assembleRow schema idxs defaults row
        >>= insertRow ctx schema accesses checks txn guard

    /// INSERT ... SELECTの選択結果を1行ずつ挿入する再帰本体。
    [<TailCall>]
    let rec private insertSelectGo
        (ctx: ExecContext)
        (schema: TableSchema)
        (idxs: int list)
        (defaults: SqlValue array)
        (accesses: Dml.IndexAccess list)
        (checks: ChildCheck list)
        (txn: Transaction)
        (guard: UniqueGuard)
        (count: int)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (txn, count)
        | OpStep.OpRow(row, nxt) ->
            match insertSelectOne ctx schema idxs defaults accesses checks txn guard row with
            | Ok(next, guard') -> insertSelectGo ctx schema idxs defaults accesses checks next guard' (count + 1) nxt
            | Error e -> err e

    /// INSERT ... SELECT。
    /// 選択結果のOpを行ごとに変換して挿入する。
    /// 選択結果の列数は、行を1つも消費する前に検査する
    /// （0行のときに列数不一致が黙って成功しないようにするため）。
    let insertSelect
        (ctx: ExecContext)
        (schema: TableSchema)
        (columns: string list option)
        (sourceWidth: int)
        (source: Op)
        =
        result {
            let! idxs = insertTargets schema columns

            if sourceWidth <> List.length idxs then
                return! err (insertWidthMismatchOf (List.length idxs) sourceWidth)
            else
                let! defaults = defaultValuesOf schema (Set.ofList idxs)
                let! accesses, checks, guard = prepareInsert ctx schema
                return! insertSelectGo ctx schema idxs defaults accesses checks ctx.Txn guard 0 source
        }
