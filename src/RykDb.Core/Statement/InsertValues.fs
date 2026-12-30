// ===========================================================================
// InsertValues — INSERT値の準備（既定値・IDENTITY・行の組み立て・幅検査）。
// 依存: DbError / DmlWriteGuards / Eval / Expr / Op / RowPrimary / Schema / SqlName / SqlValue / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal InsertValues =
    /// 列リストの重複を検査する。
    let private checkDuplicateInsertColumns (names: string list) =
        match SqlName.duplicate names with
        | Some name -> sprintf "INSERTの列%sが重複しています" name |> DbError.name |> err
        | None -> OkUnit

    /// 列リストを列位置へ解決する。
    let private resolveInsertPositions (schema: TableSchema) (names: string list) =
        names |> List.map (TableSchema.requireIndexOf schema) |> all

    /// 列リストを列位置へ解決する。
    /// 列リストが無ければテーブル定義の順に並べる。
    let insertTargets (schema: TableSchema) =
        function
        | Some names ->
            result {
                do! checkDuplicateInsertColumns names
                return! resolveInsertPositions schema names
            }
        | None -> schema.Columns |> List.mapi (fun i _ -> i) |> ret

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

        RowPrimary.scanByPrimaryKeyWithTxnMask ctx.Store schema -1 mask ctx.Visible (Some ctx.Scope) txn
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
    let defaultValuesOf (schema: TableSchema) (supplied: Set<int>) =
        schema.Columns
        |> List.mapi (fun i _ ->
            if Set.contains i supplied then
                ret SqlValue.Null
            else
                evalDefaultValue schema i)
        |> all
        |> Result.map List.toArray

    /// IDENTITY列を現在のtxnの状態から採番して行へ反映する。
    let fillIdentityValues (ctx: ExecContext) (txn: Transaction) (schema: TableSchema) (supplied: Set<int>) (row: Row) =
        schema.Columns
        |> List.mapi (fun i col ->
            match col.Constraint.Identity with
            | Some _ when Set.contains i supplied -> ret row.[i]
            | Some spec -> nextIdentityValue ctx txn schema i spec |> Result.map SqlValue.Int
            | None -> ret row.[i])
        |> all
        |> Result.map List.toArray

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
        | _ -> insertWidthMismatch idxs values |> err

    /// 提供された値（`idxs` の順）を列の型へ強制し、省略列を `defaults` で埋めて列順の行にする。
    let assembleRow (schema: TableSchema) (idxs: int list) (defaults: SqlValue array) (values: SqlValue array) =
        if values.Length <> List.length idxs then
            insertWidthMismatch idxs values |> err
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
        | _ -> insertWidthMismatchOf (List.length idxs) (List.length values) |> err

    /// INSERTの値式を評価して列順の配列にする。
    let insertEvalValues
        (schema: TableSchema)
        (idxs: int list)
        (values: Expr list)
        (evalConstant: Expr -> Result<SqlValue, DbError>)
        =
        if List.length values <> List.length idxs then
            insertWidthMismatchOf (List.length idxs) (List.length values) |> err
        else
            insertGather schema idxs values evalConstant [] values idxs

    /// 選択結果の列数がINSERTの列数と合うことを検査する。
    let checkInsertSelectWidth (idxs: int list) (sourceWidth: int) =
        if sourceWidth <> List.length idxs then
            insertWidthMismatchOf (List.length idxs) sourceWidth |> err
        else
            OkUnit
