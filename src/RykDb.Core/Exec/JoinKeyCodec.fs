// ===========================================================================
// JoinKeyCodec — 結合キーの符号化・NULL判定・残差述語の判定。
// 依存: DbError / Eval / EvalPrepare / KeyBuilder / Schema / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

/// ハッシュ結合のキー評価器。列位置と式をキーごとに切り替えられる。
/// `Resolve` は式キーを含むときだけ準備する（列だけのキーは従来の経路を使う）。
type internal JoinKeyPlan =
    {
        Indices: int array
        Exprs: Expr option array
        FloatKeys: bool array
        Resolve: Prepared option
        HasExpressions: bool
    }

module internal JoinKeyCodec =

    /// 退避した右を左ブロックごとに流すときの左ブロック行数。
    [<Literal>]
    let SpilledBlockRows = 64

    /// 行の末尾にNULLを足した新しい行を作る。
    /// `Array.create` + `Array.append` の2回の割当を避ける。
    let padWithNulls (row: Row) (width: int) =
        let combined = Array.zeroCreate<SqlValue>(row.Length + width)
        Array.blit row 0 combined 0 row.Length
        Array.fill combined row.Length width SqlValue.Null
        combined

    /// 結合キーの値だけを取り出す（キー配列を作る）。
    let keyOf (row: Row) (keys: int array) = Array.map (fun i -> row.[i]) keys

    /// 結合キーをSQLの等値（`DISTINCT` / `ValueSet` と同じ `keyNormalize`）で符号化する。
    /// 型が違うキー（INTEGERとDECIMAL）でも同じ値なら同じキーになる。
    let encodeNormalizedKey (row: Row) (keys: int array) =
        KeyBuilder.ofValues (keys |> Array.map (fun i -> SqlValueCompare.keyNormalize row.[i]))

    /// 数値配列をハッシュ結合のキーへ符号化する。
    let private encodeHashValues (floatKeys: bool array) (values: SqlValue array) =
        if floatKeys |> Array.exists id then
            values
            |> Array.mapi (fun i v ->
                if floatKeys.[i] then
                    match v with
                    | SqlValue.Real f when System.Double.IsNaN f || System.Double.IsInfinity f ->
                        DbError.typeError "NaNや±Infinityは数値比較できません" |> err
                    | value -> ret (SqlValueCompare.keyNormalizeNumeric value)
                else
                    ret (SqlValueCompare.keyNormalize v))
            |> all
            >>= KeyBuilder.ofValues
        else
            values |> Array.map SqlValueCompare.keyNormalize |> KeyBuilder.ofValues

    /// ハッシュ結合用の結合キー符号化。
    /// `floatKeys` がtrueのキーは REAL と INTEGER/DECIMAL を `keyNormalizeNumeric` で寄せる。
    /// この丸めは `compareValuesV` より粗いので、呼び出し側は元の等値を residual で再検査する。
    /// 非有限の REAL は比較自体が TypeError なので、ここでも同じエラーを返す。
    let encodeHashKey (row: Row) (keys: int array) (floatKeys: bool array) =
        if floatKeys |> Array.exists id then
            keys
            |> Array.mapi (fun i k ->
                if floatKeys.[i] then
                    match row.[k] with
                    | SqlValue.Real f when System.Double.IsNaN f || System.Double.IsInfinity f ->
                        DbError.typeError "NaNや±Infinityは数値比較できません" |> err
                    | value -> ret (SqlValueCompare.keyNormalizeNumeric value)
                else
                    ret (SqlValueCompare.keyNormalize row.[k]))
            |> all
            >>= KeyBuilder.ofValues
        else
            encodeNormalizedKey row keys

    /// スキーマとキー定義からキー評価器を作る。
    let keyPlanOf (schema: Schema) (indices: int array) (exprs: Expr option array) (floatKeys: bool array) =
        let hasExprs = exprs |> Array.exists Option.isSome

        let resolve =
            if hasExprs then
                exprs |> Array.choose id |> Array.toList |> EvalPrepare.prepare schema |> Some
            else
                None

        {
            Indices = indices
            Exprs = exprs
            FloatKeys = floatKeys
            Resolve = resolve
            HasExpressions = hasExprs
        }

    /// キーごとの値を評価するループ本体。
    [<TailCall>]
    let rec private evalKeyValuesLoop
        (plan: JoinKeyPlan)
        (row: Row)
        (values: SqlValue array)
        (resolve: Prepared)
        (i: int)
        =
        if i >= plan.Indices.Length then
            ret values
        else
            let exprOpt = if i < plan.Exprs.Length then plan.Exprs.[i] else None

            match exprOpt with
            | Some e ->
                match Eval.evalWithV resolve row e with
                | DbOk v ->
                    values.[i] <- v
                    evalKeyValuesLoop plan row values resolve (i + 1)
                | DbErr e -> err e
            | None ->
                let idx = plan.Indices.[i]

                if idx < 0 || idx >= row.Length then
                    DbError.internalError "結合キーの列位置が範囲外です" |> err
                else
                    values.[i] <- row.[idx]
                    evalKeyValuesLoop plan row values resolve (i + 1)

    /// キーごとの値を評価する（式キー含む）。
    /// 式キーがあるのに評価器が無いのは計画側の不整合なので内部エラーにする。
    let private evalKeyValues (plan: JoinKeyPlan) (row: Row) =
        match plan.Resolve with
        | Some resolve ->
            let values = Array.zeroCreate<SqlValue> plan.Indices.Length
            evalKeyValuesLoop plan row values resolve 0
        | None -> DbError.internalError "結合キーの評価器が準備されていません" |> err

    /// 式キーを含むプランのキーを符号化する（NULLも値として符号化する）。
    /// 退避のパーティション分割ではNULLキーも同じパーティションへ集める必要がある。
    let encodePlanKey (plan: JoinKeyPlan) (row: Row) =
        if plan.HasExpressions then
            evalKeyValues plan row >>= encodeHashValues plan.FloatKeys
        else
            encodeHashKey row plan.Indices plan.FloatKeys

    /// 式キーを含むプランのキーを符号化する。
    /// NULLキーは `None`（ハッシュ表へは登録せず、探索もしない）。
    let encodeExprKey (plan: JoinKeyPlan) (row: Row) =
        evalKeyValues plan row
        >>= fun values ->
            if values |> Array.exists SqlValue.isNull then
                ret None
            else
                encodeHashValues plan.FloatKeys values |> Result.map Some

    /// 型の対が正規化ハッシュキーで比較可能か。
    let hashComparableTypes (lt: DataType) (rt: DataType) =
        match lt, rt with
        | DataType.Integer, DataType.Decimal
        | DataType.Decimal, DataType.Integer
        | DataType.Real, DataType.Integer
        | DataType.Integer, DataType.Real
        | DataType.Real, DataType.Decimal
        | DataType.Decimal, DataType.Real
        | DataType.Date, DataType.Timestamp
        | DataType.Timestamp, DataType.Date -> true
        | _ -> false

    /// 型違いのキーで REAL の数値正規化を使う必要があるか。
    let hashFloatKey (lt: DataType) (rt: DataType) =
        lt <> rt && (lt = DataType.Real || rt = DataType.Real)

    /// 型推論の継続フレーム（明示スタック用）。
    type private InferFrame =
        /// 単項演算の結果を数値型だけ通す。
        | InferUnary
        /// 左辺の型が決まったら右辺を推論する。
        | InferBinaryLeft of Expr
        /// 右辺の型が決まったら左辺と合成する。
        | InferBinaryRight of DataType option

    /// 式の型を静的に推論する本体（列・リテラル・CAST・数値演算だけ）。
    /// 再帰呼び出しはすべて末尾位置に置く（深さは部分式を下るときだけ減らす）。
    [<TailCall>]
    let rec private inferExprLoop (depth: int) (frames: InferFrame list) (schema: Schema) (e: Expr) =
        if depth <= 0 then
            None |> inferExprFinish depth frames schema
        else
            match e with
            | Expr.Column c ->
                match Schema.resolve c schema with
                | Ok i -> schema.Columns.[i].DataType
                | Error _ -> None
                |> inferExprFinish depth frames schema
            | Expr.Name n ->
                match Schema.resolve { Qualifier = None; Name = n } schema with
                | Ok i -> schema.Columns.[i].DataType
                | Error _ -> None
                |> inferExprFinish depth frames schema
            | Expr.Literal l ->
                SqlValueCompare.dataType l.ToSqlValue
                |> Result.toOption
                |> inferExprFinish depth frames schema
            | Expr.Value v ->
                SqlValueCompare.dataType v
                |> Result.toOption
                |> inferExprFinish depth frames schema
            | Expr.Cast(_, dt) -> Some dt |> inferExprFinish depth frames schema
            | Expr.Unary(UnaryOp.Neg, x)
            | Expr.Unary(UnaryOp.Pos, x) -> inferExprLoop (depth - 1) (InferUnary :: frames) schema x
            | Expr.Binary(BinaryOp.Add, a, b)
            | Expr.Binary(BinaryOp.Sub, a, b)
            | Expr.Binary(BinaryOp.Mul, a, b)
            | Expr.Binary(BinaryOp.Div, a, b)
            | Expr.Binary(BinaryOp.Mod, a, b) -> inferExprLoop (depth - 1) (InferBinaryLeft b :: frames) schema a
            | _ -> None |> inferExprFinish depth frames schema

    /// 部分式の型が決まったあとの継続を、明示スタックで処理する。
    and [<TailCall>] private inferExprFinish
        (depth: int)
        (frames: InferFrame list)
        (schema: Schema)
        (value: DataType option)
        =
        match frames with
        | [] -> value
        | InferUnary :: rest ->
            match value with
            | Some(DataType.Integer | DataType.Real | DataType.Decimal) -> value
            | _ -> None
            |> inferExprFinish depth rest schema
        | InferBinaryLeft right :: rest ->
            match value with
            | None -> None |> inferExprFinish depth rest schema
            | Some _ -> inferExprLoop depth (InferBinaryRight value :: rest) schema right
        | InferBinaryRight left :: rest ->
            match left, value with
            | Some(DataType.Integer | DataType.Real | DataType.Decimal as ta),
              Some(DataType.Integer | DataType.Real | DataType.Decimal as tb) ->
                if ta = DataType.Real || tb = DataType.Real then
                    Some DataType.Real
                elif ta = DataType.Decimal || tb = DataType.Decimal then
                    Some DataType.Decimal
                else
                    Some DataType.Integer
            | _ -> None
            |> inferExprFinish depth rest schema

    /// 式の型を静的に推論する（型が決まらない式は `None`）。
    let private exprTypeOf = inferExprLoop 32 []

    /// 列参照がスキーマで解決できるか。
    let private resolvesInSchema (schema: Schema) (r: ColumnRef) =
        match Schema.resolve r schema with
        | Ok _ -> true
        | Error _ -> false

    /// 式が左右どちらか一方のスキーマだけに属するか（属する側, 型）。
    /// 先頭のboolは左スキーマならtrue。曖昧な列参照や両側参照はNone。
    let exprSideTypeOf (leftSchema: Schema) (rightSchema: Schema) (e: Expr) =
        if Expr.hasAnySubquery e then
            None
        else
            let refs = Expr.columnRefsWithNames e

            if List.isEmpty refs then
                None
            else
                let onLeft = refs |> List.forall (resolvesInSchema leftSchema)
                let onRight = refs |> List.forall (resolvesInSchema rightSchema)

                match onLeft, onRight with
                | true, false -> exprTypeOf leftSchema e |> Option.map (fun t -> true, t)
                | false, true -> exprTypeOf rightSchema e |> Option.map (fun t -> false, t)
                | _ -> None

    /// 等値結合のキーがNULLを含むか（SQLではNULLは一致しない）。
    let hasNullKey (row: Row) (keys: int array) =
        Array.exists (fun i -> SqlValue.isNull row.[i]) keys

    /// ハッシュ表の登録・probe共通のキー符号化。
    /// 式キーは式を評価し、列キーはNULLを検査する。NULLキーは `None`（登録も探索もしない）。
    let encodeHashKeyOrNone (plan: JoinKeyPlan) (row: Row) =
        if plan.HasExpressions then
            encodeExprKey plan row
        elif hasNullKey row plan.Indices then
            ret None
        else
            encodeHashKey row plan.Indices plan.FloatKeys |> Result.map Some

    /// residualのON表現をリストにする。
    let residualExprs =
        function
        | Some p -> [ p ]
        | None -> []

    /// 等値キー以外のON句（residual）を評価する。
    /// 左右の行を連結せずに評価する。
    let residualMatches (resolve: Prepared) (lrow: Row) (rrow: Row) =
        function
        | Some p -> Eval.matchesJoinedV resolve lrow rrow p
        | None -> DbOk true

    /// ON句・residualの列参照を検査する。
    /// 入力が0行でも未知の列は演算子の構築時にNameErrorにする。
    let checkExprs (leftSchema: Schema) (rightSchema: Schema) (exprs: Expr list) =
        EvalPrepare.prepare (Schema.concat leftSchema rightSchema) exprs
        |> EvalPrepare.checkPrepared

    /// residual（等値キー以外のON句）の列参照を検査する。
    let checkResidual (leftSchema: Schema) (rightSchema: Schema) =
        function
        | Some p -> checkExprs leftSchema rightSchema [ p ]
        | None -> ret ()
