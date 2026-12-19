// ===========================================================================
// EvalValue — スカラー値の演算・比較・3値論理。
// 依存: DbError / Scalar / SqlLiteral / SqlValue / SqlValueCompare / TruthValue
// ===========================================================================

namespace RykDb.Core

/// スカラー値の演算・比較・3値論理。
/// `Eval` のCPS評価機から呼ぶ値レベルのヘルパー。
module internal EvalValue =
    /// LIKE照合。コンパイル失敗は偽（ESCAPEなしの単純一致と同じ振る舞い）。
    let private likeMatches (resolve: Prepared) (escape: int) (pattern: string) (text: string) =
        match resolve.Like escape pattern with
        | Ok compiled -> Scalar.matchLikeTokens compiled (System.MemoryExtensions.AsSpan text)
        | Error _ -> false

    /// LIKE照合。コンパイル失敗をエラーとして返す（ESCAPE付き）。
    let private tryLikeMatches (resolve: Prepared) (escape: int) (pattern: string) (text: string) =
        resolve.Like escape pattern
        |> Result.map (fun compiled -> Scalar.matchLikeTokens compiled (System.MemoryExtensions.AsSpan text))

    /// 桁あふれのエラー。
    let private overflowError () =
        DbErr(DbError.constraintViolation "数値演算の結果が表現可能な範囲を超えました")

    /// 加算が桁あふれするか。
    let private addOverflows (a: int64) (b: int64) =
        b > 0L && a > System.Int64.MaxValue - b
        || b < 0L && a < System.Int64.MinValue - b

    /// 減算が桁あふれするか。
    let private subOverflows (a: int64) (b: int64) =
        b > 0L && a < System.Int64.MinValue + b
        || b < 0L && a > System.Int64.MaxValue + b

    /// 乗算が桁あふれするか。
    let private mulOverflows (a: int64) (b: int64) =
        if a = 0L || b = 0L then
            false
        elif a > 0L then
            if b > 0L then
                a > System.Int64.MaxValue / b
            else
                b < System.Int64.MinValue / a
        elif b > 0L then
            a < System.Int64.MinValue / b
        else
            b < System.Int64.MaxValue / a

    type private ArithOp =
        | Add
        | Sub
        | Mul
        | Div
        | Mod

    /// 整数演算の結果（桁あふれを演算前に判定する）。
    let private intArithResult (a: int64) (b: int64) =
        function
        | Add ->
            if addOverflows a b then
                overflowError ()
            else
                DbOk(SqlValue.Int(a + b))
        | Sub ->
            if subOverflows a b then
                overflowError ()
            else
                DbOk(SqlValue.Int(a - b))
        | Mul ->
            if mulOverflows a b then
                overflowError ()
            else
                DbOk(SqlValue.Int(a * b))
        | Div ->
            if a = System.Int64.MinValue && b = -1L then
                overflowError ()
            else
                DbOk(SqlValue.Int(a / b))
        | Mod ->
            if b = -1L then
                DbOk(SqlValue.Int 0L)
            else
                DbOk(SqlValue.Int(a % b))

    /// 整数の四則演算。
    let private intArith (a: int64) (b: int64) (op: ArithOp) = intArithResult a b op

    /// DECIMALの加算。
    let private decimalAdd (a: decimal) (b: decimal) =
        let maxD = System.Decimal.MaxValue
        let minD = System.Decimal.MinValue

        if a > 0M && b > 0M && a > maxD - b || a < 0M && b < 0M && a < minD - b then
            overflowError ()
        else
            DbOk(SqlValue.Decimal(a + b))

    /// DECIMALの減算。
    let private decimalSub (a: decimal) (b: decimal) =
        let maxD = System.Decimal.MaxValue
        let minD = System.Decimal.MinValue

        if a < 0M && b > 0M && a < minD + b || a > 0M && b < 0M && a > maxD + b then
            overflowError ()
        else
            DbOk(SqlValue.Decimal(a - b))

    /// DECIMALの乗算。
    let private decimalMul (a: decimal) (b: decimal) =
        if a = 0M || b = 0M then
            DbOk(SqlValue.Decimal 0M)
        else
            let aa = abs a
            let bb = abs b

            if bb >= 1M && aa > System.Decimal.MaxValue / bb then
                overflowError ()
            else
                DbOk(SqlValue.Decimal(a * b))

    /// DECIMALの除算。
    let private decimalDiv (a: decimal) (b: decimal) =
        if abs b < 1M && abs a > System.Decimal.MaxValue * abs b then
            overflowError ()
        else
            DbOk(SqlValue.Decimal(a / b))

    /// DECIMALの四則演算（桁あふれを検査する）。
    let private decimalArith (a: decimal) (b: decimal) =
        function
        | Add -> decimalAdd a b
        | Sub -> decimalSub a b
        | Mul -> decimalMul a b
        | Div -> decimalDiv a b
        | Mod -> DbOk(SqlValue.Decimal(a % b))

    /// REAL演算の生結果。
    let private realResultOf (a: float) (b: float) =
        function
        | Add -> a + b
        | Sub -> a - b
        | Mul -> a * b
        | Div -> a / b
        | Mod -> a % b

    /// REALの四則演算（非有限の結果を拒否する）。
    let private realArith (a: float) (b: float) (op: ArithOp) =
        let r = realResultOf a b op

        if
            not (System.Double.IsFinite r)
            && System.Double.IsFinite a
            && System.Double.IsFinite b
        then
            overflowError ()
        else
            DbOk(SqlValue.vReal r)

    /// INTEGER / DECIMALをdecimalにする。
    let private decimalOf (v: SqlValue) =
        match v with
        | SqlValue.Int i -> decimal i
        | SqlValue.Decimal d -> d
        | _ -> 0M

    /// 数値をfloatにする。
    let private floatOf (v: SqlValue) =
        match v with
        | SqlValue.Int i -> float i
        | SqlValue.Decimal d -> float d
        | SqlValue.Real f -> f
        | _ -> 0.0

    /// ゼロか（除算・剰余の前に見る）。
    let private isZero (v: SqlValue) =
        match v with
        | SqlValue.Int 0L
        | SqlValue.Decimal 0M
        | SqlValue.Real 0.0 -> true
        | _ -> false

    /// 数値3型を共通の型へ持ち上げてから演算する。
    let private liftNumeric (op: ArithOp) (a: SqlValue) (b: SqlValue) =
        match a, b with
        | SqlValue.Int x, SqlValue.Int y -> intArith x y op
        | (SqlValue.Int _ | SqlValue.Decimal _), (SqlValue.Int _ | SqlValue.Decimal _) ->
            decimalArith (decimalOf a) (decimalOf b) op
        | (SqlValue.Int _ | SqlValue.Decimal _ | SqlValue.Real _),
          (SqlValue.Int _ | SqlValue.Decimal _ | SqlValue.Real _) -> realArith (floatOf a) (floatOf b) op
        | _ -> DbOk SqlValue.Null

    /// 四則演算の入口。
    /// 数値以外はNULLを返す。
    let private arith (op: ArithOp) (a: SqlValue) (b: SqlValue) =
        if SqlValue.isNull a || SqlValue.isNull b then
            DbOk SqlValue.Null
        elif (op = Div || op = Mod) && isZero b then
            DbErr(DbError.constraintViolation "0での除算は定義されていません")
        else
            liftNumeric op a b

    /// 比較演算子を適用して3値論理に変換する。
    /// <remarks>
    /// compare（SqlValueを返す文脈）とtruthOf（TruthValueを返す文脈）は
    /// NULL判定と演算子の表だけが違うので、両方ここへ寄せる。
    /// 演算子は文字列タグではなく `CompareOp` で受け、6演算子を漏れなく分岐する
    /// （未知の演算子を黙ってUnknownへ寄せる既定分岐は持たない）。
    /// </remarks>
    /// 比較結果を3値論理へ変換する。
    let private comparisonTruth (b: bool) =
        if b then TruthValue.True else TruthValue.False

    /// 比較結果の符号に演算子を適用する。
    let private applyComparison (op: CompareOp) (c: int) =
        match op with
        | CompareOp.Eq -> comparisonTruth (c = 0)
        | CompareOp.Ne -> comparisonTruth (c <> 0)
        | CompareOp.Lt -> comparisonTruth (c < 0)
        | CompareOp.Le -> comparisonTruth (c <= 0)
        | CompareOp.Gt -> comparisonTruth (c > 0)
        | CompareOp.Ge -> comparisonTruth (c >= 0)

    /// 比較を3値論理に変換する。
    let private compare (op: CompareOp) (a: SqlValue) (b: SqlValue) =
        if SqlValue.isNull a || SqlValue.isNull b then
            DbOk SqlValue.Null
        else
            match SqlValueCompare.compareValuesV a b with
            | DbErr e -> DbErr e
            | DbOk c -> DbOk(SqlValue.ofBool (applyComparison op c = TruthValue.True))

    /// WHERE用にTruthValueで判定する（UNKNOWNは偽）。
    let truthOf (op: CompareOp) (a: SqlValue) (b: SqlValue) =
        if SqlValue.isNull a || SqlValue.isNull b then
            DbOk TruthValue.Unknown
        else
            match SqlValueCompare.compareValuesV a b with
            | DbErr e -> DbErr e
            | DbOk c -> DbOk(applyComparison op c)

    /// SqlValueを3値に変換する。
    /// BOOLはそのまま、NULLはUNKNOWN。
    /// BOOLEAN以外はUNKNOWNだが、`WHERE` の互換のためINTEGERだけは
    /// 0 = FALSE / 非0 = TRUEとする（AND / OR / NOT / CASE / IS TRUE / IS UNKNOWNも同じ規則）。
    let truthOfValue =
        function
        | SqlValue.Bool b -> if b then TruthValue.True else TruthValue.False
        | SqlValue.Int i -> if i <> 0L then TruthValue.True else TruthValue.False
        | _ -> TruthValue.Unknown

    /// 2値（真偽を直接返す）の文脈用。
    /// UNKNOWNはFalse（`WHERE` と同じ扱い）。
    let boolOf (v: SqlValue) = truthOfValue v = TruthValue.True

    /// 3値の判定結果をSqlValueへ戻す（UNKNOWNはNULL）。
    let private ofTruth =
        function
        | TruthValue.True -> SqlValue.TrueValue
        | TruthValue.False -> SqlValue.FalseValue
        | TruthValue.Unknown -> SqlValue.Null

    /// ANDの3値結合（両辺は既に評価済み）。
    /// FALSEでの短絡はKBinaryL側で先に済む。
    let private andValue (l: SqlValue) (r: SqlValue) =
        ofTruth (TruthValue.and2 (truthOfValue l) (truthOfValue r))

    /// ORの3値結合（両辺は既に評価済み）。
    /// TRUEでの短絡はKBinaryL側で先に済む。
    let private orValue (l: SqlValue) (r: SqlValue) =
        ofTruth (TruthValue.or2 (truthOfValue l) (truthOfValue r))

    /// NOTの結果。
    let private notValueOf (v: SqlValue) =
        DbOk(
            match truthOfValue v with
            | TruthValue.True -> SqlValue.FalseValue
            | TruthValue.False -> SqlValue.TrueValue
            | TruthValue.Unknown -> SqlValue.Null
        )

    /// 符号反転の結果。
    let private negValueOf (v: SqlValue) =
        if SqlValue.isNull v then
            DbOk SqlValue.Null
        else
            match v with
            | SqlValue.Int i when i = System.Int64.MinValue -> DbErr(DbError.constraintViolation "符号反転の結果が範囲を超えました")
            | SqlValue.Int i -> DbOk(SqlValue.Int -i)
            | SqlValue.Real f -> DbOk(SqlValue.vReal -f)
            | SqlValue.Decimal d -> DbOk(SqlValue.Decimal -d)
            | _ -> DbErr(sprintf "'-' は数値に適用できません: %s" (SqlLiteral.toSqlLiteral v) |> DbError.typeError)

    /// 単項演算子の結果。
    let unaryValueOf (op: UnaryOp) (v: SqlValue) =
        match op with
        | UnaryOp.Not -> notValueOf v
        | UnaryOp.Pos -> DbOk v
        | UnaryOp.Neg -> negValueOf v

    /// AND / ORの短絡値。
    let binaryShortOf (op: BinaryOp) (v: SqlValue) =
        match op with
        | BinaryOp.And when v = SqlValue.FalseValue -> Some SqlValue.FalseValue
        | BinaryOp.Or when v = SqlValue.TrueValue -> Some SqlValue.TrueValue
        | _ -> None

    /// 文字列連結の結果。
    let private concatValueOf (l: SqlValue) (r: SqlValue) =
        if SqlValue.isNull l || SqlValue.isNull r then
            DbOk SqlValue.Null
        else
            DbOk(SqlValue.Text(SqlValue.toDisplayString l + SqlValue.toDisplayString r))

    /// LIKE演算子の結果。
    let private likeBinaryValueOf (resolve: Prepared) (l: SqlValue) (r: SqlValue) =
        if SqlValue.isNull l || SqlValue.isNull r then
            DbOk SqlValue.Null
        else
            DbOk(
                SqlValue.ofBool (
                    likeMatches resolve Scalar.NoEscape (SqlValue.toDisplayString r) (SqlValue.toDisplayString l)
                )
            )

    /// 比較演算子の結果。
    let private comparisonBinaryValueOf =
        function
        | BinaryOp.Eq -> compare CompareOp.Eq
        | BinaryOp.Ne -> compare CompareOp.Ne
        | BinaryOp.Lt -> compare CompareOp.Lt
        | BinaryOp.Le -> compare CompareOp.Le
        | BinaryOp.Gt -> compare CompareOp.Gt
        | BinaryOp.Ge -> compare CompareOp.Ge
        | _ -> fun _ _ -> DbOk SqlValue.Null

    /// 論理演算子の結果。
    let private logicalBinaryValueOf =
        function
        | BinaryOp.And -> fun l r -> DbOk(andValue l r)
        | BinaryOp.Or -> fun l r -> DbOk(orValue l r)
        | _ -> fun _ _ -> DbOk SqlValue.Null

    /// 二項演算子の結果。
    let binaryValueOf (resolve: Prepared) (op: BinaryOp) (l: SqlValue) (r: SqlValue) =
        match op with
        | BinaryOp.Add -> arith Add l r
        | BinaryOp.Sub -> arith Sub l r
        | BinaryOp.Mul -> arith Mul l r
        | BinaryOp.Div -> arith Div l r
        | BinaryOp.Mod -> arith Mod l r
        | BinaryOp.Concat -> concatValueOf l r
        | BinaryOp.Like -> likeBinaryValueOf resolve l r
        | BinaryOp.Eq
        | BinaryOp.Ne
        | BinaryOp.Lt
        | BinaryOp.Le
        | BinaryOp.Gt
        | BinaryOp.Ge -> comparisonBinaryValueOf op l r
        | BinaryOp.And
        | BinaryOp.Or -> logicalBinaryValueOf op l r

    /// BETWEENの3値結果。
    let betweenValueOf (x: SqlValue) (lo: SqlValue) (hi: SqlValue) (negated: bool) =
        match truthOf CompareOp.Ge x lo with
        | DbErr e -> DbErr e
        | DbOk ge ->
            match truthOf CompareOp.Le x hi with
            | DbErr e -> DbErr e
            | DbOk le ->
                match TruthValue.and2 ge le with
                | TruthValue.True -> DbOk(SqlValue.ofBool (not negated))
                | TruthValue.False -> DbOk(SqlValue.ofBool negated)
                | TruthValue.Unknown -> DbOk SqlValue.Null

    /// INリストの最終結果。
    let inListFinalOf (negated: bool) (sawUnknown: bool) =
        if sawUnknown then
            SqlValue.Null
        else
            SqlValue.ofBool negated

    /// IN集合の結果。
    let inSetValueOf (set: Membership) (v: SqlValue) (negated: bool) =
        match set.Contains v with
        | DbErr e -> DbErr e
        | DbOk TruthValue.True -> DbOk(SqlValue.ofBool (not negated))
        | DbOk TruthValue.False -> DbOk(SqlValue.ofBool negated)
        | DbOk TruthValue.Unknown -> DbOk SqlValue.Null

    /// LIKE（ESCAPEなし）の結果。
    let likeValueOf (resolve: Prepared) (x: SqlValue) (pattern: SqlValue) (negated: bool) =
        if SqlValue.isNull x || SqlValue.isNull pattern then
            DbOk SqlValue.Null
        else
            let m =
                likeMatches resolve Scalar.NoEscape (SqlValue.toDisplayString pattern) (SqlValue.toDisplayString x)

            DbOk(SqlValue.ofBool (if negated then not m else m))

    /// LIKE（ESCAPE付き）の結果。
    let likeWithEscapeValueOf (resolve: Prepared) (escape: SqlValue) (x: SqlValue) (pattern: SqlValue) (negated: bool) =
        if SqlValue.isNull escape then
            DbOk SqlValue.Null
        else
            match Scalar.escapeCodePoint (SqlValue.toDisplayString escape) with
            | Error e -> DbErr e
            | Ok cp ->
                match tryLikeMatches resolve cp (SqlValue.toDisplayString pattern) (SqlValue.toDisplayString x) with
                | Error e -> DbErr e
                | Ok m -> DbOk(SqlValue.ofBool (if negated then not m else m))
