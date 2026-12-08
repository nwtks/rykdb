namespace RykDb.Core

/// 演算子ごとのLIKEキャッシュの上限。
module private EvalLimits =
    [<Literal>]
    let LikeCacheEntries = 1024

/// 1オペレータ分の評価準備。
/// <remarks>
/// 演算子が評価する式から、列参照の解決とリテラルLIKEパターンのコンパイルを
/// 計画時に1回だけ行って保持する。
/// 行ごとの `Schema.resolve` とLIKEの再コンパイルを繰り返さないための前計算である。
/// `Schema` が変わるところ（JOINの出力、集約後など）では新しい `Prepared` を作る。
/// 列パターン（`a LIKE b`）は計画時に決まらないので、評価中に見たパターンを
/// 演算子1つ分のスクラッチ（`LikeCache`、上限付き）に覚えて再利用する。
/// このキャッシュは `Prepared` の外へ出さず、DB / プロセス寿命のものではない。
/// </remarks>
[<NoEquality; NoComparison>]
type internal Prepared =
    private
        {
            Source: Schema
            Resolved:
                System.Collections.Immutable.ImmutableDictionary<struct (string option * string), Result<int, DbError>>
            Patterns:
                System.Collections.Immutable.ImmutableDictionary<
                    struct (int * string),
                    Result<Scalar.LikePattern, DbError>
                 >
            /// 列パターンLIKEのコンパイル結果（演算子ごとのスクラッチ）。
            /// 上限を超えたら追加しない（高カーディナリティのパターンでメモリを食わない）。
            LikeCache: System.Collections.Generic.Dictionary<struct (int * string), Result<Scalar.LikePattern, DbError>>
            /// 計画時に解決できなかった列参照の最初のエラー。
            /// 評価は行ごとなので、入力が0行だとこのエラーが表に出ない。
            /// 演算子は `Eval.checkPrepared` で構築時に検査する。
            FirstError: DbError option
        }

    /// 解決できなかった列参照の最初のエラー（無ければNone）。
    member this.TryError = this.FirstError

    /// 列参照を列位置へ解決する。
    /// 計画時に拾えなかった参照だけ `Schema.resolve` に落ちる。
    /// <remarks>
    /// `TryGetValue` はF# では `bool * 'T` のタプルを返すため行ごとに確保する。
    /// ホットパスなので `ContainsKey` + インデクサで引く（参照の割当なし）。
    /// </remarks>
    member this.Resolve(r: ColumnRef) =
        let key = struct (r.Qualifier, r.Name)

        if this.Resolved.ContainsKey key then
            this.Resolved.[key]
        else
            Schema.resolve r this.Source

    /// コンパイル済みLIKEパターンを返す。
    /// `escape` はコードポイント（`Scalar.NoEscape` = ESCAPEなし）。
    /// リテラル以外のパターンはここでコンパイルし、演算子ごとのスクラッチに覚える。
    member this.Like (escape: int) (pattern: string) =
        let key = struct (escape, pattern)

        if this.Patterns.ContainsKey key then
            this.Patterns.[key]
        else
            match this.LikeCache.TryGetValue key with
            | true, compiled -> compiled
            | false, _ ->
                let compiled =
                    Scalar.compileTokens (if escape = Scalar.NoEscape then None else Some escape) pattern

                if this.LikeCache.Count < EvalLimits.LikeCacheEntries then
                    this.LikeCache.[key] <- compiled

                compiled

/// 評価対象の行。
/// JOINのON句では左右の行を連結せずに参照する（構造体なのでヒープ割当なし）。
[<Struct>]
type private RowView =
    | Single of Row
    | Joined of Row * Row

    /// 相関サブクエリのrunnerへ渡す実際の行。
    /// JOINのON句で相関サブクエリがある場合だけ連結する（通常は分配なし）。
    member this.ToArray() =
        match this with
        | Single row -> row
        | Joined(l, r) -> Array.append l r

/// スカラー式の評価器。
/// 集約を含まない式だけを扱う（集約はEvalに組めない）。
/// NULLの伝播と3値論理はSQL標準に合わせる。
module internal Eval =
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
            match SqlValue.compareValuesV a b with
            | DbErr e -> DbErr e
            | DbOk c -> DbOk(SqlValue.ofBool (applyComparison op c = TruthValue.True))

    /// WHERE用にTruthValueで判定する（UNKNOWNは偽）。
    let private truthOf (op: CompareOp) (a: SqlValue) (b: SqlValue) =
        if SqlValue.isNull a || SqlValue.isNull b then
            DbOk TruthValue.Unknown
        else
            match SqlValue.compareValuesV a b with
            | DbErr e -> DbErr e
            | DbOk c -> DbOk(applyComparison op c)

    /// SqlValueを3値に変換する。
    /// BOOLはそのまま、NULLはUNKNOWN。
    /// BOOLEAN以外はUNKNOWNだが、`WHERE` の互換のためINTEGERだけは
    /// 0 = FALSE / 非0 = TRUEとする（AND / OR / NOT / CASE / IS TRUE / IS UNKNOWNも同じ規則）。
    let private truthOfValue =
        function
        | SqlValue.Bool b -> if b then TruthValue.True else TruthValue.False
        | SqlValue.Int i -> if i <> 0L then TruthValue.True else TruthValue.False
        | _ -> TruthValue.Unknown

    /// 2値（真偽を直接返す）の文脈用。
    /// UNKNOWNはFalse（`WHERE` と同じ扱い）。
    let private boolOf (v: SqlValue) = truthOfValue v = TruthValue.True

    /// 行の列数。
    let private rowLengthOf =
        function
        | Single r -> r.Length
        | Joined(l, r) -> l.Length + r.Length

    /// 行から列値を引く（JOINは左右を連結せずに読む）。
    let private rowValueAt (row: RowView) (i: int) =
        match row with
        | Single r -> DbOk r.[i]
        | Joined(l, r) -> if i < l.Length then DbOk l.[i] else DbOk r.[i - l.Length]

    /// 行の範囲外アクセスを安全なエラーにする。
    let private valueAt (row: RowView) (i: int) (e: Expr) =
        let length = rowLengthOf row

        if i < 0 || i >= length then
            sprintf "列インデックス%dが範囲外です（%d列中）: %s" i length (Expr.toDisplayString e)
            |> DbError.internalError
            |> DbErr
        else
            rowValueAt row i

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
    let private unaryValueOf (op: UnaryOp) (v: SqlValue) =
        match op with
        | UnaryOp.Not -> notValueOf v
        | UnaryOp.Pos -> DbOk v
        | UnaryOp.Neg -> negValueOf v

    /// AND / ORの短絡値。
    let private binaryShortOf (op: BinaryOp) (v: SqlValue) =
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
    let private binaryValueOf (resolve: Prepared) (op: BinaryOp) (l: SqlValue) (r: SqlValue) =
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
    let private betweenValueOf (x: SqlValue) (lo: SqlValue) (hi: SqlValue) (negated: bool) =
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
    let private inListFinalOf (negated: bool) (sawUnknown: bool) =
        if sawUnknown then
            SqlValue.Null
        else
            SqlValue.ofBool negated

    /// IN集合の結果。
    let private inSetValueOf (set: Membership) (v: SqlValue) (negated: bool) =
        match set.Contains v with
        | DbErr e -> DbErr e
        | DbOk TruthValue.True -> DbOk(SqlValue.ofBool (not negated))
        | DbOk TruthValue.False -> DbOk(SqlValue.ofBool negated)
        | DbOk TruthValue.Unknown -> DbOk SqlValue.Null

    /// LIKE（ESCAPEなし）の結果。
    let private likeValueOf (resolve: Prepared) (x: SqlValue) (pattern: SqlValue) (negated: bool) =
        if SqlValue.isNull x || SqlValue.isNull pattern then
            DbOk SqlValue.Null
        else
            let m =
                likeMatches resolve Scalar.NoEscape (SqlValue.toDisplayString pattern) (SqlValue.toDisplayString x)

            DbOk(SqlValue.ofBool (if negated then not m else m))

    /// LIKE（ESCAPE付き）の結果。
    let private likeWithEscapeValueOf
        (resolve: Prepared)
        (escape: SqlValue)
        (x: SqlValue)
        (pattern: SqlValue)
        (negated: bool)
        =
        if SqlValue.isNull escape then
            DbOk SqlValue.Null
        else
            match Scalar.escapeCodePoint (SqlValue.toDisplayString escape) with
            | Error e -> DbErr e
            | Ok cp ->
                match tryLikeMatches resolve cp (SqlValue.toDisplayString pattern) (SqlValue.toDisplayString x) with
                | Error e -> DbErr e
                | Ok m -> DbOk(SqlValue.ofBool (if negated then not m else m))

    /// 継続（評価待ちの処理）。
    /// CPSの継続はクロージャではなく値として持つ。
    /// 再帰を1つの関数stepの自己再帰にまとめれば末尾呼び出しで回り、
    /// ラムダの継続（継続の数だけフレームが積もる）や相互再帰（1フレーム残る）の問題がない。
    type private Kont =
        /// 単項演算子。
        /// 値が上がってから適用する。
        | KUnary of UnaryOp
        /// IS [NOT] TRUE / FALSE / UNKNOWNの判定。
        | KIsTruth of TruthValue * bool
        /// CASTの変換先。
        | KCast of DataType
        /// 二項演算子の左辺を評価中。
        /// 上がってから右辺へ進む。
        | KBinaryL of BinaryOp * Expr
        /// 二項演算子の右辺を評価中。
        /// 上がってから両辺を結合する。
        | KBinaryR of BinaryOp * SqlValue
        | KIsNull of bool
        /// BETWEENはx → lo → hiの順に評価する。
        | KBetweenX of Expr * Expr * bool
        | KBetweenLo of SqlValue * Expr * bool
        | KBetweenHi of SqlValue * SqlValue * bool
        /// INの左辺を評価中（候補リストと否定）。
        | KInX of Expr list * bool
        /// INの候補1件を評価中（左辺の値, 否定, 残りの候補, UNKNOWNを見たか）。
        | KInArg of SqlValue * bool * Expr list * bool
        /// INの集合に対する判定待ち（集合, 否定）。
        | KInSet of Membership * bool
        | KLikeX of Expr * bool * Expr option
        | KLikeP of SqlValue * bool * Expr option
        /// ESCAPE式の評価中（左辺, パターン, 否定）。
        | KLikeE of SqlValue * SqlValue * bool
        /// CASEのWHENを評価中（当該のWHEN/THEN, 残りの枝, ELSE）。
        | KCaseWhen of (Expr * Expr) * (Expr * Expr) list * Expr option
        /// 関数の引数1個を評価中（関数名, 確定済みの逆順, 残りの引数）。
        | KFuncArg of string * SqlValue list * Expr list
        /// COALESCEの残りの引数（NULLのときだけ次を評価する）。
        | KCoalesce of Expr list

    /// 評価機の状態。
    /// 式を1つ降りるか（Descend）、値が上がってきたか（Arrive）。
    /// ヒープに載せない（呼び出しごとに新しい値を作るだけなのでstructで足りる）。
    [<Struct>]
    type private Step =
        | Descend of expr: Expr
        | Arrive of value: SqlValue

    /// 式評価機。
    /// 降りる／上がるを継続スタックKontでつなぐ（CPS）。
    /// 再帰は相互再帰だけで、呼び出しはすべて末尾位置なので
    /// 式の深さ・INの候補数に依存せずスタックは一定（継続はヒープのリストに積む）。
    /// `resolve` は計画時に作った評価準備（`Eval.prepare`）で、
    /// 列解決とLIKEのコンパイルを済ませてある。
    [<TailCall>]
    let rec private step (resolve: Prepared) (row: RowView) (kont: Kont list) =
        function
        | Descend e -> descend resolve row kont e
        | Arrive v ->
            match kont with
            | [] -> DbOk v
            | k :: rest -> arrive resolve row rest v k

    /// 式を1つ降りる（評価機のDescend側）。
    and [<TailCall>] private descend (resolve: Prepared) (row: RowView) (kont: Kont list) =
        function
        | Expr.Literal l -> step resolve row kont (Arrive l.ToSqlValue)
        | Expr.Value v -> step resolve row kont (Arrive v)
        | Expr.Subquery _
        | Expr.Exists _
        | Expr.InSubquery _ -> DbErr(DbError.create ErrorKind.SyntaxError "サブクエリはここでは使えません")
        | Expr.CorrelatedSubquery c ->
            match c.Run(row.ToArray()) with
            | Error er -> DbErr er
            | Ok v -> step resolve row kont (Arrive v)
        | Expr.Column c as e -> descendColumn resolve row kont c e
        | Expr.Name n as e -> descendName resolve row kont n e
        | Expr.Star -> DbErr(DbError.create ErrorKind.SyntaxError "'*' はここでは使えません")
        | Expr.QualifiedStar q -> DbErr(sprintf "'%s.*' はここでは使えません" q |> DbError.name)
        | Expr.Unary(op, x) -> step resolve row (KUnary op :: kont) (Descend x)
        | Expr.Binary(op, a, b) -> step resolve row (KBinaryL(op, b) :: kont) (Descend a)
        | Expr.IsNull(x, negated) -> step resolve row (KIsNull negated :: kont) (Descend x)
        | Expr.IsTruth(x, expected, negated) -> step resolve row (KIsTruth(expected, negated) :: kont) (Descend x)
        | Expr.Between(x, lo, hi, negated) -> step resolve row (KBetweenX(lo, hi, negated) :: kont) (Descend x)
        | Expr.InList(x, list, negated) -> step resolve row (KInX(list, negated) :: kont) (Descend x)
        | Expr.InSet(x, set, negated) -> step resolve row (KInSet(set, negated) :: kont) (Descend x)
        | Expr.Like(x, p, negated, esc) -> step resolve row (KLikeX(p, negated, esc) :: kont) (Descend x)
        | Expr.Case(branches, elseE) -> descendCase resolve row kont branches elseE
        | Expr.FuncCall(n, args) -> descendFuncCall resolve row kont n args
        | Expr.Cast(x, dt) -> step resolve row (KCast dt :: kont) (Descend x)
        | Expr.Default -> DbErr(DbError.create ErrorKind.SyntaxError "DEFAULTはINSERTのVALUESでのみ使えます")
        | Expr.AggCall(f, _, _) -> DbErr(sprintf "%sは集約なのでここでは評価できません" f.Name |> DbError.name)

    /// 列参照を解決し、値を1つ上げる（評価機のDescend側）。
    and [<TailCall>] private descendColumn
        (resolve: Prepared)
        (row: RowView)
        (kont: Kont list)
        (c: ColumnRef)
        (e: Expr)
        =
        match resolve.Resolve c with
        | Error er -> DbErr er
        | Ok i ->
            match valueAt row i e with
            | DbErr er -> DbErr er
            | DbOk v -> step resolve row kont (Arrive v)

    /// 名前参照を列として解決し、値を1つ上げる（解決できなければNameError）。
    and [<TailCall>] private descendName (resolve: Prepared) (row: RowView) (kont: Kont list) (n: string) (e: Expr) =
        let probeRef = { Qualifier = None; Name = n }

        match resolve.Resolve probeRef with
        | Error _ -> DbErr(sprintf "'%s' は列でも関数でもありません" n |> DbError.name)
        | Ok i ->
            match valueAt row i e with
            | DbErr er -> DbErr er
            | DbOk v -> step resolve row kont (Arrive v)

    /// CASEの最初のWHEN（無ければELSE）の評価を開始する。
    and [<TailCall>] private descendCase
        (resolve: Prepared)
        (row: RowView)
        (kont: Kont list)
        (branches: (Expr * Expr) list)
        (elseExpr: Expr option)
        =
        match branches with
        | (w, t) :: tail -> step resolve row (KCaseWhen((w, t), tail, elseExpr) :: kont) (Descend w)
        | [] ->
            match elseExpr with
            | Some elseTree -> step resolve row kont (Descend elseTree)
            | None -> step resolve row kont (Arrive SqlValue.Null)

    /// 関数呼び出しの引数評価を開始する（COALESCEはNULLのときだけ次を評価する）。
    and [<TailCall>] private descendFuncCall
        (resolve: Prepared)
        (row: RowView)
        (kont: Kont list)
        (n: string)
        (args: Expr list)
        =
        if SqlName.equal n "COALESCE" then
            match args with
            | a :: tail -> step resolve row (KCoalesce tail :: kont) (Descend a)
            | [] -> step resolve row kont (Arrive SqlValue.Null)
        else
            match args with
            | a :: tail -> step resolve row (KFuncArg(n, [], tail) :: kont) (Descend a)
            | [] ->
                match Scalar.applyFunc n [||] with
                | Error er -> DbErr er
                | Ok v -> step resolve row kont (Arrive v)

    /// 値が1つ上がってきた（評価機のArrive側）。
    and [<TailCall>] private arrive (resolve: Prepared) (row: RowView) (rest: Kont list) (v: SqlValue) =
        function
        | KUnary op ->
            match unaryValueOf op v with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KBinaryL(op, b) ->
            match binaryShortOf op v with
            | Some res -> step resolve row rest (Arrive res)
            | None -> step resolve row (KBinaryR(op, v) :: rest) (Descend b)
        | KBinaryR(op, l) ->
            match binaryValueOf resolve op l v with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KIsNull negated ->
            let isNull = SqlValue.isNull v
            step resolve row rest (Arrive(SqlValue.ofBool (if negated then not isNull else isNull)))
        | KIsTruth(expected, negated) ->
            let result = truthOfValue v = expected
            step resolve row rest (Arrive(SqlValue.ofBool (if negated then not result else result)))
        | KCast dt ->
            match SqlValue.cast dt v with
            | Error er -> DbErr er
            | Ok res -> step resolve row rest (Arrive res)
        | KBetweenX(lo, hi, negated) -> step resolve row (KBetweenLo(v, hi, negated) :: rest) (Descend lo)
        | KBetweenLo(x, hi, negated) -> step resolve row (KBetweenHi(x, v, negated) :: rest) (Descend hi)
        | KBetweenHi(x, lov, negated) ->
            match betweenValueOf x lov v negated with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KInX(list, negated) ->
            match list with
            | [] -> step resolve row rest (Arrive(SqlValue.ofBool negated))
            | cand :: tail -> step resolve row (KInArg(v, negated, tail, false) :: rest) (Descend cand)
        | KInArg(x, negated, tail, sawUnknown) -> arriveInArg resolve row rest v x negated tail sawUnknown
        | KInSet(set, negated) ->
            match inSetValueOf set v negated with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KLikeX(p, negated, esc) -> step resolve row (KLikeP(v, negated, esc) :: rest) (Descend p)
        | KLikeP(x, negated, esc) ->
            match esc with
            | None ->
                match likeValueOf resolve x v negated with
                | DbErr er -> DbErr er
                | DbOk res -> step resolve row rest (Arrive res)
            | Some escExpr -> step resolve row (KLikeE(x, v, negated) :: rest) (Descend escExpr)
        | KLikeE(x, pattern, negated) ->
            match likeWithEscapeValueOf resolve v x pattern negated with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KCaseWhen((_, t), tail, elseE) -> arriveCaseWhen resolve row rest v t tail elseE
        | KCoalesce remaining -> arriveCoalesce resolve row rest v remaining
        | KFuncArg(n, doneRev, tail) -> arriveFuncArg resolve row rest v n doneRev tail

    /// INリストの候補1件を評価した結果を3値論理で畳み込む。
    and [<TailCall>] private arriveInArg
        (resolve: Prepared)
        (row: RowView)
        (rest: Kont list)
        (v: SqlValue)
        (x: SqlValue)
        (negated: bool)
        (tail: Expr list)
        (sawUnknown: bool)
        =
        match truthOf CompareOp.Eq x v with
        | DbErr er -> DbErr er
        | DbOk TruthValue.True -> step resolve row rest (Arrive(SqlValue.ofBool (not negated)))
        | DbOk tv ->
            let saw = sawUnknown || tv = TruthValue.Unknown

            match tail with
            | [] -> step resolve row rest (Arrive(inListFinalOf negated saw))
            | cand :: more -> step resolve row (KInArg(x, negated, more, saw) :: rest) (Descend cand)

    /// CASEのWHENが真だったときのTHEN評価と、残りのWHEN/ELSEへの継続。
    and [<TailCall>] private arriveCaseWhen
        (resolve: Prepared)
        (row: RowView)
        (rest: Kont list)
        (v: SqlValue)
        (thenExpr: Expr)
        (tail: (Expr * Expr) list)
        (elseExpr: Expr option)
        =
        if not (SqlValue.isNull v) && boolOf v then
            step resolve row rest (Descend thenExpr)
        else
            match tail with
            | (w2, t2) :: more -> step resolve row (KCaseWhen((w2, t2), more, elseExpr) :: rest) (Descend w2)
            | [] ->
                match elseExpr with
                | Some elseTree -> step resolve row rest (Descend elseTree)
                | None -> step resolve row rest (Arrive SqlValue.Null)

    /// COALESCEの残り引数を評価する（NULLのときだけ次を評価する）。
    and [<TailCall>] private arriveCoalesce
        (resolve: Prepared)
        (row: RowView)
        (rest: Kont list)
        (v: SqlValue)
        (remaining: Expr list)
        =
        if not (SqlValue.isNull v) then
            step resolve row rest (Arrive v)
        else
            match remaining with
            | a :: tail -> step resolve row (KCoalesce tail :: rest) (Descend a)
            | [] -> step resolve row rest (Arrive SqlValue.Null)

    /// 関数引数の評価結果を集め、最後にスカラー関数を適用する。
    and [<TailCall>] private arriveFuncArg
        (resolve: Prepared)
        (row: RowView)
        (rest: Kont list)
        (v: SqlValue)
        (n: string)
        (doneRev: SqlValue list)
        (tail: Expr list)
        =
        let acc = v :: doneRev

        match tail with
        | [] ->
            match Scalar.applyFunc n (List.rev acc |> List.toArray) with
            | Error er -> DbErr er
            | Ok res -> step resolve row rest (Arrive res)
        | a :: more -> step resolve row (KFuncArg(n, acc, more) :: rest) (Descend a)

    /// 最初のエラーだけを保持する（2回目以降は捨てる）。
    let private remember (e: DbError) (firstError: DbError option) =
        match firstError with
        | Some _ -> firstError
        | None -> Some e

    /// 列参照を解決する（名前として拾う場合はNameErrorにする）。
    let private resolvedColumnOf (schema: Schema) (asName: bool) (c: ColumnRef) =
        match Schema.resolve c schema with
        | Error _ when asName -> Error(DbError.name (sprintf "'%s' は列でも関数でもありません" c.Name))
        | other -> other

    /// 列解決辞書。
    type private ResolvedColumnMap =
        System.Collections.Immutable.ImmutableDictionary<struct (string option * string), Result<int, DbError>>

    /// 解決結果を辞書へ加え、最初のエラーを更新する。
    let private addResolvedColumnOf
        (dict: ResolvedColumnMap)
        (key: struct (string option * string))
        (resolved: Result<int, DbError>)
        (firstError: DbError option)
        =
        match resolved, firstError with
        | Error e, None -> dict.Add(key, resolved), Some e
        | _ -> dict.Add(key, resolved), firstError

    /// 列参照を1つ解決して準備済み辞書へ加える。
    let private prepareAddColumn
        (schema: Schema)
        (
            acc:
                System.Collections.Immutable.ImmutableDictionary<struct (string option * string), Result<int, DbError>> *
                DbError option
        )
        (asName: bool)
        (c: ColumnRef)
        =
        let dict, firstError = acc
        let key = struct (c.Qualifier, c.Name)

        if dict.ContainsKey key then
            acc
        else
            resolvedColumnOf schema asName c |> addResolvedColumnOf dict key <| firstError

    /// リテラルLIKEパターンの文字列を取り出す（列パターンは対象外）。
    let private likePatternText =
        function
        | Expr.Literal(Literal.String p) -> Some p
        | Expr.Value(SqlValue.Text p) -> Some p
        | _ -> None

    /// ESCAPE式から照合するコードポイントを求める（リテラル以外は計画時に決めない）。
    let private likeEscapeCode (escape: Expr option) =
        match escape with
        | None -> Some Scalar.NoEscape, None
        | Some(Expr.Literal(Literal.String s))
        | Some(Expr.Value(SqlValue.Text s)) ->
            match Scalar.escapeCodePoint s with
            | Ok cp -> Some cp, None
            | Error e -> None, Some e
        | Some _ -> None, None

    /// コードポイントからLIKEパターンをコンパイルする。
    let private compiledLikeOf (code: int) (p: string) =
        Scalar.compileTokens (if code = Scalar.NoEscape then None else Some code) p

    /// LIKEパターン辞書。
    type private LikePatternMap =
        System.Collections.Immutable.ImmutableDictionary<struct (int * string), Result<Scalar.LikePattern, DbError>>

    /// コンパイル結果を辞書へ加え、最初のエラーを更新する。
    let private addLikeOf
        (dict: LikePatternMap)
        (key: struct (int * string))
        (compiled: Result<Scalar.LikePattern, DbError>)
        (firstError: DbError option)
        =
        match compiled with
        | Error e -> dict.Add(key, compiled), remember e firstError
        | Ok _ -> dict.Add(key, compiled), firstError

    /// リテラルLIKEパターンを1つコンパイルして辞書へ加える。
    /// ESCAPEの検証エラーやパターンのコンパイルエラーは、行が1つも流れなくても
    /// 検出できるよう `FirstError` にも載せる。
    let private prepareAddLike
        (
            acc:
                System.Collections.Immutable.ImmutableDictionary<
                    struct (int * string),
                    Result<Scalar.LikePattern, DbError>
                 > *
                DbError option
        )
        (escape: Expr option)
        (pattern: Expr)
        =
        let dict, firstError = acc

        match likePatternText pattern with
        | None -> acc
        | Some p ->
            let code, escapeError = likeEscapeCode escape

            let firstError' =
                match escapeError with
                | Some e -> remember e firstError
                | None -> firstError

            match code with
            | None -> dict, firstError'
            | Some code ->
                let key = struct (code, p)

                if dict.ContainsKey key then
                    dict, firstError'
                else
                    compiledLikeOf code p |> addLikeOf dict key <| firstError'

    /// 空の列解決辞書。
    let private emptyResolvedColumns =
        System.Collections.Immutable.ImmutableDictionary.Create<struct (string option * string), Result<int, DbError>>()

    /// 空のLIKEパターン辞書。
    let private emptyLikePatterns =
        System.Collections.Immutable.ImmutableDictionary.Create<
            struct (int * string),
            Result<Scalar.LikePattern, DbError>
         >()

    /// ノード1つから列参照を準備する。
    let private prepareNodeColumn
        (schema: Schema)
        (
            acc:
                System.Collections.Immutable.ImmutableDictionary<struct (string option * string), Result<int, DbError>> *
                DbError option
        )
        =
        function
        | Expr.Column c -> prepareAddColumn schema acc false c
        | Expr.Name n -> prepareAddColumn schema acc true { Qualifier = None; Name = n }
        | Expr.AggCall(f, _, _) ->
            let err = sprintf "%s は集約なのでここでは評価できません" f.Name |> DbError.name
            fst acc, remember err (snd acc)
        | _ -> acc

    /// 式列から列解決辞書を作る。
    let private prepareColumnsOf (schema: Schema) (exprs: Expr list) =
        ((emptyResolvedColumns, None), exprs)
        ||> List.fold (fun acc e -> Expr.fold (prepareNodeColumn schema) acc e)

    /// ノード1つからリテラルLIKEを準備する。
    let private prepareNodeLike
        (
            acc:
                System.Collections.Immutable.ImmutableDictionary<
                    struct (int * string),
                    Result<Scalar.LikePattern, DbError>
                 > *
                DbError option
        )
        =
        function
        | Expr.Like(_, p, _, esc) -> prepareAddLike acc esc p
        | Expr.Binary(BinaryOp.Like, _, p) -> prepareAddLike acc None p
        | _ -> acc

    /// 式列からLIKEパターン辞書を作る。
    let private prepareLikesOf (exprs: Expr list) =
        ((emptyLikePatterns, None), exprs)
        ||> List.fold (fun acc e -> Expr.fold prepareNodeLike acc e)

    /// 演算子が評価する式から、列解決とリテラルLIKEのコンパイルを1回で済ませる。
    /// 可変のキャッシュではなく、返した値は評価中に変化しない。
    /// 列パターン（`a LIKE b`）は計画時に決まらないので、ここではコンパイルしない。
    let prepare (schema: Schema) (exprs: Expr list) =
        let columns, firstError = prepareColumnsOf schema exprs
        let likes, likeError = prepareLikesOf exprs

        {
            Source = schema
            Resolved = columns
            Patterns = likes
            LikeCache =
                System.Collections.Generic.Dictionary<struct (int * string), Result<Scalar.LikePattern, DbError>>()
            FirstError = firstError |> Option.orElse likeError
        }

    /// 解決できなかった列参照があれば、その最初のエラーを返す。
    /// 演算子は行を1つも評価する前にこれを呼び、0行の入力でもNameErrorを返す。
    let checkPrepared (resolve: Prepared) =
        match resolve.TryError with
        | Some e -> err e
        | None -> ret ()

    /// 列参照の宣言型を解決する（修飾子なしも試す）。
    let private comparableColumnType (schema: Schema) (c: ColumnRef) =
        match Schema.resolve c schema with
        | Ok i -> schema.Columns.[i].DataType
        | Error _ ->
            match Schema.resolve { Qualifier = None; Name = c.Name } schema with
            | Ok i -> schema.Columns.[i].DataType
            | Error _ -> None

    /// 型が静的に決まる式だけ型を返す。
    let private comparableSimpleType (schema: Schema) =
        function
        | Expr.Column c -> comparableColumnType schema c
        | Expr.Name n -> comparableColumnType schema { Qualifier = None; Name = n }
        | Expr.Literal l -> SqlValue.dataType l.ToSqlValue |> Result.toOption
        | Expr.Value v -> SqlValue.dataType v |> Result.toOption
        | Expr.Cast(_, dt) -> Some dt
        | _ -> None

    /// 2つの式が比較可能か検査する。
    let private comparableCheck (schema: Schema) (a: Expr) (b: Expr) =
        match comparableSimpleType schema a, comparableSimpleType schema b with
        | Some ta, Some tb when not (SqlValue.typesComparable ta tb) ->
            sprintf "型 '%s' と '%s' は比較できません" (DataType.toSqlName ta) (DataType.toSqlName tb)
            |> DbError.typeError
            |> err
        | _ -> ret ()

    /// 比較演算子のノードを検査する。
    let private comparisonNodeCheck (schema: Schema) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b)
        | Expr.Binary(BinaryOp.Ne, a, b)
        | Expr.Binary(BinaryOp.Lt, a, b)
        | Expr.Binary(BinaryOp.Le, a, b)
        | Expr.Binary(BinaryOp.Gt, a, b)
        | Expr.Binary(BinaryOp.Ge, a, b) -> Some(comparableCheck schema a b)
        | _ -> None

    /// BETWEENのノードを検査する。
    let private betweenNodeCheck (schema: Schema) =
        function
        | Expr.Between(x, lo, hi, _) -> Some(comparableCheck schema x lo >>= fun () -> comparableCheck schema x hi)
        | _ -> None

    /// INリストのノードを検査する。
    let private inListNodeCheck (schema: Schema) =
        function
        | Expr.InList(x, items, _) -> Some(items |> foldOk (fun () item -> comparableCheck schema x item) ())
        | _ -> None

    /// 比較を含むノード1つを検査する。
    let private comparableNodeCheck (schema: Schema) (node: Expr) =
        match comparisonNodeCheck schema node, betweenNodeCheck schema node, inListNodeCheck schema node with
        | Some result, _, _
        | _, Some result, _
        | _, _, Some result -> result
        | _ -> ret ()

    /// 明示スタックで全ノードを検査する。
    [<TailCall>]
    let rec private checkComparableLoop (schema: Schema) =
        function
        | [] -> ret ()
        | node :: rest ->
            match comparableNodeCheck schema node with
            | Error e -> err e
            | Ok() -> checkComparableLoop schema (List.append (Expr.children node) rest)

    /// 比較の型を静的に検査する。
    /// 列参照・リテラル・値・CASTから型が決まる比較だけを見て、
    /// `compareValuesV` が型エラーにする組み合わせ（例: INTEGERとTEXT）を
    /// 行の有無に関係なくTypeErrorにする。
    /// 演算・関数・集約の結果は型を決めないので、実行時の判定に委ねる。
    /// 走査は明示スタックなので、式の深さに依存せずスタックを食わない。
    let checkComparableTypes (schema: Schema) (e: Expr) = checkComparableLoop schema [ e ]

    /// 計画時に作った評価準備で式を評価する（内部ホットパス用）。
    /// 集約呼び出しはここでエラーになる。
    /// 評価機stepを空の継続スタックで始める（末尾再帰のまま深さ・候補数に依存しない）。
    let evalWithV (resolve: Prepared) (row: Row) (e: Expr) =
        step resolve (Single row) [] (Descend e)

    /// 評価準備で式を評価する（公開境界用）。
    let evalWith (resolve: Prepared) (row: Row) (e: Expr) =
        evalWithV resolve row e |> DbResult.toResult

    /// 式を評価する（評価準備を都度作る簡易版）。
    /// 行ごとに呼ぶホットパスでは `prepare` を1回だけ作って `evalWithV` に渡すこと。
    let eval (schema: Schema) = prepare schema [] |> evalWith

    /// 評価結果をWHEREの真偽へ変換する（UNKNOWNは偽）。
    /// 真偽の解釈は `truthOfValue` に一本化する。
    let private asMatchV (r: DbResult<SqlValue>) =
        match r with
        | DbErr e -> DbErr e
        | DbOk v -> DbOk(truthOfValue v = TruthValue.True)

    /// WHEREの判定（内部ホットパス用）。
    /// UNKNOWNは偽（SQL標準）。
    let matchesWithV (resolve: Prepared) (row: Row) (predicate: Expr) =
        evalWithV resolve row predicate |> asMatchV

    /// JOINのON句（およびresidual）の判定（内部ホットパス用）。
    /// 左右の行を連結せずに、左の列の後ろに右の列が並んでいるものとして評価する。
    /// resolveは `Schema.concat leftSchema rightSchema` とON句の式から作る。
    let matchesJoinedV (resolve: Prepared) (left: Row) (right: Row) (predicate: Expr) =
        step resolve (Joined(left, right)) [] (Descend predicate) |> asMatchV
