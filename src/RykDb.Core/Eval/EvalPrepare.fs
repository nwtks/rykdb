// ===========================================================================
// EvalPrepare — 式評価の準備（スロット解決・演算子準備）。
// 依存: DataType / DbError / Expr / Scalar / Schema / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

/// 式評価の作業領域の上限。
module internal EvalLimits =
    /// 1オペレータあたりのLIKEキャッシュ上限件数。
    [<Literal>]
    let LikeCacheEntries = 1024

    /// 1つの評価準備が覚えるコンパイル済み評価器の上限件数。
    [<Literal>]
    let CompiledEvalEntries = 4096

/// 評価対象の行の参照。
/// JOINのON句では左右の行を連結せずに参照する（構造体なのでヒープ割当なし）。
[<Struct>]
type internal RowView =
    | Single of Row
    | Joined of Row * Row

    /// 相関サブクエリのrunnerへ渡す実際の行。
    /// JOINのON句で相関サブクエリがある場合だけ連結する（通常は分配なし）。
    member this.ToArray() =
        match this with
        | Single row -> row
        | Joined(l, r) -> Array.append l r

    /// 行の列数。
    member this.Length =
        match this with
        | Single r -> r.Length
        | Joined(l, r) -> l.Length + r.Length

    /// 行から列値を引く（JOINは左右を連結せずに読む）。
    /// 範囲外は診断用に式 `e` を添えたInternalErrorにする。
    member this.ValueAt(i: int, e: Expr) =
        let length = this.Length

        if i < 0 || i >= length then
            sprintf "列インデックス%dが範囲外です（%d列中）: %s" i length (Expr.toDisplayString e)
            |> DbError.internalError
            |> DbErr
        else
            match this with
            | Single r -> DbOk r.[i]
            | Joined(l, r) -> if i < l.Length then DbOk l.[i] else DbOk r.[i - l.Length]

/// 1オペレータ分の評価準備。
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
            /// 式ごとのコンパイル済み評価器（参照等価のキャッシュ）。
            /// 上限を超えたら追加しない（行ごとに式を作る呼び出しで増え続けないように）。
            CompiledCache: System.Collections.Generic.Dictionary<Expr, RowView -> DbResult<SqlValue>>
            /// 計画時に解決できなかった列参照の最初のエラー。
            /// 評価は行ごとなので、入力が0行だとこのエラーが表に出ない。
            /// 演算子は `EvalPrepare.checkPrepared` で構築時に検査する。
            FirstError: DbError option
        }

    /// 解決できなかった列参照の最初のエラー（無ければNone）。
    member this.TryError = this.FirstError

    /// コンパイル済み評価器のキャッシュ（式は参照等価で引く）。
    member this.CompiledEvaluators = this.CompiledCache

    /// 列参照を列位置へ解決する。
    /// 計画時に拾えなかった参照だけ `Schema.resolve` に落ちる。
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

/// 評価準備の構築と検査。
/// `Prepared` はこのファイルでだけ生成する（フィールドは private）。
module internal EvalPrepare =
    /// 最初のエラーだけを保持する（2回目以降は捨てる）。
    let private remember (e: DbError) (firstError: DbError option) =
        match firstError with
        | Some _ -> firstError
        | None -> Some e

    /// 列参照を解決する（名前として拾う場合はNameErrorにする）。
    let private resolvedColumnOf (schema: Schema) (asName: bool) (c: ColumnRef) =
        match Schema.resolve c schema with
        | Error _ when asName -> sprintf "'%s' は列でも関数でもありません" c.Name |> DbError.name |> err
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
        | Ok _ -> dict.Add(key, compiled), firstError
        | Error e -> dict.Add(key, compiled), remember e firstError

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
            CompiledCache =
                System.Collections.Generic.Dictionary<Expr, RowView -> DbResult<SqlValue>> HashIdentity.Reference
            FirstError = firstError |> Option.orElse likeError
        }

    /// 解決できなかった列参照があれば、その最初のエラーを返す。
    /// 演算子は行を1つも評価する前にこれを呼び、0行の入力でもNameErrorを返す。
    let checkPrepared (resolve: Prepared) =
        match resolve.TryError with
        | Some e -> err e
        | None -> OkUnit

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
        | Expr.Literal l -> SqlValueCompare.dataType l.ToSqlValue |> Result.toOption
        | Expr.Value v -> SqlValueCompare.dataType v |> Result.toOption
        | Expr.Cast(_, dt) -> Some dt
        | _ -> None

    /// 2つの式が比較可能か検査する。
    let private comparableCheck (schema: Schema) (a: Expr) (b: Expr) =
        match comparableSimpleType schema a, comparableSimpleType schema b with
        | Some ta, Some tb when not (SqlValueCompare.typesComparable ta tb) ->
            sprintf "型 '%s' と '%s' は比較できません" (DataType.toSqlName ta) (DataType.toSqlName tb)
            |> DbError.typeError
            |> err
        | _ -> OkUnit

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
        | _ -> OkUnit

    /// 明示スタックで全ノードを検査する。
    [<TailCall>]
    let rec private checkComparableLoop (schema: Schema) =
        function
        | [] -> OkUnit
        | node :: rest ->
            match comparableNodeCheck schema node with
            | Ok() -> checkComparableLoop schema (List.append (Expr.children node) rest)
            | Error e -> err e

    /// 比較の型を静的に検査する。
    /// 列参照・リテラル・値・CASTから型が決まる比較だけを見て、
    /// `compareValuesV` が型エラーにする組み合わせ（例: INTEGERとTEXT）を
    /// 行の有無に関係なくTypeErrorにする。
    /// 演算・関数・集約の結果は型を決めないので、実行時の判定に委ねる。
    /// 走査は明示スタックなので、式の深さに依存せずスタックを食わない。
    let checkComparableTypes (schema: Schema) (e: Expr) = checkComparableLoop schema [ e ]
