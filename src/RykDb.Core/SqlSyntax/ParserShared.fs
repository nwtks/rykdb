// ===========================================================================
// ParserShared — 式・SELECT構文規則が共有する字句ヘルパー。
// 依存: DataType / DbError / Expr
// ===========================================================================

namespace RykDb.Core

/// パーサの状態。
/// 読み取り位置は値が持つのでmutableは使わない。
/// すべての構文規則は (値, 次の状態) を返す純粋な関数になる。
/// `Parameters` は `?` へ出現順に割り当てる値。
type internal PState =
    {
        Tokens: TokenItem array
        Pos: int
        Parameters: SqlValue array
        /// `:name` の名前付きパラメータの値。
        NamedParameters: Map<string, SqlValue>
        /// 列定義の `DEFAULT` 式を読んでいる途中か。
        /// `NOT NULL` などの制約の開始で式を終えるために使う（`NOT IN` などは述語のまま）。
        InDefault: bool
    }

module internal ParserShared =
    /// 型名の綴り → DataTypeの表。綴りを増やすときはここだけ直す
    /// （`dataTypeOfName` と `parseDataType` の両方がこの表から導出される）。
    let private TypeTable =
        [
            "INTEGER", DataType.Integer
            "INT", DataType.Integer
            "BIGINT", DataType.Integer
            "REAL", DataType.Real
            "DOUBLE", DataType.Real
            "TEXT", DataType.Text
            "BLOB", DataType.Blob
            "BOOLEAN", DataType.Boolean
            "BOOL", DataType.Boolean
            "DATE", DataType.Date
            "TIMESTAMP", DataType.Timestamp
            "DATETIME", DataType.Timestamp
            "DECIMAL", DataType.Decimal
            "NUMERIC", DataType.Decimal
            "UUID", DataType.Uuid
        ]

    /// 綴り（大文字）からDataTypeへ。
    /// 未知ならNone。
    let private dataTypeOfName (name: string) =
        TypeTable |> List.tryFind (fun (n, _) -> n = name) |> Option.map snd

    /// 現在位置のトークン。
    let peek (st: PState) = st.Tokens.[st.Pos].Token

    /// 現在位置のソース位置。
    let private peekPos (st: PState) = st.Tokens.[st.Pos].Pos

    /// 1トークン消費した次の状態を返す。
    /// 末尾なら動かない。
    let advance (st: PState) =
        if st.Pos < st.Tokens.Length - 1 then
            { st with Pos = st.Pos + 1 }
        else
            st

    /// 現在位置を添えた構文エラーを返す。
    /// 送出はしない。
    let fail (msg: string) (st: PState) = err (DbError.syntax msg (peekPos st))

    /// 単純リテラルなら式を返す。
    /// `parsePrimaryC` と `ParserDml.parseInsert` のVALUES高速経路が共有する
    /// （同じ分岐を2箇所に持たない）。
    /// 部分アクティブパターンは既定で `Some` を確保するため、
    /// `[<return: Struct>]` + `voption` でホットパスを割当ゼロに保つ。
    [<return: Struct>]
    let (|LiteralExpr|_|) (tok: Token) =
        match tok with
        | Token.IntLit v -> ValueSome(Expr.Literal(Literal.Int v))
        | Token.RealLit v -> ValueSome(Expr.Literal(Literal.Real v))
        | Token.StringLit v -> ValueSome(Expr.Literal(Literal.String v))
        | Token.BlobLit v -> ValueSome(Expr.Literal(Literal.Blob v))
        | Token.Keyword "NULL" -> ValueSome(Expr.Literal Literal.Null)
        | Token.Keyword "TRUE" -> ValueSome(Expr.Literal(Literal.Bool true))
        | Token.Keyword "FALSE" -> ValueSome(Expr.Literal(Literal.Bool false))
        | Token.Keyword "DEFAULT" -> ValueSome Expr.Default
        | _ -> ValueNone

    /// 識別子（引用識別子を含む）なら名前を返す。
    /// 別名の解析には使わない
    /// （`QuotedIdent` は予約語チェックを通さない仕様なので、`Ident` と混ぜると
    /// `"UNION"` を別名にできなくなる）。
    [<return: Struct>]
    let (|NameToken|_|) (tok: Token) =
        match tok with
        | Token.Ident s
        | Token.QuotedIdent s -> ValueSome s
        | _ -> ValueNone

    /// 現在位置が指定の記号か。
    let isSymbol (s: string) (st: PState) =
        match peek st with
        | Token.Symbol x -> x = s
        | _ -> false

    /// 現在位置が指定のキーワードか。
    let isKeyword (k: string) (st: PState) =
        match peek st with
        | Token.Keyword x -> x = k
        | _ -> false

    /// 集合演算の語。
    /// これらは予約語ではないため、テーブル別名として飲み込むと
    /// 後続のSELECTが別の文として実行されてしまう。
    let SetOperationWords = Set.ofList [ "UNION"; "INTERSECT"; "EXCEPT" ]

    /// 未対応のJOIN系の語。
    /// テーブル別名として飲み込むと、RIGHT JOINなどがINNER JOINとして静かに実行される。
    let UnsupportedJoinWords =
        Set.ofList [ "RIGHT"; "FULL"; "NATURAL"; "OUTER"; "LATERAL" ]

    /// 対応済みのJOINの語。
    /// 裸の別名として飲み込むと `FROM t CROSS JOIN u` が `FROM t AS CROSS JOIN u` になるため、
    /// テーブル別名の位置では消費しない（`parseJoinsLoop` がJOINとして読む）。
    let private SupportedJoinWords = Set.ofList [ "CROSS" ]

    /// 裸の別名として飲み込んではいけない語。
    /// 集合演算の語はここでは消費せず、後続の構文規則（集合演算・文の境界）に判定を委ねる。
    let ReservedAliasWords =
        Set.union (Set.union SetOperationWords UnsupportedJoinWords) SupportedJoinWords

    /// 現在位置が指定した識別子（大文字小文字を無視）か。
    let isIdentName (name: string) (st: PState) =
        match peek st with
        | Token.Ident s -> s.ToUpperInvariant() = name
        | _ -> false

    /// 指定した識別子があれば消費する（無くてもエラーにしない）。
    let eatIdentName (name: string) (st: PState) =
        if isIdentName name st then advance st else st

    /// 未対応語をテーブル別名として飲み込まないためのメッセージ。
    let unsupportedAliasMessage (word: string) =
        match word with
        | "UNION"
        | "INTERSECT"
        | "EXCEPT" -> sprintf "%sは集合演算として解釈されます（列や表の別名にする場合はASを付けてください）" word
        | "RIGHT"
        | "FULL"
        | "NATURAL"
        | "OUTER" -> sprintf "%sは未対応です（INNER JOIN / LEFT JOIN / CROSS JOINに対応。別名にする場合はASを付けてください）" word
        | "LATERAL" -> sprintf "%sは未対応です（LATERAL JOINは使えません。別名にする場合はASを付けてください）" word
        | _ -> sprintf "%sは未対応です" word

    /// 指定の記号を消費する（無ければ何もしない）。
    let private eatSymbol (s: string) (st: PState) =
        if isSymbol s st then advance st else st

    /// 指定のキーワードを消費する（無ければ何もしない）。
    let eatKeyword (k: string) (st: PState) =
        if isKeyword k st then advance st else st

    /// 指定の記号を消費する（無ければSyntaxError）。
    let expectSymbol (s: string) (st: PState) =
        if isSymbol s st then
            ret ((), advance st)
        else
            fail (sprintf "'%s' が必要ですが見つかりませんでした" s) st

    /// 指定のキーワードを消費する（無ければSyntaxError）。
    let expectKeyword (k: string) (st: PState) =
        if isKeyword k st then
            ret ((), advance st)
        else
            fail (sprintf "%sが必要ですが見つかりませんでした" k) st

    /// 末尾の ';' は任意なので、失敗扱いにしない。
    let eatOptionalSemicolon (st: PState) = ret ((), eatSymbol ";" st)

    /// 識別子を読む。
    /// 型名（INTEGERなど）は予約語ではなくIdentとして字句解析されるので、ここでそのまま通る。
    let parseIdent (st: PState) =
        match peek st with
        | NameToken s -> ret (s, advance st)
        | _ -> fail "識別子が必要ですが見つかりませんでした" st

    /// 括弧の対応を取って読み飛ばす（CASTの型引数用）。
    [<TailCall>]
    let rec private skipParensLoop (depth: int) (st: PState) =
        if depth = 0 then
            ret st
        elif st.Pos >= st.Tokens.Length - 1 then
            fail "型引数の ')' がありません" st
        else
            match peek st with
            | Token.Symbol "(" -> skipParensLoop (depth + 1) (advance st)
            | Token.Symbol ")" -> skipParensLoop (depth - 1) (advance st)
            | _ -> skipParensLoop depth (advance st)

    /// 括弧の対応を取って読み飛ばす（CASTの型引数用）。
    let skipParens (st: PState) =
        if isSymbol "(" st then
            skipParensLoop 1 (advance st)
        else
            ret st

    /// 括弧で囲まれた識別子リストを読む（走査ループ）。
    [<TailCall>]
    let rec private parseParenIdentListLoop (acc: string list) (st: PState) =
        match parseIdent st with
        | Error e -> err e
        | Ok(c, st) ->
            if isSymbol "," st then
                advance st |> parseParenIdentListLoop (c :: acc)
            else
                expectSymbol ")" st |> Result.map (fun (_, st) -> List.rev (c :: acc), st)

    /// 括弧で囲まれた識別子リストを読む。
    let parseParenIdentList (st: PState) =
        expectSymbol "(" st >>= fun (_, st) -> parseParenIdentListLoop [] st

    /// 型名をDataTypeとして読む（未知の型はSyntaxError）。
    let parseDataType (st: PState) =
        match peek st with
        | Token.Ident s ->
            match dataTypeOfName (s.ToUpperInvariant()) with
            | Some dt -> ret (dt, advance st)
            | None -> fail (sprintf "未知の型 '%s'" s) st
        | _ -> fail "型名が必要です" st

    /// テーブル別名を読む。
    /// 未対応のSQL語は裸の別名として飲み込まない（`AS` を付ければ別名として使える）。
    /// 集合演算の語（UNIONなど）はここでは消費もエラーもしない
    /// （`SELECT ... FROM t UNION ALL ...` を後段の集合演算の規則で扱うため）。
    /// `USING` はここでは消費せず、呼び出し側がJOIN / DELETEの文脈に応じてエラーにする。
    /// `RETURNING` は `DELETE FROM t RETURNING ...` の句として後段で読む。
    let parseTableAlias (st: PState) =
        if isKeyword "AS" st then
            advance st |> parseIdent |> Result.map (fun (a, st) -> Some a, st)
        else
            match peek st with
            | Token.Ident s when s.ToUpperInvariant() = "USING" -> ret (None, st)
            | Token.Ident s when s.ToUpperInvariant() = "RETURNING" -> ret (None, st)
            | Token.Ident s when Set.contains (s.ToUpperInvariant()) SetOperationWords -> ret (None, st)
            | Token.Ident s when Set.contains (s.ToUpperInvariant()) SupportedJoinWords -> ret (None, st)
            | Token.Ident s when Set.contains (s.ToUpperInvariant()) UnsupportedJoinWords ->
                fail (unsupportedAliasMessage (s.ToUpperInvariant())) st
            | Token.Ident s -> ret (Some s, advance st)
            | Token.QuotedIdent s -> ret (Some s, advance st)
            | _ -> ret (None, st)

    /// 現在位置が `識別子 . *` の形かどうかを返す。
    /// 先頭が識別子でない `NULL.*` などを誤って `QualifiedStar ""` にしないよう、字句も検証する。
    let isDotStar (st: PState) =
        st.Pos + 2 < st.Tokens.Length
        && (match st.Tokens.[st.Pos].Token with
            | Token.Ident _
            | Token.QuotedIdent _ -> true
            | _ -> false)
        && st.Tokens.[st.Pos + 1].Token = Token.Symbol "."
        && st.Tokens.[st.Pos + 2].Token = Token.Symbol "*"

    // -----------------------------------------------------------------------
    // 式（Pratt / precedence climbing）
    //
    // 優先順位（低い → 高い）:
    //   OR 10
    //   AND 20
    //   NOT（前置）30
    //   比較 / IS / IN / BETWEEN / LIKE 40（非結合）
    //   + - || 50
    //   * / % 60
    //   単項 + -（前置）70
    //   primary
    //
    // 中置演算子はループで左から読み、右辺だけを結合強度で再帰させる。
    // 左結合の右辺はlbp + 1、比較・述語の右辺は50（加算以上）で読む。
    // 述語は非結合なので、1つの式に2つ目の述語が来たらエラーにする。
    //
    // 再帰はすべて「継続を引数で受け、末尾で呼ぶ」形にする。
    // 継続はヒープに積まれるので、括弧・前置演算子・CASE・関数呼び出し・
    // サブクエリの入れ子段数に依存せずスタックは一定になる。
    // 深さ上限は設けない。
    // -----------------------------------------------------------------------

    /// ORの結合強度。
    [<Literal>]
    let OrBp = 10

    /// ANDの結合強度。
    [<Literal>]
    let AndBp = 20

    /// NOT（前置）の結合強度。
    [<Literal>]
    let NotPrefixBp = 30

    /// 比較・述語の結合強度（非結合）。
    [<Literal>]
    let CompareBp = 40

    /// 比較・述語の右辺を読む最低結合強度。
    /// 加算（50）以上を受けるので `a = b + c` は比較の右辺に入り、
    /// `a = b IS NULL` のISは右辺に入らない。
    [<Literal>]
    let PredicateRightBp = 50

    /// 加減の結合強度。
    [<Literal>]
    let AddBp = 50

    /// 乗除の結合強度。
    [<Literal>]
    let MulBp = 60

    /// 単項 +/- の結合強度。
    [<Literal>]
    let UnaryBp = 70

    /// 中置演算子の種類。
    [<RequireQualifiedAccess>]
    type InfixKind =
        /// 左結合の二項演算子
        | Binary of BinaryOp
        /// 比較（非結合）
        | Compare of BinaryOp
        /// IS [NOT] NULL / TRUE / FALSE / UNKNOWN
        | IsPredicate
        /// [NOT] IN
        | InPredicate of bool
        /// [NOT] BETWEEN
        | BetweenPredicate of bool
        /// [NOT] LIKE
        | LikePredicate of bool
        /// NOTの後ろがIN / BETWEEN / LIKEでない
        | BadNot

    /// 記号トークンを中置演算子として解釈する。
    let private symbolInfix =
        function
        | "=" -> Some(CompareBp, InfixKind.Compare BinaryOp.Eq)
        | "<>" -> Some(CompareBp, InfixKind.Compare BinaryOp.Ne)
        | "!=" -> Some(CompareBp, InfixKind.Compare BinaryOp.Ne)
        | "<=" -> Some(CompareBp, InfixKind.Compare BinaryOp.Le)
        | ">=" -> Some(CompareBp, InfixKind.Compare BinaryOp.Ge)
        | "<" -> Some(CompareBp, InfixKind.Compare BinaryOp.Lt)
        | ">" -> Some(CompareBp, InfixKind.Compare BinaryOp.Gt)
        | "+" -> Some(AddBp, InfixKind.Binary BinaryOp.Add)
        | "-" -> Some(AddBp, InfixKind.Binary BinaryOp.Sub)
        | "||" -> Some(AddBp, InfixKind.Binary BinaryOp.Concat)
        | "*" -> Some(MulBp, InfixKind.Binary BinaryOp.Mul)
        | "/" -> Some(MulBp, InfixKind.Binary BinaryOp.Div)
        | "%" -> Some(MulBp, InfixKind.Binary BinaryOp.Mod)
        | _ -> None

    /// NOTの後ろの字句を見て、否定の述語の種類を決める。
    let private notInfix (st: PState) =
        let next =
            if st.Pos + 1 < st.Tokens.Length then
                st.Tokens.[st.Pos + 1].Token
            else
                Token.Eos

        match next with
        | Token.Keyword "IN" -> Some(CompareBp, InfixKind.InPredicate true)
        | Token.Keyword "BETWEEN" -> Some(CompareBp, InfixKind.BetweenPredicate true)
        | Token.Keyword "LIKE" -> Some(CompareBp, InfixKind.LikePredicate true)
        | _ -> Some(CompareBp, InfixKind.BadNot)

    /// `NOT` の後ろが否定の述語（IN / BETWEEN / LIKE）か。
    let private notStartsPredicate (st: PState) =
        let next =
            if st.Pos + 1 < st.Tokens.Length then
                st.Tokens.[st.Pos + 1].Token
            else
                Token.Eos

        match next with
        | Token.Keyword "IN"
        | Token.Keyword "BETWEEN"
        | Token.Keyword "LIKE" -> true
        | _ -> false

    /// キーワードトークンを中置演算子として解釈する。
    let private keywordInfix (st: PState) =
        function
        | "OR" -> Some(OrBp, InfixKind.Binary BinaryOp.Or)
        | "AND" -> Some(AndBp, InfixKind.Binary BinaryOp.And)
        | "IS" -> Some(CompareBp, InfixKind.IsPredicate)
        | "IN" -> Some(CompareBp, InfixKind.InPredicate false)
        | "BETWEEN" -> Some(CompareBp, InfixKind.BetweenPredicate false)
        | "LIKE" -> Some(CompareBp, InfixKind.LikePredicate false)
        | "NOT" ->
            if st.InDefault && not (notStartsPredicate st) then
                None
            else
                notInfix st
        | _ -> None

    /// 現在位置が中置演算子なら (左の結合強度, 種類) を返す。
    /// NOTは後ろの字句を見て否定の述語かを決める。
    let infixAt (st: PState) =
        match peek st with
        | Token.Keyword word -> keywordInfix st word
        | Token.Symbol symbol -> symbolInfix symbol
        | _ -> None
