// ===========================================================================
// ParserPratt — 式のPratt構文の結合強度と中置演算子の表。
// 依存: Expr / ParserShared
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
// ===========================================================================

namespace RykDb.Core

/// 中置演算子の種類。
[<RequireQualifiedAccess>]
type internal InfixKind =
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

module internal ParserPratt =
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
        match ParserShared.peek st with
        | Token.Keyword word -> keywordInfix st word
        | Token.Symbol symbol -> symbolInfix symbol
        | _ -> None
