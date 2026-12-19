// ===========================================================================
// ParserExpr — 式（Pratt + CPS）とSELECTの構文規則。
// 依存: AggFunc / Expr / ParserShared / TruthValue
// 例外: 式のPratt構文とCPS評価グループは相互再帰のため単一ファイルに残す（<=800行）。
// ===========================================================================

namespace RykDb.Core

open ParserShared

module internal ParserExpr =
    /// 集合演算がORDER BY / LIMITの後ろに続いている場合は、専用のエラーにする。
    /// ORDER BY / LIMITは複合文全体に掛かるため、枝の後ろ（集合演算より前）にしか書けない。
    let private rejectSetOperation (st: PState) =
        match peek st with
        | Token.Ident s when Set.contains (s.ToUpperInvariant()) SetOperationWords ->
            fail "UNION / INTERSECT / EXCEPTはORDER BY / LIMITより前に書いてください" st
        | _ -> ret ()

    /// JOINの位置に未対応構文が来たら、別名や別のJOINとして解釈せず明示エラーにする。
    /// テーブルに `AS` で別名を付けた場合（`FROM t AS x RIGHT JOIN u`）もここで拾う。
    let private rejectUnsupportedClause (st: PState) =
        match peek st with
        | Token.Symbol "," -> fail "カンマ結合は未対応です（JOIN ... ONまたはCROSS JOINを使ってください）" st
        | Token.Ident s when Set.contains (s.ToUpperInvariant()) UnsupportedJoinWords ->
            fail (unsupportedAliasMessage (s.ToUpperInvariant())) st
        | _ -> ret ()

    /// 列の別名を読む。
    /// 未対応のSQL語（UNION / RIGHTなど）は裸の別名として飲み込まない
    /// （後続のSELECTが別の文として実行されるのを防ぐ。`AS` を付ければ別名にできる）。
    let private parseOptAlias (st: PState) =
        if isKeyword "AS" st then
            advance st |> parseIdent |> Result.map (fun (a, st) -> Some a, st)
        else
            match peek st with
            | Token.Ident s when Set.contains (s.ToUpperInvariant()) ReservedAliasWords -> ret (None, st)
            | Token.Ident s -> ret (Some s, advance st)
            | Token.QuotedIdent s -> ret (Some s, advance st)
            | _ -> ret (None, st)

    /// JOINの種類（INNER / LEFT [OUTER] / CROSS）を読む。
    /// 語を消費した後の状態と種類を返す。
    /// どの語も無ければNone。
    let private parseJoinKind (st: PState) =
        if isKeyword "INNER" st then
            Some(JoinKind.Inner, advance st)
        elif isKeyword "LEFT" st then
            Some(JoinKind.Left, advance st |> eatIdentName "OUTER")
        elif isIdentName "CROSS" st then
            Some(JoinKind.Cross, advance st)
        else
            None

    /// 式を1つ読み、継続へ渡す。
    /// 継続は「残りの解析」を表す関数で、必ず末尾位置で呼ぶ。
    /// これにより式・サブクエリの入れ子段数に依存せずスタックは積み上がらない。
    /// 実行時の末尾呼び出しはDirectory.Build.propsのTailcalls=trueと
    /// 深い入れ子の回帰テストで担保する。
    [<TailCall>]
    let rec private parseExprC (st: PState) (k: Expr * PState -> Result<'r, DbError>) : Result<'r, DbError> =
        parseExprBpC 0 st k

    /// 結合強度minBp以上の式を読む。
    and [<TailCall>] private parseExprBpC (minBp: int) (st: PState) (k: Expr * PState -> Result<'r, DbError>) =
        parsePrefixC minBp st (fun (left, st) -> parseExprLoopC minBp false left st k)

    /// 中置演算子のループ。
    /// 右辺を読むときは継続を1つ積み、読み終えたら自分自身か継続を末尾で呼ぶ。
    and private parseExprLoopC
        (minBp: int)
        (seenPredicate: bool)
        (left: Expr)
        (st: PState)
        (k: Expr * PState -> Result<'r, DbError>)
        =
        match peek st with
        | Token.Symbol "." ->
            match left with
            | Expr.Column { Qualifier = Some _ } -> fail "3部名（a.b.c）は未対応です（テーブル別名または列の別名を使ってください）" st
            | _ -> fail "'.' の後ろには列名か '*' が必要です（修飾子は識別子にだけ付けられます）" st
        | _ ->
            match infixAt st with
            | Some(lbp, kind) when lbp >= minBp ->
                if seenPredicate && lbp >= CompareBp then
                    fail "比較・述語は1つの式に1回だけ書けます（括弧で囲んでください）" st
                else
                    match kind with
                    | InfixKind.Binary op ->
                        parseExprBpC (lbp + 1) (advance st) (fun (right, st) ->
                            parseExprLoopC minBp false (Expr.Binary(op, left, right)) st k)
                    | InfixKind.Compare op ->
                        parseExprBpC PredicateRightBp (advance st) (fun (right, st) ->
                            parseExprLoopC minBp true (Expr.Binary(op, left, right)) st k)
                    | InfixKind.IsPredicate ->
                        let afterIs = advance st
                        let negated = isKeyword "NOT" afterIs
                        let afterNot = eatKeyword "NOT" afterIs

                        if isKeyword "TRUE" afterNot then
                            parseExprLoopC
                                minBp
                                true
                                (Expr.IsTruth(left, TruthValue.True, negated))
                                (advance afterNot)
                                k
                        elif isKeyword "FALSE" afterNot then
                            parseExprLoopC
                                minBp
                                true
                                (Expr.IsTruth(left, TruthValue.False, negated))
                                (advance afterNot)
                                k
                        elif isIdentName "UNKNOWN" afterNot then
                            parseExprLoopC
                                minBp
                                true
                                (Expr.IsTruth(left, TruthValue.Unknown, negated))
                                (advance afterNot)
                                k
                        else
                            match expectKeyword "NULL" afterNot with
                            | Error e -> err e
                            | Ok(_, st) -> parseExprLoopC minBp true (Expr.IsNull(left, negated)) st k
                    | InfixKind.InPredicate negated ->
                        let atIn = if negated then advance st else st

                        match expectKeyword "IN" atIn with
                        | Error e -> err e
                        | Ok(_, st) ->
                            parseInPredicateBodyC left negated st (fun (expr, st) ->
                                parseExprLoopC minBp true expr st k)
                    | InfixKind.BetweenPredicate negated ->
                        let atBetween = if negated then advance st else st

                        match expectKeyword "BETWEEN" atBetween with
                        | Error e -> err e
                        | Ok(_, st) ->
                            parseExprBpC PredicateRightBp st (fun (lo, st) ->
                                match expectKeyword "AND" st with
                                | Error e -> err e
                                | Ok(_, st) ->
                                    parseExprBpC PredicateRightBp st (fun (hi, st) ->
                                        parseExprLoopC minBp true (Expr.Between(left, lo, hi, negated)) st k))
                    | InfixKind.LikePredicate negated ->
                        let atLike = if negated then advance st else st

                        match expectKeyword "LIKE" atLike with
                        | Error e -> err e
                        | Ok(_, st) ->
                            parseExprBpC PredicateRightBp st (fun (pattern, st) ->
                                if isIdentName "ESCAPE" st then
                                    parseExprBpC PredicateRightBp (advance st) (fun (escape, st) ->
                                        parseExprLoopC
                                            minBp
                                            true
                                            (Expr.Like(left, pattern, negated, Some escape))
                                            st
                                            k)
                                else
                                    parseExprLoopC minBp true (Expr.Like(left, pattern, negated, None)) st k)
                    | InfixKind.BadNot -> fail "NOTの後ろにはIN / BETWEEN / LIKEが必要です" (advance st)
            | _ -> k (left, st)

    /// 前置演算子（NOT / 単項 - +）とprimary。
    and [<TailCall>] private parsePrefixC (minBp: int) (st: PState) (k: Expr * PState -> Result<'r, DbError>) =
        match peek st with
        | Token.Keyword "NOT" when NotPrefixBp >= minBp ->
            parseExprBpC NotPrefixBp (advance st) (fun (operand, st) -> k (Expr.Unary(UnaryOp.Not, operand), st))
        | Token.Symbol "-" when UnaryBp >= minBp ->
            parseExprBpC UnaryBp (advance st) (fun (operand, st) -> k (Expr.Unary(UnaryOp.Neg, operand), st))
        | Token.Symbol "+" when UnaryBp >= minBp ->
            parseExprBpC UnaryBp (advance st) (fun (operand, st) -> k (Expr.Unary(UnaryOp.Pos, operand), st))
        | _ -> parsePrimaryC st k

    /// 原子式（リテラル・列・関数・括弧・サブクエリ）を読む。
    and [<TailCall>] private parsePrimaryC (st: PState) (k: Expr * PState -> Result<'r, DbError>) =
        match peek st with
        | LiteralExpr e -> k (e, advance st)
        | Token.Param i ->
            match Array.tryItem i st.Parameters with
            | Some v -> k (Expr.Value v, advance st)
            | None -> fail (sprintf "パラメータ ?%d が指定されていません" (i + 1)) st
        | Token.NamedParam name ->
            match Map.tryFind name st.NamedParameters with
            | Some v -> k (Expr.Value v, advance st)
            | None -> fail (sprintf "パラメータ :%s が指定されていません" name) st
        | Token.Keyword "CASE" -> parseCaseC st k
        | Token.Symbol "*" -> k (Expr.Star, advance st)
        | Token.Keyword "EXISTS" -> parseExistsC st k
        | Token.Symbol "(" -> parseParenExprC st k
        | NameToken name -> parseNamedPrimaryC name st k
        | _ -> fail "式が必要ですが見つかりませんでした" st

    /// CASE式。
    /// 単純CASE（`CASE式WHEN値THEN ...`）は未対応なので、式が来た時点で明示エラーにする。
    and private parseCaseC (st: PState) (k: Expr * PState -> Result<'r, DbError>) =
        match expectKeyword "CASE" st with
        | Error e -> err e
        | Ok(_, st) ->
            if isKeyword "WHEN" st || isKeyword "ELSE" st || isKeyword "END" st then
                parseCaseBranchesC [] st (fun (branches, st) ->
                    if List.isEmpty branches then
                        fail "CASEにはWHEN句が必要です" st
                    elif isKeyword "ELSE" st then
                        parseExprC (advance st) (fun (elseE, st) ->
                            match expectKeyword "END" st with
                            | Error e -> err e
                            | Ok(_, st) -> k (Expr.Case(branches, Some elseE), st))
                    else
                        match expectKeyword "END" st with
                        | Error e -> err e
                        | Ok(_, st) -> k (Expr.Case(branches, None), st))
            else
                fail "単純CASE（CASE 式 WHEN ...）は未対応です（CASE WHEN 条件 THEN ...を使ってください）" st

    /// CASEのWHEN節を読む。
    and [<TailCall>] private parseCaseBranchesC
        (acc: (Expr * Expr) list)
        (st: PState)
        (k: (Expr * Expr) list * PState -> Result<'r, DbError>)
        =
        if isKeyword "WHEN" st then
            parseExprC (advance st) (fun (cond, st) ->
                match expectKeyword "THEN" st with
                | Error e -> err e
                | Ok(_, st) -> parseExprC st (fun (res, st) -> parseCaseBranchesC ((cond, res) :: acc) st k))
        else
            k (List.rev acc, st)

    /// EXISTS (SELECT ...)
    and [<TailCall>] private parseExistsC (st: PState) (k: Expr * PState -> Result<'r, DbError>) =
        match advance st |> expectSymbol "(" with
        | Error e -> err e
        | Ok(_, afterParen) ->
            parseSelectStatementC afterParen (fun (sel, st) ->
                match expectSymbol ")" st with
                | Error e -> err e
                | Ok(_, st) -> k (Expr.Exists sel, st))

    /// 括弧付きの式、またはスカラーサブクエリ `(SELECT ...)`。
    and [<TailCall>] private parseParenExprC (st: PState) (k: Expr * PState -> Result<'r, DbError>) =
        let afterParen = advance st

        if isKeyword "SELECT" afterParen then
            parseSelectStatementC afterParen (fun (sel, st) ->
                match expectSymbol ")" st with
                | Error e -> err e
                | Ok(_, st) -> k (Expr.Subquery sel, st))
        else
            parseExprC afterParen (fun (e, st) ->
                match expectSymbol ")" st with
                | Error e -> err e
                | Ok(_, st) -> k (e, st))

    /// 識別子の後ろ（列参照 / t.* / 関数呼び出し / CAST）。
    and [<TailCall>] private parseNamedPrimaryC (name: string) (st: PState) (k: Expr * PState -> Result<'r, DbError>) =
        let quoted =
            match peek st with
            | Token.QuotedIdent _ -> true
            | _ -> false

        let st = advance st

        if isSymbol "." st then
            let afterDot = advance st

            if isSymbol "*" afterDot then
                k (Expr.QualifiedStar name, advance afterDot)
            else
                match parseIdent afterDot with
                | Error e -> err e
                | Ok(c, st) -> k (Expr.Column { Qualifier = Some name; Name = c }, st)
        elif isSymbol "(" st then
            if not quoted && name.ToUpperInvariant() = "CAST" then
                parseCastExprC st k
            else
                parseCallBodyC name st k
        else
            k (Expr.Name name, st)

    /// CAST(expr AS型[型引数])。
    and [<TailCall>] private parseCastExprC (st: PState) (k: Expr * PState -> Result<'r, DbError>) =
        match expectSymbol "(" st with
        | Error e -> err e
        | Ok(_, st) ->
            parseExprC st (fun (e, st) ->
                match expectKeyword "AS" st with
                | Error e -> err e
                | Ok(_, st) ->
                    match parseDataType st with
                    | Error e -> err e
                    | Ok(dt, st) ->
                        match skipParens st with
                        | Error e -> err e
                        | Ok st ->
                            match expectSymbol ")" st with
                            | Error e -> err e
                            | Ok(_, st) -> k (Expr.Cast(e, dt), st))

    /// 関数呼び出し（集約のDISTINCTとCOUNT(*) を含む）。
    and [<TailCall>] private parseCallBodyC (name: string) (st: PState) (k: Expr * PState -> Result<'r, DbError>) =
        match expectSymbol "(" st with
        | Error e -> err e
        | Ok(_, st) ->
            let upper = name.ToUpperInvariant()
            let isAgg = (AggFunc.tryParse upper).IsSome

            if upper = "COUNT" && isSymbol "*" st then
                match advance st |> expectSymbol ")" with
                | Error e -> err e
                | Ok(_, st) -> k (Expr.AggCall(AggFunc.Count, false, Expr.Star), st)
            elif isAgg && isSymbol "*" st then
                fail (sprintf "%sに '*' は使えません（'*' を使えるのはCOUNT(*)だけです）" upper) st
            else
                let distinct = isAgg && isKeyword "DISTINCT" st
                let st = if distinct then advance st else st

                parseExprListC st (fun (argList, st) ->
                    match AggFunc.tryParse upper, argList with
                    | Some _, Expr.Star :: _ -> fail (sprintf "%sに '*' は使えません（'*' を使えるのはCOUNT(*)だけです）" upper) st
                    | Some _, Expr.QualifiedStar _ :: _ ->
                        fail (sprintf "%sに 't.*' は使えません（'*' を使えるのはCOUNT(*)だけです）" upper) st
                    | Some agg, [ arg ] -> k (Expr.AggCall(agg, distinct, arg), st)
                    | Some _, args -> fail (sprintf "%sの引数は1個です（%d個渡されました）" upper args.Length) st
                    | _ -> k (Expr.FuncCall(upper, argList), st))

    /// 式の並びを読むループ。
    and private parseExprListLoop (acc: Expr list) (st: PState) (k: Expr list * PState -> Result<'r, DbError>) =
        parseExprC st (fun (e, st) ->
            if isSymbol "," st then
                parseExprListLoop (e :: acc) (advance st) k
            else
                match expectSymbol ")" st with
                | Error e -> err e
                | Ok(_, st) -> k (List.rev (e :: acc), st))

    /// `(` の後ろの式を `,` 区切りで読み、`)` まで消費する。
    and [<TailCall>] private parseExprListC (st: PState) (k: Expr list * PState -> Result<'r, DbError>) =
        parseExprListLoop [] st k

    /// INの右辺（`(SELECT ...)` か式のリスト）を読み、`)` まで消費する。
    and [<TailCall>] private parseInPredicateBodyC
        (left: Expr)
        (negated: bool)
        (st: PState)
        (k: Expr * PState -> Result<'r, DbError>)
        =
        match expectSymbol "(" st with
        | Error e -> err e
        | Ok(_, afterParen) ->
            if isKeyword "SELECT" afterParen then
                parseSelectStatementC afterParen (fun (sel, st) ->
                    match expectSymbol ")" st with
                    | Error e -> err e
                    | Ok(_, st) -> k (Expr.InSubquery(left, sel, negated), st))
            else
                parseExprListC afterParen (fun (xs, st) -> k (Expr.InList(left, xs, negated), st))

    /// SELECT文（集合演算の複合文を含む）。
    /// 先頭のSELECT（コア）→ 集合演算の枝 → ORDER BY / LIMIT / OFFSETの順に読む。
    /// ORDER BY / LIMITは複合文全体に掛かる（枝の後ろには書けない）。
    and [<TailCall>] private parseSelectStatementC (st: PState) (k: SelectStatement * PState -> Result<'r, DbError>) =
        parseSelectCoreC st (fun (core, st) ->
            parseSetOperationsC [] st (fun (setOps, st) ->
                parseOrderByC st (fun (orderBy, st) ->
                    parseLimitOffsetC st (fun ((limit, offset), st) ->
                        match rejectSetOperation st with
                        | Error e -> err e
                        | Ok() ->
                            k (
                                { core with
                                    SetOperations = setOps
                                    OrderBy = orderBy
                                    Limit = limit
                                    Offset = offset
                                },
                                st
                            )))))

    /// 集合演算を除いた1つのSELECT（`SELECT ... WHERE ... GROUP BY ... HAVING ...`）。
    /// `ORDER BY` / `LIMIT` / `OFFSET` は複合文全体に掛かるのでここでは読まない。
    and [<TailCall>] private parseSelectCoreC (st: PState) (k: SelectStatement * PState -> Result<'r, DbError>) =
        match expectKeyword "SELECT" st with
        | Error e -> err e
        | Ok(_, st) ->
            let distinct = isKeyword "DISTINCT" st
            let st = if distinct then advance st else st

            if distinct && isIdentName "ALL" st then
                fail "SELECTにDISTINCTとALLは同時に書けません" st
            else
                let st = if isIdentName "ALL" st then advance st else st

                parseSelectItemsC st (fun (items, st) ->
                    if isKeyword "FROM" st then
                        parseSourceC (advance st) (fun (fromRef, st) ->
                            parseSelectCoreTailC distinct items (Some fromRef) st k)
                    elif
                        isKeyword "JOIN" st
                        || isKeyword "INNER" st
                        || isKeyword "LEFT" st
                        || isIdentName "CROSS" st
                    then
                        fail "JOINにはFROMが必要です" st
                    else
                        parseSelectCoreTailC distinct items None st k)

    /// 集合演算の枝（0個以上）を読む。
    /// `UNION [ALL]` / `INTERSECT` / `EXCEPT` を受理する。
    /// `INTERSECT ALL` / `EXCEPT ALL` は未対応なので明示エラーにする
    /// （`ALL` を読み飛ばすと次のSELECTの解釈がずれる）。
    and [<TailCall>] private parseSetOperationsC
        (acc: SetOperation list)
        (st: PState)
        (k: SetOperation list * PState -> Result<'r, DbError>)
        =
        if isIdentName "UNION" st then
            let afterUnion = advance st

            let kind, afterKind =
                if isIdentName "ALL" afterUnion then
                    SetOperationKind.UnionAll, advance afterUnion
                else
                    SetOperationKind.Union, afterUnion

            parseSelectCoreC afterKind (fun (core, st) ->
                parseSetOperationsC ({ Kind = kind; Statement = core } :: acc) st k)
        elif isIdentName "INTERSECT" st then
            let after = advance st

            if isIdentName "ALL" after then
                fail "INTERSECT ALLは未対応です" st
            else
                parseSelectCoreC after (fun (core, st) ->
                    parseSetOperationsC
                        ({
                            Kind = SetOperationKind.Intersect
                            Statement = core
                         }
                         :: acc)
                        st
                        k)
        elif isIdentName "EXCEPT" st then
            let after = advance st

            if isIdentName "ALL" after then
                fail "EXCEPT ALLは未対応です" st
            else
                parseSelectCoreC after (fun (core, st) ->
                    parseSetOperationsC
                        ({
                            Kind = SetOperationKind.Except
                            Statement = core
                         }
                         :: acc)
                        st
                        k)
        else
            k (List.rev acc, st)

    /// SELECT項目の並びを読むループ。
    and private parseSelectItemsLoop
        (acc: SelectItem list)
        (st: PState)
        (k: SelectItem list * PState -> Result<'r, DbError>)
        =
        parseSelectItemC st (fun (item, st) ->
            if isSymbol "," st then
                parseSelectItemsLoop (item :: acc) (advance st) k
            else
                k (List.rev (item :: acc), st))

    /// SELECTの項目リスト（カンマ区切り、1個以上）。
    and [<TailCall>] private parseSelectItemsC (st: PState) (k: SelectItem list * PState -> Result<'r, DbError>) =
        parseSelectItemsLoop [] st k

    /// SELECTの1項目。
    /// `*` / `t.*` は別名を取らない（`SELECT * x` を別名として飲み込まない）。
    and [<TailCall>] private parseSelectItemC (st: PState) (k: SelectItem * PState -> Result<'r, DbError>) =
        match peek st with
        | Token.Symbol "*" -> k ({ Expression = Expr.Star; Alias = None }, advance st)
        | NameToken name when isDotStar st ->
            k (
                {
                    Expression = Expr.QualifiedStar name
                    Alias = None
                },
                st |> advance |> advance |> advance
            )
        | _ ->
            parseExprC st (fun (e, st) ->
                match parseOptAlias st with
                | Error e -> err e
                | Ok(alias, st) -> k ({ Expression = e; Alias = alias }, st))

    /// FROM / JOINの入力を読む。
    /// `(` の次がSELECTなら派生テーブル（`FROM (SELECT ...) AS x`）。
    /// 派生テーブルには別名を必須にしている（列修飾とJOINのスキーマ特定に使うため）。
    and private parseSourceC (st: PState) (k: TableSource * PState -> Result<'r, DbError>) =
        match peek st with
        | Token.Ident s when s.ToUpperInvariant() = "LATERAL" -> fail (unsupportedAliasMessage "LATERAL") st
        | Token.Symbol "(" ->
            let afterParen = advance st

            if isKeyword "SELECT" afterParen then
                parseSelectStatementC afterParen (fun (sel, st) ->
                    match expectSymbol ")" st with
                    | Error e -> err e
                    | Ok(_, st) ->
                        match parseTableAlias st with
                        | Error e -> err e
                        | Ok(Some alias, st) -> k (TableSource.Derived(sel, alias), st)
                        | Ok(None, st) -> fail "サブクエリ（派生テーブル）には別名が必要です（例: AS x）" st)
            else
                fail "FROMの括弧の中にはSELECTを書いてください" afterParen
        | _ ->
            match parseIdent st with
            | Error e -> err e
            | Ok(name, st) ->
                match parseTableAlias st with
                | Error e -> err e
                | Ok(alias, st) -> k (TableSource.Named { Name = name; Alias = alias }, st)

    /// SELECTのコア（FROM省略可）より後ろの句を順に読む。
    /// FROMを省略したSELECTの入力は1行0列になる。
    /// `ORDER BY` / `LIMIT` / `OFFSET` は集合演算（`parseSelectStatementC`）が読む。
    and [<TailCall>] private parseSelectCoreTailC
        (distinct: bool)
        (items: SelectItem list)
        (fromRef: TableSource option)
        (st: PState)
        (k: SelectStatement * PState -> Result<'r, DbError>)
        =
        parseJoinsC st (fun (joins, st) ->
            parseWhereC st (fun (whereE, st) ->
                parseGroupByC st (fun (groupBy, st) ->
                    parseHavingC st (fun (having, st) ->
                        k (
                            {
                                Distinct = distinct
                                Items = items
                                From = fromRef
                                Joins = joins
                                Where = whereE
                                GroupBy = groupBy
                                Having = having
                                OrderBy = []
                                Limit = None
                                Offset = None
                                SetOperations = []
                            },
                            st
                        )))))

    /// JOIN句の並びを読むループ。
    and [<TailCall>] private parseJoinsLoop
        (acc: JoinClause list)
        (st: PState)
        (k: JoinClause list * PState -> Result<'r, DbError>)
        =
        let kindName =
            function
            | JoinKind.Inner -> "INNER"
            | JoinKind.Left -> "LEFT"
            | JoinKind.Cross -> "CROSS"

        match rejectUnsupportedClause st with
        | Error e -> err e
        | Ok() ->
            let parsedKind = parseJoinKind st

            let kindAnswer =
                if isKeyword "JOIN" st then
                    ret (JoinKind.Inner, st)
                else
                    match parsedKind with
                    | Some(kind, afterKind) ->
                        if isKeyword "JOIN" afterKind then
                            ret (kind, afterKind)
                        else
                            fail (sprintf "%sの後ろにはJOINが必要です" (kindName kind)) afterKind
                    | None -> ret (JoinKind.Inner, st)

            match kindAnswer with
            | Error e -> err e
            | Ok(kind, atJoin) ->
                if isKeyword "JOIN" atJoin then
                    parseSourceC (advance atJoin) (fun (tbl, st) ->
                        if isIdentName "USING" st then
                            fail "USINGは未対応です（JOINではONを使ってください）" st
                        elif kind = JoinKind.Cross then
                            if isKeyword "ON" st then
                                fail "CROSS JOINにONは書けません（条件を付けるならINNER JOIN ... ONを使ってください）" st
                            else
                                parseJoinsLoop
                                    ({
                                        Kind = kind
                                        Table = tbl
                                        On = Expr.Literal(Literal.Bool true)
                                     }
                                     :: acc)
                                    st
                                    k
                        else
                            match expectKeyword "ON" st with
                            | Error e -> err e
                            | Ok(_, st) ->
                                parseExprC st (fun (on, st) ->
                                    parseJoinsLoop ({ Kind = kind; Table = tbl; On = on } :: acc) st k))
                else
                    k (List.rev acc, st)

    /// JOIN句の並び（0個以上）。
    /// 種類だけ書いてJOINが続かない入力は黙って捨てずにエラーにする
    /// （`FROM t LEFT WHERE ...` がLEFT JOINなしとして静かに通っていた）。
    and [<TailCall>] private parseJoinsC (st: PState) (k: JoinClause list * PState -> Result<'r, DbError>) =
        parseJoinsLoop [] st k

    /// WHERE句を読む。
    and [<TailCall>] private parseWhereC (st: PState) (k: Expr option * PState -> Result<'r, DbError>) =
        if isKeyword "WHERE" st then
            parseExprC (advance st) (fun (e, st) -> k (Some e, st))
        else
            k (None, st)

    /// GROUP BY句を読む。
    and [<TailCall>] private parseGroupByC (st: PState) (k: Expr list * PState -> Result<'r, DbError>) =
        if isKeyword "GROUP" st then
            match advance st |> expectKeyword "BY" with
            | Error e -> err e
            | Ok(_, st) -> parseGroupByItemsC st k
        else
            k ([], st)

    /// GROUP BYの式の並びを読むループ。
    and private parseGroupByItemsLoop (acc: Expr list) (st: PState) (k: Expr list * PState -> Result<'r, DbError>) =
        parseExprC st (fun (e, st) ->
            if isSymbol "," st then
                parseGroupByItemsLoop (e :: acc) (advance st) k
            else
                k (List.rev (e :: acc), st))

    /// GROUP BYの式の並びを読む。
    and [<TailCall>] private parseGroupByItemsC (st: PState) (k: Expr list * PState -> Result<'r, DbError>) =
        parseGroupByItemsLoop [] st k

    /// HAVING句を読む。
    and [<TailCall>] private parseHavingC (st: PState) (k: Expr option * PState -> Result<'r, DbError>) =
        if isKeyword "HAVING" st then
            parseExprC (advance st) (fun (e, st) -> k (Some e, st))
        else
            k (None, st)

    /// ORDER BY句を読む。
    and [<TailCall>] private parseOrderByC (st: PState) (k: SortKey list * PState -> Result<'r, DbError>) =
        if isKeyword "ORDER" st then
            match advance st |> expectKeyword "BY" with
            | Error e -> err e
            | Ok(_, st) -> parseOrderByItemsC st k
        else
            k ([], st)

    /// ORDER BYのキーの並びを読むループ。
    and private parseOrderByItemsLoop
        (acc: SortKey list)
        (st: PState)
        (k: SortKey list * PState -> Result<'r, DbError>)
        =
        parseExprC st (fun (e, st) ->
            let dir, st =
                if isKeyword "DESC" st then
                    SortDirection.Descending, advance st
                elif isKeyword "ASC" st then
                    SortDirection.Ascending, advance st
                else
                    SortDirection.Ascending, st

            let key = { Expression = e; Direction = dir }

            if isSymbol "," st then
                parseOrderByItemsLoop (key :: acc) (advance st) k
            else
                k (List.rev (key :: acc), st))

    /// ORDER BYのキーの並びを読む。
    and [<TailCall>] private parseOrderByItemsC (st: PState) (k: SortKey list * PState -> Result<'r, DbError>) =
        parseOrderByItemsLoop [] st k

    /// LIMIT / OFFSET句を読む。
    and private parseLimitOffsetC (st: PState) (k: (Expr option * Expr option) * PState -> Result<'r, DbError>) =
        if isKeyword "LIMIT" st then
            parseExprC (advance st) (fun (limit, st) ->
                if isKeyword "OFFSET" st then
                    parseExprC (advance st) (fun (offset, st) -> k ((Some limit, Some offset), st))
                else
                    k ((Some limit, None), st))
        elif isKeyword "OFFSET" st then
            parseExprC (advance st) (fun (offset, st) -> k ((None, Some offset), st))
        else
            k ((None, None), st)

    /// CPSの構文規則を、値をそのまま返す形で呼ぶ入口。
    /// DML・文の列挙など、呼び出しの入れ子が入力サイズに比例しない箇所で使う。
    let parseExprValue (st: PState) = parseExprC st ret

    /// WHERE句を値として読む。
    let parseWhereValue (st: PState) = parseWhereC st ret

    /// SELECT文を値として読む。
    let parseSelectStatementValue (st: PState) = parseSelectStatementC st ret

    /// SELECT文（末尾の ; は任意）をStatementとして読む。
    let parseSelect (st: PState) =
        result {
            let! sel, st = parseSelectStatementValue st
            let! _, st = eatOptionalSemicolon st
            return Statement.Select sel, st
        }
