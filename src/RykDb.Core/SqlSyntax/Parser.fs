// ===========================================================================
// Parser — 文の分岐と公開API。
// 依存: DbError / Lexer / ParserDdl / ParserDml / ParserExpr / ParserShared / ParserTxnMeta
// ===========================================================================

namespace RykDb.Core

open ParserShared

/// SQL文をASTに変換するパーサ（文は再帰下降、式は `ParserExpr` のPratt / CPS）。
/// 失敗はすべてResult<'T, DbError>として返し、例外は送らない。
module internal Parser =
    /// 1文を読む（文の種類で分岐する）。
    let private parseOne (st: PState) =
        let nextToken =
            if st.Pos + 1 < st.Tokens.Length then
                st.Tokens.[st.Pos + 1].Token
            else
                Token.Eos

        match peek st with
        | Token.Keyword "SELECT" -> ParserExpr.parseSelect st
        | Token.Keyword "INSERT" -> ParserDml.parseInsert st |> Result.map (fun (x, st) -> Statement.Insert x, st)
        | Token.Keyword "UPDATE" -> ParserDml.parseUpdate st |> Result.map (fun (x, st) -> Statement.Update x, st)
        | Token.Keyword "DELETE" -> ParserDml.parseDelete st |> Result.map (fun (x, st) -> Statement.Delete x, st)
        | Token.Keyword "CREATE" -> ParserDdl.parseCreate nextToken st
        | Token.Keyword "DROP" -> ParserDdl.parseDrop nextToken st
        | Token.Keyword "BEGIN" -> ParserTxnMeta.parseBegin st
        | Token.Keyword "COMMIT" -> ParserTxnMeta.parseCommit st
        | Token.Keyword "END" -> ParserTxnMeta.parseEnd st
        | Token.Keyword "ROLLBACK" -> ParserTxnMeta.parseRollback st
        | Token.Ident name when name.ToUpperInvariant() = "ALTER" -> advance st |> ParserDdl.parseAlter nextToken
        | Token.Ident name when name.ToUpperInvariant() = "EXPLAIN" -> ParserTxnMeta.parseExplain st
        | Token.Ident name when name.ToUpperInvariant() = "ANALYZE" -> advance st |> ParserTxnMeta.parseAnalyze
        | Token.Ident name when name.ToUpperInvariant() = "SHOW" -> advance st |> ParserTxnMeta.parseShow
        | Token.Ident name when name.ToUpperInvariant() = "DESCRIBE" -> advance st |> ParserTxnMeta.parseDescribe
        | Token.Ident name when name.ToUpperInvariant() = "START" -> ParserTxnMeta.parseStartTransaction st
        | Token.Ident name when name.ToUpperInvariant() = "SAVEPOINT" -> ParserTxnMeta.parseSavepoint st
        | Token.Ident name when name.ToUpperInvariant() = "RELEASE" -> ParserTxnMeta.parseReleaseSavepoint st
        | Token.Ident name when name.ToUpperInvariant() = "CHECKPOINT" -> advance st |> ParserTxnMeta.parseCheckpoint
        | Token.Ident name when name.ToUpperInvariant() = "VACUUM" -> advance st |> ParserTxnMeta.parseVacuum
        | Token.Ident name when Set.contains (name.ToUpperInvariant()) SetOperationWords ->
            fail "集合演算の前にはSELECTが必要です" st
        | _ -> fail "文の開始として解釈できません" st

    /// `Token.Param` の個数。
    let private parameterCount =
        Array.sumBy (fun t ->
            match t.Token with
            | Token.Param _ -> 1
            | _ -> 0)

    /// 最初の `Token.Param` の位置。個数不一致のエラー位置に使う。
    let private firstParameterPosition =
        Array.tryPick (fun t ->
            match t.Token with
            | Token.Param _ -> Some t.Pos
            | _ -> None)
        >> Option.defaultValue { Offset = 0; Line = 1; Column = 1 }

    /// パラメータの個数を検査する。
    let private checkParameterCount (parameters: SqlValue array) (tokens: TokenItem array) =
        let expected = parameterCount tokens

        if expected <> parameters.Length then
            let message = sprintf "パラメータの個数が一致しません（SQL: %d個、指定: %d個）" expected parameters.Length

            { DbError.typeError message with
                Position = Some(firstParameterPosition tokens)
            }
            |> err
        else
            ret ()

    /// トークン列を1文以上へ分解し、`?` を `parameters` の順に値へ置き換える。
    /// トークン列を文へ分解し、区切りを検査する。
    [<TailCall>]
    let rec private parseAllStatements (acc: Statement list) (st: PState) =
        if st.Pos >= st.Tokens.Length - 1 then
            ret (List.rev acc)
        else
            match parseOne st with
            | Ok(statement, next) ->
                let separated =
                    next.Pos > st.Pos && st.Tokens.[next.Pos - 1].Token = Token.Symbol ";"

                if next.Pos < st.Tokens.Length - 1 && not separated then
                    fail "文の区切りには ; が必要です（複数文は ; で区切ってください）" next
                else
                    parseAllStatements (statement :: acc) next
            | Error e -> err e

    /// トークン列を文の列にする。
    let private parseTokens (parameters: SqlValue array) (named: Map<string, SqlValue>) (tokens: TokenItem array) =
        result {
            do! checkParameterCount parameters tokens

            return!
                parseAllStatements
                    []
                    {
                        Tokens = tokens
                        Pos = 0
                        Parameters = parameters
                        NamedParameters = named
                        InDefault = false
                    }
        }

    /// SQLテキストを1文以上へ分解してASTにする。
    /// `?` は出現順に `parameters` の値へ置き換える。
    let parseStatementsWith (parameters: SqlValue array) (sql: string) =
        Lexer.tokenize sql
        >>= fun tokens -> parseTokens parameters Map.empty (Array.ofList tokens)

    /// 名前付きパラメータ（`:name`）も受け付ける。
    let parseStatementsWithNamed (parameters: SqlValue array) (named: Map<string, SqlValue>) (sql: string) =
        Lexer.tokenize sql
        >>= fun tokens -> parseTokens parameters named (Array.ofList tokens)

    /// 式の後に余分なトークンが無いことを検査する。
    let private checkExpressionEnd (st: PState) =
        if st.Pos >= st.Tokens.Length - 1 then
            ret ()
        else
            fail "式の後に余分なトークンがあります" st

    /// SQLテキストを1つの式として解析する。
    /// DEFAULTの永続化文字列を復元するために使う。
    let parseExpression (sql: string) =
        result {
            let! tokens = Lexer.tokenize sql

            let st =
                {
                    Tokens = Array.ofList tokens
                    Pos = 0
                    Parameters = [||]
                    NamedParameters = Map.empty
                    InDefault = false
                }

            let! e, st = ParserExpr.parseExprValue st
            do! checkExpressionEnd st
            return e
        }
