// ===========================================================================
// Parser — 文の分岐、トランザクション・メタデータ文、公開API。
// 依存: DbError / Lexer / ParserDdl / ParserDml / ParserExpr / ParserShared
// ===========================================================================

namespace RykDb.Core

open ParserShared

/// SQL文をASTに変換するパーサ（文は再帰下降、式は `ParserExpr` のPratt / CPS）。
/// 失敗はすべてResult<'T, DbError>として返し、例外は送らない。
module internal Parser =
    /// 現在位置が `SAMPLE` で、直後が数値（`SAMPLE n` のn）か。
    /// `SAMPLE` は予約語にしないので、表名と区別するために1トークン先を見る。
    let private sampleClauseAhead (st: PState) =
        isIdentName "SAMPLE" st
        && st.Pos + 1 < st.Tokens.Length
        && match st.Tokens.[st.Pos + 1].Token with
           | Token.IntLit _
           | Token.RealLit _
           | Token.Symbol "-" -> true
           | _ -> false

    /// `ANALYZE [TABLE] テーブル名` / `ANALYZE [TABLE] SAMPLE n`。
    /// `ANALYZE` / `TABLE` は予約語にしない（`EXPLAIN` / `ALTER` と同じ）。
    let private parseSample (st: PState) =
        if isIdentName "SAMPLE" st then
            let st = advance st

            result {
                match peek st with
                | Token.IntLit n when n > 0L && n <= int64 System.Int32.MaxValue ->
                    let st = advance st
                    return Some(int n), st
                | _ -> return! fail "SAMPLEには正の整数が必要です" st
            }
        else
            ret (None, st)

    /// `ANALYZE name [SAMPLE n]` を読む。
    let private parseAnalyzeNamed (name: string) (st: PState) =
        result {
            let! sample, st = parseSample st
            let! _, st = eatOptionalSemicolon st
            return Statement.Analyze(Some name, sample), st
        }

    /// `ANALYZE [TABLE] name [SAMPLE n]` の本体（表名と標本数を読む）。
    let private parseAnalyzeTarget (st: PState) =
        match peek st with
        | Token.Ident name
        | Token.QuotedIdent name -> parseAnalyzeNamed name (advance st)
        | Token.Eos
        | Token.Symbol ";" ->
            eatOptionalSemicolon st
            |> Result.map (fun (_, st) -> Statement.Analyze(None, None), st)
        | _ -> fail "ANALYZEにはテーブル名が必要です" st

    /// ANALYZE文を読む。
    let private parseAnalyze (st: PState) =
        let st =
            match peek st with
            | Token.Keyword "TABLE" -> advance st
            | _ -> st

        if sampleClauseAhead st then
            result {
                let! sample, st = parseSample st
                let! _, st = eatOptionalSemicolon st
                return Statement.Analyze(None, sample), st
            }
        else
            parseAnalyzeTarget st

    /// `EXPLAIN [ANALYZE]` の修飾を読む（解析モードの有無を返す）。
    let private parseExplainMode (st: PState) =
        if isIdentName "ANALYZE" st then
            advance st, true
        else
            st, false

    /// EXPLAINの対象SELECTを読み、文を組み立てる。
    let private parseExplainSelect (analyze: bool) (st: PState) =
        result {
            let! sel, st = ParserExpr.parseSelectStatementValue st
            let! _, st = eatOptionalSemicolon st

            return
                (if analyze then
                     Statement.ExplainAnalyze sel
                 else
                     Statement.Explain sel),
                st
        }

    /// EXPLAIN [ANALYZE] SELECT ...
    let private parseExplain (st: PState) =
        let st, analyze = advance st |> parseExplainMode

        match peek st with
        | Token.Keyword "SELECT" -> parseExplainSelect analyze st
        | _ -> fail "EXPLAINはSELECT文だけに対応しています" st

    /// `[READ ONLY]`（BEGIN / START TRANSACTIONの後ろに付く任意の修飾）。
    let private parseReadOnlySuffix (st: PState) =
        if not (isIdentName "READ" st) then
            ret (false, st)
        else
            let st = advance st

            if isIdentName "ONLY" st then
                ret (true, advance st)
            else
                fail "READの後ろにはONLYが必要です" st

    /// `[ISOLATION LEVEL {SNAPSHOT | SERIALIZABLE}]`。
    let private parseIsolationLevel (st: PState) =
        if not (isIdentName "ISOLATION" st) then
            ret (IsolationLevel.Snapshot, st)
        else
            let st = advance st

            if isIdentName "LEVEL" st then
                let st = advance st

                if isIdentName "SNAPSHOT" st then
                    ret (IsolationLevel.Snapshot, advance st)
                elif isIdentName "SERIALIZABLE" st then
                    ret (IsolationLevel.Serializable, advance st)
                else
                    fail "ISOLATION LEVELにはSNAPSHOTまたはSERIALIZABLEを指定してください" st
            else
                fail "ISOLATIONの後ろにはLEVELが必要です" st

    /// `[READ ONLY] [ISOLATION LEVEL ...]` と文末を読んでBEGIN文を組み立てる。
    let private beginStatement (readOnly: bool) (st: PState) =
        parseIsolationLevel st
        >>= fun (isolation, st) ->
            eatOptionalSemicolon st
            |> Result.map (fun (_, st) -> Statement.Begin(readOnly, isolation), st)

    /// BEGIN [TRANSACTION] [READ ONLY] [ISOLATION LEVEL ...]
    let private parseBegin (st: PState) =
        parseReadOnlySuffix (advance st |> eatIdentName "TRANSACTION")
        >>= fun (readOnly, st) -> beginStatement readOnly st

    /// START TRANSACTION [READ ONLY] [ISOLATION LEVEL ...]
    let private parseStartTransaction (st: PState) =
        let st = advance st

        if isIdentName "TRANSACTION" st then
            parseReadOnlySuffix (advance st)
            >>= fun (readOnly, st) -> beginStatement readOnly st
        else
            fail "START TRANSACTIONが必要です" st

    /// `SHOW INDEXES FROMテーブル`。
    let private parseShowIndexes (st: PState) =
        result {
            let! _, st = expectKeyword "FROM" (advance st)
            let! table, st = parseIdent st
            let! _, st = eatOptionalSemicolon st
            return Statement.ShowIndexes table, st
        }

    /// `SHOW CREATE TABLEテーブル`。
    let private parseShowCreateTable (st: PState) =
        result {
            let! _, st = expectKeyword "TABLE" (advance st)
            let! table, st = parseIdent st
            let! _, st = eatOptionalSemicolon st
            return Statement.ShowCreateTable table, st
        }

    /// `SHOW TABLES` / `SHOW INDEXES FROMテーブル` / `SHOW CREATE TABLEテーブル`。
    let private parseShow (st: PState) =
        if isIdentName "TABLES" st then
            eatOptionalSemicolon (advance st)
            |> Result.map (fun (_, st) -> Statement.ShowTables, st)
        elif isIdentName "INDEXES" st then
            parseShowIndexes st
        elif isKeyword "CREATE" st then
            parseShowCreateTable st
        else
            fail "SHOWの後ろにはTABLES / INDEXES FROM / CREATE TABLEが必要です" st

    /// `DESCRIBE [TABLE] テーブル`。
    let private parseDescribe (st: PState) =
        let st =
            match peek st with
            | Token.Keyword "TABLE" -> advance st
            | _ -> st

        result {
            let! table, st = parseIdent st
            let! _, st = eatOptionalSemicolon st
            return Statement.Describe table, st
        }

    /// `[WORK] [TRANSACTION] ;` の共通後置を読む。
    let private parseTxnEndSuffix (st: PState) =
        advance st
        |> eatIdentName "WORK"
        |> eatIdentName "TRANSACTION"
        |> eatOptionalSemicolon

    /// COMMIT [WORK|TRANSACTION]
    let private parseCommit (st: PState) =
        parseTxnEndSuffix st |> Result.map (fun (_, st) -> Statement.Commit, st)

    /// END
    let private parseEnd (st: PState) =
        advance st
        |> eatOptionalSemicolon
        |> Result.map (fun (_, st) -> Statement.Commit, st)

    /// ROLLBACK [WORK|TRANSACTION] [TO [SAVEPOINT] name]
    let private parseRollback (st: PState) =
        let st = advance st |> eatIdentName "WORK" |> eatIdentName "TRANSACTION"

        if isIdentName "TO" st then
            let st = advance st |> eatIdentName "SAVEPOINT"

            result {
                let! name, st = parseIdent st
                let! _, st = eatOptionalSemicolon st
                return Statement.RollbackTo name, st
            }
        else
            eatOptionalSemicolon st |> Result.map (fun (_, st) -> Statement.Rollback, st)

    /// SAVEPOINT name
    let private parseSavepoint (st: PState) =
        result {
            let! name, st = parseIdent (advance st)
            let! _, st = eatOptionalSemicolon st
            return Statement.Savepoint name, st
        }

    /// RELEASE [SAVEPOINT] name
    let private parseReleaseSavepoint (st: PState) =
        let st = advance st |> eatIdentName "SAVEPOINT"

        result {
            let! name, st = parseIdent st
            let! _, st = eatOptionalSemicolon st
            return Statement.ReleaseSavepoint name, st
        }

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
        | Token.Keyword "BEGIN" -> parseBegin st
        | Token.Ident name when name.ToUpperInvariant() = "EXPLAIN" -> parseExplain st
        | Token.Ident name when name.ToUpperInvariant() = "ALTER" -> ParserDdl.parseAlter nextToken (advance st)
        | Token.Ident name when name.ToUpperInvariant() = "ANALYZE" -> advance st |> parseAnalyze
        | Token.Ident name when name.ToUpperInvariant() = "SHOW" -> advance st |> parseShow
        | Token.Ident name when name.ToUpperInvariant() = "DESCRIBE" -> advance st |> parseDescribe
        | Token.Ident name when name.ToUpperInvariant() = "START" -> parseStartTransaction st
        | Token.Keyword "COMMIT" -> parseCommit st
        | Token.Keyword "END" -> parseEnd st
        | Token.Keyword "ROLLBACK" -> parseRollback st
        | Token.Ident name when name.ToUpperInvariant() = "SAVEPOINT" -> parseSavepoint st
        | Token.Ident name when name.ToUpperInvariant() = "RELEASE" -> parseReleaseSavepoint st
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

    /// SQLテキストを1文以上へ分解してASTにする（パラメータなし）。
    let parseStatements (sql: string) = parseStatementsWith [||] sql

    /// 式の後に余分なトークンが無いことを検査する。
    let private checkExpressionEnd (st: PState) =
        if st.Pos >= st.Tokens.Length - 1 then
            ret ()
        else
            { DbError.create ErrorKind.SyntaxError "式の後に余分なトークンがあります" with
                Position = Some st.Tokens.[st.Pos].Pos
            }
            |> err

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
