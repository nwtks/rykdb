// ===========================================================================
// ParserTxnMeta — トランザクション制御とメタデータ文の構文規則。
// 依存: ParserExpr / ParserShared
// ===========================================================================

namespace RykDb.Core

open ParserShared

module internal ParserTxnMeta =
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
    let parseAnalyze (st: PState) =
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
    let parseExplain (st: PState) =
        let st, analyze = advance st |> parseExplainMode

        match peek st with
        | Token.Keyword "SELECT" -> parseExplainSelect analyze st
        | _ -> fail "EXPLAINはSELECT文だけに対応しています" st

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

    /// `SHOW TABLES` / `SHOW INDEXES FROMテーブル` / `SHOW CREATE TABLEテーブル` / `SHOW STATUS`。
    let parseShow (st: PState) =
        if isIdentName "TABLES" st then
            eatOptionalSemicolon (advance st)
            |> Result.map (fun (_, st) -> Statement.ShowTables, st)
        elif isIdentName "INDEXES" st then
            parseShowIndexes st
        elif isKeyword "CREATE" st then
            parseShowCreateTable st
        elif isIdentName "STATUS" st then
            eatOptionalSemicolon (advance st)
            |> Result.map (fun (_, st) -> Statement.ShowStatus, st)
        else
            fail "SHOWの後ろにはTABLES / INDEXES FROM / CREATE TABLE / STATUSが必要です" st

    /// `CHECKPOINT`。
    /// 確定済みmemtableをSSTableへflushする。
    let parseCheckpoint (st: PState) =
        eatOptionalSemicolon st |> Result.map (fun (_, st) -> Statement.Checkpoint, st)

    /// `VACUUM`。
    /// flushし、閾値に関係なく全レベルを強制compactionする。
    let parseVacuum (st: PState) =
        eatOptionalSemicolon st |> Result.map (fun (_, st) -> Statement.Vacuum, st)

    /// `DESCRIBE [TABLE] テーブル`。
    let parseDescribe (st: PState) =
        let st =
            match peek st with
            | Token.Keyword "TABLE" -> advance st
            | _ -> st

        result {
            let! table, st = parseIdent st
            let! _, st = eatOptionalSemicolon st
            return Statement.Describe table, st
        }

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
    let parseBegin (st: PState) =
        parseReadOnlySuffix (advance st |> eatIdentName "TRANSACTION")
        >>= fun (readOnly, st) -> beginStatement readOnly st

    /// START TRANSACTION [READ ONLY] [ISOLATION LEVEL ...]
    let parseStartTransaction (st: PState) =
        let st = advance st

        if isIdentName "TRANSACTION" st then
            parseReadOnlySuffix (advance st)
            >>= fun (readOnly, st) -> beginStatement readOnly st
        else
            fail "START TRANSACTIONが必要です" st

    /// `[WORK] [TRANSACTION] ;` の共通後置を読む。
    let private parseTxnEndSuffix (st: PState) =
        advance st
        |> eatIdentName "WORK"
        |> eatIdentName "TRANSACTION"
        |> eatOptionalSemicolon

    /// COMMIT [WORK|TRANSACTION]
    let parseCommit (st: PState) =
        parseTxnEndSuffix st |> Result.map (fun (_, st) -> Statement.Commit, st)

    /// END
    let parseEnd (st: PState) =
        advance st
        |> eatOptionalSemicolon
        |> Result.map (fun (_, st) -> Statement.Commit, st)

    /// ROLLBACK [WORK|TRANSACTION] [TO [SAVEPOINT] name]
    let parseRollback (st: PState) =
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
    let parseSavepoint (st: PState) =
        result {
            let! name, st = parseIdent (advance st)
            let! _, st = eatOptionalSemicolon st
            return Statement.Savepoint name, st
        }

    /// RELEASE [SAVEPOINT] name
    let parseReleaseSavepoint (st: PState) =
        let st = advance st |> eatIdentName "SAVEPOINT"

        result {
            let! name, st = parseIdent st
            let! _, st = eatOptionalSemicolon st
            return Statement.ReleaseSavepoint name, st
        }
