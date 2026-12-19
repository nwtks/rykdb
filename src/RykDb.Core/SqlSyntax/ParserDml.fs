// ===========================================================================
// ParserDml — INSERT / UPDATE / DELETEの構文規則。
// 依存: ParserExpr / ParserShared
// ===========================================================================

namespace RykDb.Core

open ParserShared

module internal ParserDml =
    /// `RETURNING 式 [, ...]` を読む（無ければNone）。
    [<TailCall>]
    let rec private returningItems (acc: Expr list) (st: PState) =
        match ParserExpr.parseExprValue st with
        | Error e -> err e
        | Ok(e, st) ->
            if isSymbol "," st then
                returningItems (e :: acc) (advance st)
            else
                ret (Some(List.rev (e :: acc)), st)

    /// RETURNING句を読む（無ければNone）。
    let private parseReturning (st: PState) =
        if isIdentName "RETURNING" st then
            returningItems [] (advance st)
        else
            ret (None, st)

    /// INSERT / UPDATE / DELETEの対象テーブル。
    /// 別名は受理しない（列解決に使われず、`WHERE x.id` だけがNameErrorになる
    /// 中途半端な状態を避けるため、パース時点で明示エラーにする）。
    let parseTableRef (st: PState) =
        match peek st with
        | Token.Symbol "(" -> fail "INSERT / UPDATE / DELETEの対象テーブルにサブクエリは使えません" st
        | _ ->
            match parseIdent st with
            | Error e -> err e
            | Ok(name, st) ->
                match parseTableAlias st with
                | Error e -> err e
                | Ok(None, st) -> ret ({ Name = name; Alias = None }, st)
                | Ok(Some _, st) -> fail "INSERT / UPDATE / DELETEの対象テーブルに別名は使えません（別名を外してください）" st

    /// 次のトークンが値の区切り（`,` または `)`）か。
    let private insertLiteralEnds (st: PState) =
        st.Pos + 1 < st.Tokens.Length
        && match st.Tokens.[st.Pos + 1].Token with
           | Token.Symbol ","
           | Token.Symbol ")" -> true
           | _ -> false

    /// INSERTの値が単純リテラルで、直後に区切りがあるかを調べる。
    let private simpleInsertLiteral (st: PState) =
        if not (insertLiteralEnds st) then
            None
        else
            match peek st with
            | LiteralExpr e -> Some(e, advance st)
            | _ -> None

    /// INSERTの1行分の値を読む。
    [<TailCall>]
    let rec private insertOne (acc: Expr list) (st: PState) =
        let parsed =
            match simpleInsertLiteral st with
            | Some e -> ret e
            | None -> ParserExpr.parseExprValue st

        match parsed with
        | Ok(e, st) ->
            if isSymbol "," st then
                advance st |> insertOne (e :: acc)
            else
                expectSymbol ")" st |> Result.map (fun (_, st) -> List.rev (e :: acc), st)
        | Error e -> err e

    /// INSERTのVALUES行を読む。
    [<TailCall>]
    let rec private insertRows (acc: Expr list list) (st: PState) =
        match expectSymbol "(" st with
        | Ok(_, st) ->
            match insertOne [] st with
            | Ok(r, st) ->
                if isSymbol "," st then
                    advance st |> insertRows (r :: acc)
                else
                    ret (List.rev (r :: acc), st)
            | Error e -> err e
        | Error e -> err e

    /// `INSERT INTO t (列リスト)` の列リストを読む（無ければNone）。
    let private parseInsertColumns (st: PState) =
        if isSymbol "(" st then
            parseParenIdentList st |> Result.map (fun (cols, st) -> Some cols, st)
        else
            ret (None, st)

    /// UPDATE / ON CONFLICT DO UPDATEのSET代入リストを読む。
    [<TailCall>]
    let rec private updateAssigns (acc: (string * Expr) list) (st: PState) =
        match parseIdent st with
        | Ok(col, st) ->
            match expectSymbol "=" st with
            | Ok(_, st) ->
                match ParserExpr.parseExprValue st with
                | Ok(e, st) ->
                    if isSymbol "," st then
                        advance st |> updateAssigns ((col, e) :: acc)
                    else
                        ret (List.rev ((col, e) :: acc), st)
                | Error e -> err e
            | Error e -> err e
        | Error e -> err e

    /// `ON CONFLICT [(列, ...)] DO NOTHING | DO UPDATE SET ...` を読む（無ければNone）。
    let private parseConflictClause (st: PState) =
        if not (isKeyword "ON" st) then
            ret (None, st)
        else
            result {
                let! _, st = expectKeyword "ON" st

                if not (isIdentName "CONFLICT" st) then
                    return! fail "ONの後ろにはCONFLICTが必要です" st
                else
                    let st = advance st

                    let! target, st =
                        if isSymbol "(" st then
                            parseParenIdentList st |> Result.map (fun (cols, st) -> Some cols, st)
                        else
                            ret (None, st)

                    if not (isIdentName "DO" st) then
                        return! fail "ON CONFLICTの後ろにはDOが必要です" st
                    else
                        let st = advance st

                        if isIdentName "NOTHING" st then
                            return
                                Some
                                    {
                                        Target = target
                                        Action = ConflictAction.DoNothing
                                    },
                                advance st
                        elif isKeyword "UPDATE" st then
                            let! _, st = expectKeyword "UPDATE" st
                            let! _, st = expectKeyword "SET" st
                            let! asg, st = updateAssigns [] st

                            return
                                Some
                                    {
                                        Target = target
                                        Action = ConflictAction.DoUpdate asg
                                    },
                                st
                        else
                            return! fail "ON CONFLICTの後ろにはDO NOTHINGかDO UPDATEが必要です" st
            }

    /// `INSERT ... DEFAULT VALUES`。
    let private parseInsertDefaultValues (tbl: TableRef) (columns: string list option) (st: PState) =
        match columns with
        | Some _ -> fail "INSERT ... DEFAULT VALUESでは列リストを指定できません" st
        | None ->
            result {
                let st = advance st
                let! _, st = expectKeyword "VALUES" st
                let! conflict, st = parseConflictClause st
                let! returning, st = parseReturning st
                let! _, st = eatOptionalSemicolon st

                return
                    {
                        Table = tbl
                        Columns = None
                        Source = InsertSource.Values [ [] ]
                        Conflict = conflict
                        Returning = returning
                    },
                    st
            }

    /// `INSERT ... SELECT ...`。
    let private parseInsertSelect (tbl: TableRef) (columns: string list option) (st: PState) =
        result {
            let! sel, st = ParserExpr.parseSelectStatementValue st
            let! conflict, st = parseConflictClause st
            let! returning, st = parseReturning st
            let! _, st = eatOptionalSemicolon st

            return
                {
                    Table = tbl
                    Columns = columns
                    Source = InsertSource.Select sel
                    Conflict = conflict
                    Returning = returning
                },
                st
        }

    /// `INSERT ... VALUES (...), ...`。
    let private parseInsertValues (tbl: TableRef) (columns: string list option) (st: PState) =
        result {
            let! _, st = expectKeyword "VALUES" st
            let! rs, st = insertRows [] st
            let! conflict, st = parseConflictClause st
            let! returning, st = parseReturning st
            let! _, st = eatOptionalSemicolon st

            return
                {
                    Table = tbl
                    Columns = columns
                    Source = InsertSource.Values rs
                    Conflict = conflict
                    Returning = returning
                },
                st
        }

    /// INSERT文を読む。
    let parseInsert (st: PState) =
        result {
            let! _, st = expectKeyword "INSERT" st
            let! _, st = expectKeyword "INTO" st
            let! tbl, st = parseTableRef st
            let! columns, st = parseInsertColumns st

            if isKeyword "DEFAULT" st then
                return! parseInsertDefaultValues tbl columns st
            elif isKeyword "SELECT" st then
                return! parseInsertSelect tbl columns st
            else
                return! parseInsertValues tbl columns st
        }

    /// WHERE句と文末を読む（UPDATE / DELETEで共有）。
    let private parseWhereAndEnd (st: PState) =
        result {
            let! whereE, st = ParserExpr.parseWhereValue st
            let! returning, st = parseReturning st
            let! _, st = eatOptionalSemicolon st
            return whereE, returning, st
        }

    /// UPDATE文を読む。
    let parseUpdate (st: PState) =
        result {
            let! _, st = expectKeyword "UPDATE" st
            let! tbl, st = parseTableRef st
            let! _, st = expectKeyword "SET" st
            let! asg, st = updateAssigns [] st
            let! whereE, returning, st = parseWhereAndEnd st

            return
                {
                    Table = tbl
                    Assignments = asg
                    Where = whereE
                    Returning = returning
                },
                st
        }

    /// `DELETE ... USING` を明示エラーにする。
    let private rejectDeleteUsing (st: PState) =
        if isIdentName "USING" st then
            fail "DELETE ... USINGは未対応です" st
        else
            ret ()

    /// DELETE文を読む。
    let parseDelete (st: PState) =
        result {
            let! _, st = expectKeyword "DELETE" st
            let! _, st = expectKeyword "FROM" st
            let! tbl, st = parseTableRef st
            do! rejectDeleteUsing st
            let! whereE, returning, st = parseWhereAndEnd st

            return
                {
                    Table = tbl
                    Where = whereE
                    Returning = returning
                },
                st
        }
