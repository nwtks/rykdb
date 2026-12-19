// ===========================================================================
// ParserDdlTypes — 型引数・列定義・列制約・REFERENCES・テーブル制約。
// 依存: DataType / Expr / ParserExpr / ParserShared
// ===========================================================================

namespace RykDb.Core

open ParserShared

module internal ParserDdlTypes =
    /// 型引数のカンマ区切り要素を読む。
    [<TailCall>]
    let rec private typeArgumentsLoop (acc: (int * bool) list) (st: PState) =
        match ParserExpr.parseExprValue st with
        | Ok(e, st) ->
            let v =
                match e with
                | Expr.Literal(Literal.Int n) -> int n, true
                | _ -> 0, false

            if isSymbol "," st then
                advance st |> typeArgumentsLoop (v :: acc)
            else
                expectSymbol ")" st
                |> Result.map (fun (_, st) ->
                    v :: acc
                    |> List.rev
                    |> List.choose (fun (n, ok) -> if ok then Some("n", n) else None),
                    st)
        | Error e -> err e

    /// 型引数の開始か（`(` の直後が整数リテラルのときだけ）。
    /// CHECK (...) の括弧を型引数と誤判定しないため。
    let private isTypeArgumentsAhead (st: PState) =
        isSymbol "(" st
        && st.Pos + 1 < st.Tokens.Length
        && match st.Tokens.[st.Pos + 1].Token with
           | Token.IntLit _ -> true
           | Token.Ident _ -> true
           | _ -> false

    /// DECIMAL(10, 2)のような型引数を読む。
    let private parseTypeArguments (st: PState) =
        if not (isTypeArgumentsAhead st) then
            ret ([], st)
        else
            advance st |> typeArgumentsLoop []

    /// 参照アクションの語を読む。
    let private parseReferentialAction (st: PState) =
        if isIdentName "CASCADE" st then
            ret (ReferentialAction.Cascade, advance st)
        elif isIdentName "RESTRICT" st then
            ret (ReferentialAction.Restrict, advance st)
        elif isIdentName "NO" st then
            let st1 = advance st

            if isIdentName "ACTION" st1 then
                ret (ReferentialAction.NoAction, advance st1)
            else
                fail "NOの後ろにはACTIONが必要です" st1
        elif isKeyword "SET" st then
            let st1 = advance st

            if isKeyword "NULL" st1 then
                ret (ReferentialAction.SetNull, advance st1)
            else
                fail "参照アクションのSETにはNULLを指定してください" st1
        else
            fail "参照アクションはCASCADE / RESTRICT / NO ACTION / SET NULLのいずれかです" st

    /// `ON DELETE` / `ON UPDATE` の参照アクションを繰り返し読む。
    [<TailCall>]
    let rec private parseReferenceOptionsLoop
        (onDelete: ReferentialAction option)
        (onUpdate: ReferentialAction option)
        (st: PState)
        =
        if isKeyword "ON" st then
            let st1 = advance st

            if isKeyword "DELETE" st1 then
                if onDelete.IsSome then
                    fail "ON DELETEは1回だけ指定できます" st1
                else
                    match parseReferentialAction (advance st1) with
                    | Error e -> err e
                    | Ok(a, st2) -> parseReferenceOptionsLoop (Some a) onUpdate st2
            elif isKeyword "UPDATE" st1 then
                if onUpdate.IsSome then
                    fail "ON UPDATEは1回だけ指定できます" st1
                else
                    match parseReferentialAction (advance st1) with
                    | Error e -> err e
                    | Ok(a, st2) -> parseReferenceOptionsLoop onDelete (Some a) st2
            else
                fail "ONの後ろにはDELETEかUPDATEが必要です" st1
        elif isIdentName "MATCH" st then
            fail "MATCHの指定は未対応です" st
        elif isIdentName "DEFERRABLE" st then
            fail "DEFERRABLEは未対応です" st
        else
            ret (defaultArg onDelete ReferentialAction.NoAction, defaultArg onUpdate ReferentialAction.NoAction, st)

    /// `REFERENCES親 [(列 [, …])]` の列リスト（省略可）を読む。
    let private parseReferenceColumns (st: PState) =
        if isSymbol "(" st then
            parseParenIdentList st |> Result.map (fun (cols, st) -> Some cols, st)
        else
            ret (None, st)

    /// `REFERENCES親 [(列 [, …])] [ON DELETE …] [ON UPDATE …]` を読む。
    let parseReferences (st: PState) =
        result {
            let! parent, st = parseIdent st
            let! columns, st = parseReferenceColumns st
            let! onDelete, onUpdate, st = parseReferenceOptionsLoop None None st

            return
                {
                    ParentTable = parent
                    ParentColumns = columns
                    OnDelete = onDelete
                    OnUpdate = onUpdate
                },
                st
        }

    /// `FOREIGN KEY`（テーブルレベルの外部キー）の開始位置か。
    /// `FOREIGN` は予約語ではないので、続く `KEY` まで見て判定する
    /// （`foreign` という名前の列を壊さない）。
    let isForeignKeyStart (st: PState) =
        isIdentName "FOREIGN" st
        && st.Pos + 1 < st.Tokens.Length
        && match st.Tokens.[st.Pos + 1].Token with
           | Token.Keyword "KEY" -> true
           | _ -> false

    /// `DEFAULT式` を読む（重複指定はエラー）。
    let private parseColumnDefault (c: ColumnConstraint) (st: PState) =
        if c.Default.IsSome then
            fail "DEFAULTは1回だけ指定できます" st
        else
            match ParserExpr.parseExprValue { advance st with InDefault = true } with
            | Ok(e, st) -> ret (Some { c with Default = Some e }, { st with InDefault = false })
            | Error e -> err e

    /// `REFERENCES親` を読む。
    let private parseColumnReferences (c: ColumnConstraint) (st: PState) =
        match advance st |> parseReferences with
        | Ok(r, st) -> ret (Some { c with References = Some r }, st)
        | Error e -> err e

    /// `NOT NULL` 制約を読む。
    let private parseNotNullConstraint (c: ColumnConstraint) (st: PState) =
        match advance st |> expectKeyword "NULL" with
        | Ok(_, st) -> ret (Some { c with NotNull = true }, st)
        | Error e -> err e

    /// `PRIMARY KEY` 制約を読む（主キーは暗黙にNOT NULL）。
    let private parsePrimaryKeyColumnConstraint (c: ColumnConstraint) (st: PState) =
        match advance st |> expectKeyword "KEY" with
        | Ok(_, st) ->
            ret (
                Some
                    { c with
                        PrimaryKey = true
                        NotNull = true
                    },
                st
            )
        | Error e -> err e

    /// 列レベルの `UNIQUE` を読む。
    let private parseUniqueConstraintColumn (c: ColumnConstraint) (st: PState) =
        ret (Some { c with Unique = true }, advance st)

    /// `IDENTITY [(seed, increment)]` を読む。
    let private parseIdentity (c: ColumnConstraint) (st: PState) =
        let st = advance st

        if not (isSymbol "(" st) then
            ret (
                Some
                    { c with
                        Identity = Some { Seed = 1L; Increment = 1L }
                    },
                st
            )
        else
            match expectSymbol "(" st with
            | Error e -> err e
            | Ok(_, st) ->
                match ParserExpr.parseExprValue st with
                | Error e -> err e
                | Ok(seed, st) ->
                    match expectSymbol "," st with
                    | Error e -> err e
                    | Ok(_, st) ->
                        match ParserExpr.parseExprValue st with
                        | Error e -> err e
                        | Ok(increment, st) ->
                            match expectSymbol ")" st with
                            | Error e -> err e
                            | Ok(_, st) ->
                                match seed, increment with
                                | Expr.Literal(Literal.Int seed), Expr.Literal(Literal.Int increment) ->
                                    ret (
                                        Some
                                            { c with
                                                Identity = Some { Seed = seed; Increment = increment }
                                            },
                                        st
                                    )
                                | _ -> fail "IDENTITYの初期値と増分は整数リテラルで指定してください" st

    /// 列レベルの `CHECK (式)` を読む（CHECKは予約語ではない）。
    let private parseColumnCheck (c: ColumnConstraint) (st: PState) =
        result {
            let st = advance st
            let! _, st = expectSymbol "(" st
            let! expr, st = ParserExpr.parseExprValue st
            let! _, st = expectSymbol ")" st
            return Some { c with Check = Some expr }, st
        }

    /// 列制約を1つ読む（制約が無ければNone）。
    let private parseOneColumnConstraint (c: ColumnConstraint) (st: PState) =
        if isKeyword "NOT" st then
            parseNotNullConstraint c st
        elif isKeyword "PRIMARY" st then
            parsePrimaryKeyColumnConstraint c st
        elif isKeyword "UNIQUE" st then
            parseUniqueConstraintColumn c st
        elif isKeyword "DEFAULT" st then
            parseColumnDefault c st
        elif isIdentName "CHECK" st then
            parseColumnCheck c st
        elif isIdentName "IDENTITY" st then
            parseIdentity c st
        elif isIdentName "REFERENCES" st then
            parseColumnReferences c st
        else
            ret (None, st)

    /// 列制約を1つずつ畳み込む。
    [<TailCall>]
    let rec private columnConstraintLoop (c: ColumnConstraint) (st: PState) =
        match parseOneColumnConstraint c st with
        | Error e -> err e
        | Ok(None, st) -> ret (c, st)
        | Ok(Some c, st) -> columnConstraintLoop c st

    /// 型が省略され、制約だけが続く位置か。
    let private isConstraintOnlyAhead (st: PState) =
        match peek st with
        | Token.Keyword "NOT"
        | Token.Keyword "PRIMARY"
        | Token.Keyword "UNIQUE"
        | Token.Keyword "DEFAULT" -> true
        | Token.Ident s when s.ToUpperInvariant() = "CHECK" -> true
        | Token.Ident s when s.ToUpperInvariant() = "IDENTITY" -> true
        | Token.Ident s when s.ToUpperInvariant() = "REFERENCES" -> true
        | _ -> false

    /// 列のデータ型を読む（制約だけが続く位置はTEXTを仮定）。
    let private parseColumnDataType (st: PState) =
        if isConstraintOnlyAhead st then
            ret (DataType.Text, st)
        else
            parseDataType st

    /// 列定義（型・制約・既定値）を読む。
    let parseColumnDefinition (st: PState) =
        result {
            let! name, st = parseIdent st
            let! dt, st = parseColumnDataType st
            let! args, st = parseTypeArguments st
            let! columnConstraint, st = columnConstraintLoop ColumnConstraint.Empty st

            return
                {
                    Name = name
                    DataType = dt
                    TypeArguments = args
                    Constraint = columnConstraint
                },
                st
        }
