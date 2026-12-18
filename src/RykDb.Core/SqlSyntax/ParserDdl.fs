// ===========================================================================
// ParserDdl — CREATE / DROP / ALTER（列定義・制約を含む）の構文規則。
// ===========================================================================

namespace RykDb.Core

open ParserShared

module internal ParserDdl =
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
    let private parseReferences (st: PState) =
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
    let private isForeignKeyStart (st: PState) =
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
    let private parseColumnDefinition (st: PState) =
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

    /// `IF [NOT] EXISTS` を読む。
    /// 戻り値は `(IF句があるか, NOTがあるか)`。
    /// `CREATE ... IF NOT EXISTS` と `DROP ... IF EXISTS` を取り違えないよう、
    /// 綴りの検査は `ifFlag` で文種ごとに行う。
    let private parseIfExists (st: PState) =
        if isKeyword "IF" st then
            let st1 = advance st

            if isKeyword "NOT" st1 then
                expectKeyword "EXISTS" (advance st1)
                |> Result.map (fun (_, st) -> (true, true), st)
            else
                expectKeyword "EXISTS" st1 |> Result.map (fun (_, st) -> (true, false), st)
        else
            ret ((false, false), st)

    /// `IF` 句の綴りを文種ごとに検査し、AST用のフラグを返す。
    /// `wantNot = true` はCREATE用（`IF NOT EXISTS`）、falseはDROP用（`IF EXISTS`）。
    let private ifFlag (kind: string) (wantNot: bool) (hasIf: bool) (hasNot: bool) (st: PState) =
        if hasIf && hasNot <> wantNot then
            let expected = if wantNot then "IF NOT EXISTS" else "IF EXISTS"
            fail (sprintf "%sでは%sを使ってください" kind expected) st
        else
            ret (hasIf, st)

    /// `PRIMARY KEY (列, …)` を読む。
    let private parsePrimaryKeyConstraint (st: PState) =
        result {
            let! _, st = expectKeyword "PRIMARY" st
            let! _, st = expectKeyword "KEY" st
            let! cols, st = parseParenIdentList st
            return TableConstraint.PrimaryKeyColumns cols, st
        }

    /// `UNIQUE (列, …)` を読む。
    let private parseUniqueConstraint (st: PState) =
        advance st
        |> parseParenIdentList
        |> Result.map (fun (cols, st) -> TableConstraint.UniqueColumns cols, st)

    /// `FOREIGN KEY (列, …) REFERENCES ...` を読む。
    let private parseForeignKeyConstraint (st: PState) =
        let st1 = advance st

        match advance st1 |> parseParenIdentList with
        | Error e -> err e
        | Ok(fkCols, st2) ->
            if not (isIdentName "REFERENCES" st2) then
                fail "FOREIGN KEYの後ろにはREFERENCESが必要です" st2
            else
                advance st2
                |> parseReferences
                |> Result.map (fun (r, st3) -> TableConstraint.ForeignKey(fkCols, r), st3)

    /// `CHECK (式)` を読む（CHECKは予約語ではない）。
    let private parseCheckConstraint (name: string option) (st: PState) =
        result {
            let st = advance st
            let! _, st = expectSymbol "(" st
            let! expr, st = ParserExpr.parseExprValue st
            let! _, st = expectSymbol ")" st
            return TableConstraint.Check(name, expr), st
        }

    /// 名前付き制約の名前を読む（CONSTRAINTは予約語ではない）。
    let private parseConstraintName (st: PState) =
        result {
            let! name, st = parseIdent (advance st)
            return name, st
        }

    /// テーブル制約（PRIMARY KEY / UNIQUE / FOREIGN KEY / CHECK）を1つ読む。
    let private parseTableConstraint (st: PState) =
        if isKeyword "PRIMARY" st then
            parsePrimaryKeyConstraint st
        elif isKeyword "UNIQUE" st then
            parseUniqueConstraint st
        elif isIdentName "CONSTRAINT" st then
            result {
                let! name, st = parseConstraintName st

                if isIdentName "CHECK" st then
                    return! parseCheckConstraint (Some name) st
                else
                    return! fail "名前付き制約はCHECKだけ対応しています" st
            }
        elif isIdentName "CHECK" st then
            parseCheckConstraint None st
        elif isForeignKeyStart st then
            parseForeignKeyConstraint st
        else
            fail "制約ではありません" st

    /// CREATE TABLEの列・テーブル制約を1つずつ読む。
    [<TailCall>]
    let rec private createTableBody (cols: ColumnDefinition list) (constrs: TableConstraint list) (st: PState) =
        let isConstraint =
            isKeyword "PRIMARY" st
            || isKeyword "UNIQUE" st
            || isIdentName "CHECK" st
            || isIdentName "CONSTRAINT" st
            || isForeignKeyStart st

        let next =
            if isConstraint then
                parseTableConstraint st |> Result.map (fun (c, st) -> cols, c :: constrs, st)
            else
                parseColumnDefinition st |> Result.map (fun (c, st) -> c :: cols, constrs, st)

        match next with
        | Ok(cols, constrs, st) ->
            if isSymbol "," st then
                advance st |> createTableBody cols constrs
            else
                expectSymbol ")" st
                |> Result.map (fun (_, st) -> List.rev cols, List.rev constrs, st)
        | Error e -> err e

    /// `CREATE TABLE [IF NOT EXISTS] name (` の共通前置を読む。
    let private parseCreateTableHead (st: PState) =
        result {
            let! _, st = expectKeyword "CREATE" st
            let! _, st = expectKeyword "TABLE" st
            let! (hasIf, hasNot), st = parseIfExists st
            let! ifNotExists, st = ifFlag "CREATE TABLE" true hasIf hasNot st
            let! name, st = parseIdent st
            let! _, st = expectSymbol "(" st
            return ifNotExists, name, st
        }

    /// CREATE TABLE文を読む。
    let private parseCreateTable (st: PState) =
        result {
            let! ifNotExists, name, st = parseCreateTableHead st
            let! cols, constrs, st = createTableBody [] [] st
            let! _, st = eatOptionalSemicolon st

            return
                {
                    Name = name
                    IfNotExists = ifNotExists
                    Columns = cols
                    Constraints = constrs
                },
                st
        }

    /// `CREATE [UNIQUE] INDEX [IF NOT EXISTS] name` の共通前置を読む。
    let private parseCreateIndexHead (st: PState) =
        result {
            let! _, st = expectKeyword "CREATE" st
            let unique = isKeyword "UNIQUE" st
            let st = if unique then advance st else st
            let! _, st = expectKeyword "INDEX" st
            let! (hasIf, hasNot), st = parseIfExists st
            let! ifNotExists, st = ifFlag "CREATE INDEX" true hasIf hasNot st
            let! name, st = parseIdent st
            return unique, ifNotExists, name, st
        }

    /// `ONテーブル (列, …)` を読む。
    let private parseCreateIndexTail (st: PState) =
        result {
            let! _, st = expectKeyword "ON" st
            let! tbl, st = parseIdent st
            let! cols, st = parseParenIdentList st
            let! _, st = eatOptionalSemicolon st
            return tbl, cols, st
        }

    /// CREATE INDEX文を読む。
    let private parseCreateIndex (st: PState) =
        result {
            let! unique, ifNotExists, name, st = parseCreateIndexHead st
            let! tbl, cols, st = parseCreateIndexTail st

            return
                {
                    Name = name
                    Table = tbl
                    Columns = cols
                    Unique = unique
                    IfNotExists = ifNotExists
                },
                st
        }

    /// `DROP [TABLE|INDEX] [IF EXISTS] name` の共通前置を読む。
    let private parseDropHead (kind: string) (objectWord: string) (st: PState) =
        result {
            let! _, st = expectKeyword "DROP" st
            let! _, st = expectKeyword objectWord st
            let! (hasIf, hasNot), st = parseIfExists st
            let! ifEx, st = ifFlag kind false hasIf hasNot st
            let! name, st = parseIdent st
            let! _, st = eatOptionalSemicolon st
            return ifEx, name, st
        }

    /// DROP TABLE文を読む。
    let private parseDropTable (st: PState) =
        parseDropHead "DROP TABLE" "TABLE" st
        |> Result.map (fun (ifEx, name, st) -> Statement.DropTable(name, ifEx), st)

    /// DROP INDEX文を読む。
    let private parseDropIndex (st: PState) =
        parseDropHead "DROP INDEX" "INDEX" st
        |> Result.map (fun (ifEx, name, st) -> Statement.DropIndex(name, ifEx), st)

    /// ALTERのCOLUMNキーワードを読み飛ばす。
    let private optionalColumnKeyword (st: PState) =
        if isIdentName "COLUMN" st then advance st else st

    /// `ALTER TABLE name ADD [COLUMN] 定義`。
    let private alterAddColumn (name: string) (st: PState) =
        let st = advance st |> optionalColumnKeyword

        result {
            let! col, st = parseColumnDefinition st
            let! _, st = eatOptionalSemicolon st

            return
                Statement.AlterTable
                    {
                        Table = name
                        Action = AlterTableAction.AddColumn col
                    },
                st
        }

    /// `ALTER TABLE name DROP [COLUMN] 列`。
    let private alterDropColumn (name: string) (st: PState) =
        let st = advance st |> optionalColumnKeyword

        result {
            let! column, st = parseIdent st
            let! _, st = eatOptionalSemicolon st

            return
                Statement.AlterTable
                    {
                        Table = name
                        Action = AlterTableAction.DropColumn column
                    },
                st
        }

    /// `ALTER TABLE旧名RENAME TO新名`。
    let private alterRenameTable (name: string) (st: PState) =
        result {
            let! newName, st = parseIdent (advance st)
            let! _, st = eatOptionalSemicolon st

            return
                Statement.AlterTable
                    {
                        Table = name
                        Action = AlterTableAction.RenameTable newName
                    },
                st
        }

    /// `RENAME ... TO` の `TO` を検査する。
    let private expectRenameTo (message: string) (st: PState) =
        if isIdentName "TO" st then
            ret (advance st)
        else
            fail message st

    /// `ALTER TABLE t RENAME [COLUMN] 旧名TO新名`。
    let private alterRenameColumn (name: string) (st: PState) =
        let st = if isIdentName "COLUMN" st then advance st else st

        result {
            let! oldName, st = parseIdent st
            let! st = expectRenameTo "RENAME COLUMNの後ろにはTOが必要です" st
            let! newName, st = parseIdent st
            let! _, st = eatOptionalSemicolon st

            return
                Statement.AlterTable
                    {
                        Table = name
                        Action = AlterTableAction.RenameColumn(oldName, newName)
                    },
                st
        }

    /// `ALTER TABLE t RENAME ...`（`TO` ならテーブル名、それ以外は列名の変更）。
    let private alterRename (name: string) (st: PState) =
        let st = advance st

        if isIdentName "TO" st then
            alterRenameTable name st
        else
            alterRenameColumn name st

    /// `SET DEFAULT値`。
    let private alterColumnSetDefault (name: string) (column: string) (st: PState) =
        result {
            let! value, st = ParserExpr.parseExprValue { advance st with InDefault = true }
            let! _, st = eatOptionalSemicolon st

            return
                Statement.AlterTable
                    {
                        Table = name
                        Action = AlterTableAction.SetDefault(column, value)
                    },
                st
        }

    /// `SET NOT NULL`。
    let private alterColumnSetNotNull (name: string) (column: string) (st: PState) =
        result {
            let! _, st = expectKeyword "NULL" (advance st)
            let! _, st = eatOptionalSemicolon st

            return
                Statement.AlterTable
                    {
                        Table = name
                        Action = AlterTableAction.SetNotNull column
                    },
                st
        }

    /// `SET DEFAULT | NOT NULL`。
    let private alterColumnSet (name: string) (column: string) (st: PState) =
        let st = advance st

        if isKeyword "DEFAULT" st then
            alterColumnSetDefault name column st
        elif isKeyword "NOT" st then
            alterColumnSetNotNull name column st
        else
            fail "SETの後ろにはDEFAULTかNOT NULLが必要です" st

    /// `ALTER TABLE t ALTER c DROP DEFAULT`。
    let private alterColumnDropDefault (name: string) (column: string) (st: PState) =
        result {
            let! _, st = eatOptionalSemicolon (advance st)

            return
                Statement.AlterTable
                    {
                        Table = name
                        Action = AlterTableAction.DropDefault column
                    },
                st
        }

    /// `ALTER TABLE t ALTER c DROP NOT NULL`。
    let private alterColumnDropNotNull (name: string) (column: string) (st: PState) =
        result {
            let! _, st = expectKeyword "NULL" (advance st)
            let! _, st = eatOptionalSemicolon st

            return
                Statement.AlterTable
                    {
                        Table = name
                        Action = AlterTableAction.DropNotNull column
                    },
                st
        }

    /// `DROP DEFAULT | NOT NULL`。
    let private alterColumnDrop (name: string) (column: string) (st: PState) =
        let st = advance st

        if isKeyword "DEFAULT" st then
            alterColumnDropDefault name column st
        elif isKeyword "NOT" st then
            alterColumnDropNotNull name column st
        else
            fail "DROPの後ろにはDEFAULTかNOT NULLが必要です" st

    /// `ALTER TABLE t ALTER [COLUMN] c SET | DROP ...`。
    let private alterColumn (name: string) (st: PState) =
        let st = advance st |> optionalColumnKeyword

        result {
            let! column, st = parseIdent st

            if isKeyword "SET" st then
                return! alterColumnSet name column st
            elif isKeyword "DROP" st then
                return! alterColumnDrop name column st
            elif isIdentName "TYPE" st then
                return! fail "ALTER TABLE ... ALTER COLUMN ... TYPE（列型の変更）は未対応です" st
            else
                return! fail "ALTER COLUMNではSET / DROP DEFAULTまたはSET / DROP NOT NULLを指定してください" st
        }

    /// ALTER TABLEの操作を読む。
    let private alterTableAction (name: string) (st: PState) =
        if isIdentName "ADD" st then
            alterAddColumn name st
        elif isKeyword "DROP" st then
            alterDropColumn name st
        elif isIdentName "RENAME" st then
            alterRename name st
        elif isIdentName "ALTER" st then
            alterColumn name st
        else
            fail "ALTER TABLEではADD COLUMN / DROP COLUMN / RENAME COLUMN / ALTER COLUMNを指定してください" st

    /// `ALTER TABLE`。
    /// <remarks>
    /// `ALTER` / `ADD` / `COLUMN` / `RENAME` / `TO` は予約語にしない
    /// （`EXPLAIN` と同じく、識別子として使える語を増やさないため）。
    /// 未対応の操作（型変更・テーブル名の変更など）は黙って無視せずSyntaxErrorにする。
    /// </remarks>
    let private parseAlterTable (st: PState) =
        result {
            let! _, st = expectKeyword "TABLE" st
            let! name, st = parseIdent st
            return! alterTableAction name st
        }

    /// `ALTER INDEX name` の後ろの `RENAME` を検査して進める。
    let private expectAlterIndexRename (st: PState) =
        if isIdentName "RENAME" st then
            ret (advance st)
        else
            fail "ALTER INDEXの後ろにはRENAME TOが必要です" st

    /// `ALTER INDEX旧名RENAME TO新名`。
    let private parseAlterIndex (st: PState) =
        result {
            let! _, st = expectKeyword "INDEX" st
            let! name, st = parseIdent st
            let! st = expectAlterIndexRename st
            let! st = expectRenameTo "RENAME の後ろには TO が必要です" st
            let! newName, st = parseIdent st
            let! _, st = eatOptionalSemicolon st
            return Statement.AlterIndex { Name = name; NewName = newName }, st
        }

    /// `ALTER TABLE ...` / `ALTER INDEX ...`。
    let parseAlter (nextToken: Token) (st: PState) =
        if nextToken = Token.Keyword "TABLE" then
            parseAlterTable st
        elif nextToken = Token.Keyword "INDEX" then
            parseAlterIndex st
        else
            fail "ALTERの後ろにはTABLEまたはINDEXが必要です" st

    /// CREATE TABLE / CREATE [UNIQUE] INDEX
    let parseCreate (nextToken: Token) (st: PState) =
        if nextToken = Token.Keyword "TABLE" then
            parseCreateTable st |> Result.map (fun (x, st) -> Statement.CreateTable x, st)
        elif nextToken = Token.Keyword "UNIQUE" || nextToken = Token.Keyword "INDEX" then
            parseCreateIndex st |> Result.map (fun (x, st) -> Statement.CreateIndex x, st)
        else
            fail "CREATE TABLEまたはCREATE INDEXを指定してください" st

    /// DROP TABLE / DROP INDEX
    let parseDrop (nextToken: Token) (st: PState) =
        if nextToken = Token.Keyword "TABLE" then
            parseDropTable st
        elif nextToken = Token.Keyword "INDEX" then
            parseDropIndex st
        else
            fail "DROP TABLEまたはDROP INDEXを指定してください" st
