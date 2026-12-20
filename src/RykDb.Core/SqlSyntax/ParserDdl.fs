// ===========================================================================
// ParserDdl — CREATE / DROP / ALTER 文の構文規則。
// 依存: ParserDdlTypes / ParserExpr / ParserShared
// ===========================================================================

namespace RykDb.Core

open ParserShared

module internal ParserDdl =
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

        advance st1
        |> parseParenIdentList
        >>= fun (fkCols, st2) ->
            if not (isIdentName "REFERENCES" st2) then
                fail "FOREIGN KEYの後ろにはREFERENCESが必要です" st2
            else
                advance st2
                |> ParserDdlTypes.parseReferences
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
        elif ParserDdlTypes.isForeignKeyStart st then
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
            || ParserDdlTypes.isForeignKeyStart st

        let next =
            if isConstraint then
                parseTableConstraint st |> Result.map (fun (c, st) -> cols, c :: constrs, st)
            else
                ParserDdlTypes.parseColumnDefinition st
                |> Result.map (fun (c, st) -> c :: cols, constrs, st)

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
            let! col, st = ParserDdlTypes.parseColumnDefinition st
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
