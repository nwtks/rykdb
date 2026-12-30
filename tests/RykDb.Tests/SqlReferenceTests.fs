// ===========================================================================
// docs/sql-reference.mdのテスト: SQLの構文・意味論
//
// 「SQL文字列 → 結果」で、リファレンスに書かれた構文（文・句・式・リテラル・
// 識別子）が受理 / 拒否され、評価結果も仕様どおりであることを検証する。
// ハンドルAPI・トランザクション機構・ロック・永続化・索引の内部実装は
// DatabaseTests.fsにある。
// ===========================================================================

module RykDb.SqlReferenceTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// REALを取り出す（集計結果の検証用）。
let private asReal (v: SqlValue) =
    match v with
    | SqlValue.Real f -> f
    | _ -> failwithf "REAL ではありません: %A" v

/// EXPLAINの出力から最初の `rows=` を数値で取り出す。
let private plannedRows (text: string) =
    text.Split '\n'
    |> Array.pick (fun line ->
        let i = line.IndexOf "rows="

        if i < 0 then
            None
        else
            line.Substring(i + 5)
            |> Seq.takeWhile (fun c -> System.Char.IsDigit c || c = '.')
            |> System.String.Concat
            |> float
            |> Some)

/// 同期flush（background compactionなし）でディスクのDBを開く（テスト用）。
let private openDb (root: string) =
    ok (Session.OpenWithSync(root, SessionOptions.Default))

/// 作業メモリを絞ったメモリDBでテストする（DISTINCT集約の退避経路）。
let private withTightMemory (_tag: string) (f: Session -> unit) =
    let root = "mem:" + System.Guid.NewGuid().ToString "N"
    let store = openStoreWith "" (memoryEngine ())

    let options =
        { SessionOptions.Default with
            WorkMemBytes = 2048L
        }

    let session = ok (Session.OpenWithStore(root, options, store))

    try
        f session
    finally
        ok (session.Close()) |> ignore

/// テスト用のテーブルを用意する。
let private seeded (tag: string) (f: Session -> unit) =
    withSession tag (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT, age INTEGER)"

        let db2, _ =
            ok (execSql db1 "INSERT INTO people VALUES (1,'alice',30),(2,'bob',25),(3,'carol',35)")

        f db2)

/// SQLを実行し、エラーメッセージに断片が含まれることを確かめる。
/// §13「よく見るメッセージ（実測）」は文言そのものが仕様なので文字で照合する。
let private expectMessage (fragment: string) (sql: string) (db: Session) =
    match execSql db sql with
    | Ok _ -> Assert.Fail(sprintf "エラーにならないはず: %s" sql)
    | Error e -> Assert.Contains(fragment, DbError.toDisplayString e)

// ---------------------------------------------------------------------------
// 静かな誤答を防ぐ（識別子の大小文字・集計・HAVING・LIMIT・DEFAULT）
// ---------------------------------------------------------------------------

[<Fact>]
let ``SqlReference: 索引列と主キーの大文字小文字は区別しない`` () =
    withSession "case-ident" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE c (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO c VALUES (1, 'a'), (2, 'b')"
        let db3 = exec db2 "CREATE INDEX ci ON c (V)"

        // 索引キーが正しく作られ、索引経由でも行が見つかる
        let _, byIndex = ok (execSql db3 "SELECT id FROM c WHERE v = 'b'")
        Assert.Equal<int>(1, byIndex.Rows.Length)
        Assert.Equal<int64>(2L, asInt byIndex.Rows.[0].[0])

        // PRIMARY KEY (ID) の表記も通る
        let db4 = exec db3 "CREATE TABLE p (id INTEGER, v TEXT, PRIMARY KEY (ID))"
        let _, inserted = ok (execSql db4 "INSERT INTO p VALUES (1, 'x')")
        Assert.Equal(1, inserted.RowsAffected))

[<Fact>]
let ``SqlReference: SUM / AVGは型が混在しても値を落とさない`` () =
    withSession "sum-mixed" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE s (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO s VALUES (1), (2), (3)"

        // 1 + 1.5 + 1.5 = 4.0（INTとREALの混在）
        let _, sum =
            ok (execSql db2 "SELECT SUM(CASE WHEN id = 1 THEN 1 ELSE 1.5 END) FROM s")

        Assert.Equal(4.0, asReal sum.Rows.[0].[0], 10)

        let _, avg =
            ok (execSql db2 "SELECT AVG(CASE WHEN id = 1 THEN 1 ELSE 1.5 END) FROM s")

        Assert.Equal(4.0 / 3.0, asReal avg.Rows.[0].[0], 10))

[<Fact>]
let ``SqlReference: 集約なしのHAVINGはエラー`` () =
    withSession "having-noagg" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1), (2)"

        expectErrorKind
            ErrorKind.SyntaxError
            "HAVING には GROUP BY か集約が必要"
            (execSql db2 "SELECT id FROM t HAVING id = 999"))

[<Fact>]
let ``SqlReference: GROUP BYと * の併用はエラー`` () =
    withSession "group-star" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10), (2, 10)"
        expectErrorKind ErrorKind.SyntaxError "SELECT * は GROUP BY と併用できない" (execSql db2 "SELECT * FROM t GROUP BY v"))

[<Fact>]
let ``SqlReference: テーブル名と同じ非修飾名は列として解決しない`` () =
    withSession "resolve-qual" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE q (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO q VALUES (1)"
        expectErrorKind ErrorKind.NameError "テーブル名を列として解決しない" (execSql db2 "SELECT q FROM q"))

[<Fact>]
let ``SqlReference: t.* の大文字小文字は区別しない`` () =
    withSession "star-case" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE st (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO st VALUES (1)"
        let _, r = ok (execSql db2 "SELECT ST.* FROM st")
        Assert.Equal<string list>([ "st.id" ], r.Columns |> Array.toList))

[<Fact>]
let ``SqlReference: FROMに無いt.* はNameError`` () =
    withSession "star-unknown" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1)"
        // 一致0件の `t.*` を「0列の1行」で成功させない。
        expectErrorKind ErrorKind.NameError "未知のテーブル名の t.*" (execSql db2 "SELECT nope.* FROM t")
        expectErrorKind ErrorKind.NameError "別名を実名で指定した t.*" (execSql db2 "SELECT t.* FROM t AS x"))

[<Fact>]
let ``SqlReference: LIMITの定数式と負数`` () =
    withSession "limit-expr" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1), (2), (3)"

        // 定数式は評価される
        let _, one = ok (execSql db2 "SELECT id FROM t LIMIT 1+0")
        Assert.Equal<int>(1, one.Rows.Length)

        let _, offset = ok (execSql db2 "SELECT id FROM t LIMIT 2 OFFSET 1+0")
        Assert.Equal<int>(2, offset.Rows.Length)

        expectErrorKind ErrorKind.SyntaxError "LIMIT -1 はエラー" (execSql db2 "SELECT id FROM t LIMIT -1")
        expectError "LIMIT に列参照は使えない" (execSql db2 "SELECT id FROM t LIMIT id")

        // LIMIT 0は0行
        let _, none = ok (execSql db2 "SELECT id FROM t LIMIT 0")
        Assert.Empty none.Rows)

[<Fact>]
let ``SqlReference: DEFAULTの評価エラーはDDL時に拒否する`` () =
    withSession "default-error" (fun db0 ->
        expectErrorKind
            ErrorKind.ConstraintViolation
            "0 除算の DEFAULT"
            (execSql db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER DEFAULT (1 / 0))"))

[<Fact>]
let ``SqlReference: DEFAULTは列型へ暗黙変換される`` () =
    withSession "default-coerce" (fun db0 ->
        // INTEGERの既定値をTEXT列へ入れるとTEXTに変換される
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT DEFAULT 42)"
        let db2, _ = ok (execSql db1 "INSERT INTO t (id) VALUES (1)")
        let _, rows = ok (execSql db2 "SELECT v FROM t")
        Assert.Equal<string>("42", asText rows.Rows.[0].[0])

        // 変換できない既定値はDDLの時点で型エラーになる。
        expectErrorKind
            ErrorKind.TypeError
            "INTEGER 列の変換できない DEFAULT"
            (execSql db2 "CREATE TABLE u (id INTEGER PRIMARY KEY, v INTEGER DEFAULT 'oops')"))

[<Fact>]
let ``SqlReference: DEFAULTは制約の順序に依存しない`` () =
    // `DEFAULT 0 NOT NULL` のNOTを否定の述語として読み、構文エラーになっていた。
    withSession "default-order" (fun db0 ->
        let db1 =
            exec
                db0
                "CREATE TABLE t (id INTEGER PRIMARY KEY, x INTEGER DEFAULT 0 NOT NULL, y TEXT NOT NULL DEFAULT 'n')"

        let db2, _ = ok (execSql db1 "INSERT INTO t (id) VALUES (1)")
        let _, rows = ok (execSql db2 "SELECT x, y FROM t")
        Assert.Equal<int64>(0L, asInt rows.Rows.[0].[0])
        Assert.Equal<string>("n", asText rows.Rows.[0].[1])

        // ALTER ... ADDの既定値でも同じ順序を受理する
        let db3 = exec db2 "ALTER TABLE t ADD COLUMN z INTEGER DEFAULT 5 NOT NULL"
        let _, altered = ok (execSql db3 "SELECT z FROM t WHERE id = 1")
        Assert.Equal<int64>(5L, asInt altered.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: DEFAULTに非有限のREALは指定できない`` () =
    // 既定式はカタログへ表示文字列で保存するため、`Infinity` / `NaN` へ表示される
    // リテラルは再オープン後に読み戻せない。
    withSession "default-nonfinite" (fun db0 ->
        expectErrorKind
            ErrorKind.ConstraintViolation
            "DEFAULT 1e999"
            (execSql db0 "CREATE TABLE d (id INTEGER PRIMARY KEY, x REAL DEFAULT 1e999)")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "DEFAULT -1e999"
            (execSql db0 "CREATE TABLE d (id INTEGER PRIMARY KEY, x REAL DEFAULT -1e999)")

        let db1 = exec db0 "CREATE TABLE d (id INTEGER PRIMARY KEY, x REAL DEFAULT 1e10)"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "ALTER の DEFAULT 1e999"
            (execSql db1 "ALTER TABLE d ADD COLUMN y REAL DEFAULT 1e999"))

[<Fact>]
let ``SqlReference: 非有限REALでも式で書いたDEFAULTは再オープン後も使える`` () =
    withDir "default-nonfinite-e2e" (fun dir ->
        let db0 = openDb dir

        let db1 =
            exec db0 "CREATE TABLE d (id INTEGER PRIMARY KEY, x REAL DEFAULT CAST('NaN' AS REAL))"

        let db2 = exec db1 "INSERT INTO d (id) VALUES (1)"
        let _, first = ok (execSql db2 "SELECT x FROM d WHERE id = 1")

        match first.Rows.[0].[0] with
        | SqlValue.Real f -> Assert.True(System.Double.IsNaN f)
        | other -> failwithf "REAL ではありません: %A" other

        ok (db2.Close())

        let db3 = openDb dir
        let db4 = exec db3 "INSERT INTO d (id) VALUES (2)"
        let _, second = ok (execSql db4 "SELECT x FROM d WHERE id = 2")

        match second.Rows.[0].[0] with
        | SqlValue.Real f -> Assert.True(System.Double.IsNaN f)
        | other -> failwithf "REAL ではありません: %A" other

        ok (db4.Close()))

[<Fact>]
let ``SqlReference: 複合索引の全列等値で行を引ける`` () =
    withSession "comp-index-eq" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (a INTEGER, b INTEGER, id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 2, 10), (1, 3, 11), (2, 2, 12)"
        let db3 = exec db2 "CREATE INDEX ix_ab ON t (a, b)"

        // 索引のbackfill後、全列等値で1行だけ返る
        let _, r = ok (execSql db3 "SELECT id FROM t WHERE a = 1 AND b = 2")
        Assert.Equal<int>(1, r.Rows.Length)
        Assert.Equal<int64>(10L, asInt r.Rows.[0].[0])

        // 前置1列だけでもIndexLookup（結果は同じ）
        let _, prefix = ok (execSql db3 "SELECT id FROM t WHERE a = 1")
        Assert.Equal<int>(2, prefix.Rows.Length))

[<Fact>]
let ``SqlReference: txn内の索引スキャンはキー順にマージされLIMITでも正しい行を返す`` () =
    withSession "index-txn-merge-order" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id TEXT PRIMARY KEY, g INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES ('aaaaaaaaa', 1), ('aaab', 1)"
        let db3 = exec db2 "CREATE INDEX ix_g ON t (g)"
        let db4 = exec db3 "BEGIN"
        let db5 = exec db4 "INSERT INTO t VALUES ('b', 1), ('aaaaaaaaaaaa', 1)"

        // 索引キーは辞書順でaaaaaaaaa < aaaaaaaaaaaa < aaab < b。
        // txnスロットをMap順（長さ優先）のままマージするとLIMIT 2が誤る。
        let _, r = ok (execSql db5 "SELECT id FROM t WHERE g = 1 LIMIT 2")

        let ids =
            r.Rows
            |> Array.map (fun row ->
                match row.[0] with
                | SqlValue.Text s -> s
                | _ -> failwithf "TEXT ではありません: %A" row.[0])

        Assert.Equal<string[]>([| "aaaaaaaaa"; "aaaaaaaaaaaa" |], ids)
        exec db5 "ROLLBACK" |> ignore)

[<Fact>]
let ``SqlReference: DECIMAL(10, 2) は再オープン後も使える`` () =
    withDir "typeargs-reopen" (fun dir ->
        let db0 = openDb dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v DECIMAL(10, 2))"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 1.5)"
        ok (db2.Close())

        // 型引数はカタログに保存され、再オープン後も検査される
        let db3 = openDb dir
        let _, r = ok (execSql db3 "SELECT v FROM t")
        Assert.Equal<SqlValue>(SqlValue.Decimal 1.5M, r.Rows.[0].[0])

        expectErrorKind
            ErrorKind.ConstraintViolation
            "再オープン後もDECIMAL(10, 2)を検査する"
            (execSql db3 "INSERT INTO t VALUES (2, 123456789.12)")

        ok (db3.Close()))

[<Fact>]
let ``SqlReference: SQLのBEGIN / COMMIT / ROLLBACKは受理される`` () =
    // 文として受理され、暗黙のtransactionを制御する（§12）。
    // `Session` はSQLのBEGIN / COMMIT / ROLLBACKをライブラリAPIと同じ状態機械で扱う。
    withSession "tx5" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "BEGIN"
        Assert.True db2.InTransaction
        let db3 = exec db2 "INSERT INTO t VALUES (1)"
        let db4 = exec db3 "COMMIT"
        let db5, res = ok (execSql db4 "SELECT id FROM t")
        Assert.Equal<int>(1, res.Rows.Length)
        Assert.False db5.InTransaction

        // transactionが無い状態のROLLBACKは何もしない（後始末を失敗させない）
        let db6, _ = ok (execSql db5 "ROLLBACK")
        Assert.False db6.InTransaction
        let _, after = ok (execSql db6 "SELECT id FROM t")
        Assert.Equal<int>(1, after.Rows.Length))

[<Fact>]
let ``SqlReference: BEGIN READ ONLYはDMLとDDLを拒否し、COMMITで終われる`` () =
    withSession "tx-read-only" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10), (2, 20)"
        let db3 = exec db2 "BEGIN READ ONLY"
        Assert.True db3.InTransaction

        // 読み取りは通常どおり。
        let _, selected = ok (execSql db3 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(2L, asInt selected.Rows.[0].[0])

        let message = "読み取り専用のtransactionでは書き込みできません。COMMITまたはROLLBACKしてから実行してください"

        match execSql db3 "INSERT INTO t VALUES (3, 30)" with
        | Error e ->
            Assert.Equal<ErrorKind>(ErrorKind.SyntaxError, e.Kind)
            Assert.Equal<string>(message, e.Message)
        | Ok _ -> Assert.Fail "読み取り専用の INSERT が通った"

        expectErrorKind ErrorKind.SyntaxError "読み取り専用の DELETE" (execSql db3 "DELETE FROM t")
        expectErrorKind ErrorKind.SyntaxError "読み取り専用の UPDATE" (execSql db3 "UPDATE t SET v = 0")
        // DDLはtransaction中として拒否される。
        expectErrorKind
            ErrorKind.SyntaxError
            "読み取り専用の CREATE TABLE"
            (execSql db3 "CREATE TABLE u (id INTEGER PRIMARY KEY)")

        expectErrorKind ErrorKind.SyntaxError "読み取り専用の ANALYZE" (execSql db3 "ANALYZE t")

        // COMMITで閉じれば書き込める（COMMIT自体は成功する）。
        let db4 = exec db3 "COMMIT"
        Assert.False db4.InTransaction
        let db5 = exec db4 "INSERT INTO t VALUES (3, 30)"
        let _, after = ok (execSql db5 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(3L, asInt after.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: START TRANSACTION READ ONLYは変更を拒否する`` () =
    withSession "tx-start-read-only" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "START TRANSACTION READ ONLY"
        Assert.True db2.InTransaction
        expectErrorKind ErrorKind.SyntaxError "読み取り専用の INSERT" (execSql db2 "INSERT INTO t VALUES (1)")
        // ROLLBACKでも終われる。
        let db3 = exec db2 "ROLLBACK"
        Assert.False db3.InTransaction
        exec db3 "INSERT INTO t VALUES (1)" |> ignore)

[<Fact>]
let ``SqlReference: CREATE TABLEでテーブルができる`` () =
    withSession "ddl1" (fun db0 ->
        let db =
            exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT, age INTEGER)"

        Assert.Equal<string list>([ "people" ], ok (db.TableNames())))

[<Fact>]
let ``SqlReference: CREATE TABLE IF NOT EXISTSは2回呼んでもOK`` () =
    withSession "ddl2" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT)"

        let db2 =
            exec db1 "CREATE TABLE IF NOT EXISTS people (id INTEGER PRIMARY KEY, name TEXT)"

        Assert.Equal<string list>([ "people" ], ok (db2.TableNames())))

[<Fact>]
let ``SqlReference: CREATE TABLEの重複はエラー（IF NOT EXISTSなし）`` () =
    withSession "ddl3" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT)"

        expectError
            "重複した CREATE TABLE が OK になっています"
            (execSql db1 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT)"))

[<Fact>]
let ``SqlReference: テーブル制約の複合主キー`` () =
    withSession "ddl6" (fun db0 ->
        // 主キーをテーブル制約で指定（列制約ではない）
        let db1 =
            exec db0 "CREATE TABLE t (a INTEGER, b INTEGER, v INTEGER, PRIMARY KEY (a, b))"

        let db2, ins = ok (execSql db1 "INSERT INTO t (a, b) VALUES (1, 2), (1, 3)")
        Assert.Equal<int>(2, ins.RowsAffected)

        // 同じaでもbが違えば別の行
        let _, res = ok (execSql db2 "SELECT a, b FROM t ORDER BY b")
        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(2L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(3L, asInt res.Rows.[1].[1]))

[<Fact>]
let ``SqlReference: 複合主キーは全列一致で検索でき、部分一致も取りこぼさない`` () =
    withSession "ddl6-search" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (a INTEGER, b INTEGER, v TEXT, PRIMARY KEY (a, b))"

        let db2 = exec db1 "INSERT INTO t VALUES (1, 2, 'x'), (1, 3, 'y'), (2, 2, 'z')"

        let _, full = ok (execSql db2 "SELECT v FROM t WHERE a = 1 AND b = 2")
        Assert.Equal<int>(1, full.Rows.Length)
        Assert.Equal<string>("x", asText full.Rows.[0].[0])

        let _, partialA = ok (execSql db2 "SELECT v FROM t WHERE a = 1 ORDER BY b")
        Assert.Equal<string list>([ "x"; "y" ], partialA.Rows |> Array.map (fun r -> asText r.[0]) |> List.ofArray)

        let _, partialB = ok (execSql db2 "SELECT v FROM t WHERE b = 2 ORDER BY a")
        Assert.Equal<string list>([ "x"; "z" ], partialB.Rows |> Array.map (fun r -> asText r.[0]) |> List.ofArray)

        // 型が違うリテラルは黙って0行にせず、比較時に型エラーにする
        expectErrorKind ErrorKind.TypeError "型不一致の主キー検索" (execSql db2 "SELECT v FROM t WHERE a = '1'"))

[<Fact>]
let ``SqlReference: DROP TABLEでテーブルが消える`` () =
    withSession "ddl4" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT)"
        let db2 = exec db1 "DROP TABLE people"
        Assert.Empty(ok (db2.TableNames())))

[<Fact>]
let ``SqlReference: DROP TABLE IF EXISTSは無ければOK`` () =
    withSession "ddl5" (fun db0 ->
        let db1 = exec db0 "DROP TABLE IF EXISTS nothing"
        Assert.Empty(ok (db1.TableNames())))

[<Fact>]
let ``SqlReference: 存在しない列の索引はエラー`` () =
    withSession "ddl7" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT)"
        expectError "存在しない列の CREATE INDEX が OK になっています" (execSql db1 "CREATE INDEX ix ON people (nope)"))

[<Fact>]
let ``SqlReference: 存在しないテーブルの索引と索引名の重複はエラー`` () =
    withSession "ddl8" (fun db0 ->
        expectError "存在しないテーブルの CREATE INDEX が OK になっています" (execSql db0 "CREATE INDEX ix ON nope (a)")

        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_a ON t (a)"
        expectError "同名の CREATE INDEX が OK になっています" (execSql db2 "CREATE INDEX ix_a ON t (a)"))

[<Fact>]
let ``SqlReference: DROP INDEXで索引が消える`` () =
    withSession "ddl9" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let db2, _ = execRes db1 "INSERT INTO t VALUES (1, 10)"

        let db3 = exec db2 "CREATE INDEX ix_a ON t (a)"
        // 索引を使う検索が通る
        let _, found = ok (execSql db3 "SELECT id FROM t WHERE a = 10")
        Assert.Equal<int>(1, found.Rows.Length)

        let db4 = exec db3 "DROP INDEX ix_a"
        let _, after = ok (execSql db4 "SELECT id FROM t WHERE a = 10")
        Assert.Equal<int>(1, after.Rows.Length)

        // 消えたので同じ名前で作り直せる
        let db5 = exec db4 "CREATE INDEX ix_a ON t (a)"
        let _, again = ok (execSql db5 "SELECT id FROM t WHERE a = 10")
        Assert.Equal<int>(1, again.Rows.Length))

[<Fact>]
let ``SqlReference: DROP INDEX IF EXISTSと存在しない索引のエラー`` () =
    withSession "ddl10" (fun db0 ->
        let db1 = exec db0 "DROP INDEX IF EXISTS nothing"
        expectError "存在しない DROP INDEX が OK になっています" (execSql db1 "DROP INDEX nothing"))

[<Fact>]
let ``SqlReference: 暗黙のUNIQUE索引はDROPできない`` () =
    withSession "ddl-implicit-unique" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a@example.com')"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "暗黙の UNIQUE 索引を DROP できてしまう"
            (execSql db2 "DROP INDEX __unique_t_0")

        // DROPに失敗しても制約は残る
        expectErrorKind
            ErrorKind.ConstraintViolation
            "暗黙 UNIQUE 索引の DROP 後に制約が消えている"
            (execSql db2 "INSERT INTO t VALUES (2, 'a@example.com')")

        // 予約名の索引はユーザーが作れない
        expectErrorKind ErrorKind.NameError "予約された索引名を許してはいけない" (execSql db2 "CREATE INDEX __unique_t_9 ON t (email)"))

[<Fact>]
let ``SqlReference: ALTER TABLE ADD COLUMNは既存行をDEFAULTで埋める`` () =
    withSession "alter-add" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a'), (2, 'b')"
        let db3 = exec db2 "CREATE INDEX ix_name ON t (name)"
        let db4 = exec db3 "ALTER TABLE t ADD COLUMN age INTEGER DEFAULT 0"
        let db5 = exec db4 "ALTER TABLE t ADD nn INTEGER NOT NULL DEFAULT 7"

        // 既存行は既定値で埋まる（DEFAULTなしならNULL）
        let _, rows = ok (execSql db5 "SELECT * FROM t ORDER BY id")
        Assert.Equal<string list>([ "id"; "name"; "age"; "nn" ], rows.Columns |> Array.toList)
        Assert.Equal<int64 list>([ 0L; 0L ], rows.Rows |> Array.map (fun r -> asInt r.[2]) |> List.ofArray)
        Assert.Equal<int64 list>([ 7L; 7L ], rows.Rows |> Array.map (fun r -> asInt r.[3]) |> List.ofArray)

        // 索引経由でも新しい列が本体からfetchされて返る
        let _, byIndex = ok (execSql db5 "SELECT age, nn FROM t WHERE name = 'b'")
        Assert.Equal<int64>(0L, asInt byIndex.Rows.[0].[0])
        Assert.Equal<int64>(7L, asInt byIndex.Rows.[0].[1])

        // 新しいINSERTも既定値を使える
        let db6 = exec db5 "INSERT INTO t (id, name) VALUES (3, 'c')"
        let _, inserted = ok (execSql db6 "SELECT age, nn FROM t WHERE id = 3")
        Assert.Equal<int64>(0L, asInt inserted.Rows.[0].[0])
        Assert.Equal<int64>(7L, asInt inserted.Rows.[0].[1])

        // UPDATEも新しい列を含む行で動く
        let db7 = exec db6 "UPDATE t SET age = 5, nn = 8 WHERE id = 1"
        let _, updated = ok (execSql db7 "SELECT age, nn FROM t WHERE id = 1")
        Assert.Equal<int64>(5L, asInt updated.Rows.[0].[0])
        Assert.Equal<int64>(8L, asInt updated.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: ALTER TABLE ADD COLUMNの制約`` () =
    withSession "alter-add-errors" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        expectErrorKind ErrorKind.NameError "重複した列" (execSql db1 "ALTER TABLE t ADD COLUMN v INTEGER")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "PRIMARY KEY の追加"
            (execSql db1 "ALTER TABLE t ADD COLUMN k INTEGER PRIMARY KEY")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "UNIQUE の追加"
            (execSql db1 "ALTER TABLE t ADD COLUMN u INTEGER UNIQUE")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "CHECK の追加"
            (execSql db1 "ALTER TABLE t ADD COLUMN c INTEGER CHECK (c > 0)")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "IDENTITY の追加"
            (execSql db1 "ALTER TABLE t ADD COLUMN n2 INTEGER IDENTITY")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "DEFAULT なしの NOT NULL"
            (execSql db1 "ALTER TABLE t ADD COLUMN n INTEGER NOT NULL")

        expectErrorKind ErrorKind.NotFound "存在しないテーブル" (execSql db1 "ALTER TABLE nope ADD COLUMN n INTEGER")

        // 失敗したALTERはテーブルを変えない
        let _, rows = ok (execSql db1 "SELECT * FROM t")
        Assert.Equal<string list>([ "id"; "v" ], rows.Columns |> Array.toList))

[<Fact>]
let ``SqlReference: ALTER TABLE ADD COLUMNのNOT NULL既定値はNULLを拒否する`` () =
    withSession "alter-add-null-default" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10)"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "DEFAULT NULL"
            (execSql db2 "ALTER TABLE t ADD COLUMN n INTEGER NOT NULL DEFAULT NULL")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "CAST(NULL)"
            (execSql db2 "ALTER TABLE t ADD COLUMN n INTEGER NOT NULL DEFAULT CAST(NULL AS INTEGER)")

        // 失敗しても列は増えない。
        let _, rows = ok (execSql db2 "SELECT * FROM t")
        Assert.Equal<string list>([ "id"; "v" ], rows.Columns |> Array.toList)
        Assert.Equal<int64>(10L, asInt rows.Rows.[0].[1])

        // nullableのDEFAULT NULLは許可する。
        let db3 = exec db2 "ALTER TABLE t ADD COLUMN z INTEGER DEFAULT NULL"
        let _, nullable = ok (execSql db3 "SELECT z FROM t WHERE id = 1")

        match nullable.Rows.[0].[0] with
        | SqlValue.Null -> ()
        | other -> failActual "NULL" other)

[<Fact>]
let ``SqlReference: NOT NULL列のDEFAULT NULLはCREATE TABLEでも拒否する`` () =
    withSession "create-null-default" (fun db0 ->
        expectErrorKind
            ErrorKind.ConstraintViolation
            "NOT NULL + DEFAULT NULL"
            (execSql db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER NOT NULL DEFAULT NULL)")

        // 主キー列もNOT NULL扱いになる。
        expectErrorKind
            ErrorKind.ConstraintViolation
            "主キー + DEFAULT NULL"
            (execSql db0 "CREATE TABLE u (id INTEGER PRIMARY KEY DEFAULT NULL)"))

[<Fact>]
let ``SqlReference: DEFAULTのREAL式は再オープン後も同じ値になる`` () =
    withDir "default-real-roundtrip" (fun dir ->
        let db1 = openDb dir

        let db2 =
            exec db1 "CREATE TABLE t (id INTEGER PRIMARY KEY, v REAL DEFAULT (1.0 / 2))"

        let db3 = exec db2 "INSERT INTO t (id) VALUES (1)"
        let _, first = ok (execSql db3 "SELECT v FROM t WHERE id = 1")
        Assert.Equal(0.5, asReal first.Rows.[0].[0])
        ok (db3.Close())

        let db4 = openDb dir
        let db5 = exec db4 "INSERT INTO t (id) VALUES (2)"
        let _, second = ok (execSql db5 "SELECT v FROM t WHERE id = 2")
        Assert.Equal(0.5, asReal second.Rows.[0].[0])
        ok (db5.Close()))

[<Fact>]
let ``SqlReference: DEFAULTにサブクエリは指定できない`` () =
    withSession "default-subquery" (fun db0 ->
        expectErrorKind
            ErrorKind.ConstraintViolation
            "スカラーサブクエリ"
            (execSql db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER DEFAULT (SELECT 1))")

        // EXISTSは構文として受理される場合だけDEFAULT検査で拒否する。
        expectError
            "EXISTS の DEFAULT"
            (execSql db0 "CREATE TABLE u (id INTEGER PRIMARY KEY, v INTEGER DEFAULT EXISTS (SELECT 1))")

        // どちらもテーブルを作らない。
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE u (id INTEGER PRIMARY KEY, v INTEGER)"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "ALTER のサブクエリ"
            (execSql db2 "ALTER TABLE t ADD COLUMN w INTEGER DEFAULT (SELECT 1)"))

[<Fact>]
let ``SqlReference: ALTERは統計からtransaction上限の超過を見積もって拒否する`` () =
    withDir "alter-capacity" (fun dir ->
        let defn =
            {
                Name = "t"
                Columns = [ pkCol "id" DataType.Integer ]
                PrimaryKeyColumns = [ "id" ]
                ForeignKeys = []
                StorageName = None
                Checks = []
            }

        let stats =
            { tableStats "t" 10_000_000L [] [] with
                RowBytes = 1024.0
            }

        // 小さなデータでも、ANALYZEの統計が上限超過を示せば書き換えを始めない。
        let store = ok (RowStoreOpen.openStore dir)

        let store =
            ok (
                CatalogStore.saveWith
                    false
                    store
                    Catalog.Empty
                    (Catalog.addStats stats (Catalog.addTable defn Catalog.Empty))
            )

        ok (RowStoreOpen.close store)

        let session = ok (Session.OpenWithSync(dir, SessionOptions.Default))

        match execSql session "ALTER TABLE t ADD COLUMN v INTEGER" with
        | Ok _ -> Assert.Fail "上限を超える ALTER が成功しています"
        | Error e ->
            Assert.Equal<ErrorKind>(ErrorKind.CapacityError, e.Kind)
            Assert.True(e.Message.Contains "上限", e.Message)

        // 行を書き換えないRENAMEは統計が大きくても実行できる。
        let session = exec session "ALTER TABLE t RENAME COLUMN id TO tid"
        let _, rows = ok (execSql session "SELECT * FROM t")
        Assert.Equal<string list>([ "tid" ], rows.Columns |> Array.toList)
        ok (session.Close()))

[<Fact>]
let ``SqlReference: ALTER TABLE DROP COLUMNは行と索引から列を除く`` () =
    withSession "alter-drop" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10, 'x'), (2, 20, 'y')"
        let db3 = exec db2 "CREATE INDEX ix_a ON t (a)"
        let db4 = exec db3 "ALTER TABLE t DROP COLUMN b"

        let _, rows = ok (execSql db4 "SELECT * FROM t ORDER BY id")
        Assert.Equal<string list>([ "id"; "a" ], rows.Columns |> Array.toList)
        Assert.Equal<int64 list>([ 10L; 20L ], rows.Rows |> Array.map (fun r -> asInt r.[1]) |> List.ofArray)
        expectErrorKind ErrorKind.NameError "削除した列" (execSql db4 "SELECT b FROM t")

        // 索引値は空のまま（キーは変わらない）で、索引経由で正しい行が引ける
        let _, byIndex = ok (execSql db4 "SELECT id FROM t WHERE a = 20")
        Assert.Equal<int64>(2L, asInt byIndex.Rows.[0].[0])

        // 主キー列・索引列・存在しない列は削除できない
        expectErrorKind ErrorKind.ConstraintViolation "主キー列の削除" (execSql db4 "ALTER TABLE t DROP COLUMN id")
        expectErrorKind ErrorKind.ConstraintViolation "索引列の削除" (execSql db4 "ALTER TABLE t DROP COLUMN a")
        expectErrorKind ErrorKind.NameError "存在しない列の削除" (execSql db4 "ALTER TABLE t DROP COLUMN nope")

        // UNIQUE制約の列も削除できない
        let db5 = exec db0 "CREATE TABLE u (id INTEGER PRIMARY KEY, email TEXT UNIQUE)"
        expectErrorKind ErrorKind.ConstraintViolation "UNIQUE 列の削除" (execSql db5 "ALTER TABLE u DROP COLUMN email"))

[<Fact>]
let ``SqlReference: ALTER TABLE RENAME COLUMNは行と索引の列名を書き換える`` () =
    withSession "alter-rename" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10), (2, 20)"
        let db3 = exec db2 "CREATE INDEX ix_a ON t (a)"
        let db4 = exec db3 "ALTER TABLE t RENAME COLUMN a TO b"

        let _, rows = ok (execSql db4 "SELECT b FROM t ORDER BY b")
        Assert.Equal<int64 list>([ 10L; 20L ], rows.Rows |> Array.map (fun r -> asInt r.[0]) |> List.ofArray)
        expectErrorKind ErrorKind.NameError "旧名では引けない" (execSql db4 "SELECT a FROM t")

        // 索引の定義も新しい名前になっている（索引経由で引ける）
        let _, byIndex = ok (execSql db4 "SELECT id FROM t WHERE b = 20")
        Assert.Equal<int64>(2L, asInt byIndex.Rows.[0].[0])

        // 主キー列の名前も変えられる
        let db5 = exec db4 "ALTER TABLE t RENAME COLUMN id TO tid"
        let _, pk = ok (execSql db5 "SELECT tid FROM t WHERE tid = 1")
        Assert.Equal<int64>(1L, asInt pk.Rows.[0].[0])

        // 大小文字だけの変更もできる
        let db6 = exec db5 "ALTER TABLE t RENAME COLUMN b TO B"
        let _, upper = ok (execSql db6 "SELECT B FROM t WHERE B = 10")
        Assert.Equal<int64>(10L, asInt upper.Rows.[0].[0])

        // 重複・存在しない列
        expectErrorKind ErrorKind.NameError "重複" (execSql db6 "ALTER TABLE t RENAME COLUMN B TO tid")
        expectErrorKind ErrorKind.NameError "不在" (execSql db6 "ALTER TABLE t RENAME COLUMN nope TO x"))

[<Fact>]
let ``SqlReference: DMLは統計の行数を増減しROLLBACKで戻す`` () =
    withSession "stats-incremental" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let seed = [ 1..10 ] |> List.map (fun i -> sprintf "(%d,1)" i) |> String.concat ","
        let db2 = exec db1 ("INSERT INTO t VALUES " + seed)
        let db3 = exec db2 "ANALYZE t"

        let rowsOf db =
            let _, plan = ok (execSql db "EXPLAIN SELECT * FROM t")

            plan.Rows
            |> Array.map (fun row -> asText row.[0])
            |> String.concat "\n"
            |> plannedRows

        Assert.Equal(10.0, rowsOf db3)

        let more =
            [ 11..110 ] |> List.map (fun i -> sprintf "(%d,1)" i) |> String.concat ","

        let db4 = exec db3 ("INSERT INTO t VALUES " + more)
        Assert.Equal(110.0, rowsOf db4)

        let db5 = exec db4 "DELETE FROM t WHERE id <= 50"
        Assert.Equal(60.0, rowsOf db5)

        let db6 = exec db5 "UPDATE t SET v = v + 1"
        Assert.Equal(60.0, rowsOf db6)

        // ROLLBACKした行数増減は統計に入らない。
        let db7 = exec db6 "BEGIN"
        let db8 = exec db7 "INSERT INTO t VALUES (200,1),(201,1)"
        Assert.Equal(60.0, rowsOf db8)
        let db9 = exec db8 "ROLLBACK"
        Assert.Equal(60.0, rowsOf db9))

[<Fact>]
let ``SqlReference: DMLは列統計の最小最大とヒストグラム外側の境界も広げる`` () =
    withSession "stats-incremental-bounds" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        let nulls =
            [ 1..30 ] |> List.map (fun i -> sprintf "(%d,NULL)" i) |> String.concat ","

        let db2 = exec db1 ("INSERT INTO t VALUES " + nulls)
        let db3 = exec db2 "ANALYZE t"

        let rowsOf db (condition: string) =
            let _, plan = ok (execSql db ("EXPLAIN SELECT * FROM t " + condition))

            plan.Rows
            |> Array.map (fun row -> asText row.[0])
            |> String.concat "\n"
            |> plannedRows

        // 全NULLを解析したvは最小/最大が無く、範囲は既定選択性(1/3)で見積もる。
        Assert.Equal(10.0, rowsOf db3 "WHERE v >= 1000")

        let db4 = exec db3 "INSERT INTO t VALUES (31,10),(32,20),(33,30)"
        // COMMITで最小/最大が10..30へ広がり、範囲外の推定は0行（下限1行）になる。
        Assert.Equal(1.0, rowsOf db4 "WHERE v >= 1000")
        Assert.Equal(1.0, rowsOf db4 "WHERE v <= 0")
        // 範囲内は全行走査に見積もる。
        Assert.Equal(33.0, rowsOf db4 "WHERE v >= 10")

        // 行数増を伴わないUPDATEでは、NULL数・MCVは増やさず最小/最大だけ広げる。
        Assert.Equal(1.0, rowsOf db4 "WHERE v >= 35")
        let db5 = exec db4 "UPDATE t SET v = 40 WHERE id = 31"
        Assert.Equal(6.0, rowsOf db5 "WHERE v >= 35")
        Assert.Equal(1.0, rowsOf db5 "WHERE v <= -1"))

[<Fact>]
let ``SqlReference: 大量のDMLの後は統計を自動で取り直す`` () =
    withSession "stats-auto-analyze" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        let valuesOf first count =
            [ first .. first + count - 1 ]
            |> List.map (fun i -> sprintf "(%d,%d)" i (i % 100))
            |> String.concat ","

        let db2 = exec db1 ("INSERT INTO t VALUES " + valuesOf 1 1000)
        let db3 = exec db2 "ANALYZE t"

        let planOf db sql =
            let _, plan = ok (execSql db ("EXPLAIN " + sql))

            plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        Assert.DoesNotContain("Stats stale", planOf db3 "SELECT * FROM t")

        // 変更行数が下限(1000)未満なら古いまま。
        let db4 = exec db3 ("INSERT INTO t VALUES " + valuesOf 1001 100)
        Assert.Contains("Stats stale", planOf db4 "SELECT * FROM t")

        // さらに1000行入れると、次の文で自動ANALYZEされる。
        let db5 = exec db4 ("INSERT INTO t VALUES " + valuesOf 1101 1000)
        Assert.DoesNotContain("Stats stale", planOf db5 "SELECT * FROM t")
        Assert.Contains("rows=2100", planOf db5 "SELECT * FROM t"))

[<Fact>]
let ``SqlReference: 複合等値は列ペアNDVで相関を見積る`` () =
    withSession "stats-column-pairs" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, x INTEGER, y INTEGER)"

        let values =
            [ 1..10000 ]
            |> List.map (fun i -> sprintf "(%d,%d,%d)" i (i % 100) (i % 100))
            |> String.concat ","

        let db2 = exec db1 ("INSERT INTO t VALUES " + values)
        let db3, analyzed = execRes db2 "ANALYZE t"
        Assert.Contains("x,y=100", asText analyzed.Rows.[0].[9])

        let _, plan = ok (execSql db3 "EXPLAIN SELECT * FROM t WHERE x = 1 AND y = 1")
        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])
        let filterLine = lines |> Array.find (fun line -> line.Contains "Filter(")
        // 独立と仮定すると 10000 * (1/100) * (1/100) = 1行。
        // 相関（x=y）を反映すると 10000 * (1/100) = 100行。
        Assert.InRange(plannedRows filterLine, 80.0, 120.0))

[<Fact>]
let ``SqlReference: 2列の等値結合は列ペアNDVで相関を見積る`` () =
    withSession "stats-column-pairs-join" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, x INTEGER, y INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, x INTEGER, y INTEGER)"

        let values =
            [ 1..1000 ]
            |> List.map (fun i -> sprintf "(%d,%d,%d)" i (i % 10) (i % 10))
            |> String.concat ","

        let db3 = exec db2 ("INSERT INTO a VALUES " + values)
        let db4 = exec db3 ("INSERT INTO b VALUES " + values)
        let db5 = exec db4 "ANALYZE"

        let _, plan =
            ok (execSql db5 "EXPLAIN SELECT COUNT(*) FROM a JOIN b ON a.x = b.x AND a.y = b.y")

        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])
        let joinLine = lines |> Array.find (fun line -> line.Contains "Join(")
        Assert.Contains("sel=0.1", joinLine)
        Assert.InRange(plannedRows joinLine, 80000.0, 120000.0))

[<Fact>]
let ``SqlReference: ANALYZEはテーブルの統計を再収集する`` () =
    withSession "analyze" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,10),(3,20)"
        let db3, analyzed = execRes db2 "ANALYZE t"
        Assert.Equal<int>(1, analyzed.Rows.Length)
        Assert.Equal<string>("t", asText analyzed.Rows.[0].[0])
        Assert.Equal<int64>(3L, asInt analyzed.Rows.[0].[1])
        // 列数とNDVの表示
        Assert.Equal<int64>(2L, asInt analyzed.Rows.[0].[2])
        Assert.Contains("id=3", asText analyzed.Rows.[0].[3])
        // NULL数・数値範囲・索引prefix NDV・ヒストグラム・収集時刻
        Assert.Equal<string list>(
            [
                "table"
                "rows"
                "columns"
                "ndv"
                "nulls"
                "ranges"
                "indexes"
                "histograms"
                "mcv"
                "pairs"
                "row_bytes"
                "analyzed_at"
            ],
            analyzed.Columns |> Array.toList
        )

        Assert.Equal<string>("id=0,v=0", asText analyzed.Rows.[0].[4])
        Assert.Equal<string>("id=[1,3],v=[10,20]", asText analyzed.Rows.[0].[5])
        // 数値列は等頻度ヒストグラムを持つ。
        Assert.Contains("id:", asText analyzed.Rows.[0].[7])
        Assert.Contains("v:", asText analyzed.Rows.[0].[7])
        // 2回以上現れた値は頻出値として残す（vは10が2回）。
        Assert.Equal<string>("v:1", asText analyzed.Rows.[0].[8])
        // 2列の組の異なり数（3行とも異なる）。
        Assert.Equal<string>("id,v=3", asText analyzed.Rows.[0].[9])
        // 1行の管理メモリ概算（型別サイズ + 24Bヘッダ）が入る。
        // INTEGER 2列 = 24 + 2*8 + 24 + 24。
        Assert.Equal<int64>(88L, asInt analyzed.Rows.[0].[10])
        // 収集時刻が入る。
        Assert.False(System.String.IsNullOrEmpty(asText analyzed.Rows.[0].[11]))

        let _ = exec db3 "ANALYZE TABLE t;"
        let _ = exec db3 "ANALYZE t"

        // 名前を省略すると全テーブル
        let db4 = exec db3 "CREATE TABLE u (id INTEGER PRIMARY KEY, w INTEGER)"
        let db5, all = execRes db4 "ANALYZE"
        Assert.Equal<int>(2, all.Rows.Length)

        // SAMPLEは標本からNDVを集めるが、行数は全体を数える。
        let _, sampled = execRes db5 "ANALYZE t SAMPLE 2"
        Assert.Equal<int>(1, sampled.Rows.Length)
        Assert.Equal<int64>(3L, asInt sampled.Rows.[0].[1])

        // テーブル名を省略したSAMPLEは全テーブルの標本解析
        let _, sampledAll = execRes db5 "ANALYZE SAMPLE 2"
        Assert.Equal<int>(2, sampledAll.Rows.Length)

        // 存在しないテーブルはNameError
        expectErrorKind ErrorKind.NotFound "存在しないテーブル" (execSql db5 "ANALYZE nope")
        // DDLと同じくtransaction中は実行できない
        let db6 = exec db5 "BEGIN"
        expectErrorKind ErrorKind.SyntaxError "transaction 中の ANALYZE" (execSql db6 "ANALYZE t")
        exec db6 "ROLLBACK" |> ignore)

[<Fact>]
let ``SqlReference: ANALYZE SAMPLEはNDVを全体の行数へスケールする`` () =
    // 標本のNDVをそのまま使うと、高NDV列の選択性を過大評価してしまう。
    // 全行が異なる1000行から100行を標本にすると、NDVは1000へスケールされる。
    withSession "analyze-sample-ndv" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let values = [ for i in 1..1000 -> sprintf "(%d,%d)" i i ] |> String.concat ","
        let db2 = exec db1 "BEGIN"
        let db3 = exec db2 (sprintf "INSERT INTO t VALUES %s" values)
        let db4 = exec db3 "COMMIT"
        let db5 = exec db4 "ANALYZE t SAMPLE 100"
        let _, plan = ok (execSql db5 "EXPLAIN SELECT id FROM t WHERE v = 500")
        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])
        let filterLine = lines |> Array.find (fun line -> line.Contains "Filter(")
        // NDV=1000 → 1000 * (1/1000) = 1行。スケールしないと10行になる。
        Assert.Contains("rows=1", filterLine))

[<Fact>]
let ``SqlReference: 標本NDVは重複があればChao1で推定する`` () =
    let counts (items: (string * int64) list) =
        let d = System.Collections.Generic.Dictionary<string, int64>()
        items |> List.iter (fun (k, v) -> d.[k] <- v)
        d

    // 63種類（1回37・2回18・3回8）。線形スケールなら6300だが、実際は100種類。
    let mixed =
        [
            for i in 1..37 do
                yield sprintf "s%d" i, 1L
            for i in 1..18 do
                yield sprintf "d%d" i, 2L
            for i in 1..8 do
                yield sprintf "t%d" i, 3L
        ]
    // 63 + 37^2 / (2*18) = 101.027...
    Assert.Equal<int64>(101L, StatsMath.estimateNdv 10000L 100L (counts mixed))

    // 全値が1回ずつ（一意キー）なら線形スケールする。
    let unique = [ for i in 1..100 -> sprintf "u%d" i, 1L ]
    Assert.Equal<int64>(10000L, StatsMath.estimateNdv 10000L 100L (counts unique))
    // 全件解析なら観測値をそのまま使う。
    Assert.Equal<int64>(100L, StatsMath.estimateNdv 100L 100L (counts unique))

[<Fact>]
let ``SqlReference: ANALYZEのヒストグラムは主キー昇順でも低値に偏らない`` () =
    withSession "analyze-histogram-order" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        let values =
            [ for i in 1..4000 -> sprintf "(%d,%d)" i (i % 100) ] |> String.concat ","

        let db2 = exec db1 (sprintf "INSERT INTO t VALUES %s" values)
        let db3 = exec db2 "ANALYZE t"
        let _, plan = ok (execSql db3 "EXPLAIN SELECT * FROM t WHERE id < 1000")
        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])
        let filterLine = lines |> Array.find (fun line -> line.Contains "Filter(")
        let rows = plannedRows filterLine
        // 一様な4000行なら1000行。旧reservoirは1444行（36%高）だった。
        Assert.InRange(rows, 850.0, 1150.0))

[<Fact>]
let ``SqlReference: ANALYZE SAMPLEのNDVで結合行数を過小評価しない`` () =
    withSession "analyze-sample-join-ndv" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        let values =
            [ for i in 1..4000 -> sprintf "(%d,%d)" i (i % 100) ] |> String.concat ","

        let db2 = exec db1 (sprintf "INSERT INTO t VALUES %s" values)
        let db3 = exec db2 "ANALYZE t SAMPLE 100"

        let _, plan =
            ok (execSql db3 "EXPLAIN SELECT COUNT(*) AS c FROM t a JOIN t b ON a.v = b.v")

        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])
        let joinLine = lines |> Array.find (fun line -> line.Contains "Join(")
        let rows = plannedRows joinLine
        // vは100種類で各40行。結合は160000行。線形スケールでは約6000行と推定していた。
        Assert.InRange(rows, 80000.0, 320000.0))

[<Fact>]
let ``SqlReference: 相関スカラーサブクエリのLEFT結合は直積で見積らない`` () =
    withSession "decorrelate-scalar-estimate" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE p (id INTEGER PRIMARY KEY, g INTEGER)"

        let pvalues =
            [ for i in 1..100 -> sprintf "(%d,%d)" i (i % 10) ] |> String.concat ","

        let db2 = exec db1 (sprintf "INSERT INTO p VALUES %s" pvalues)

        let cvalues =
            [ for i in 1..100 -> sprintf "(%d,%d)" i (i % 25) ] |> String.concat ","

        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER)"
        let db4 = exec db3 (sprintf "INSERT INTO c VALUES %s" cvalues)
        let db5 = exec db4 "ANALYZE p"
        let db6 = exec db5 "ANALYZE c"

        let _, plan =
            ok (execSql db6 "EXPLAIN SELECT (SELECT MAX(c.id) FROM c WHERE c.pid = p.id) AS m FROM p")

        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])
        let joinLine = lines |> Array.find (fun line -> line.Contains "Join(")
        // 外側100行 × 内側25グループ = 2500（直積）ではなく、左100行。
        Assert.Equal(100.0, plannedRows joinLine)
        Assert.Contains("sel=", joinLine))

[<Fact>]
let ``SqlReference: ANALYZEは進捗を通知し、キャンセルできる`` () =
    withDir "analyze-cancel" (fun dir ->
        let progress = ResizeArray<string * int64>()

        let options =
            { SessionOptions.Default with
                OnAnalyzeProgress = Some(fun item -> progress.Add item)
            }

        let s1 = ok (Session.OpenWithSync(dir, options))
        let s1 = exec s1 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let s1 = exec s1 "INSERT INTO t VALUES (1,10),(2,20)"
        let s1 = exec s1 "ANALYZE t"
        Assert.NotEmpty progress
        ok (s1.Close()) |> ignore

        use cts = new System.Threading.CancellationTokenSource()
        cts.Cancel()

        let options =
            { SessionOptions.Default with
                Cancel = cts.Token
            }

        let s2 = ok (Session.OpenWithSync(dir, options))
        expectErrorKind ErrorKind.Cancelled "キャンセル済みの ANALYZE" (execSql s2 "ANALYZE t")
        ok (s2.Close()) |> ignore)

[<Fact>]
let ``SqlReference: EXPLAINは統計があるとき推定行数と結合選択性を表示する`` () =
    withSession "explain-stats" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER, k INTEGER)"
        let db2 = exec db1 "CREATE TABLE u (id INTEGER PRIMARY KEY, k INTEGER)"
        let db3 = exec db2 "INSERT INTO t VALUES (1,10,100),(2,20,200),(3,30,300)"
        let db4 = exec db3 "INSERT INTO u VALUES (1,100),(2,200),(3,300)"

        // 統計が無いときは行数・選択性を出さない。
        let _, before = execRes db4 "EXPLAIN SELECT * FROM t JOIN u ON t.k = u.k"

        let beforeText =
            before.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        Assert.DoesNotContain("rows=", beforeText)
        Assert.DoesNotContain("sel=", beforeText)

        let db5 = exec db4 "ANALYZE"
        let _, after = execRes db5 "EXPLAIN SELECT * FROM t JOIN u ON t.k = u.k"
        let afterLines = after.Rows |> Array.map (fun row -> asText row.[0])
        let afterText = afterLines |> String.concat "\n"
        Assert.Contains("rows=", afterText)
        Assert.Contains("sel=", afterText)
        // 選択性は結合ノードにだけ付く。
        Assert.DoesNotContain(
            "sel=",
            afterLines
            |> Array.filter (fun line -> line.Contains "Scan(")
            |> String.concat "\n"
        ))

[<Fact>]
let ``SqlReference: ANALYZEの統計は再オープン後も残り、ALTER TABLEで消える`` () =
    withDir "analyze-reopen" (fun dir ->
        let s1 = ok (Session.OpenWithSync(dir, SessionOptions.Default))
        let s1 = exec s1 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let s1 = exec s1 "INSERT INTO t VALUES (1,10),(2,10),(3,20)"
        let s1 = exec s1 "UPDATE t SET v = 30 WHERE id = 2"
        let s1 = exec s1 "DELETE FROM t WHERE id = 1"
        let s1 = exec s1 "ANALYZE t"
        ok (s1.Close()) |> ignore

        let store = ok (RowStoreOpen.openStore dir)
        let loaded = ok (CatalogStore.load store)
        let stats = expectSome "t の統計" (Catalog.findStats "t" loaded)
        Assert.Equal<int64>(2L, stats.RowCount)
        let idColumn = stats.Columns |> List.find (fun c -> c.Name = "id")
        let vColumn = stats.Columns |> List.find (fun c -> c.Name = "v")
        Assert.Equal<int64>(2L, idColumn.NDV)
        Assert.Equal<int64>(2L, vColumn.NDV)
        Assert.False(List.isEmpty vColumn.Histogram)
        ok (RowStoreOpen.close store) |> ignore

        // ALTER TABLEは統計を削除する（行の形が変わるため）。
        let s2 = ok (Session.OpenWithSync(dir, SessionOptions.Default))
        let s2 = exec s2 "ALTER TABLE t ADD COLUMN x INTEGER"
        ok (s2.Close()) |> ignore

        let store2 = ok (RowStoreOpen.openStore dir)
        let loaded2 = ok (CatalogStore.load store2)
        Assert.True(Catalog.findStats "t" loaded2 |> Option.isNone)
        ok (RowStoreOpen.close store2) |> ignore)

[<Fact>]
let ``SqlReference: ALTER TABLEはtransaction中に実行できない`` () =
    withSession "alter-txn" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"

        ok (db1.Begin())
        expectErrorKind ErrorKind.SyntaxError "transaction 中の ALTER" (execSql db1 "ALTER TABLE t ADD COLUMN v INTEGER")

        ok (db1.Rollback())
        let db2 = exec db1 "ALTER TABLE t ADD COLUMN v INTEGER"
        let _, rows = ok (execSql db2 "SELECT * FROM t")
        Assert.Equal<string list>([ "id"; "v" ], rows.Columns |> Array.toList))

[<Fact>]
let ``SqlReference: ALTER TABLEの変更は再オープン後も残る`` () =
    withDir "alter-reopen" (fun dir ->
        let db0 = openDb dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER, x TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10, 'x'), (2, 20, 'y')"
        let db3 = exec db2 "ALTER TABLE t ADD COLUMN n INTEGER NOT NULL DEFAULT 7"
        let db4 = exec db3 "ALTER TABLE t RENAME COLUMN v TO val"
        let db5 = exec db4 "ALTER TABLE t DROP COLUMN x"
        ok (db5.Close())

        let db6 = openDb dir
        let _, rows = ok (execSql db6 "SELECT * FROM t ORDER BY id")
        Assert.Equal<string list>([ "id"; "val"; "n" ], rows.Columns |> Array.toList)
        Assert.Equal<int64 list>([ 7L; 7L ], rows.Rows |> Array.map (fun r -> asInt r.[2]) |> List.ofArray)

        let db7 = exec db6 "INSERT INTO t (id, val) VALUES (3, 30)"
        let _, inserted = ok (execSql db7 "SELECT n FROM t WHERE id = 3")
        Assert.Equal<int64>(7L, asInt inserted.Rows.[0].[0])
        ok (db7.Close()))

[<Fact>]
let ``SqlReference: ALTER COLUMNでDEFAULTを設定・削除できる`` () =
    withDir "alter-set-default" (fun dir ->
        let db0 = openDb dir
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "ALTER TABLE t ALTER COLUMN v SET DEFAULT 7"
        let db3 = exec db2 "INSERT INTO t (id) VALUES (1)"
        let _, set = ok (execSql db3 "SELECT v FROM t WHERE id = 1")
        Assert.Equal<int64>(7L, asInt set.Rows.[0].[0])

        // 再オープン後も既定値が残る。
        ok (db3.Close())
        let db4 = openDb dir
        let db5 = exec db4 "INSERT INTO t (id) VALUES (2)"
        let _, reopened = ok (execSql db5 "SELECT v FROM t WHERE id = 2")
        Assert.Equal<int64>(7L, asInt reopened.Rows.[0].[0])

        // DROP DEFAULTで既定値がNULLに戻る。
        let db6 = exec db5 "ALTER TABLE t ALTER COLUMN v DROP DEFAULT"
        let db7 = exec db6 "INSERT INTO t (id) VALUES (3)"
        let _, dropped = ok (execSql db7 "SELECT v FROM t WHERE id = 3")

        match dropped.Rows.[0].[0] with
        | SqlValue.Null -> ()
        | other -> failActual "NULL" other

        ok (db7.Close()))

[<Fact>]
let ``SqlReference: ALTER COLUMN SET NOT NULLは既存行のNULLを拒否する`` () =
    withSession "alter-set-not-null" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10), (2, NULL)"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "NULL 行がある SET NOT NULL"
            (execSql db2 "ALTER TABLE t ALTER COLUMN v SET NOT NULL")

        // 列の制約は変わっていない。
        let _, desc1 = ok (execSql db2 "DESCRIBE t")
        let nullable1 = asBool desc1.Rows.[1].[2]
        Assert.True nullable1

        let db3 = exec db2 "DELETE FROM t WHERE id = 2"
        let db4 = exec db3 "ALTER TABLE t ALTER COLUMN v SET NOT NULL"
        let _, desc2 = ok (execSql db4 "DESCRIBE t")
        Assert.False(asBool desc2.Rows.[1].[2])

        // 以後のNULL挿入は拒否される。
        expectErrorKind
            ErrorKind.ConstraintViolation
            "NOT NULL にした列の NULL"
            (execSql db4 "INSERT INTO t VALUES (3, NULL)")

        // 既にNOT NULLならSETはno-op。
        let _ = exec db4 "ALTER TABLE t ALTER COLUMN v SET NOT NULL"
        ())

[<Fact>]
let ``SqlReference: ALTER COLUMN DROP NOT NULLは主キー列には使えない`` () =
    withSession "alter-drop-not-null" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER NOT NULL)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10)"
        let db3 = exec db2 "ALTER TABLE t ALTER COLUMN v DROP NOT NULL"
        let db4 = exec db3 "INSERT INTO t VALUES (2, NULL)"
        let _, rows = ok (execSql db4 "SELECT v FROM t WHERE id = 2")

        match rows.Rows.[0].[0] with
        | SqlValue.Null -> ()
        | other -> failActual "NULL" other

        expectErrorKind
            ErrorKind.ConstraintViolation
            "主キー列の DROP NOT NULL"
            (execSql db4 "ALTER TABLE t ALTER COLUMN id DROP NOT NULL"))

[<Fact>]
let ``SqlReference: SHOW / DESCRIBEがスキーマを返す`` () =
    withSession "meta-show" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE b (id INTEGER PRIMARY KEY)"

        let db2 =
            exec db1 "CREATE TABLE a (id INTEGER PRIMARY KEY, v INTEGER NOT NULL DEFAULT 3, u TEXT UNIQUE)"

        let db3 = exec db2 "CREATE INDEX ix_v ON a (v)"

        // SHOW TABLESは名前順。
        let _, tables = ok (execSql db3 "SHOW TABLES")
        Assert.Equal<string list>([ "a"; "b" ], tables.Rows |> Array.map (fun r -> asText r.[0]) |> List.ofArray)

        // SHOW INDEXESはテーブルの索引（暗黙UNIQUEを含む）。
        let _, indexes = ok (execSql db3 "SHOW INDEXES FROM a")
        Assert.Equal<int>(2, indexes.Rows.Length)

        let indexNames = indexes.Rows |> Array.map (fun r -> asText r.[0]) |> List.ofArray
        Assert.Contains("ix_v", indexNames)

        let uniqueIndex = indexes.Rows |> Array.find (fun r -> asText r.[0] <> "ix_v")
        Assert.True(asBool uniqueIndex.[1])
        Assert.Equal<string>("u", asText uniqueIndex.[2])

        // DESCRIBEの列と制約。
        let _, desc = ok (execSql db3 "DESCRIBE a")
        Assert.Equal<int>(3, desc.Rows.Length)
        Assert.Equal<string>("id", asText desc.Rows.[0].[0])
        Assert.Equal<string>("INTEGER", asText desc.Rows.[0].[1])
        Assert.False(asBool desc.Rows.[0].[2])
        Assert.True(asBool desc.Rows.[0].[3])
        Assert.Equal<string>("3", asText desc.Rows.[1].[5])

        expectErrorKind ErrorKind.NotFound "存在しないテーブルの DESCRIBE" (execSql db3 "DESCRIBE nope")
        expectErrorKind ErrorKind.NotFound "存在しないテーブルの SHOW INDEXES" (execSql db3 "SHOW INDEXES FROM nope"))

[<Fact>]
let ``SqlReference: SHOW CREATE TABLEのDDLで同じテーブルを作り直せる`` () =
    withSession "meta-create" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (a INTEGER, b INTEGER, id INTEGER PRIMARY KEY, s TEXT NOT NULL DEFAULT 'x')"

        let _, rows = ok (execSql db1 "SHOW CREATE TABLE t")
        let ddl = asText rows.Rows.[0].[1]
        let db2 = exec db1 "DROP TABLE t"
        let db3 = exec db2 ddl
        let _, desc = ok (execSql db3 "DESCRIBE t")
        Assert.Equal<int>(4, desc.Rows.Length)
        Assert.Equal<string>("id", asText desc.Rows.[2].[0])
        Assert.True(asBool desc.Rows.[2].[3])
        Assert.Equal<string>("'x'", asText desc.Rows.[3].[5])

        expectErrorKind ErrorKind.NotFound "存在しないテーブルの SHOW CREATE TABLE" (execSql db3 "SHOW CREATE TABLE nope"))

[<Fact>]
let ``SqlReference: SHOW CREATE TABLEは型引数とIDENTITYを再現する`` () =
    withSession "meta-create-typeargs-identity" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY IDENTITY(10, 5), v DECIMAL(10, 2), n INTEGER IDENTITY)"

        let _, rows = ok (execSql db1 "SHOW CREATE TABLE t")
        let ddl = asText rows.Rows.[0].[1]
        Assert.Contains("DECIMAL(10, 2)", ddl)
        Assert.Contains("IDENTITY(10, 5)", ddl)
        Assert.Contains("n INTEGER IDENTITY", ddl)

        let db2 = exec db1 "DROP TABLE t"
        let db3 = exec db2 ddl
        let db4 = exec db3 "INSERT INTO t (v) VALUES (1.5), (2.5)"
        let _, rows = ok (execSql db4 "SELECT id, n, v FROM t ORDER BY id")
        Assert.Equal<SqlValue>(SqlValue.Int 10L, rows.Rows.[0].[0])
        Assert.Equal<SqlValue>(SqlValue.Int 15L, rows.Rows.[1].[0])
        Assert.Equal<SqlValue>(SqlValue.Int 1L, rows.Rows.[0].[1])
        Assert.Equal<SqlValue>(SqlValue.Int 2L, rows.Rows.[1].[1])
        Assert.Equal<SqlValue>(SqlValue.Decimal 1.5M, rows.Rows.[0].[2])

        // 型引数とIDENTITYの指定は再作成後も効く。
        expectErrorKind
            ErrorKind.ConstraintViolation
            "再作成後もDECIMAL(10, 2)を検査する"
            (execSql db4 "INSERT INTO t (v) VALUES (123456789.12)")

        // 出力DDLは再作成後も同じ（往復で形が変わらない）。
        let _, rows = ok (execSql db4 "SHOW CREATE TABLE t")
        Assert.Equal<string>(ddl, asText rows.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: ALTER TABLE RENAME TOは行と索引を保持し旧名を作り直せる`` () =
    withDir "alter-rename-table" (fun dir ->
        let db0 = openDb dir

        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER, u TEXT UNIQUE)"

        let db2 = exec db1 "INSERT INTO t VALUES (1, 10, 'a'), (2, 20, NULL)"
        let db3 = exec db2 "CREATE INDEX ix_v ON t (v)"
        let db4 = exec db3 "ALTER TABLE t RENAME TO u1"

        // 索引経由でも読める。
        let _, byIndex = ok (execSql db4 "SELECT id FROM u1 WHERE v = 20")
        Assert.Equal<int64>(2L, asInt byIndex.Rows.[0].[0])

        // 暗黙UNIQUE索引も新しいテーブルに付いてくる。
        expectErrorKind
            ErrorKind.ConstraintViolation
            "リネーム後も UNIQUE"
            (execSql db4 "INSERT INTO u1 VALUES (3, 30, 'a')")

        expectErrorKind ErrorKind.NameError "旧名の参照" (execSql db4 "SELECT * FROM t")

        // 旧名を作り直しても物理keyspaceは衝突しない。
        let db5 = exec db4 "CREATE TABLE t (id INTEGER PRIMARY KEY, u TEXT UNIQUE)"
        let db6 = exec db5 "INSERT INTO t VALUES (1, 'a')"
        let _, renamed = ok (execSql db6 "SELECT COUNT(*) FROM u1")
        let _, recreated = ok (execSql db6 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(2L, asInt renamed.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt recreated.Rows.[0].[0])

        ok (db6.Close())

        let db7 = openDb dir
        let _, after = ok (execSql db7 "SELECT COUNT(*) FROM u1")
        Assert.Equal<int64>(2L, asInt after.Rows.[0].[0])

        // リネーム後のDROPは元の物理keyspaceを掃除し、新設したtは残る。
        let db8 = exec db7 "DROP TABLE u1"
        let _, kept = ok (execSql db8 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt kept.Rows.[0].[0])
        ok (db8.Close())

        let store = ok (RowStoreOpen.openStore dir)

        let oldSpace =
            ok (RowStoreScan.scan (Keyspace.table "t") [||] 0 store)
            |> SstScan.toArray
            |> ok

        Assert.Empty oldSpace
        ok (RowStoreOpen.close store))

[<Fact>]
let ``SqlReference: ALTER INDEX RENAME TOは索引エントリを保持する`` () =
    withSession "alter-rename-index" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10), (2, 20)"
        let db3 = exec db2 "CREATE INDEX ix_v ON t (v)"
        let db4 = exec db3 "ALTER INDEX ix_v RENAME TO iy_v"
        let _, rows = ok (execSql db4 "SELECT id FROM t WHERE v = 20")
        Assert.Equal<int64>(2L, asInt rows.Rows.[0].[0])

        // 新しい名前でDROPでき、旧名で作り直せる。
        let db5 = exec db4 "DROP INDEX iy_v"
        let db6 = exec db5 "CREATE INDEX ix_v ON t (v)"
        let db7 = exec db6 "INSERT INTO t VALUES (3, 999)"
        let _, fresh = ok (execSql db7 "SELECT id FROM t WHERE v = 999")
        Assert.Equal<int64>(3L, asInt fresh.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: RENAME TABLEは統計と外部キーの参照を追随する`` () =
    withSession "rename-fk-stats" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE p (id INTEGER PRIMARY KEY, v INTEGER)"

        let db2 =
            exec db1 "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p (id))"

        let db3 = exec db2 "INSERT INTO p VALUES (1, 10), (2, 20)"
        let db4 = exec db3 "INSERT INTO c VALUES (1, 1)"
        let db5 = exec db4 "ANALYZE p"
        let db6 = exec db5 "ALTER TABLE p RENAME TO parent"
        let db7 = exec db6 "INSERT INTO c VALUES (2, 2)"
        expectErrorKind ErrorKind.ConstraintViolation "存在しない親" (execSql db7 "INSERT INTO c VALUES (3, 99)")

        // 統計はリネーム後も残り、EXPLAINが推定行数を出す。
        let _, plan = ok (execSql db7 "EXPLAIN SELECT * FROM parent WHERE id = 1")
        let text = plan.Rows |> Array.map (fun r -> asText r.[0]) |> String.concat "\n"
        Assert.Contains("rows=", text))

[<Fact>]
let ``SqlReference: 自己参照外部キーを持つテーブルをRENAMEできる`` () =
    withSession "rename-self-fk" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE emp (id INTEGER PRIMARY KEY, mgr INTEGER REFERENCES emp (id))"

        let db2 = exec db1 "INSERT INTO emp VALUES (1, NULL)"
        let db3 = exec db2 "ALTER TABLE emp RENAME TO staff"
        let db4 = exec db3 "INSERT INTO staff VALUES (2, 1)"
        expectErrorKind ErrorKind.ConstraintViolation "自己参照の親なし" (execSql db4 "INSERT INTO staff VALUES (3, 99)"))

[<Fact>]
let ``SqlReference: UNIQUE制約は複数のNULLを許す`` () =
    withSession "unique-null" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE u (id INTEGER PRIMARY KEY, email TEXT UNIQUE)"
        let db2 = exec db1 "INSERT INTO u VALUES (1, NULL), (2, NULL)"
        let _, count = ok (execSql db2 "SELECT COUNT(*) FROM u")
        Assert.Equal<int64>(2L, asInt count.Rows.[0].[0])

        expectErrorKind
            ErrorKind.ConstraintViolation
            "UNIQUE の非 NULL 重複を許してはいけない"
            (execSql db2 "INSERT INTO u VALUES (3, 'x'), (4, 'x')"))

[<Fact>]
let ``SqlReference: 複合UNIQUEはNULLを含む行を重複扱いしない`` () =
    withSession "unique-null-composite" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE u (id INTEGER PRIMARY KEY, a INTEGER, b INTEGER, UNIQUE (a, b))"

        let db2 = exec db1 "INSERT INTO u VALUES (1, NULL, 1), (2, NULL, 2)"
        let _, count = ok (execSql db2 "SELECT COUNT(*) FROM u")
        Assert.Equal<int64>(2L, asInt count.Rows.[0].[0])

        expectErrorKind
            ErrorKind.ConstraintViolation
            "複合 UNIQUE の非 NULL 重複を許してはいけない"
            (execSql db2 "INSERT INTO u VALUES (3, 7, 1), (4, 7, 1)"))

[<Fact>]
let ``SqlReference: UNIQUE列のUPDATEでもNULLは重複扱いしない`` () =
    withSession "unique-null-update" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a'), (2, 'b')"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "UNIQUE 列の UPDATE で非 NULL 重複を許してはいけない"
            (execSql db2 "UPDATE t SET email = 'x'")

        let db3 = exec db2 "UPDATE t SET email = NULL"
        let _, count = ok (execSql db3 "SELECT COUNT(*) FROM t WHERE email IS NULL")
        Assert.Equal<int64>(2L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: UPDATEでUNIQUE値を交換できる`` () =
    withSession "unique-update-swap" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a'), (2, 'b')"

        // 更新対象外の行との衝突は即時エラー
        expectErrorKind
            ErrorKind.ConstraintViolation
            "更新対象外の UNIQUE 値との衝突を許してはいけない"
            (execSql db2 "UPDATE t SET email = 'b' WHERE id = 1")

        // 同一文内で入れ替える更新は最終状態が一意なので成功する
        let db3 = exec db2 "UPDATE t SET email = CASE WHEN id = 1 THEN 'b' ELSE 'a' END"
        let _, rows = ok (execSql db3 "SELECT id, email FROM t ORDER BY id")
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[0])
        Assert.Equal<string>("b", asText rows.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt rows.Rows.[1].[0])
        Assert.Equal<string>("a", asText rows.Rows.[1].[1]))

[<Fact>]
let ``SqlReference: UPDATEでUNIQUE値を3行で回転できる`` () =
    withSession "unique-update-rotate" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, u INTEGER UNIQUE)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10), (2, 20), (3, 30)"

        // a -> b, b -> c, c -> aの回転（全行が更新対象なので衝突しない）
        let db3 =
            exec db2 "UPDATE t SET u = CASE WHEN id = 1 THEN 20 WHEN id = 2 THEN 30 ELSE 10 END"

        let _, rows = ok (execSql db3 "SELECT u FROM t ORDER BY id")
        Assert.Equal<int64 list>([ 20L; 30L; 10L ], rows.Rows |> Array.toList |> List.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: 明示transactionのINSERTは前の文のUNIQUE値も見る`` () =
    // 文単位ガードのBaseSlots（文開始時のtxnスロット）経由で衝突を検出する。
    withSession "unique-prior-statement" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)"
        let db2 = exec db1 "BEGIN"
        let db3 = exec db2 "INSERT INTO t VALUES (1, 'a')"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "前の文で挿入した UNIQUE 値との衝突"
            (execSql db3 "INSERT INTO t VALUES (2, 'a')")

        // 同じ文ならPKが違っても重複を検出する（Added経由）。
        expectErrorKind
            ErrorKind.ConstraintViolation
            "同一文内の UNIQUE 重複"
            (execSql db3 "INSERT INTO t VALUES (3, 'b'), (4, 'b')")

        let db4 = exec db3 "ROLLBACK"
        let _, rows = ok (execSql db4 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(0L, asInt rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: BLOB索引の等値検索はNUL継続値を返さない`` () =
    // TEXT/BLOBのNULは0x00 0xFFにエスケープされるため、生の接頭辞一致だけでは
    // 「短い値」の索引検索が「短い値 + NUL + 続き」の行まで拾ってしまう。
    withSession "index-blob-nul" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v BLOB, note TEXT)"
        let db2 = exec db1 "CREATE INDEX iv ON t (v)"
        let db3 = exec db2 "INSERT INTO t VALUES (1, X'61', 'one'), (2, X'610062', 'two')"

        // 被覆索引（id + v）と非被覆索引（noteのfetchあり）の両方。
        let _, covered = ok (execSql db3 "SELECT id FROM t WHERE v = X'61' ORDER BY id")
        Assert.Equal<int64 list>([ 1L ], covered.Rows |> Array.toList |> List.map (fun r -> asInt r.[0]))

        let _, fetched = ok (execSql db3 "SELECT note FROM t WHERE v = X'61'")
        Assert.Equal<int>(1, fetched.Rows.Length)
        Assert.Equal<string>("one", asText fetched.Rows.[0].[0])

        let _, count = ok (execSql db3 "SELECT COUNT(*) FROM t WHERE v = X'61'")
        Assert.Equal<int64>(1L, asInt count.Rows.[0].[0])

        // より長い値の完全一致は引き続き引ける。
        let _, longer = ok (execSql db3 "SELECT id FROM t WHERE v = X'610062'")
        Assert.Equal<int64 list>([ 2L ], longer.Rows |> Array.toList |> List.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: BLOBのUNIQUEはNUL継続値を重複と見なさない`` () =
    withSession "unique-blob-nul" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v BLOB UNIQUE)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, X'610062')"
        let db3 = exec db2 "INSERT INTO t VALUES (2, X'61')"

        let _, count = ok (execSql db3 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(2L, asInt count.Rows.[0].[0])

        // 同じ値の重複は引き続き拒否する。
        expectErrorKind
            ErrorKind.ConstraintViolation
            "同じ BLOB 値の UNIQUE 重複"
            (execSql db3 "INSERT INTO t VALUES (3, X'61')"))

[<Fact>]
let ``SqlReference: 外部キーの子行検索はNUL継続値を一致と見なさない`` () =
    withSession "fk-blob-nul" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE p (id BLOB PRIMARY KEY)"

        let db2 =
            exec db1 "CREATE TABLE c (id INTEGER PRIMARY KEY, pid BLOB REFERENCES p(id))"

        let db3 = exec db2 "CREATE INDEX ci ON c (pid)"
        let db4 = exec db3 "INSERT INTO p VALUES (X'61'), (X'610062')"
        let db5 = exec db4 "INSERT INTO c VALUES (1, X'610062')"

        // 子が参照しているのはX'610062' だけなので、X'61' は削除できる。
        let db6 = exec db5 "DELETE FROM p WHERE id = X'61'"
        let _, count = ok (execSql db6 "SELECT COUNT(*) FROM p")
        Assert.Equal<int64>(1L, asInt count.Rows.[0].[0])

        // 実際に参照されている親は削除できない。
        expectErrorKind
            ErrorKind.ConstraintViolation
            "子行がある親の DELETE"
            (execSql db6 "DELETE FROM p WHERE id = X'610062'"))

[<Fact>]
let ``SqlReference: UNIQUE列を代入しても値が変わらなければ通る`` () =
    withSession "unique-update-same" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, email TEXT UNIQUE)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'A'), (2, 'B')"

        // 同じ値に戻す更新（索引列は代入対象だが全行が変化しない）
        let db3 = exec db2 "UPDATE t SET email = email"
        let _, rows = ok (execSql db3 "SELECT email FROM t ORDER BY id")
        Assert.Equal<string list>([ "A"; "B" ], rows.Rows |> Array.toList |> List.map (fun r -> asText r.[0])))

[<Fact>]
let ``SqlReference: table-level PRIMARY KEYはNULLを拒否する`` () =
    withSession "table-pk-not-null" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER, v TEXT, PRIMARY KEY (id))"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "table-level PRIMARY KEY の NULL を許してはいけない"
            (execSql db1 "INSERT INTO t VALUES (NULL, 'x')"))

[<Fact>]
let ``SqlReference: 重複列・重複INSERT列・重複UPDATE代入を拒否する`` () =
    withSession "duplicate-names" (fun db0 ->
        expectErrorKind
            ErrorKind.NameError
            "CREATE TABLE の重複列を許してはいけない"
            (execSql db0 "CREATE TABLE dup (id INTEGER PRIMARY KEY, a INTEGER, A TEXT)")

        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"

        expectErrorKind
            ErrorKind.NameError
            "INSERT の重複列を許してはいけない"
            (execSql db1 "INSERT INTO t (id, a, a) VALUES (1, 2, 3)")

        expectErrorKind ErrorKind.NameError "UPDATE の重複代入を許してはいけない" (execSql db1 "UPDATE t SET a = 1, a = 2")

        expectErrorKind
            ErrorKind.NameError
            "CREATE INDEX の重複列を許してはいけない"
            (execSql db1 "CREATE INDEX ix_dup ON t (a, a)"))

[<Fact>]
let ``SqlReference: 長すぎるテーブル名・索引名は拒否する`` () =
    withSession "long-name" (fun db0 ->
        let name = System.String('a', 128 + 1)

        expectErrorKind
            ErrorKind.NameError
            "長すぎるテーブル名を許してはいけない"
            (execSql db0 (sprintf "CREATE TABLE %s (id INTEGER PRIMARY KEY)" name))

        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"

        expectErrorKind ErrorKind.NameError "長すぎる索引名を許してはいけない" (execSql db1 (sprintf "CREATE INDEX %s ON t (id)" name)))

[<Fact>]
let ``SqlReference: DEFAULT付きの列定義も保存できる`` () =
    withSession "ddl-default" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT DEFAULT 'x')"

        // 保存時にDEFAULT式が書かれる（再読込後に既定値として使われるかは別問題）
        let _, rows = ok (execSql db1 "SELECT id, v FROM t")
        Assert.Empty rows.Rows)

[<Fact>]
let ``SqlReference: DEFAULTは再オープン後も既定値として使われる`` () =
    withDir "default-e2e" (fun dir ->
        let db0 = openDb dir

        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER DEFAULT 42, s TEXT DEFAULT 'hi')"

        let db2 = exec db1 "INSERT INTO t (id) VALUES (1)"
        let _, before = ok (execSql db2 "SELECT v, s FROM t WHERE id = 1")
        Assert.Equal<int64>(42L, asInt before.Rows.[0].[0])
        Assert.Equal<string>("hi", asText before.Rows.[0].[1])
        ok (db2.Close())

        let db3 = openDb dir
        let _, after = ok (execSql db3 "SELECT v, s FROM t WHERE id = 1")
        Assert.Equal<int64>(42L, asInt after.Rows.[0].[0])
        Assert.Equal<string>("hi", asText after.Rows.[0].[1])

        let db4 = exec db3 "INSERT INTO t (id) VALUES (2)"
        let _, inserted = ok (execSql db4 "SELECT v, s FROM t WHERE id = 2")
        Assert.Equal<int64>(42L, asInt inserted.Rows.[0].[0])
        Assert.Equal<string>("hi", asText inserted.Rows.[0].[1])
        ok (db4.Close()))

[<Fact>]
let ``SqlReference: 数値の範囲外は例外ではなくエラーを返す`` () =
    withSession "numeric-e2e" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v REAL, d DECIMAL)"
        let db2 = exec db1 "INSERT INTO t (id, v, d) VALUES (1, 1e30, 7.9e28)"

        // REALはdecimalの範囲を超えてもそのまま計算できる
        let _, big = ok (execSql db2 "SELECT (v * v) FROM t WHERE id = 1")

        match big.Rows.[0].[0] with
        | SqlValue.Real f -> Assert.True(f > 1e59 && f < 1e61, sprintf "想定外の REAL: %f" f)
        | v -> failActual "REAL ではありません" v

        // 極小のREALも0に丸めない
        let _, tiny = ok (execSql db2 "SELECT (1e-30 * 1.0) FROM t WHERE id = 1")

        match tiny.Rows.[0].[0] with
        | SqlValue.Real f -> Assert.True(f > 0.0 && f < 1e-29, sprintf "想定外の REAL: %f" f)
        | v -> failActual "REAL ではありません" v

        let _, sum = ok (execSql db2 "SELECT SUM(v) FROM t")

        match sum.Rows.[0].[0] with
        | SqlValue.Real f -> Assert.Equal(1e30, f)
        | v -> failActual "REAL ではありません" v

        // 整数・DECIMALのオーバーフローはDbErrorになる
        expectErrorKind
            ErrorKind.ConstraintViolation
            "整数加算のオーバーフロー"
            (execSql db2 "SELECT 9223372036854775807 + 1 FROM t")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "整数除算のオーバーフロー"
            (execSql db2 "SELECT (-9223372036854775807 - 1) / -1 FROM t")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "ABS のオーバーフロー"
            (execSql db2 "SELECT ABS(-9223372036854775807 - 1) FROM t")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "DECIMAL 乗算のオーバーフロー"
            (execSql db2 "SELECT (d * d) FROM t WHERE id = 1")

        // DECIMALの範囲外のREALは変換時に型エラー
        expectErrorKind ErrorKind.TypeError "DECIMAL の範囲外" (execSql db2 "INSERT INTO t (id, d) VALUES (2, 1e30)"))

[<Fact>]
let ``SqlReference: INSERTした行がSELECTで見える`` () =
    withSession "dml1" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT, age INTEGER)"

        let db2, ins =
            ok (execSql db1 "INSERT INTO people VALUES (1, 'alice', 30), (2, 'bob', 25)")

        Assert.Equal<int>(2, ins.RowsAffected)

        let _db1, res = ok (execSql db2 "SELECT id, name FROM people ORDER BY id")
        Assert.Equal<string array>([| "id"; "name" |], res.Columns)
        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0])
        Assert.Equal<string>("alice", asText res.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: INSERTは複数VALUESを1文で`` () =
    withSession "dml2" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2, ins = ok (execSql db1 "INSERT INTO t VALUES (1,'a'),(2,'b'),(3,'c')")
        Assert.Equal<int>(3, ins.RowsAffected)

        let _db2, res = ok (execSql db2 "SELECT id FROM t")
        Assert.Equal<int>(3, res.Rows.Length))

[<Fact>]
let ``SqlReference: INSERT ... SELECTは選択結果を挿入する`` () =
    withSession "insert-select" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE src (id INTEGER PRIMARY KEY, v TEXT, n INTEGER)"

        let db2 = exec db1 "INSERT INTO src VALUES (1, 'a', 10), (2, 'b', 20), (3, 'c', 30)"

        let db3 =
            exec db2 "CREATE TABLE dst (id INTEGER PRIMARY KEY, v TEXT, n INTEGER DEFAULT 0)"

        // 列リストあり・式・WHERE・ORDER BY・UPPER。列リストに無いnはDEFAULTで埋まる。
        let db4, ins =
            ok (execSql db3 "INSERT INTO dst (id, v) SELECT n + 100, UPPER(v) FROM src WHERE id <= 2 ORDER BY id")

        Assert.Equal<int>(2, ins.RowsAffected)

        let _db4, rows = ok (execSql db4 "SELECT id, v, n FROM dst ORDER BY id")
        Assert.Equal<int>(2, rows.Rows.Length)
        Assert.Equal<int64>(110L, asInt rows.Rows.[0].[0])
        Assert.Equal<string>("A", asText rows.Rows.[0].[1])
        Assert.Equal<int64>(0L, asInt rows.Rows.[0].[2])
        Assert.Equal<int64>(120L, asInt rows.Rows.[1].[0])

        // FROMなしのSELECTも挿入できる
        let db5, one = ok (execSql db4 "INSERT INTO dst (id, v) SELECT 500, 'x'")
        Assert.Equal<int>(1, one.RowsAffected)

        // 自分自身から選ぶ（文の開始時点のsnapshotを読み、増え続けない）
        let db6, copied =
            ok (execSql db5 "INSERT INTO src SELECT id + 10, v || '2', n FROM src")

        Assert.Equal<int>(3, copied.RowsAffected)

        let _, count = ok (execSql db6 "SELECT COUNT(*) FROM src")
        Assert.Equal<int64>(6L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: INSERT ... SELECTの制約違反は文全体を取り消す`` () =
    withSession "insert-select-errors" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT NOT NULL, n INTEGER DEFAULT 0)"

        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a', 10)"

        let countOf db =
            ok (execSql db "SELECT COUNT(*) FROM t") |> snd |> fun r -> asInt r.Rows.[0].[0]

        // 主キー重複
        expectErrorKind
            ErrorKind.ConstraintViolation
            "INSERT ... SELECT の主キー重複"
            (execSql db2 "INSERT INTO t (id) SELECT 1")

        Assert.Equal<int64>(1L, countOf db2)

        // NOT NULL違反（DEFAULTの無い列をNULLにしてしまう）
        expectErrorKind
            ErrorKind.ConstraintViolation
            "INSERT ... SELECT の NOT NULL 違反"
            (execSql db2 "INSERT INTO t (id) SELECT 2")

        Assert.Equal<int64>(1L, countOf db2)

        // 列数の不一致
        expectErrorKind
            ErrorKind.SyntaxError
            "INSERT ... SELECT の列数不一致"
            (execSql db2 "INSERT INTO t (id) SELECT id, v FROM t")

        Assert.Equal<int64>(1L, countOf db2))

[<Fact>]
let ``SqlReference: INSERT ... SELECTの列数不一致は選択が0行でもエラー`` () =
    // 行が1つも流れないと列数検査が走らず、不正なDMLが0行の成功になる穴を塞ぐ。
    withSession "insert-select-empty" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE src (a INTEGER PRIMARY KEY, b INTEGER)"
        let db2 = exec db1 "CREATE TABLE dst (a INTEGER PRIMARY KEY)"

        expectErrorKind
            ErrorKind.SyntaxError
            "0 行の INSERT ... SELECT の列数不一致"
            (execSql db2 "INSERT INTO dst (a) SELECT a, b FROM src")

        // 列数が合っていれば0行で成功する。
        let _, empty = ok (execSql db2 "INSERT INTO dst (a) SELECT a FROM src")
        Assert.Equal<int>(0, empty.RowsAffected)

        // 1行でも流れれば従来どおり不一致を検出する。
        let db3 = exec db2 "INSERT INTO src VALUES (1, 10)"

        expectErrorKind
            ErrorKind.SyntaxError
            "1 行の INSERT ... SELECT の列数不一致"
            (execSql db3 "INSERT INTO dst (a) SELECT a, b FROM src"))

[<Fact>]
let ``SqlReference: UPDATEはWHEREに合う行だけを変える`` () =
    withSession "dml3" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2, _ = execRes db1 "INSERT INTO t VALUES (1, 10), (2, 20), (3, 30)"
        let db3, upd = ok (execSql db2 "UPDATE t SET v = 99 WHERE id > 1")
        Assert.Equal<int>(2, upd.RowsAffected)

        let _db3, res = ok (execSql db3 "SELECT id, v FROM t ORDER BY id")
        Assert.Equal<int64>(10L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(99L, asInt res.Rows.[1].[1])
        Assert.Equal<int64>(99L, asInt res.Rows.[2].[1]))

[<Fact>]
let ``SqlReference: DELETEはWHEREに合う行を消す`` () =
    withSession "dml4" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1, 10), (2, 20), (3, 30)")
        let db3, del = ok (execSql db2 "DELETE FROM t WHERE v >= 20")
        Assert.Equal<int>(2, del.RowsAffected)

        let _db4, res = ok (execSql db3 "SELECT id FROM t")
        Assert.Equal<int>(1, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: UPDATE / DELETEは索引・主キーの走査で候補を絞ってもWHEREで再評価する`` () =
    // DMLの候補走査はSELECTと同じ規則（PkLookup / IndexLookup / 範囲）。
    // 走査は候補の十分条件なので、WHERE全体は行ごとに再評価される。
    withSession "dml-scan-method" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)"
        let db2 = exec db1 "CREATE INDEX ix_a ON t (a)"
        let db3 = exec db2 "INSERT INTO t VALUES (1, 10, 'x'), (2, 20, 'y'), (3, 10, 'z')"

        // 索引等値（a = 10）で2行に絞り、WHERE全体（id < 3）で1行に再評価
        let db4, u1 = ok (execSql db3 "UPDATE t SET b = 'u' WHERE a = 10 AND id < 3")
        Assert.Equal<int>(1, u1.RowsAffected)

        let _, r1 = ok (execSql db4 "SELECT id, b FROM t ORDER BY id")
        Assert.Equal<string>("u", asText r1.Rows.[0].[1])
        Assert.Equal<string>("y", asText r1.Rows.[1].[1])
        Assert.Equal<string>("z", asText r1.Rows.[2].[1])

        // 主キー等値
        let db5, u2 = ok (execSql db4 "UPDATE t SET b = 'v' WHERE id = 2")
        Assert.Equal<int>(1, u2.RowsAffected)

        // 索引等値で削除（2行）
        let db6, d1 = ok (execSql db5 "DELETE FROM t WHERE a = 10")
        Assert.Equal<int>(2, d1.RowsAffected)

        // 主キーの範囲（閉区間の広い走査）でもWHEREで再評価して1行だけ消す
        let db7, d2 = ok (execSql db6 "DELETE FROM t WHERE id > 0 AND id <= 2")
        Assert.Equal<int>(1, d2.RowsAffected)

        let _, left = ok (execSql db7 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(0L, asInt left.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: DMLは複合主キー前置と索引INの候補走査を使う`` () =
    withSession "dml-scan-prefix-in" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (a INTEGER, b INTEGER, v INTEGER, PRIMARY KEY (a, b))"

        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"
        let db3 = exec db2 "INSERT INTO t VALUES (1,1,10),(1,2,20),(2,1,10),(2,2,30)"

        // 複合主キーの前置等値（PkPrefixScan）で a=1 の2行を更新する。
        let db4, u1 = ok (execSql db3 "UPDATE t SET v = v + 1 WHERE a = 1")
        Assert.Equal<int>(2, u1.RowsAffected)

        let _, r1 = ok (execSql db4 "SELECT a, b, v FROM t ORDER BY a, b")
        Assert.Equal<int64 list>([ 11L; 21L; 10L; 30L ], r1.Rows |> Array.toList |> List.map (fun r -> asInt r.[2]))

        // 索引列のIN（IndexInLookup）で2行を削除する。
        let db5, d1 = ok (execSql db4 "DELETE FROM t WHERE v IN (10, 30)")
        Assert.Equal<int>(2, d1.RowsAffected)

        let _, r2 = ok (execSql db5 "SELECT a, b, v FROM t ORDER BY a, b")
        Assert.Equal<int64 list>([ 11L; 21L ], r2.Rows |> Array.toList |> List.map (fun r -> asInt r.[2])))

[<Fact>]
let ``SqlReference: SELECT * は全列を返す`` () =
    seeded "sel1" (fun db ->
        let _db5, res = ok (execSql db "SELECT * FROM people ORDER BY id")
        Assert.Equal<string array>([| "id"; "name"; "age" |], res.Columns)
        Assert.Equal<int>(3, res.Rows.Length))

[<Fact>]
let ``SqlReference: WHEREで絞る`` () =
    seeded "sel2" (fun db ->
        let _db6, res =
            ok (execSql db "SELECT name FROM people WHERE age > 26 ORDER BY name")

        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<string>("alice", asText res.Rows.[0].[0])
        Assert.Equal<string>("carol", asText res.Rows.[1].[0]))

[<Fact>]
let ``SqlReference: ORDER BYが効く`` () =
    seeded "sel3" (fun db ->
        let _, asc = ok (execSql db "SELECT name FROM people ORDER BY age")
        Assert.Equal<string>("bob", asText asc.Rows.[0].[0])

        let _, desc = ok (execSql db "SELECT name FROM people ORDER BY age DESC")
        Assert.Equal<string>("carol", asText desc.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 主キー順のORDER BYは昇順・降順・LIMITが正しい`` () =
    // 主キー昇順のORDER BYはSortノードを作らない（走査順がそのまま答え）。
    withSession "orderby-pk" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (3,'c'),(1,'a'),(4,'d'),(2,'b')")

        let ids sql =
            let _, res = ok (execSql db2 sql)
            res.Rows |> Array.map (fun r -> int (asInt r.[0])) |> Array.toList

        Assert.Equal<int list>([ 1; 2; 3; 4 ], ids "SELECT id FROM t ORDER BY id")
        Assert.Equal<int list>([ 4; 3; 2; 1 ], ids "SELECT id FROM t ORDER BY id DESC")
        Assert.Equal<int list>([ 1; 2 ], ids "SELECT id FROM t ORDER BY id LIMIT 2")
        Assert.Equal<int list>([ 2; 3 ], ids "SELECT id FROM t ORDER BY id LIMIT 2 OFFSET 1")
        // 別名越しでも列参照に解決される
        Assert.Equal<int list>([ 1; 2; 3; 4 ], ids "SELECT id AS k FROM t ORDER BY k"))

[<Fact>]
let ``SqlReference: 複合主キーは全列の昇順で並ぶ`` () =
    withSession "orderby-pk2" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE c (a INTEGER, b INTEGER, v TEXT, PRIMARY KEY (a, b))"

        let db2, _ =
            ok (execSql db1 "INSERT INTO c VALUES (2,2,'x'),(1,5,'y'),(1,2,'z'),(2,1,'w')")

        let _, rows = ok (execSql db2 "SELECT a, b FROM c ORDER BY a, b")

        let pairs =
            rows.Rows
            |> Array.map (fun r -> int (asInt r.[0]), int (asInt r.[1]))
            |> Array.toList

        Assert.Equal<(int * int) list>([ (1, 2); (1, 5); (2, 1); (2, 2) ], pairs)

        // 主キーの先頭1列だけでは並びが決まらないので、全列の昇順の結果だけを確認する
        let _, partial = ok (execSql db2 "SELECT a FROM c ORDER BY a")

        Assert.Equal<int list>([ 1; 1; 2; 2 ], partial.Rows |> Array.map (fun r -> int (asInt r.[0])) |> Array.toList))

[<Fact>]
let ``SqlReference: ORDER BYはNULLを昇順で先頭、降順で末尾に置く`` () =
    withSession "orderby-null" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, x INTEGER)"

        let db2, _ =
            ok (execSql db1 "INSERT INTO t VALUES (1,NULL),(2,30),(3,NULL),(4,10),(5,20)")

        let ids sql =
            let _, res = ok (execSql db2 sql)
            res.Rows |> Array.map (fun r -> int (asInt r.[0])) |> Array.toList

        Assert.Equal<int list>([ 1; 3; 4; 5; 2 ], ids "SELECT id FROM t ORDER BY x, id")
        Assert.Equal<int list>([ 2; 5; 4; 1; 3 ], ids "SELECT id FROM t ORDER BY x DESC, id")

        // 単一キーでもNULL以外が昇順であること。
        let _, res = ok (execSql db2 "SELECT x FROM t ORDER BY x")
        let nulls = res.Rows |> Array.filter (fun r -> SqlValue.isNull r.[0])

        let nonNull =
            res.Rows
            |> Array.choose (fun r ->
                match r.[0] with
                | SqlValue.Int i -> Some i
                | _ -> None)

        Assert.Equal<int>(2, nulls.Length)
        Assert.Equal<int64 list>([ 10L; 20L; 30L ], nonNull |> Array.toList))

[<Fact>]
let ``SqlReference: TEXTの比較はUTF-8の符号化順に一致する`` () =
    withSession "text-utf8-order" (fun db0 ->
        // UTF-16のコード単位順では絵文字が全角Aより小さいが、
        // UTF-8の符号化順（コードポイント順）では全角Aのほうが小さい。
        let fullwidthA = "\uFF21"
        let emoji = "\U0001F600"

        let db1 = exec db0 "CREATE TABLE t (id TEXT PRIMARY KEY)"

        let db2, _ =
            ok (execSql db1 (sprintf "INSERT INTO t VALUES ('%s'), ('%s')" fullwidthA emoji))

        let textIds sql =
            let _, res = ok (execSql db2 sql)
            res.Rows |> Array.map (fun r -> asText r.[0]) |> Array.toList

        // 主キー走査順（ソート省略）と式ソートの結果が一致する。
        Assert.Equal<string list>([ fullwidthA; emoji ], textIds "SELECT id FROM t ORDER BY id")

        Assert.Equal<string list>([ fullwidthA; emoji ], textIds "SELECT id FROM t ORDER BY id || ''")

        // 主キーの範囲走査でも比較順が符号化順と一致する。
        Assert.Equal<string list>(
            [ emoji ],
            textIds (sprintf "SELECT id FROM t WHERE id > '%s' ORDER BY id" fullwidthA)
        )

        Assert.Equal<string list>(
            [ fullwidthA; emoji ],
            textIds (sprintf "SELECT id FROM t WHERE id BETWEEN '%s' AND '%s' ORDER BY id" fullwidthA emoji)
        )

        // 下限と上限が逆のBETWEENは空。
        Assert.Equal<string list>(
            [],
            textIds (sprintf "SELECT id FROM t WHERE id BETWEEN '%s' AND '%s'" emoji fullwidthA)
        )

        // 索引走査でも同じ。比較順がずれると、索引の範囲に含まれる行を
        // フィルタで落としてしまう。
        let db3 = exec db2 "CREATE TABLE u (id INTEGER PRIMARY KEY, s TEXT)"

        let db4, _ =
            ok (execSql db3 (sprintf "INSERT INTO u VALUES (1,'%s'),(2,'%s')" fullwidthA emoji))

        let db5 = exec db4 "CREATE INDEX us ON u (s)"

        let intIds sql =
            let _, res = ok (execSql db5 sql)
            res.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList

        Assert.Equal<int64 list>([ 2L ], intIds (sprintf "SELECT id FROM u WHERE s > '%s' ORDER BY id" fullwidthA))

        Assert.Equal<int64 list>(
            [ 1L; 2L ],
            intIds (sprintf "SELECT id FROM u WHERE s BETWEEN '%s' AND '%s' ORDER BY id" fullwidthA emoji)
        )

        let _, sorted = ok (execSql db5 "SELECT s FROM u ORDER BY s")

        Assert.Equal<string list>(
            [ fullwidthA; emoji ],
            sorted.Rows |> Array.map (fun r -> asText r.[0]) |> Array.toList
        ))

[<Fact>]
let ``SqlReference: REALの -0.0は +0.0と同じ主キー`` () =
    withSession "real-negative-zero" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE r (x REAL PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO r VALUES (0.0, 'a')"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "REAL の -0.0 が +0.0 と別の主キーになっています"
            (execSql db2 "INSERT INTO r VALUES (-0.0, 'b')")

        let _, res = ok (execSql db2 "SELECT x FROM r")
        Assert.Equal<int>(1, res.Rows.Length)

        match res.Rows.[0].[0] with
        | SqlValue.Real f -> Assert.Equal(0L, System.BitConverter.DoubleToInt64Bits f)
        | v -> failActual "REAL ではありません" v

        let _, byValue = ok (execSql db2 "SELECT x FROM r WHERE x = -0.0")
        Assert.Equal<int>(1, byValue.Rows.Length)

        // UNIQUE索引も同じキーで重複を検出する。
        let db3 = exec db2 "CREATE TABLE u (id INTEGER PRIMARY KEY, x REAL)"
        let db4 = exec db3 "CREATE UNIQUE INDEX ux ON u (x)"
        let db5 = exec db4 "INSERT INTO u VALUES (1, 0.0)"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "UNIQUE 索引で -0.0 と +0.0 が別の値になっています"
            (execSql db5 "INSERT INTO u VALUES (2, -0.0)"))

[<Fact>]
let ``SqlReference: 別名をORDER BYで参照できる`` () =
    seeded "sel-alias-order" (fun db ->
        // 別名aはageを指すのでageの順（bob 25 → alice 30 → carol 35）で並ぶ
        let _, res = ok (execSql db "SELECT name AS x, age AS a FROM people ORDER BY a")
        Assert.Equal<int>(3, res.Rows.Length)
        Assert.Equal<string>("bob", asText res.Rows.[0].[0])
        Assert.Equal<string>("carol", asText res.Rows.[2].[0]))

[<Fact>]
let ``SqlReference: 別名をGROUP BYとHAVINGで参照できる`` () =
    seeded "sel-alias-group" (fun db ->
        let _, res = ok (execSql db "SELECT age AS a, COUNT(*) FROM people GROUP BY a")
        Assert.Equal<int>(3, res.Rows.Length)

        // HAVINGにも別名を参照できる
        let _, having = ok (execSql db "SELECT COUNT(*) AS c FROM people HAVING c > 2")
        Assert.Equal<int>(1, having.Rows.Length)
        Assert.Equal<int64>(3L, asInt having.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 別名より列が優先される`` () =
    seeded "sel-alias-priority" (fun db ->
        // ageという列があるのにageという別名を付けても、ORDER BYは列を見る
        // （列の順: bob 25 → alice 30 → carol 35。別名=nameならaliceが先）
        let _, res = ok (execSql db "SELECT name AS age FROM people ORDER BY age")
        Assert.Equal<string>("alice", asText res.Rows.[1].[0]))

[<Fact>]
let ``SqlReference: 別名の循環参照でも止まる`` () =
    seeded "sel-alias-cycle" (fun db ->
        // xとyが互いを指す（差し替えで無限ループにしない）
        expectError "循環参照する別名は参照できない" (execSql db "SELECT x AS y, y AS x FROM people ORDER BY x"))

[<Fact>]
let ``SqlReference: GROUP BYとCOUNT`` () =
    seeded "sel4" (fun db ->
        let db2, _r = execRes db "INSERT INTO people VALUES (4,'dave',30)"

        let _q, res =
            execRes db2 "SELECT age, COUNT(*) FROM people GROUP BY age ORDER BY age"
        // age 25, 30(x2), 35の3グループ
        Assert.Equal<int>(3, res.Rows.Length)
        Assert.Equal<int64>(25L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(30L, asInt res.Rows.[1].[0])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[1]))

[<Fact>]
let ``SqlReference: GROUP BYの式をSELECT / HAVINGでも使える`` () =
    seeded "group-expr" (fun db ->
        // age 30, 25, 35 → age/10は3, 2, 3の2グループ。
        let _q, res = execRes db "SELECT age / 10, COUNT(*) FROM people GROUP BY age / 10"
        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(3L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(2L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[0])
        Assert.Equal<int64>(1L, asInt res.Rows.[1].[1])

        // 集約をSELECTに含めなくても、GROUP BY式を射影できる。
        let _q2, only = execRes db "SELECT age / 10 FROM people GROUP BY age / 10"
        Assert.Equal<int>(2, only.Rows.Length)
        Assert.Equal<int64>(3L, asInt only.Rows.[0].[0])
        Assert.Equal<int64>(2L, asInt only.Rows.[1].[0])

        // HAVINGでも同じ式を参照できる。
        let _q3, having =
            execRes db "SELECT age / 10 FROM people GROUP BY age / 10 HAVING age / 10 = 2"

        Assert.Equal<int>(1, having.Rows.Length)
        Assert.Equal<int64>(2L, asInt having.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 集約後の参照は識別子の大小文字を区別しない`` () =
    // 識別子は大小文字を区別しない（§5）。集約後のスロット対応も同じ規則にする。
    withSession "agg-case" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 1), (2, 1), (3, 2)"

        let _, res = ok (execSql db2 "SELECT A, COUNT(*) FROM t GROUP BY a ORDER BY A")
        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(2L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[0])
        Assert.Equal<int64>(1L, asInt res.Rows.[1].[1])

        // HAVINGとORDER BYも同じ規則で解決する。
        let _, having = ok (execSql db2 "SELECT a FROM t GROUP BY A HAVING A > 1")
        Assert.Equal<int>(1, having.Rows.Length)
        Assert.Equal<int64>(2L, asInt having.Rows.[0].[0])

        let _, ordered =
            ok (execSql db2 "SELECT a, COUNT(*) FROM t GROUP BY A ORDER BY COUNT(*) DESC, a")

        Assert.Equal<int64>(1L, asInt ordered.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 表示が同じでも型が違う集約を混同しない`` () =
    // `1` と `1e0` は表示が同じだが型が違う。スロット対応を表示文字列で行うと
    // 後勝ちで取り違え、`MIN(1) / 2` がREALの0.5になる（INTEGERの0が正しい）。
    withSession "agg-key-type" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1)"

        let _, res = ok (execSql db2 "SELECT MIN(1) / 2, MIN(1e0) FROM t")

        match res.Rows.[0].[0], res.Rows.[0].[1] with
        | SqlValue.Int 0L, SqlValue.Real 1.0 -> ()
        | other -> failActual "INTEGER 0 と REAL 1.0" other

        // 順序を入れ替えても取り違えない。
        let _, rev = ok (execSql db2 "SELECT MIN(1e0), MIN(1) / 2 FROM t")

        match rev.Rows.[0].[0], rev.Rows.[0].[1] with
        | SqlValue.Real 1.0, SqlValue.Int 0L -> ()
        | other -> failActual "REAL 1.0 と INTEGER 0" other)

[<Fact>]
let ``SqlReference: HAVINGでグループを絞る`` () =
    seeded "sel-having" (fun db ->
        let db2, _r = execRes db "INSERT INTO people VALUES (4,'dave',30)"

        // age 30のグループ（2人）だけ残る
        let _q, res =
            execRes db2 "SELECT age, COUNT(*) FROM people GROUP BY age HAVING COUNT(*) > 1 ORDER BY age"

        Assert.Equal<int>(1, res.Rows.Length)
        Assert.Equal<int64>(30L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(2L, asInt res.Rows.[0].[1])

        // 集約を含まないHAVINGも動く（グループ側の値で評価される）
        let _q2, res2 =
            execRes db2 "SELECT age FROM people GROUP BY age HAVING age >= 30 ORDER BY age"

        Assert.Equal<int>(2, res2.Rows.Length)
        Assert.Equal<int64>(30L, asInt res2.Rows.[0].[0])
        Assert.Equal<int64>(35L, asInt res2.Rows.[1].[0]))

[<Fact>]
let ``SqlReference: HAVINGにしか現れない集約でも絞り込める`` () =
    seeded "sel-having-only" (fun db ->
        let db2, _r = execRes db "INSERT INTO people VALUES (4,'dave',30)"

        // COUNT(*) はSELECTに含めない（HAVINGだけで使う）。
        let _q, res =
            execRes db2 "SELECT age FROM people GROUP BY age HAVING COUNT(*) > 1 ORDER BY age"

        Assert.Equal<int>(1, res.Rows.Length)
        Assert.Equal<int64>(30L, asInt res.Rows.[0].[0])

        // GROUP BYなしでもHAVINGの集約を使える。
        let _q2, grouped = execRes db2 "SELECT 1 FROM people HAVING COUNT(*) > 0"
        Assert.Equal<int>(1, grouped.Rows.Length)

        let _q3, empty = execRes db2 "SELECT 1 FROM people HAVING COUNT(*) > 100"
        Assert.Equal<int>(0, empty.Rows.Length))

[<Fact>]
let ``SqlReference: LIMIT`` () =
    seeded "sel5" (fun db ->
        let _db7, res = ok (execSql db "SELECT id FROM people ORDER BY id LIMIT 2")
        Assert.Equal<int>(2, res.Rows.Length))

[<Fact>]
let ``SqlReference: OFFSET`` () =
    seeded "sel6" (fun db ->
        let _db8, res = ok (execSql db "SELECT id FROM people ORDER BY id LIMIT 5 OFFSET 1")
        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(2L, asInt res.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: DISTINCT`` () =
    withSession "sel7" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1,10),(2,20),(3,10),(4,30)")
        let _db9, res = ok (execSql db2 "SELECT DISTINCT g FROM t ORDER BY g")
        Assert.Equal<int>(3, res.Rows.Length)
        Assert.Equal<int64>(10L, asInt res.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: DISTINCTを続けて実行しても毎回全行が返る`` () =
    // 既出集合をモジュール初期化時に1個だけ作ると、2回目以降が全行を重複と見なして0行になる。
    withSession "sel7b" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1,10),(2,20),(3,10),(4,30)")

        for _ in 1..3 do
            let _db, res = ok (execSql db2 "SELECT DISTINCT g FROM t ORDER BY g")
            Assert.Equal<int>(3, res.Rows.Length)
            Assert.Equal<int64>(10L, asInt res.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: GROUP BYとハッシュ結合を続けて実行しても毎回同じ結果になる`` () =
    // 演算子の作業用コレクション（グループ表・ハッシュ表）はOpの構築時に作り、
    // 返したOpの外へ持ち出さない。モジュールスコープに置くと2回目以降が壊れる。
    withSession "sel7c" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2 = exec db1 "CREATE TABLE u (id INTEGER PRIMARY KEY, h INTEGER)"
        let db3, _ = ok (execSql db2 "INSERT INTO t VALUES (1,10),(2,20),(3,10),(4,30)")
        let db4, _ = ok (execSql db3 "INSERT INTO u VALUES (1,10),(2,99),(3,10)")

        let groupSql = "SELECT g, COUNT(*) FROM t GROUP BY g ORDER BY g"
        let joinSql = "SELECT t.id, u.h FROM t JOIN u ON t.g = u.h ORDER BY t.id"

        let expectedGroups = execSql db4 groupSql |> ok |> snd
        let expectedJoin = execSql db4 joinSql |> ok |> snd

        Assert.Equal<int>(3, expectedGroups.Rows.Length)
        Assert.Equal<int>(4, expectedJoin.Rows.Length)

        for _ in 1..3 do
            let _db, groups = ok (execSql db4 groupSql)
            let _db, joined = ok (execSql db4 joinSql)
            Assert.Equal<int>(expectedGroups.Rows.Length, groups.Rows.Length)
            Assert.Equal<int>(expectedJoin.Rows.Length, joined.Rows.Length)
            Assert.Equal<int64>(asInt expectedGroups.Rows.[0].[1], asInt groups.Rows.[0].[1])
            Assert.Equal<int64>(asInt expectedJoin.Rows.[0].[0], asInt joined.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 別名を付けられる`` () =
    seeded "sel8" (fun db ->
        let _db10, res = ok (execSql db "SELECT name AS n FROM people ORDER BY id LIMIT 1")
        Assert.Equal<string array>([| "n" |], res.Columns))

[<Fact>]
let ``SqlReference: 集約関数`` () =
    seeded "sel9" (fun db ->
        let _, cnt = ok (execSql db "SELECT COUNT(*) FROM people")
        Assert.Equal<int64>(3L, asInt cnt.Rows.[0].[0])

        let _, sum = ok (execSql db "SELECT SUM(age) FROM people")
        Assert.True(SqlValue.isNull sum.Rows.[0].[0] |> not)

        let _, mn = ok (execSql db "SELECT MIN(age), MAX(age) FROM people")
        Assert.Equal<int64>(25L, asInt mn.Rows.[0].[0])
        Assert.Equal<int64>(35L, asInt mn.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: JOIN`` () =
    withSession "sel10" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT, age INTEGER)"

        let db2, _ = execRes db1 "INSERT INTO people VALUES (1,'alice',30),(2,'bob',25)"

        let db3 =
            exec db2 "CREATE TABLE orders (oid INTEGER PRIMARY KEY, person_id INTEGER, amount INTEGER)"

        let db4, _ = execRes db3 "INSERT INTO orders VALUES (1,1,100),(2,1,200),(3,2,50)"

        let _, res =
            ok (
                execSql
                    db4
                    "SELECT people.name, SUM(orders.amount) FROM people JOIN orders ON people.id = orders.person_id GROUP BY people.name ORDER BY people.name"
            )

        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<string>("alice", asText res.Rows.[0].[0])
        Assert.Equal<string>("bob", asText res.Rows.[1].[0]))

[<Fact>]
let ``SqlReference: 3テーブルの入れ子JOINが行を返す`` () =
    // 左部分木へ渡すスキーマは「右テーブルを除いたもの」。
    withSession "join3" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, av INTEGER)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY, bv INTEGER)"
        let db4, _ = execRes db3 "INSERT INTO a VALUES (1,10),(2,20)"
        let db5, _ = execRes db4 "INSERT INTO b VALUES (1,100),(2,200)"
        let db6, _ = execRes db5 "INSERT INTO c VALUES (1,1000),(2,2000)"

        let _, res =
            ok (execSql db6 "SELECT a.v, b.av, c.bv FROM a JOIN b ON a.id = b.id JOIN c ON b.id = c.id ORDER BY a.id")

        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(10L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(100L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(1000L, asInt res.Rows.[0].[2])
        Assert.Equal<int64>(20L, asInt res.Rows.[1].[0])
        Assert.Equal<int64>(200L, asInt res.Rows.[1].[1])
        Assert.Equal<int64>(2000L, asInt res.Rows.[1].[2]))

[<Fact>]
let ``SqlReference: エイリアスでの自己結合が行を返す`` () =
    // 自己結合の対応付けはテーブル名ではなく別名で行う。
    withSession "selfjoin" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20),(3,30)"

        // 右だけを絞り込むWHEREが効くこと（JOINが本当に組まれていること）。
        let _, res =
            ok (execSql db2 "SELECT p.id, q.v FROM t AS p JOIN t AS q ON p.id = q.id WHERE q.v > 15 ORDER BY p.id")

        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(2L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(20L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(3L, asInt res.Rows.[1].[0])
        Assert.Equal<int64>(30L, asInt res.Rows.[1].[1])

        // 非キーでの自己結合（それぞれ自分自身とだけ一致する）。
        let _, res2 =
            ok (execSql db2 "SELECT p.id, q.id FROM t AS p JOIN t AS q ON p.v = q.v ORDER BY p.id")

        Assert.Equal<int>(3, res2.Rows.Length)
        Assert.Equal<int64>(2L, asInt res2.Rows.[1].[0])
        Assert.Equal<int64>(2L, asInt res2.Rows.[1].[1])

        // 3段の自己結合（p / q / rすべてtのエイリアス）。
        let _, res3 =
            ok (
                execSql
                    db2
                    "SELECT p.id, q.id, r.v FROM t AS p JOIN t AS q ON p.id = q.id JOIN t AS r ON q.id = r.id WHERE p.v = 30 ORDER BY p.id"
            )

        Assert.Equal<int>(1, res3.Rows.Length)
        Assert.Equal<int64>(3L, asInt res3.Rows.[0].[0])
        Assert.Equal<int64>(3L, asInt res3.Rows.[0].[1])
        Assert.Equal<int64>(30L, asInt res3.Rows.[0].[2]))

[<Fact>]
let ``SqlReference: ハッシュ結合（INNER / LEFT / NULLキー）`` () =
    withSession "joinhash" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db3 = exec db2 "INSERT INTO a VALUES (1,10),(2,20),(3,NULL)"
        let db4 = exec db3 "INSERT INTO b VALUES (1,10),(2,10),(3,30),(4,NULL)"

        // INNER: NULLキーは一致しない（a3は落ちる）
        let _, inner =
            ok (execSql db4 "SELECT a.id, b.id FROM a JOIN b ON a.k = b.k ORDER BY a.id, b.id")

        Assert.Equal<int>(2, inner.Rows.Length)
        Assert.Equal<int64>(1L, asInt inner.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt inner.Rows.[0].[1])
        Assert.Equal<int64>(1L, asInt inner.Rows.[1].[0])
        Assert.Equal<int64>(2L, asInt inner.Rows.[1].[1])

        // LEFT: 一致しないa2 / a3は右側NULL
        let _, left =
            ok (execSql db4 "SELECT a.id, b.id FROM a LEFT JOIN b ON a.k = b.k ORDER BY a.id, b.id")

        Assert.Equal<int>(4, left.Rows.Length)
        Assert.True(SqlValue.isNull left.Rows.[2].[1])
        Assert.True(SqlValue.isNull left.Rows.[3].[1])

        // 残りのON句（b.id = 1）はハッシュ結合でも評価される
        let _, residual =
            ok (execSql db4 "SELECT a.id, b.id FROM a JOIN b ON a.k = b.k AND b.id = 1")

        Assert.Equal<int>(1, residual.Rows.Length)
        Assert.Equal<int64>(1L, asInt residual.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: REALのNaN同士はハッシュ結合でも一致する`` () =
    // REALの比較はNaN = NaNが真（§2）。ハッシュ結合のキーも同じ意味論にする。
    withSession "joinnan" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE nan1 (id INTEGER PRIMARY KEY, r REAL)"
        let db2 = exec db1 "CREATE TABLE nan2 (id INTEGER PRIMARY KEY, r REAL)"
        let db3 = exec db2 "INSERT INTO nan1 VALUES (1, CAST('NaN' AS REAL)), (2, 1.5)"
        let db4 = exec db3 "INSERT INTO nan2 VALUES (1, CAST('NaN' AS REAL)), (2, 1.5)"

        // rは主キーでも索引でもないのでハッシュ結合になる
        let _, res =
            ok (execSql db4 "SELECT nan1.id, nan2.id FROM nan1 JOIN nan2 ON nan1.r = nan2.r ORDER BY nan1.id")

        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[0])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[1]))

[<Fact>]
let ``SqlReference: マージ結合（主キー同士・LEFT・複合キー）`` () =
    withSession "joinmerge" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE m1 (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE m2 (id INTEGER PRIMARY KEY, w INTEGER)"
        let db3 = exec db2 "INSERT INTO m1 VALUES (1,10),(2,20),(4,40)"
        let db4 = exec db3 "INSERT INTO m2 VALUES (2,200),(3,300),(4,400)"

        // 両方が主キーidの走査 → マージ結合
        let _, inner =
            ok (execSql db4 "SELECT m1.id, m1.v, m2.w FROM m1 JOIN m2 ON m1.id = m2.id ORDER BY m1.id")

        Assert.Equal<int>(2, inner.Rows.Length)
        Assert.Equal<int64>(2L, asInt inner.Rows.[0].[0])
        Assert.Equal<int64>(200L, asInt inner.Rows.[0].[2])
        Assert.Equal<int64>(4L, asInt inner.Rows.[1].[0])
        Assert.Equal<int64>(400L, asInt inner.Rows.[1].[2])

        // LEFT: 一致しない1は右側NULL
        let _, left =
            ok (execSql db4 "SELECT m1.id, m2.w FROM m1 LEFT JOIN m2 ON m1.id = m2.id ORDER BY m1.id")

        Assert.Equal<int>(3, left.Rows.Length)
        Assert.True(SqlValue.isNull left.Rows.[0].[1])
        Assert.Equal<int64>(200L, asInt left.Rows.[1].[1])
        Assert.Equal<int64>(400L, asInt left.Rows.[2].[1])

        // ONの残り条件で一致が消えた左行もNULL拡張する
        let _, leftResidual =
            ok (execSql db4 "SELECT m1.id, m2.w FROM m1 LEFT JOIN m2 ON m1.id = m2.id AND m2.w > 250 ORDER BY m1.id")

        Assert.Equal<int>(3, leftResidual.Rows.Length)
        Assert.True(SqlValue.isNull leftResidual.Rows.[0].[1])
        Assert.True(SqlValue.isNull leftResidual.Rows.[1].[1])
        Assert.Equal<int64>(400L, asInt leftResidual.Rows.[2].[1])

        // 複合主キー: ONの順が逆でも主キー順に並べ替えてマージ結合にする
        let c1 =
            exec db4 "CREATE TABLE c1 (a INTEGER, b INTEGER, v INTEGER, PRIMARY KEY (a, b))"

        let c2 =
            exec c1 "CREATE TABLE c2 (a INTEGER, b INTEGER, w INTEGER, PRIMARY KEY (a, b))"

        let c3 = exec c2 "INSERT INTO c1 VALUES (1,1,10),(1,2,20),(2,1,30)"
        let c4 = exec c3 "INSERT INTO c2 VALUES (1,2,200),(2,1,300),(2,2,400)"

        let _, composite =
            ok (
                execSql
                    c4
                    "SELECT c1.a, c1.b, c1.v, c2.w FROM c1 JOIN c2 ON c1.b = c2.b AND c1.a = c2.a ORDER BY c1.a, c1.b"
            )

        Assert.Equal<int>(2, composite.Rows.Length)
        Assert.Equal<int64>(1L, asInt composite.Rows.[0].[0])
        Assert.Equal<int64>(2L, asInt composite.Rows.[0].[1])
        Assert.Equal<int64>(200L, asInt composite.Rows.[0].[3])
        Assert.Equal<int64>(2L, asInt composite.Rows.[1].[0])
        Assert.Equal<int64>(1L, asInt composite.Rows.[1].[1])
        Assert.Equal<int64>(300L, asInt composite.Rows.[1].[3])

        // 重複キー: 両方のkに索引があり、範囲条件でk順の索引走査 → マージ結合
        let d1 = exec c4 "CREATE TABLE d1 (id INTEGER PRIMARY KEY, k INTEGER)"
        let d2 = exec d1 "CREATE TABLE d2 (id INTEGER PRIMARY KEY, k INTEGER)"
        let d3 = exec d2 "CREATE INDEX ix_d1_k ON d1 (k)"
        let d4 = exec d3 "CREATE INDEX ix_d2_k ON d2 (k)"
        let d5 = exec d4 "INSERT INTO d1 VALUES (1,10),(2,20),(3,20)"
        let d6 = exec d5 "INSERT INTO d2 VALUES (1,20),(2,30)"

        let _, duplicates =
            ok (
                execSql
                    d6
                    "SELECT d1.id, d2.id FROM d1 JOIN d2 ON d1.k = d2.k WHERE d1.k >= 0 AND d2.k >= 0 ORDER BY d1.id, d2.id"
            )

        Assert.Equal<int>(2, duplicates.Rows.Length)
        Assert.Equal<int64>(2L, asInt duplicates.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt duplicates.Rows.[0].[1])
        Assert.Equal<int64>(3L, asInt duplicates.Rows.[1].[0])
        Assert.Equal<int64>(1L, asInt duplicates.Rows.[1].[1]))

[<Fact>]
let ``SqlReference: クロス名の等値結合は行を取りこぼさない`` () =
    // ON x1.id = x2.k AND x1.k = x2.idは、両側の走査順の列名が同じでも
    // 連言の位置の対応は逆。キーを名前で独立に並べ替えると誤った列同士を比較し、
    // 正しい3行が0行になっていた（マージ結合の選択時）。
    withSession "join-merge-crossed" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE x1 (id INTEGER, k INTEGER, v INTEGER, PRIMARY KEY (id, k))"

        let db2 =
            exec db1 "CREATE TABLE x2 (id INTEGER, k INTEGER, w INTEGER, PRIMARY KEY (id, k))"

        let db3 = exec db2 "INSERT INTO x1 VALUES (1,2,10),(2,4,20),(3,6,30)"
        let db4 = exec db3 "INSERT INTO x2 VALUES (2,1,100),(4,2,200),(6,3,300)"

        let _, rows =
            ok (execSql db4 "SELECT COUNT(*) FROM x1 JOIN x2 ON x1.id = x2.k AND x1.k = x2.id")

        Assert.Equal<int64>(3L, asInt rows.Rows.[0].[0])

        // 対応が揃っている場合は0行（取り違えの検出用の対照）。
        let _, none =
            ok (execSql db4 "SELECT COUNT(*) FROM x1 JOIN x2 ON x1.id = x2.id AND x1.k = x2.k")

        Assert.Equal<int64>(0L, asInt none.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: CROSS JOINは直積を返す`` () =
    withSession "cross-join" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (aid INTEGER PRIMARY KEY, av TEXT)"
        let db2 = exec db1 "CREATE TABLE b (bid INTEGER PRIMARY KEY, bv TEXT)"
        let db3 = exec db2 "INSERT INTO a VALUES (1,'A'),(2,'B')"
        let db4 = exec db3 "INSERT INTO b VALUES (10,'X'),(20,'Y'),(30,'Z')"

        // 2行 × 3行 = 6行。
        let _, rows =
            ok (execSql db4 "SELECT a.aid, b.bid FROM a CROSS JOIN b ORDER BY a.aid, b.bid")

        Assert.Equal<int>(6, rows.Rows.Length)

        // CROSS JOINはINNER JOIN ... ON TRUEと同じ。
        let _, same =
            ok (execSql db4 "SELECT a.aid, b.bid FROM a JOIN b ON TRUE ORDER BY a.aid, b.bid")

        Assert.Equal<int64 list>(
            rows.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList,
            same.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList
        )

        // SELECT * はFROM順の列を返す。
        let _, star =
            ok (execSql db4 "SELECT * FROM a CROSS JOIN b WHERE a.aid = 1 ORDER BY b.bid")

        Assert.Equal<string array>([| "aid"; "av"; "bid"; "bv" |], star.Columns)
        Assert.Equal<int>(3, star.Rows.Length)

        // 派生テーブルとも結合できる。
        let _, derived =
            ok (execSql db4 "SELECT d.bid FROM a CROSS JOIN (SELECT bid FROM b WHERE bid > 10) AS d")

        Assert.Equal<int>(4, derived.Rows.Length)

        // LEFT JOINの後に書いたCROSS JOINはLEFTのNULL拡張を崩さない。
        let db5 = exec db4 "CREATE TABLE c (cid INTEGER PRIMARY KEY)"
        let db6 = exec db5 "INSERT INTO c VALUES (1)"

        let _, leftRows =
            ok (
                execSql
                    db6
                    "SELECT a.aid, c.cid FROM a LEFT JOIN c ON a.aid = c.cid CROSS JOIN b ORDER BY a.aid, b.bid"
            )

        // (a1-c1, a2-NULL) の2行 × bの3行 = 6行。
        Assert.Equal<int>(6, leftRows.Rows.Length)
        Assert.Equal<int64>(1L, asInt leftRows.Rows.[0].[1])
        Assert.True(SqlValue.isNull leftRows.Rows.[3].[1]))

[<Fact>]
let ``SqlReference: WHEREの真偽とNOT / CASE WHEN / IS UNKNOWNが一致する`` () =
    // 以前はWHERE 5がTRUEなのにNOT 5もTRUE、CASE WHEN 1はELSE側だった。
    withSession "truth-consistency" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1),(2)"

        let _, whereTrue = ok (execSql db2 "SELECT COUNT(*) FROM t WHERE 5")
        Assert.Equal<int64>(2L, asInt whereTrue.Rows.[0].[0])

        let _, notTrue = ok (execSql db2 "SELECT COUNT(*) FROM t WHERE NOT 5")
        Assert.Equal<int64>(0L, asInt notTrue.Rows.[0].[0])

        let _, case =
            ok (execSql db2 "SELECT CASE WHEN 1 THEN 'a' ELSE 'b' END FROM t LIMIT 1")

        Assert.Equal<string>("a", asText case.Rows.[0].[0])

        let _, unknown = ok (execSql db2 "SELECT COUNT(*) FROM t WHERE 1 IS UNKNOWN")
        Assert.Equal<int64>(0L, asInt unknown.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: SELECT ALLは既定どおり重複を残す`` () =
    withSession "select-all" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,10),(3,20)"

        let _, rows = ok (execSql db2 "SELECT ALL g FROM t ORDER BY g")
        Assert.Equal<int>(3, rows.Rows.Length)

        let _, distinct = ok (execSql db2 "SELECT DISTINCT g FROM t ORDER BY g")
        Assert.Equal<int>(2, distinct.Rows.Length))

[<Fact>]
let ``SqlReference: DISTINCTはDECIMALのスケール違いを同じ値とみなす`` () =
    // 1.0と1.00はSQLでは等しい。SELECT DISTINCTが2行を返していた。
    // COUNT(DISTINCT) / GROUP BY / ハッシュ結合のキーと揃える。
    withSession "distinct-decimal-scale" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, d DECIMAL)"

        let db2 =
            exec
                db1
                "INSERT INTO t VALUES (1, CAST('1.0' AS DECIMAL)), (2, CAST('1.00' AS DECIMAL)), (3, CAST('2.00' AS DECIMAL))"

        let _, rows = ok (execSql db2 "SELECT DISTINCT d FROM t ORDER BY d")
        Assert.Equal<int>(2, rows.Rows.Length)

        match rows.Rows.[0].[0], rows.Rows.[1].[0] with
        | SqlValue.Decimal a, SqlValue.Decimal b ->
            Assert.Equal<decimal>(1M, a)
            Assert.Equal<decimal>(2M, b)
        | other -> failActual "DECIMAL ではありません" other

        let _, counted = ok (execSql db2 "SELECT COUNT(DISTINCT d) FROM t")
        Assert.Equal<int64>(2L, asInt counted.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: DISTINCT集約は退避しても型の違う同じ値を1つに数える`` () =
    // 退避runに元の値だけを書いていたため、Int 1とDECIMAL 1.0を別の値として数えていた。
    withTightMemory "distinct-spill-types" (fun db ->
        let db1 = exec db "CREATE TABLE t (i INTEGER PRIMARY KEY, v INTEGER)"

        let values =
            [ 1..100 ] |> List.map (fun i -> sprintf "(%d, %d)" i i) |> String.concat ","

        let db2, _ = ok (execSql db1 (sprintf "INSERT INTO t VALUES %s, (101, 1)" values))

        let _, rows =
            ok (
                execSql
                    db2
                    "SELECT COUNT(DISTINCT CASE WHEN i = 101 THEN CAST(1 AS DECIMAL) ELSE v END) AS c, SUM(DISTINCT CASE WHEN i = 101 THEN CAST(1 AS DECIMAL) ELSE v END) AS s FROM t"
            )

        Assert.Equal<int64>(100L, asInt rows.Rows.[0].[0])

        match rows.Rows.[0].[1] with
        | SqlValue.Decimal d -> Assert.Equal<decimal>(5050M, d)
        | other -> failwithf "DECIMAL ではありません: %A" other)

[<Fact>]
let ``SqlReference: REALの演算が無限大になる場合はエラー`` () =
    // 黙ってInfinityを返すと、比較段階で初めて型エラーになる。
    withSession "real-overflow" (fun db0 ->
        expectErrorKind ErrorKind.ConstraintViolation "1e308 * 10 は Infinity になる" (execSql db0 "SELECT 1e308 * 10")

        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, x REAL)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 1e308), (2, 1e308)"

        expectErrorKind ErrorKind.ConstraintViolation "SUM(REAL) が Infinity になる" (execSql db2 "SELECT SUM(x) FROM t"))

[<Fact>]
let ``SqlReference: COUNT以外の集約に * は使えない`` () =
    withSession "aggregate-star" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        expectErrorKind ErrorKind.SyntaxError "MIN(*)" (execSql db1 "SELECT MIN(*) FROM t")
        expectErrorKind ErrorKind.SyntaxError "SUM(*)" (execSql db1 "SELECT SUM(*) FROM t")
        expectErrorKind ErrorKind.SyntaxError "COUNT(t.*)" (execSql db1 "SELECT COUNT(t.*) FROM t"))

[<Fact>]
let ``SqlReference: 型の違う列の等値結合はTypeError`` () =
    // ハッシュ結合のキーは宣言型が一致する列だけ（`JoinStrategyKeys.joinKeyPairs`）。
    // 型が違う等値はNestedLoopの比較でTypeErrorになる（無言の0行にしない）。
    withSession "join-type-mismatch" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE ai (i INTEGER PRIMARY KEY)"
        let db2 = exec db1 "CREATE TABLE bt (s TEXT PRIMARY KEY)"
        let db3 = exec db2 "INSERT INTO ai VALUES (1), (2)"
        let db4 = exec db3 "INSERT INTO bt VALUES ('1'), ('2')"

        expectErrorKind
            ErrorKind.TypeError
            "INTEGER と TEXT の等値結合"
            (execSql db4 "SELECT COUNT(*) FROM ai JOIN bt ON ai.i = bt.s"))

[<Fact>]
let ``SqlReference: ORDER BYの範囲外の序数はSyntaxError`` () =
    // 以前は `int n` へ先に変換していたため、32bit範囲外で例外が漏れる恐れがあった。
    withSession "order-by-ordinal" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1)"

        expectErrorKind
            ErrorKind.SyntaxError
            "ORDER BY 5000000000"
            (execSql db2 "SELECT id FROM t ORDER BY 5000000000")

        expectErrorKind ErrorKind.SyntaxError "ORDER BY 0" (execSql db2 "SELECT id FROM t ORDER BY 0"))

[<Fact>]
let ``SqlReference: インデックス入れ子ループ（右索引 + 左が小さい）`` () =
    withSession "joinindex" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE depts (id INTEGER PRIMARY KEY, name TEXT)"

        let db2 =
            exec db1 "CREATE TABLE users (id INTEGER PRIMARY KEY, dept_id INTEGER, name TEXT)"

        let db3 = exec db2 "CREATE INDEX ix_users_dept ON users (dept_id)"
        let db4 = exec db3 "INSERT INTO depts VALUES (1,'eng'),(2,'sales'),(3,'empty')"

        let db5 =
            exec db4 "INSERT INTO users VALUES (1,1,'alice'),(2,1,'bob'),(3,2,'carol')"

        // 左は主キー1行、右dept_idに索引 → IndexNestedLoop
        let _, inner =
            ok (
                execSql
                    db5
                    "SELECT depts.name, users.name FROM depts JOIN users ON depts.id = users.dept_id WHERE depts.id = 1 ORDER BY users.id"
            )

        Assert.Equal<int>(2, inner.Rows.Length)
        Assert.Equal<string>("alice", asText inner.Rows.[0].[1])
        Assert.Equal<string>("bob", asText inner.Rows.[1].[1])

        // 一致なしのLEFT JOINは右側NULL
        let _, left =
            ok (
                execSql
                    db5
                    "SELECT depts.name, users.name FROM depts LEFT JOIN users ON depts.id = users.dept_id WHERE depts.id = 3"
            )

        Assert.Equal<int>(1, left.Rows.Length)
        Assert.True(SqlValue.isNull left.Rows.[0].[1])

        // 等値キー以外のON句も索引結合で評価される
        let _, residual =
            ok (
                execSql
                    db5
                    "SELECT users.name FROM depts JOIN users ON depts.id = users.dept_id AND users.name = 'bob' WHERE depts.id = 1"
            )

        Assert.Equal<int>(1, residual.Rows.Length)
        Assert.Equal<string>("bob", asText residual.Rows.[0].[0])

        // 右のWHEREはFilterとしてpushdownされていても、索引結合のresidualとして評価される
        let _, local =
            ok (
                execSql
                    db5
                    "SELECT users.name FROM depts JOIN users ON depts.id = users.dept_id WHERE depts.id = 1 AND users.name <> 'alice' ORDER BY users.id"
            )

        Assert.Equal<int>(1, local.Rows.Length)
        Assert.Equal<string>("bob", asText local.Rows.[0].[0])

        // 右の等値条件が主キーそのものでも索引入れ子ループで引ける
        let _, byPk =
            ok (execSql db5 "SELECT users.name FROM depts JOIN users ON depts.id = users.id WHERE depts.id = 1")

        Assert.Equal<int>(1, byPk.Rows.Length)
        Assert.Equal<string>("alice", asText byPk.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: インデックス入れ子ループは右の吸収済み述語を落とさない`` () =
    withSession "joinindex-absorbed" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE p (id INTEGER PRIMARY KEY, name TEXT)"

        let db2 =
            exec db1 "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER, k INTEGER, v TEXT)"

        let db3 = exec db2 "CREATE INDEX ix_c_pid ON c (pid)"
        let db4 = exec db3 "CREATE INDEX ix_c_k ON c (k)"
        let db5 = exec db4 "INSERT INTO p VALUES (1,'p1'),(2,'p2')"
        let db6 = exec db5 "INSERT INTO c VALUES (1,1,10,'c1'),(2,1,20,'c2'),(3,2,99,'c3')"

        let planText (sql: string) =
            let _, plan = ok (execSql db6 ("EXPLAIN " + sql))

            plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        // 右の主キー等値はINLのlookupに吸収されず、residualとして評価される必要がある。
        let _, byPk =
            ok (execSql db6 "SELECT c.id FROM p JOIN c ON p.id = c.pid WHERE p.id = 1 AND c.id = 3")

        Assert.Empty byPk.Rows

        Assert.Contains(
            "IndexNestedLoop",
            planText "SELECT c.id FROM p JOIN c ON p.id = c.pid WHERE p.id = 1 AND c.id = 3"
        )

        // 右の索引等値も同様。
        let _, byIndex =
            ok (execSql db6 "SELECT c.id FROM p JOIN c ON p.id = c.pid WHERE p.id = 1 AND c.k = 99")

        Assert.Empty byIndex.Rows

        Assert.Contains(
            "IndexNestedLoop",
            planText "SELECT c.id FROM p JOIN c ON p.id = c.pid WHERE p.id = 1 AND c.k = 99"
        )

        // 一致する側は1行。
        let _, matched =
            ok (execSql db6 "SELECT c.id, c.k FROM p JOIN c ON p.id = c.pid WHERE p.id = 1 AND c.k = 20")

        Assert.Equal<int>(1, matched.Rows.Length)
        Assert.Equal<int64>(2L, asInt matched.Rows.[0].[0])
        Assert.Equal<int64>(20L, asInt matched.Rows.[0].[1])

        // 範囲述語はFilterに残るため、右がRangeScanでもINLのresidualで評価できる。
        let _, rightRange =
            ok (execSql db6 "SELECT c.id FROM p JOIN c ON p.id = c.pid WHERE p.id = 1 AND c.id > 1")

        Assert.Equal<int>(1, rightRange.Rows.Length)
        Assert.Equal<int64>(2L, asInt rightRange.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 左が小さいハッシュ結合は左をbuildする`` () =
    withSession "join-hash-build-left" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE s (id INTEGER PRIMARY KEY, k INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_s_k ON s (k)"
        let db3 = exec db2 "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db4 = exec db3 "INSERT INTO s VALUES (1,10),(2,20)"
        let db5 = exec db4 "INSERT INTO b VALUES (1,10),(2,20)"

        let sql = "SELECT s.id, b.id FROM s JOIN b ON s.k = b.k WHERE s.k = 10"
        let _, rows = ok (execSql db5 sql)
        Assert.Equal<int>(1, rows.Rows.Length)
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[1])

        let _, plan = ok (execSql db5 ("EXPLAIN " + sql))

        let text = plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        Assert.Contains("HashJoin(left)", text))

[<Fact>]
let ``SqlReference: JOINの並べ替え後もSELECT * はFROM順の列を返す`` () =
    withSession "join-star-order" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (aid INTEGER PRIMARY KEY, av TEXT)"
        let db2 = exec db1 "CREATE TABLE b (bid INTEGER PRIMARY KEY, bv TEXT)"
        let db3 = exec db2 "CREATE TABLE c (cid INTEGER PRIMARY KEY, cv TEXT)"
        let db4 = exec db3 "INSERT INTO a VALUES (1,'A')"
        let db5 = exec db4 "INSERT INTO b VALUES (1,'B')"
        let db6 = exec db5 "INSERT INTO c VALUES (1,'C')"

        // WHERE c.cid = 1でcが先に結合され、物理レイアウトはa, c, bになる。
        let _, star =
            ok (execSql db6 "SELECT * FROM a JOIN b ON a.aid = b.bid JOIN c ON a.aid = c.cid WHERE c.cid = 1")

        Assert.Equal<string array>([| "aid"; "av"; "bid"; "bv"; "cid"; "cv" |], star.Columns)
        Assert.Equal<int>(1, star.Rows.Length)
        Assert.Equal<int64>(1L, asInt star.Rows.[0].[0])
        Assert.Equal<string>("A", asText star.Rows.[0].[1])
        Assert.Equal<int64>(1L, asInt star.Rows.[0].[2])
        Assert.Equal<string>("B", asText star.Rows.[0].[3])
        Assert.Equal<int64>(1L, asInt star.Rows.[0].[4])
        Assert.Equal<string>("C", asText star.Rows.[0].[5])

        // 派生テーブルの `SELECT *` でも列名と値が一致する。
        let _, derived =
            ok (
                execSql
                    db6
                    "SELECT d.bv, d.cv FROM (SELECT * FROM a JOIN b ON a.aid = b.bid JOIN c ON a.aid = c.cid WHERE c.cid = 1) AS d"
            )

        Assert.Equal<int>(1, derived.Rows.Length)
        Assert.Equal<string>("B", asText derived.Rows.[0].[0])
        Assert.Equal<string>("C", asText derived.Rows.[0].[1])

        // INSERT ... SELECT * もFROM順で書き込む。
        let db7 =
            exec db6 "CREATE TABLE t2 (k INTEGER PRIMARY KEY, x TEXT, y TEXT, z TEXT, w TEXT, u TEXT, v TEXT)"

        let db8 =
            exec
                db7
                "INSERT INTO t2 (k, x, y, z, w, u, v) SELECT 1, * FROM a JOIN b ON a.aid = b.bid JOIN c ON a.aid = c.cid WHERE c.cid = 1"

        let _, inserted = ok (execSql db8 "SELECT x, y, z, w, u, v FROM t2")
        Assert.Equal<int>(1, inserted.Rows.Length)
        Assert.Equal<string>("1", asText inserted.Rows.[0].[0])
        Assert.Equal<string>("A", asText inserted.Rows.[0].[1])
        Assert.Equal<string>("1", asText inserted.Rows.[0].[2])
        Assert.Equal<string>("B", asText inserted.Rows.[0].[3])
        Assert.Equal<string>("1", asText inserted.Rows.[0].[4])
        Assert.Equal<string>("C", asText inserted.Rows.[0].[5]))

[<Fact>]
let ``SqlReference: JOINの非修飾で曖昧な列はNameError`` () =
    // 非修飾idはpとqの両方にある。各テーブルへpushdownすると
    // それぞれid = 1で絞ってしまい、曖昧エラーにならず意味が変わる。
    withSession "joinambig" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20)"

        expectErrorKind
            ErrorKind.NameError
            "JOIN の曖昧な非修飾列がエラーになりません"
            (execSql db2 "SELECT p.id FROM t AS p JOIN t AS q ON p.id = q.id WHERE id = 1"))

[<Fact>]
let ``SqlReference: テーブル名の重複はエラー（エイリアスが必要）`` () =
    // 識別名が重複するとexecが名前でスキーマを引けず（両方が消える）、
    // エラーではなく静かな誤答になるので、名前解決の段階で止める。
    withSession "dupjoin" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10)"

        expectErrorKind
            ErrorKind.NameError
            "重複したテーブル名がエラーになりません"
            (execSql db2 "SELECT t.id FROM t JOIN t ON t.id = t.id"))

[<Fact>]
let ``SqlReference: JOINのWHEREは右テーブルと横断述語に効く`` () =
    withSession "sel11" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT, age INTEGER)"

        let db2, _ =
            execRes db1 "INSERT INTO people VALUES (1,'alice',30),(2,'bob',25),(3,'carol',40)"

        let db3 =
            exec db2 "CREATE TABLE orders (oid INTEGER PRIMARY KEY, person_id INTEGER, amount INTEGER)"

        let db4, _ = execRes db3 "INSERT INTO orders VALUES (1,1,100),(2,1,200),(3,2,50)"

        // 右テーブルだけを参照するWHERE（pushdownがrTreeに残っていること）
        let _, rightOnly =
            ok (
                execSql
                    db4
                    "SELECT people.id FROM people JOIN orders ON people.id = orders.person_id WHERE orders.amount = 100"
            )

        Assert.Equal<int>(1, rightOnly.Rows.Length)
        Assert.Equal<int64>(1L, asInt rightOnly.Rows.[0].[0])

        // 非修飾でも一意に決まる列（amountはordersだけ）はpushdownできる
        let _, unqualifiedUnique =
            ok (
                execSql
                    db4
                    "SELECT people.id FROM people JOIN orders ON people.id = orders.person_id WHERE amount = 100"
            )

        Assert.Equal<int>(1, unqualifiedUnique.Rows.Length)
        Assert.Equal<int64>(1L, asInt unqualifiedUnique.Rows.[0].[0])

        // 2テーブルにまたがるWHERE（ONに無い述語がJOIN上で評価される）
        let _, cross =
            ok (
                execSql
                    db4
                    "SELECT people.id FROM people JOIN orders ON people.id = orders.person_id WHERE people.age * 4 < orders.amount"
            )

        Assert.Equal<int>(1, cross.Rows.Length)
        Assert.Equal<int64>(1L, asInt cross.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: LEFT JOINのWHEREはnull供給側に効く`` () =
    withSession "sel12" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT, age INTEGER)"

        let db2, _ =
            execRes db1 "INSERT INTO people VALUES (1,'alice',30),(2,'bob',25),(3,'carol',40)"

        let db3 =
            exec db2 "CREATE TABLE orders (oid INTEGER PRIMARY KEY, person_id INTEGER, amount INTEGER)"

        let db4, _ = execRes db3 "INSERT INTO orders VALUES (1,1,100),(2,1,200),(3,2,50)"

        // 右へのpushdownを入れると全3行がNULL拡張されて4行になる
        let _, isNullRows =
            ok (
                execSql
                    db4
                    "SELECT people.id FROM people LEFT JOIN orders ON people.id = orders.person_id WHERE orders.amount IS NULL"
            )

        Assert.Equal<int>(1, isNullRows.Rows.Length)
        Assert.Equal<int64>(3L, asInt isNullRows.Rows.[0].[0])

        // 右へのpushdownを入れるとcarolまで残って3行になる
        let _, matched =
            ok (
                execSql
                    db4
                    "SELECT people.id FROM people LEFT JOIN orders ON people.id = orders.person_id WHERE orders.amount = 100"
            )

        Assert.Equal<int>(1, matched.Rows.Length)
        Assert.Equal<int64>(1L, asInt matched.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: セミコロンなしの複数文はエラー`` () =
    withSession "p0-separator" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"

        expectError "セミコロンなしの複数文が OK になっています" (execSql db1 "SELECT id FROM t SELECT id FROM t"))

[<Fact>]
let ``SqlReference: UNIONは重複を除いて連結する`` () =
    withSession "union" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, v TEXT)"
        let db3 = exec db2 "INSERT INTO a VALUES (1, 'x'), (2, 'y')"
        let db4 = exec db3 "INSERT INTO b VALUES (2, 'y'), (3, 'z')"

        let _, res =
            ok (execSql db4 "SELECT id, v FROM a UNION SELECT id, v FROM b ORDER BY id")

        // 列名は先頭のSELECTのもの。重複する (2, 'y') は1行になる。
        Assert.Equal<string array>([| "id"; "v" |], res.Columns)
        Assert.Equal<int64 list>([ 1L; 2L; 3L ], res.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList)

        // 重複の判定はDISTINCTと同じ（INTEGERの1とDECIMALの1.0は同じ行）
        let _, mixed = ok (execSql db4 "SELECT 1 UNION SELECT 1.0")
        Assert.Equal<int>(1, mixed.Rows.Length)

        // LIMITは重複除去の後の結果全体に掛かる
        let _, limited = ok (execSql db4 "SELECT id FROM a UNION SELECT id FROM b LIMIT 2")
        Assert.Equal<int>(2, limited.Rows.Length))

[<Fact>]
let ``SqlReference: INTERSECTとEXCEPTは共通部分と差を重複なしで返す`` () =
    withSession "intersect-except" (fun db0 ->
        // vは一意でない（主キーはid）。左の重複をまとめることを確かめる。
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, v INTEGER)"
        let db3 = exec db2 "INSERT INTO a VALUES (1, 1), (2, 2), (3, 2), (4, 3)"
        let db4 = exec db3 "INSERT INTO b VALUES (1, 2), (2, 3), (3, 4)"

        let _, inter =
            ok (execSql db4 "SELECT v FROM a INTERSECT SELECT v FROM b ORDER BY v")

        Assert.Equal<int64 list>([ 2L; 3L ], inter.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList)

        let _, diff = ok (execSql db4 "SELECT v FROM a EXCEPT SELECT v FROM b ORDER BY v")
        Assert.Equal<int64 list>([ 1L ], diff.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList)

        // 左の重複もまとめる（1,2,2,3 − 2,3 = {1}）
        let _, selfDiff = ok (execSql db4 "SELECT v FROM a EXCEPT SELECT v FROM a")
        Assert.Empty selfDiff.Rows)

[<Fact>]
let ``SqlReference: INTERSECTはUNION / EXCEPTより強く結合する`` () =
    withSession "setop-precedence" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY)"
        let db4 = exec db3 "INSERT INTO a VALUES (1), (2)"
        let db5 = exec db4 "INSERT INTO b VALUES (2), (3)"
        let db6 = exec db5 "INSERT INTO c VALUES (2), (4)"

        // a UNION (b INTERSECT c) = {1,2} ∪ {2} = {1,2}。
        // 左から順に評価すると (a UNION b) INTERSECT c = {2} になり区別できる。
        let _, unionRes =
            ok (execSql db6 "SELECT id FROM a UNION SELECT id FROM b INTERSECT SELECT id FROM c ORDER BY id")

        Assert.Equal<int64 list>([ 1L; 2L ], unionRes.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList)

        // a EXCEPT (b INTERSECT c) = {1,2} − {2} = {1}。
        // 左から順に評価すると (a EXCEPT b) INTERSECT c = {} になり区別できる。
        let _, exceptRes =
            ok (execSql db6 "SELECT id FROM a EXCEPT SELECT id FROM b INTERSECT SELECT id FROM c ORDER BY id")

        Assert.Equal<int64 list>([ 1L ], exceptRes.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList))

[<Fact>]
let ``SqlReference: 集合演算ではNULLどうしを同じ行として扱う`` () =
    withSession "setop-null" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, v TEXT)"
        let db3 = exec db2 "INSERT INTO a VALUES (1, NULL), (2, 'x')"
        let db4 = exec db3 "INSERT INTO b VALUES (1, NULL)"

        let _, unionRows =
            ok (execSql db4 "SELECT id, v FROM a UNION SELECT id, v FROM b ORDER BY id")

        Assert.Equal<int64 list>([ 1L; 2L ], unionRows.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList)

        let _, interRows =
            ok (execSql db4 "SELECT id, v FROM a INTERSECT SELECT id, v FROM b")

        Assert.Equal<int>(1, interRows.Rows.Length)
        Assert.Equal<int64>(1L, asInt interRows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 集合演算の列数が違うとエラー`` () =
    withSession "setop-cols" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY)"
        let db3 = exec db2 "INSERT INTO a VALUES (1, 'x')"
        let db4 = exec db3 "INSERT INTO b VALUES (1)"
        expectMessage "UNIONの列数が一致しません" "SELECT id, v FROM a UNION SELECT id FROM b" db4
        expectMessage "INTERSECTの列数が一致しません" "SELECT id, v FROM a INTERSECT SELECT id FROM b" db4
        expectMessage "EXCEPTの列数が一致しません" "SELECT id, v FROM a EXCEPT SELECT id FROM b" db4)

[<Fact>]
let ``SqlReference: UNIONは派生テーブルとINSERT ... SELECTでも使える`` () =
    withSession "union-ctx" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY)"
        let db4 = exec db3 "INSERT INTO a VALUES (1), (2)"
        let db5 = exec db4 "INSERT INTO b VALUES (2), (3)"

        let _, derived =
            ok (execSql db5 "SELECT COUNT(*) FROM (SELECT id FROM a UNION SELECT id FROM b) AS u")

        Assert.Equal<int64>(3L, asInt derived.Rows.[0].[0])

        let db6 = exec db5 "INSERT INTO c SELECT id FROM a UNION SELECT id FROM b"
        let _, count = ok (execSql db6 "SELECT COUNT(*) FROM c")
        Assert.Equal<int64>(3L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: UNION ALLは両方の行を連結する`` () =
    withSession "union-all" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, v TEXT)"
        let db3 = exec db2 "INSERT INTO a VALUES (1, 'x'), (2, 'y')"
        let db4 = exec db3 "INSERT INTO b VALUES (2, 'y'), (3, 'z')"

        let _, res =
            ok (execSql db4 "SELECT id, v FROM a UNION ALL SELECT id, v FROM b ORDER BY id")

        // 列名は先頭のSELECTのもの。UNION ALLは重複を除かない（(2, 'y') が2行）。
        Assert.Equal<string array>([| "id"; "v" |], res.Columns)
        Assert.Equal<int>(4, res.Rows.Length)
        Assert.Equal<int64 list>([ 1L; 2L; 2L; 3L ], res.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList)

        // ORDER BY / LIMIT / OFFSETは連結後の結果全体に掛かる
        let _, limited =
            ok (execSql db4 "SELECT id FROM a UNION ALL SELECT id FROM b ORDER BY id DESC LIMIT 2 OFFSET 1")

        Assert.Equal<int64 list>([ 2L; 2L ], limited.Rows |> Array.map (fun r -> asInt r.[0]) |> Array.toList))

[<Fact>]
let ``SqlReference: UNION ALLの列数が違うとエラー`` () =
    withSession "union-all-cols" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY)"
        let db3 = exec db2 "INSERT INTO a VALUES (1, 'x')"
        let db4 = exec db3 "INSERT INTO b VALUES (1)"
        expectMessage "UNION ALLの列数が一致しません" "SELECT id, v FROM a UNION ALL SELECT id FROM b" db4)

[<Fact>]
let ``SqlReference: UNION ALLは派生テーブルとINSERT ... SELECTでも使える`` () =
    withSession "union-all-ctx" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY)"
        let db4 = exec db3 "INSERT INTO a VALUES (1), (2)"
        let db5 = exec db4 "INSERT INTO b VALUES (3)"

        let _, derived =
            ok (execSql db5 "SELECT COUNT(*) FROM (SELECT id FROM a UNION ALL SELECT id FROM b) AS u")

        Assert.Equal<int64>(3L, asInt derived.Rows.[0].[0])

        let db6 = exec db5 "INSERT INTO c SELECT id FROM a UNION ALL SELECT id FROM b"
        let _, count = ok (execSql db6 "SELECT COUNT(*) FROM c")
        Assert.Equal<int64>(3L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: EXPLAINに集合演算のノードが出る`` () =
    withSession "setop-explain" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO a VALUES (1)"

        let planLines (sql: string) =
            let _, plan = ok (execSql db2 sql)
            plan.Rows |> Array.map (fun r -> asText r.[0])

        let hasNode (node: string) (sql: string) =
            planLines sql |> Array.exists (fun line -> line.Trim() = node)

        Assert.True(hasNode "UnionAll" "EXPLAIN SELECT id FROM a UNION ALL SELECT id FROM a")
        Assert.True(hasNode "Union" "EXPLAIN SELECT id FROM a UNION SELECT id FROM a")
        Assert.True(hasNode "Intersect" "EXPLAIN SELECT id FROM a INTERSECT SELECT id FROM a")
        Assert.True(hasNode "Except" "EXPLAIN SELECT id FROM a EXCEPT SELECT id FROM a"))

[<Fact>]
let ``SqlReference: 集合演算は枝ごとの異なり行数で重複除去を見積る`` () =
    withSession "setop-estimate" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, v INTEGER)"

        let db2 =
            exec db1 "INSERT INTO a VALUES (1,1),(2,2),(3,3),(4,4),(5,1),(6,2),(7,1),(8,2)"

        let db3 = exec db2 "ANALYZE a"

        let planLines (sql: string) =
            let _, plan = ok (execSql db3 ("EXPLAIN " + sql))
            plan.Rows |> Array.map (fun r -> asText r.[0])

        let nodeLine (node: string) (sql: string) =
            planLines sql |> Array.find (fun line -> line.TrimStart().StartsWith node)

        // 8行ずつでも、枝ごとの異なり行数（v=4, id=8）の合計12が上限（合計16ではない）。
        Assert.Contains("rows=12", nodeLine "Union " "SELECT v FROM a UNION SELECT id FROM a")
        // 左の異なり4行 - 右の異なり1行 = 3。
        Assert.Contains("rows=3", nodeLine "Except" "SELECT v FROM a EXCEPT SELECT id FROM a WHERE id = 1")
        // min(4, 8) = 4。
        Assert.Contains("rows=4", nodeLine "Intersect" "SELECT v FROM a INTERSECT SELECT id FROM a")

        // 実行結果は従来どおり。
        let _, unionRows =
            ok (execSql db3 "SELECT COUNT(*) FROM (SELECT v FROM a UNION SELECT id FROM a) t")

        Assert.Equal<int64>(8L, asInt unionRows.Rows.[0].[0])

        let _, exceptRows =
            ok (execSql db3 "SELECT COUNT(*) FROM (SELECT v FROM a EXCEPT SELECT id FROM a WHERE id = 1) t")

        Assert.Equal<int64>(3L, asInt exceptRows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: RIGHT JOINはエラーになりINNER JOINとして実行されない`` () =
    withSession "p0-right-join" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "CREATE TABLE u (id INTEGER PRIMARY KEY, w TEXT)"
        let db3 = exec db2 "INSERT INTO t VALUES (1)"
        let db4 = exec db3 "INSERT INTO u VALUES (1, 'x'), (2, 'y')"

        expectError "RIGHT JOIN がエラーになっていません" (execSql db4 "SELECT u.id FROM t RIGHT JOIN u ON u.id = 1"))

// ---------------------------------------------------------------------------
// エラー
// ---------------------------------------------------------------------------

[<Fact>]
let ``SqlReference: 存在しないテーブルのSELECTはエラー`` () =
    withSession "err1" (fun db -> expectError "存在しないテーブルの SELECT が OK になっています" (execSql db "SELECT * FROM nothing"))

[<Fact>]
let ``SqlReference: 存在しない列のWHEREはエラー`` () =
    seeded "err2" (fun db ->
        expectError "存在しない列の WHERE が OK になっています" (execSql db "SELECT id FROM people WHERE nope = 1"))

[<Fact>]
let ``SqlReference: 構文エラーはエラー（例外ではない）`` () =
    withSession "err3" (fun db -> expectError "構文エラーが OK になっています" (execSql db "SELEC 1"))

[<Fact>]
let ``SqlReference: NOT NULL制約違反はエラー`` () =
    withSession "err4" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER NOT NULL)"

        expectError "NOT NULL 違反が OK になっています" (execSql db1 "INSERT INTO t (id) VALUES (1)"))

[<Fact>]
let ``SqlReference: QueryResultの表示が使える`` () =
    seeded "disp1" (fun db ->
        let _db15, res = ok (execSql db "SELECT id FROM people ORDER BY id LIMIT 1")
        let lines = res.ToDisplayLines()

        Assert.True(lines |> List.exists (fun l -> l.Contains "id"))
        Assert.True(lines |> List.exists (fun l -> l.Contains "1")))

[<Fact>]
let ``SqlReference: CASE WHENが評価できる`` () =
    seeded "reg-case" (fun db ->
        let _, res =
            ok (execSql db "SELECT name FROM people WHERE (CASE WHEN age > 26 THEN 1 ELSE 0 END) = 1 ORDER BY name")

        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<string>("alice", asText res.Rows.[0].[0])
        Assert.Equal<string>("carol", asText res.Rows.[1].[0]))

[<Fact>]
let ``SqlReference: CASE WHENが射影に書ける`` () =
    seeded "reg-case2" (fun db ->
        let _, res =
            ok (
                execSql
                    db
                    "SELECT name AS n, CASE WHEN age > 26 THEN 'old' ELSE 'young' END AS band FROM people ORDER BY id"
            )

        Assert.Equal<string array>([| "n"; "band" |], res.Columns)
        Assert.Equal<string>("old", asText res.Rows.[0].[1])
        Assert.Equal<string>("young", asText res.Rows.[1].[1]))

[<Fact>]
let ``SqlReference: LIMITはOFFSETを適用してから取る`` () =
    seeded "reg-limit" (fun db ->
        let _, res = ok (execSql db "SELECT id FROM people ORDER BY id LIMIT 2 OFFSET 1")
        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(2L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(3L, asInt res.Rows.[1].[0])

        // DESCでも同じこと。
        let _, desc =
            ok (execSql db "SELECT id FROM people ORDER BY id DESC LIMIT 2 OFFSET 1")

        Assert.Equal<int>(2, desc.Rows.Length)
        Assert.Equal<int64>(2L, asInt desc.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt desc.Rows.[1].[0]))

[<Fact>]
let ``SqlReference: 索引の等価検索は一致する行をすべて返す`` () =
    withSession "reg-index" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"

        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1,10),(2,20),(3,20),(4,30)")

        let db3 = exec db2 "CREATE INDEX ix_g ON t (g)"
        let _, res = ok (execSql db3 "SELECT id FROM t WHERE g = 20 ORDER BY id")

        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(2L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(3L, asInt res.Rows.[1].[0]))

[<Fact>]
let ``SqlReference: 被覆列の残り述語はfetchの前後に同じ結果を返す`` () =
    // 複合索引 (a, b) のa=1とb>10は被覆列、cは被覆外。
    // 被覆列だけを見るconjunctを主キーfetchの前に評価しても結果は変わらない。
    withSession "prefilter-covered" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b INTEGER, c TEXT)"

        let db2 = exec db1 "CREATE INDEX ix_ab ON t (a, b)"

        let db3 =
            exec db2 "INSERT INTO t VALUES (1,1,5,'x'),(2,1,15,'x'),(3,1,20,'y'),(4,2,15,'x')"

        let _, rows = ok (execSql db3 "SELECT c FROM t WHERE a = 1 AND b > 10 AND c = 'x'")
        Assert.Equal<string array>([| "x" |], rows.Rows |> Array.map (fun r -> asText r.[0]))

        // DMLの候補走査でも同じ述語を評価する（WHEREは再評価される）。
        let db4, upd =
            ok (execSql db3 "UPDATE t SET c = 'z' WHERE a = 1 AND b > 10 AND c = 'x'")

        Assert.Equal<int>(1, upd.RowsAffected)

        let _, after = ok (execSql db4 "SELECT id, c FROM t ORDER BY id")
        Assert.Equal<int64 list>([ 1L; 2L; 3L; 4L ], after.Rows |> Array.toList |> List.map (fun r -> asInt r.[0]))
        Assert.Equal<string array>([| "x"; "z"; "y"; "x" |], after.Rows |> Array.map (fun r -> asText r.[1])))

[<Fact>]
let ``SqlReference: 索引列を更新すると索引も追従する`` () =
    withSession "reg-index-upd" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1,10),(2,20)")
        let db3 = exec db2 "CREATE INDEX ix_g ON t (g)"
        // 索引キーが変わる更新（古いキーの削除 + 新しいキーの追加）
        let db4, upd = ok (execSql db3 "UPDATE t SET g = 99 WHERE id = 1")
        Assert.Equal<int>(1, upd.RowsAffected)

        let _, hit = ok (execSql db4 "SELECT id FROM t WHERE g = 99")
        Assert.Equal<int>(1, hit.Rows.Length)
        Assert.Equal<int64>(1L, asInt hit.Rows.[0].[0])

        // 古い索引エントリからは復活しない
        let _, miss = ok (execSql db4 "SELECT id FROM t WHERE g = 10")
        Assert.Equal<int>(0, miss.Rows.Length))

[<Fact>]
let ``SqlReference: 負数の主キー等値検索`` () =
    withSession "reg-negpk" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (-5, 50), (5, 50)")
        // 主キー検索（Unary NegのリテラルからPkLookupが選ばれる）
        let _, res = ok (execSql db2 "SELECT id, v FROM t WHERE id = -5")

        Assert.Equal<int>(1, res.Rows.Length)
        Assert.Equal<int64>(-5L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(50L, asInt res.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: Unicodeテーブル名でも再オープン後に読める`` () =
    withDir "unicode-reopen" (fun dir ->
        let db0 = openDb dir
        let db1 = exec db0 "CREATE TABLE 住所 (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO 住所 VALUES (1, '東京')"
        ok (db2.Close())

        let db3 = openDb dir
        let result = query db3 "SELECT * FROM 住所"
        Assert.Equal<int>(1, result.Rows.Length)
        Assert.Equal<string>("東京", asText result.Rows.[0].[1])
        ok (db3.Close()))

[<Fact>]
let ``SqlReference: CREATE INDEX IF NOT EXISTSは既存なら成功する`` () =
    withSession "p1-index-if" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"
        let db3 = exec db2 "CREATE INDEX IF NOT EXISTS ix_v ON t (v)"

        expectError "IF NOT EXISTS なしの重複はエラー" (execSql db3 "CREATE INDEX ix_v ON t (v)")

        let db4 = exec db3 "INSERT INTO t VALUES (1, 10), (2, 20)"
        let _, found = ok (execSql db4 "SELECT id FROM t WHERE v = 20")
        Assert.Equal<int>(1, found.Rows.Length))

[<Fact>]
let ``SqlReference: LEFT OUTER JOINのOUTER綴り`` () =
    withSession "p1-left-outer" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "CREATE TABLE u (id INTEGER PRIMARY KEY, w TEXT)"
        let db3 = exec db2 "INSERT INTO t VALUES (1), (2)"
        let db4 = exec db3 "INSERT INTO u VALUES (1, 'x')"

        let _, rows =
            ok (execSql db4 "SELECT t.id, u.w FROM t LEFT OUTER JOIN u ON t.id = u.id ORDER BY t.id")

        Assert.Equal<int>(2, rows.Rows.Length)
        Assert.Equal<string>("x", asText rows.Rows.[0].[1])
        Assert.True(SqlValue.isNull rows.Rows.[1].[1]))

[<Fact>]
let ``SqlReference: BEGIN/START/COMMIT WORK/END`` () =
    withSession "p1-txn-spellings" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "BEGIN TRANSACTION"
        let db3 = exec db2 "INSERT INTO t VALUES (1)"
        let db4 = exec db3 "COMMIT WORK"
        let db5 = exec db4 "START TRANSACTION"
        let db6 = exec db5 "INSERT INTO t VALUES (2)"
        let db7 = exec db6 "END"
        let _, count = ok (execSql db7 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(2L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 集約DISTINCTとIS TRUE/FALSE`` () =
    withSession "p1-distinct-truth" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER, b BOOLEAN)"

        let db2 =
            exec db1 "INSERT INTO t VALUES (1, 10, TRUE), (2, 10, FALSE), (3, 20, NULL)"

        let _, agg =
            ok (execSql db2 "SELECT SUM(DISTINCT v), AVG(DISTINCT v), MIN(DISTINCT v), MAX(DISTINCT v) FROM t")

        Assert.Equal(SqlValue.Decimal 30M, agg.Rows.[0].[0])
        Assert.Equal<float>(15.0, asReal agg.Rows.[0].[1])
        Assert.Equal<int64>(10L, asInt agg.Rows.[0].[2])
        Assert.Equal<int64>(20L, asInt agg.Rows.[0].[3])

        let _, isTrue = ok (execSql db2 "SELECT id FROM t WHERE b IS TRUE")
        Assert.Equal<int>(1, isTrue.Rows.Length)

        let _, isFalse = ok (execSql db2 "SELECT id FROM t WHERE b IS FALSE")
        Assert.Equal<int>(1, isFalse.Rows.Length)

        let _, isUnknown = ok (execSql db2 "SELECT id FROM t WHERE b IS UNKNOWN")
        Assert.Equal<int>(1, isUnknown.Rows.Length)

        let _, notUnknown =
            ok (execSql db2 "SELECT id FROM t WHERE b IS NOT UNKNOWN ORDER BY id")

        Assert.Equal<int>(2, notUnknown.Rows.Length)

        let _, notTrue = ok (execSql db2 "SELECT id FROM t WHERE b IS NOT TRUE ORDER BY id")
        Assert.Equal<int>(2, notTrue.Rows.Length))

[<Fact>]
let ``SqlReference: LIKE ESCAPEとCAST`` () =
    withSession "p1-like-cast" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, s TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a%b'), (2, 'axb'), (3, 'a_b')"

        let _, likePct = ok (execSql db2 "SELECT id FROM t WHERE s LIKE 'a!%b' ESCAPE '!'")
        Assert.Equal<int64>(1L, asInt likePct.Rows.[0].[0])

        let _, likeUnderscore =
            ok (execSql db2 "SELECT id FROM t WHERE s LIKE 'a!_b' ESCAPE '!'")

        Assert.Equal<int64>(3L, asInt likeUnderscore.Rows.[0].[0])

        let _, casted =
            ok (execSql db2 "SELECT CAST('42' AS INTEGER), CAST(42 AS TEXT) FROM t LIMIT 1")

        Assert.Equal<int64>(42L, asInt casted.Rows.[0].[0])
        Assert.Equal<string>("42", asText casted.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: 不正なLIKEのパターンは0行でもエラー`` () =
    // 定数パターンのコンパイルエラーは、行を1つも評価しなくても計画時に検出する。
    withSession "like-pattern-empty" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, s TEXT)"
        expectErrorKind ErrorKind.TypeError "末尾 ESCAPE" (execSql db1 "SELECT * FROM t WHERE s LIKE 'a#' ESCAPE '#'")

        expectErrorKind
            ErrorKind.TypeError
            "2 文字の ESCAPE"
            (execSql db1 "SELECT * FROM t WHERE s LIKE 'a#b' ESCAPE '##'")

        // 正しいパターンは0行で成功する。
        let _, empty = ok (execSql db1 "SELECT * FROM t WHERE s LIKE 'a#%' ESCAPE '#'")
        Assert.Equal<int>(0, empty.Rows.Length))

[<Fact>]
let ``SqlReference: COALESCEは非NULLが見つかった後の引数を評価しない`` () =
    // SQL標準のCOALESCEはCASEと等価。到達しない引数のエラーで落ちない。
    withSession "coalesce-lazy" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1)"

        let _, first = ok (execSql db2 "SELECT COALESCE(1, 1 / 0) FROM t")
        Assert.Equal<int64>(1L, asInt first.Rows.[0].[0])

        let _, second = ok (execSql db2 "SELECT COALESCE(NULL, 2, 1 / 0) FROM t")
        Assert.Equal<int64>(2L, asInt second.Rows.[0].[0])

        let _, allNull = ok (execSql db2 "SELECT COALESCE(NULL, NULL) FROM t")
        Assert.Equal<SqlValue>(SqlValue.Null, allNull.Rows.[0].[0])

        // NULLのときは次の引数を評価するので、0除算はエラーになる。
        expectErrorKind
            ErrorKind.ConstraintViolation
            "COALESCE の到達する引数のエラー"
            (execSql db2 "SELECT COALESCE(NULL, 1 / 0) FROM t"))

[<Fact>]
let ``SqlReference: LENGTHはサロゲートペアを1文字として数える`` () =
    withSession "p1-length-surrogate" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, s TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a\U0001F600b')"
        let _, rows = ok (execSql db2 "SELECT LENGTH(s) FROM t")

        Assert.Equal<int64>(3L, asInt rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: LIKEの _ はサロゲートペアを1文字として扱う`` () =
    withSession "p1-like-surrogate" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, s TEXT)"

        let db2 =
            exec db1 "INSERT INTO t VALUES (1, 'a\U0001F600b'), (2, 'a\U0001F600\U0001F600b'), (3, 'a%b')"

        // サロゲートペア1個は `_` 1個に一致し、2個なら一致しない。
        // 'a%b' も「a + 任意の1コードポイント + b」なので1に含まれる。
        let _, one = ok (execSql db2 "SELECT id FROM t WHERE s LIKE 'a_b' ORDER BY id")
        Assert.Equal<int>(2, one.Rows.Length)
        Assert.Equal<int64>(1L, asInt one.Rows.[0].[0])
        Assert.Equal<int64>(3L, asInt one.Rows.[1].[0])

        let _, two = ok (execSql db2 "SELECT id FROM t WHERE s LIKE 'a__b'")
        Assert.Equal<int>(1, two.Rows.Length)
        Assert.Equal<int64>(2L, asInt two.Rows.[0].[0])

        // ESCAPE文字自身も1コードポイント（サロゲートペア可）
        let _, esc =
            ok (execSql db2 "SELECT id FROM t WHERE s LIKE 'a\U0001F600%b' ESCAPE '\U0001F600'")

        Assert.Equal<int>(1, esc.Rows.Length)
        Assert.Equal<int64>(3L, asInt esc.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: INSERT DEFAULT VALUESとDEFAULT`` () =
    withSession "p1-default-values" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY DEFAULT 1, v INTEGER DEFAULT 5, s TEXT)"

        let db2 = exec db1 "INSERT INTO t DEFAULT VALUES"
        let db3 = exec db2 "INSERT INTO t (id, v) VALUES (2, DEFAULT)"
        let _, rows = ok (execSql db3 "SELECT id, v, s FROM t ORDER BY id")

        Assert.Equal<int>(2, rows.Rows.Length)
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[0])
        Assert.Equal<int64>(5L, asInt rows.Rows.[0].[1])
        Assert.True(SqlValue.isNull rows.Rows.[0].[2])
        Assert.Equal<int64>(2L, asInt rows.Rows.[1].[0])
        Assert.Equal<int64>(5L, asInt rows.Rows.[1].[1]))

[<Fact>]
let ``SqlReference: ORDER BYの式と序数`` () =
    withSession "p1-order-expr" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 30), (2, 10), (3, 20)"

        let _, expr = ok (execSql db2 "SELECT id FROM t ORDER BY v + 1")
        Assert.Equal<int64>(2L, asInt expr.Rows.[0].[0])
        Assert.Equal<int64>(3L, asInt expr.Rows.[1].[0])
        Assert.Equal<int64>(1L, asInt expr.Rows.[2].[0])

        let _, ordinal = ok (execSql db2 "SELECT id, v FROM t ORDER BY 2 DESC")
        Assert.Equal<int64>(1L, asInt ordinal.Rows.[0].[0])
        Assert.Equal<int64>(3L, asInt ordinal.Rows.[1].[0])
        Assert.Equal<int64>(2L, asInt ordinal.Rows.[2].[0])

        let _, alias =
            ok (execSql db2 "SELECT id, v AS k FROM t ORDER BY k + 1 DESC LIMIT 1")

        Assert.Equal<int64>(1L, asInt alias.Rows.[0].[0])

        // `SELECT *` の序数は展開後の列位置
        let _, starFirst = ok (execSql db2 "SELECT * FROM t ORDER BY 1 DESC")
        Assert.Equal<int64>(3L, asInt starFirst.Rows.[0].[0])

        let _, starSecond = ok (execSql db2 "SELECT * FROM t ORDER BY 2 ASC")
        Assert.Equal<int64>(2L, asInt starSecond.Rows.[0].[0]))

// ---------------------------------------------------------------------------
// sql-reference.mdの記載を検証（§1 / §2 / §3 / §4 / §5 / §7 / §8 / §9 / §10 /
// §11 / §12 / §13 / §14）
// ---------------------------------------------------------------------------

[<Fact>]
let ``SqlReference: FROMを省略したSELECTは定数1行を返す`` () =
    // §7.1: FROMは省略できる。入力は1行0列で、式だけを評価する。
    withSession "select-no-from" (fun db0 ->
        let _, one = ok (execSql db0 "SELECT 1")
        Assert.Equal<string array>([| "1" |], one.Columns)
        Assert.Equal<int>(1, one.Rows.Length)
        Assert.Equal<int64>(1L, asInt one.Rows.[0].[0])

        // 別名はヘッダに使われる
        let _, expr = ok (execSql db0 "SELECT 1 + 2 AS three, 'x' AS s")
        Assert.Equal<string array>([| "three"; "s" |], expr.Columns)
        Assert.Equal<int64>(3L, asInt expr.Rows.[0].[0])

        match expr.Rows.[0].[1] with
        | SqlValue.Text s -> Assert.Equal("x", s)
        | v -> failActual "TEXT ではありません" v

        // WHEREは1行に対して効く（偽なら0行）
        let _, filtered = ok (execSql db0 "SELECT 1 WHERE 1 = 2")
        Assert.Empty filtered.Rows

        // DISTINCT / LIMITも効く
        let _, distinct = ok (execSql db0 "SELECT DISTINCT 1")
        Assert.Equal<int>(1, distinct.Rows.Length)

        let _, limited = ok (execSql db0 "SELECT 1 LIMIT 0")
        Assert.Empty limited.Rows

        // 集約は1行0列の入力を1行にまとめる
        let _, counted = ok (execSql db0 "SELECT COUNT(*)")
        Assert.Equal<int64>(1L, asInt counted.Rows.[0].[0])

        // サブクエリでもFROMを省略できる
        let _, sub = ok (execSql db0 "SELECT EXISTS (SELECT 1), (SELECT 2)")
        Assert.Equal<int>(1, sub.Rows.Length)

        match sub.Rows.[0].[0], sub.Rows.[0].[1] with
        | SqlValue.Bool b, SqlValue.Int n ->
            Assert.True b
            Assert.Equal(2L, n)
        | a, b -> Assert.Fail(sprintf "想定外の値: %A / %A" a b)

        // 展開する列が無いので * / t.* はエラー
        expectErrorKind ErrorKind.SyntaxError "FROM なしの *" (execSql db0 "SELECT *")
        expectErrorKind ErrorKind.NameError "FROM なしの t.*" (execSql db0 "SELECT t.*")
        expectErrorKind ErrorKind.SyntaxError "FROM なしの JOIN" (execSql db0 "SELECT 1 JOIN t ON 1 = 1"))

[<Fact>]
let ``SqlReference: 数字から始まる識別子は受け付けない`` () =
    // §2: 数字から始められない。`_` 始まりは使える。
    withSession "ident-start" (fun db0 ->
        expectErrorKind ErrorKind.SyntaxError "数字始まりのテーブル名" (execSql db0 "CREATE TABLE 1a (id INTEGER PRIMARY KEY)")

        let db1 = exec db0 "CREATE TABLE _u (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO _u VALUES (1)"
        let _, rows = ok (execSql db2 "SELECT id FROM _u")
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 型の別綴りはすべて受理される`` () =
    // §3: BOOLEAN / BOOL, INTEGER / INT / BIGINT, REAL / DOUBLE, DECIMAL / NUMERIC,
    // TEXT, DATE, TIMESTAMP / DATETIME, UUID。
    withSession "type-aliases" (fun db0 ->
        let db1 =
            exec
                db0
                "CREATE TABLE ty (id INTEGER PRIMARY KEY, a BOOL, b INT, c BIGINT, d DOUBLE, e NUMERIC, f TEXT, g DATETIME, h UUID, i BLOB, j DATE)"

        Assert.Equal<string list>([ "ty" ], ok (db1.TableNames()))

        // 文字列で渡した値は列の型へ暗黙変換される（§3）
        let db2 =
            exec
                db1
                "INSERT INTO ty (id, j, g, h) VALUES (1, '2024-01-15', '2024-01-15T10:30:00Z', '0f8fad5b-d9cb-469f-a165-70867728950e')"

        let _, rows = ok (execSql db2 "SELECT j, g, h FROM ty WHERE id = 1")
        Assert.Equal<DataType>(DataType.Date, ok (SqlValueCompare.dataType rows.Rows.[0].[0]))
        Assert.Equal<DataType>(DataType.Timestamp, ok (SqlValueCompare.dataType rows.Rows.[0].[1]))
        Assert.Equal<DataType>(DataType.Uuid, ok (SqlValueCompare.dataType rows.Rows.[0].[2])))

[<Fact>]
let ``SqlReference: DECIMAL(3, 1) は収まらない値を拒否する`` () =
    // §3: 型引数は精度・位取りとして検証し、丸めない。
    withSession "typeargs-check" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, n DECIMAL(3, 1))"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "DECIMAL(3,1) の範囲外"
            (execSql db1 "INSERT INTO t VALUES (1, 12345.6789)")

        let db2 = exec db1 "INSERT INTO t VALUES (2, 12.3)"
        let _, rows = ok (execSql db2 "SELECT n FROM t")
        Assert.Equal<SqlValue>(SqlValue.Decimal 12.3M, rows.Rows.[0].[0])

        expectErrorKind
            ErrorKind.ConstraintViolation
            "DECIMAL(3,1) の位取り超過"
            (execSql db2 "INSERT INTO t VALUES (3, 1.23)"))

[<Fact>]
let ``SqlReference: RETURNINGは変更後の行を返す`` () =
    withSession "returning" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10), (2, 20)"

        let _, ins = ok (execSql db2 "INSERT INTO t VALUES (3, 30) RETURNING id, v")
        Assert.Equal<SqlValue array>([| SqlValue.Int 3L; SqlValue.Int 30L |], ins.Rows.[0])

        let _, upd = ok (execSql db2 "UPDATE t SET v = 99 WHERE id = 2 RETURNING id, v")
        Assert.Equal<SqlValue array>([| SqlValue.Int 2L; SqlValue.Int 99L |], upd.Rows.[0])

        let _, del = ok (execSql db2 "DELETE FROM t WHERE id = 1 RETURNING id")
        Assert.Equal<SqlValue array>([| SqlValue.Int 1L |], del.Rows.[0])

        // WHEREなしのDELETEでもRETURNINGを使える（RETURNINGを別名として消費しない）
        let _, all = ok (execSql db2 "DELETE FROM t RETURNING id")
        Assert.Equal<int>(2, all.Rows.Length))

[<Fact>]
let ``SqlReference: ON CONFLICT DO NOTHINGは衝突行をスキップする`` () =
    withSession "on-conflict-nothing" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT UNIQUE, v INTEGER)"

        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a', 10), (2, 'b', 20)"

        let _, ins =
            ok (execSql db2 "INSERT INTO t VALUES (1, 'c', 30), (3, 'd', 40) ON CONFLICT DO NOTHING")

        Assert.Equal<int>(1, ins.RowsAffected)

        let _, ins2 =
            ok (execSql db2 "INSERT INTO t VALUES (4, 'a', 50) ON CONFLICT (name) DO NOTHING")

        Assert.Equal<int>(0, ins2.RowsAffected)

        let _, rows = ok (execSql db2 "SELECT id, name, v FROM t ORDER BY id")
        Assert.Equal<int>(3, rows.Rows.Length)
        Assert.Equal<SqlValue array>([| SqlValue.Int 1L; SqlValue.Text "a"; SqlValue.Int 10L |], rows.Rows.[0])
        Assert.Equal<SqlValue array>([| SqlValue.Int 3L; SqlValue.Text "d"; SqlValue.Int 40L |], rows.Rows.[2]))

[<Fact>]
let ``SqlReference: ON CONFLICT DO UPDATEは既存行を更新する`` () =
    withSession "on-conflict-update" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT UNIQUE, v INTEGER)"

        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a', 10)"

        let _, upd =
            ok (
                execSql
                    db2
                    "INSERT INTO t VALUES (1, 'b', 30) ON CONFLICT (id) DO UPDATE SET name = excluded.name, v = v + excluded.v"
            )

        Assert.Equal<int>(1, upd.RowsAffected)

        let _, rows = ok (execSql db2 "SELECT id, name, v FROM t")
        Assert.Equal<SqlValue array>([| SqlValue.Int 1L; SqlValue.Text "b"; SqlValue.Int 40L |], rows.Rows.[0])

        let _, upd2 =
            ok (execSql db2 "INSERT INTO t VALUES (2, 'b', 5) ON CONFLICT (name) DO UPDATE SET v = excluded.v")

        Assert.Equal<int>(1, upd2.RowsAffected)

        let _, rows2 = ok (execSql db2 "SELECT id, v FROM t WHERE id = 1")
        Assert.Equal<SqlValue array>([| SqlValue.Int 1L; SqlValue.Int 5L |], rows2.Rows.[0])

        let _, ret =
            ok (
                execSql
                    db2
                    "INSERT INTO t VALUES (1, 'b', 7) ON CONFLICT (id) DO UPDATE SET v = excluded.v RETURNING id, v"
            )

        Assert.Equal<SqlValue array>([| SqlValue.Int 1L; SqlValue.Int 7L |], ret.Rows.[0])

        expectErrorKind
            ErrorKind.ConstraintViolation
            "ON CONFLICTの対象に一致する一意制約がない"
            (execSql db2 "INSERT INTO t VALUES (9, 'z', 1) ON CONFLICT (v) DO NOTHING")

        exec db2 "INSERT INTO t VALUES (2, 'x', 1)" |> ignore

        expectErrorKind
            ErrorKind.ConstraintViolation
            "DO UPDATE後のUNIQUE再検査"
            (execSql db2 "INSERT INTO t VALUES (1, 'x', 99) ON CONFLICT (id) DO UPDATE SET name = excluded.name"))

[<Fact>]
let ``SqlReference: ON CONFLICT DO UPDATEの存在しない列は実行前にエラー`` () =
    withSession "on-conflict-bad-col" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        expectErrorKind
            ErrorKind.NameError
            "存在しない列へのDO UPDATE"
            (execSql db1 "INSERT INTO t VALUES (1, 10) ON CONFLICT (id) DO UPDATE SET nope = 1"))

[<Fact>]
let ``SqlReference: IDENTITYは省略時に採番する`` () =
    withSession "identity" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY IDENTITY, v TEXT)"
        let db2 = exec db1 "INSERT INTO t (v) VALUES ('a'), ('b')"
        let _, rows = ok (execSql db2 "SELECT id, v FROM t ORDER BY id")

        Assert.Equal<SqlValue array>([| SqlValue.Int 1L; SqlValue.Text "a" |], rows.Rows.[0])
        Assert.Equal<SqlValue array>([| SqlValue.Int 2L; SqlValue.Text "b" |], rows.Rows.[1])

        let db3 = exec db2 "INSERT INTO t (v) VALUES ('c')"
        let _, rows = ok (execSql db3 "SELECT MAX(id) FROM t")
        Assert.Equal<SqlValue>(SqlValue.Int 3L, rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: IDENTITYは初期値と増分を指定できる`` () =
    withSession "identity-spec" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY IDENTITY(10, 5), v TEXT)"
        let db2 = exec db1 "INSERT INTO t (v) VALUES ('a'), ('b')"
        let _, rows = ok (execSql db2 "SELECT id FROM t ORDER BY id")
        Assert.Equal<SqlValue>(SqlValue.Int 10L, rows.Rows.[0].[0])
        Assert.Equal<SqlValue>(SqlValue.Int 15L, rows.Rows.[1].[0]))

[<Fact>]
let ``SqlReference: 名前付きパラメータを使える`` () =
    withSession "named-param" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10), (2, 20)"

        let result =
            ok (db2.Execute("SELECT v FROM t WHERE id = :id", Map.ofList [ ("id", SqlValue.Int 2L) ]))

        Assert.Equal<SqlValue>(SqlValue.Int 20L, result.Rows.[0].[0])

        expectErrorKind
            ErrorKind.SyntaxError
            "未指定の名前付きパラメータ"
            (db2.Execute("SELECT v FROM t WHERE id = :missing", Map.empty)))

[<Fact>]
let ``SqlReference: CHECK制約はFALSEだけを拒否する`` () =
    withSession "check-constraint" (fun db0 ->
        let db1 =
            exec
                db0
                "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER, CHECK (v > 0), CONSTRAINT positive CHECK (v < 100))"

        let db2 = exec db1 "INSERT INTO t VALUES (1, 5)"
        let db3 = exec db2 "INSERT INTO t VALUES (2, NULL)"
        expectErrorKind ErrorKind.ConstraintViolation "CHECK の範囲外" (execSql db3 "INSERT INTO t VALUES (3, 0)")
        expectErrorKind ErrorKind.ConstraintViolation "名前付きCHECK の範囲外" (execSql db3 "INSERT INTO t VALUES (4, 100)")

        let _, rows = ok (execSql db3 "SELECT id FROM t ORDER BY id")
        Assert.Equal<int>(2, rows.Rows.Length))

[<Fact>]
let ``SqlReference: CHECK制約はUPDATEでも検査される`` () =
    withSession "check-update" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER CHECK (v >= 0))"

        let db2 = exec db1 "INSERT INTO t VALUES (1, 1)"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "UPDATE のCHECK違反"
            (execSql db2 "UPDATE t SET v = -1 WHERE id = 1")

        let _, rows = ok (execSql db2 "SELECT v FROM t")
        Assert.Equal<SqlValue>(SqlValue.Int 1L, rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 未知の型名は受け付けない`` () =
    // §3: 型の綴りは表のとおり。CHARとVARCHARは受け付けない。
    withSession "unknown-type" (fun db0 ->
        expectErrorKind
            ErrorKind.SyntaxError
            "CHAR は未知の型"
            (execSql db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, c CHAR(3))")

        expectErrorKind
            ErrorKind.SyntaxError
            "VARCHAR は未知の型"
            (execSql db0 "CREATE TABLE u (id INTEGER PRIMARY KEY, v VARCHAR(3))"))

[<Fact>]
let ``SqlReference: INSERTの値式は列参照を含められない`` () =
    // §4: 値は定数式のみ。列参照は名前解決でエラーになる。
    withSession "insert-column-ref" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT, n INTEGER)"
        let db2, ins = ok (execSql db1 "INSERT INTO t (id, v, n) VALUES (1, 'a', 2 + 3)")
        Assert.Equal<int>(1, ins.RowsAffected)

        expectErrorKind ErrorKind.NameError "VALUES の列参照" (execSql db2 "INSERT INTO t (id, v, n) VALUES (2, v, n)")

        // 失敗した1文は残らない
        let _, rows = ok (execSql db2 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: SELECT項目の後置演算子`` () =
    // §5: SELECT項目は式として解析されるので、裸の識別子・関数の後に演算子を書ける。
    withSession "select-postfix" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT, n INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a', 1)"

        let _, cat = ok (execSql db2 "SELECT v || 'x' AS c FROM t")
        Assert.Equal<string array>([| "c" |], cat.Columns)
        Assert.Equal<string>("ax", asText cat.Rows.[0].[0])

        let _, sum = ok (execSql db2 "SELECT SUM(n) + 0.5 AS s FROM t")
        Assert.Equal(1.5, asReal sum.Rows.[0].[0], 10))

[<Fact>]
let ``SqlReference: 式の列名は丸括弧つきの表示文字列`` () =
    // §7.3: `SELECT (1 + 2)` の列名は `(1 + 2)`（常に丸括弧つき）。
    withSession "expr-column-name" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a')"
        let _, r = ok (execSql db2 "SELECT (1 + 2), v || 'x' FROM t")
        Assert.Equal<string array>([| "(1 + 2)"; "(v || 'x')" |], r.Columns))

[<Fact>]
let ``SqlReference: ORDER BYは集約式・集約の別名・序数・GROUP BY式で並べ替えられる`` () =
    // §7.3: 集約後のORDER BYはGROUP BY値と集約値を参照できる。
    withSession "order-by-agg" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 1), (2, 1), (3, 2)"

        let _, agg =
            ok (execSql db2 "SELECT g, COUNT(*) FROM t GROUP BY g ORDER BY COUNT(*) DESC")

        Assert.Equal<int64>(1L, asInt agg.Rows.[0].[0])
        Assert.Equal<int64>(2L, asInt agg.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt agg.Rows.[1].[0])

        let _, alias =
            ok (execSql db2 "SELECT g, COUNT(*) AS c FROM t GROUP BY g ORDER BY c DESC")

        Assert.Equal<int64>(1L, asInt alias.Rows.[0].[0])

        let _, ordinal =
            ok (execSql db2 "SELECT g, COUNT(*) FROM t GROUP BY g ORDER BY 2 DESC")

        Assert.Equal<int64>(1L, asInt ordinal.Rows.[0].[0])

        // GROUP BY式もORDER BY（式・序数）で参照できる
        let _, groupExpr =
            ok (execSql db2 "SELECT g + 10, COUNT(*) FROM t GROUP BY g + 10 ORDER BY g + 10 DESC")

        Assert.Equal<int64>(12L, asInt groupExpr.Rows.[0].[0])

        let _, groupExprOrdinal =
            ok (execSql db2 "SELECT g + 10, COUNT(*) FROM t GROUP BY g + 10 ORDER BY 1")

        Assert.Equal<int64>(11L, asInt groupExprOrdinal.Rows.[0].[0])

        // 集約外の列は従来どおりNameError
        expectErrorKind
            ErrorKind.NameError
            "GROUP BY に無い列の ORDER BY"
            (execSql db2 "SELECT g, COUNT(*) FROM t GROUP BY g ORDER BY id"))

[<Fact>]
let ``SqlReference: ORDER BYの集約はSELECTに無くても並べ替えに効く`` () =
    // SELECTに無いORDER BYの集約を未修飾の式で集めると、集約後のスロットに一致せず
    // NULLへ置換され、並べ替えが無効になっていた（§7.6）。
    withSession "order-by-agg-unselected" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (a INTEGER PRIMARY KEY, b INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (2, 1), (1, 100), (3, 100)")

        let _, sum = ok (execSql db2 "SELECT a FROM t GROUP BY a ORDER BY SUM(b) DESC, a")
        // SUM(b) は1:100 / 2:1 / 3:100。同点はaで並べる。
        Assert.Equal<int64 array>([| 1L; 3L; 2L |], sum.Rows |> Array.map (fun r -> asInt r.[0]))

        let _, count =
            ok (execSql db2 "SELECT a FROM t GROUP BY a ORDER BY COUNT(b) DESC, a")

        Assert.Equal<int64 array>([| 1L; 2L; 3L |], count.Rows |> Array.map (fun r -> asInt r.[0]))

        // SELECTに同じ集約がある場合も同じ結果
        let _, withSelect =
            ok (execSql db2 "SELECT a, SUM(b) FROM t GROUP BY a ORDER BY SUM(b) DESC, a")

        Assert.Equal<int64 array>([| 1L; 3L; 2L |], withSelect.Rows |> Array.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: ORDER BYの修飾列が無い場合は別の列で並べない`` () =
    withSession "order-by-qualified" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE u (x INTEGER PRIMARY KEY)"
        let db3, _ = ok (execSql db2 "INSERT INTO t VALUES (1, 50), (2, 100)")
        let db4, _ = ok (execSql db3 "INSERT INTO u VALUES (1)")

        // uはあるがu.vは無い。裸のv（t.v）で並べない。
        expectErrorKind
            ErrorKind.NameError
            "存在しない修飾列"
            (execSql db4 "SELECT t.v FROM t JOIN u ON u.x = 1 ORDER BY u.v DESC")

        // 別名を付けたテーブルを実名で修飾しても解決しない（§5）。
        expectErrorKind ErrorKind.NameError "別名を実名で修飾" (execSql db4 "SELECT v FROM t AS x ORDER BY t.v DESC")

        // 正しい修飾はそのまま使える。
        let _, rows =
            ok (execSql db4 "SELECT t.v FROM t JOIN u ON u.x = 1 ORDER BY t.v DESC")

        Assert.Equal<int64 array>([| 100L; 50L |], rows.Rows |> Array.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: WHEREの集約は0行でも計画時にエラー`` () =
    withSession "aggregate-in-where" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        // 空のテーブルでも黙って0行を返さない。
        expectErrorKind ErrorKind.NameError "空表の WHERE 集約" (execSql db1 "SELECT * FROM t WHERE COUNT(*) > 0")

        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1)")
        expectErrorKind ErrorKind.NameError "非空表の WHERE 集約" (execSql db2 "SELECT * FROM t WHERE COUNT(*) > 0")

        expectErrorKind
            ErrorKind.NameError
            "JOIN の ON の集約"
            (execSql db2 "SELECT * FROM t AS a JOIN t AS b ON COUNT(*) > 0"))

[<Fact>]
let ``SqlReference: GROUP BYのINサブクエリは集合ごとに別のキーになる`` () =
    // 式のキーが「左辺 + 否定」だけだと、内容の違うINサブクエリが同じグループ列に
    // まとまり、SELECTの値が取り違えられていた。
    withSession "group-by-in-set" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (x INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1), (2), (3)"
        let db3 = exec db2 "CREATE TABLE s1 (v INTEGER PRIMARY KEY)"
        let db4 = exec db3 "CREATE TABLE s2 (v INTEGER PRIMARY KEY)"
        let db5, _ = ok (execSql db4 "INSERT INTO s1 VALUES (1)")
        let db6, _ = ok (execSql db5 "INSERT INTO s2 VALUES (2)")

        let asBool v =
            match v with
            | SqlValue.Bool b -> b
            | _ -> failwithf "BOOLEAN ではありません: %A" v

        let _, rows =
            ok (
                execSql
                    db6
                    "SELECT x IN (SELECT v FROM s1), x IN (SELECT v FROM s2), COUNT(*) FROM t GROUP BY x IN (SELECT v FROM s1), x IN (SELECT v FROM s2)"
            )

        Assert.Equal<int>(3, rows.Rows.Length)

        let got =
            rows.Rows
            |> Array.map (fun r -> asBool r.[0], asBool r.[1], asInt r.[2])
            |> Array.sort

        Assert.Equal<(bool * bool * int64) array>([| (false, false, 1L); (false, true, 1L); (true, false, 1L) |], got)

        // SELECTとGROUP BYに同じ構文で書いたサブクエリは同じスロットに一致する。
        let _, same =
            ok (execSql db6 "SELECT x IN (SELECT v FROM s1) AS in1, COUNT(*) FROM t GROUP BY x IN (SELECT v FROM s1)")

        Assert.Equal<(bool * int64) array>(
            [| (false, 2L); (true, 1L) |],
            same.Rows |> Array.map (fun r -> asBool r.[0], asInt r.[1]) |> Array.sort
        ))

[<Fact>]
let ``SqlReference: 相関サブクエリは結合順を並べ替えても外側行を取り違えない`` () =
    // LEFT JOINの後に書いたINNERは前に繰り上げられる（§7.5）。
    // 評価行はFROM順ではなく実行順になるため、外側行をFROM順へ詰め替えないと
    // 外側参照が別の列を読む。
    withSession "correlated-hoist" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, x INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, z INTEGER)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY, a_id INTEGER)"
        let db4 = exec db3 "CREATE TABLE d (id INTEGER PRIMARY KEY, v INTEGER)"
        let db5, _ = ok (execSql db4 "INSERT INTO a VALUES (1, 10)")
        let db6, _ = ok (execSql db5 "INSERT INTO b VALUES (1, 99)")
        let db7, _ = ok (execSql db6 "INSERT INTO c VALUES (1, 10)")
        let db8, _ = ok (execSql db7 "INSERT INTO d VALUES (1, 10)")

        // b.z = 99なのでd.v = 10の行は一致しない（0行が正しい）。
        let _, exists =
            ok (
                execSql
                    db8
                    "SELECT a.id FROM a LEFT JOIN b ON b.id = a.id JOIN c ON c.a_id = a.x WHERE EXISTS (SELECT 1 FROM d WHERE d.v = b.z)"
            )

        Assert.Equal<int>(0, exists.Rows.Length)

        // スカラー相関も同じ外側行を読む。
        let _, scalar =
            ok (
                execSql
                    db8
                    "SELECT a.id, (SELECT MAX(d.v) FROM d WHERE d.v = b.z) AS mx FROM a LEFT JOIN b ON b.id = a.id JOIN c ON c.a_id = a.x"
            )

        Assert.Equal<int>(1, scalar.Rows.Length)
        Assert.Equal<int64>(1L, asInt scalar.Rows.[0].[0])

        match scalar.Rows.[0].[1] with
        | SqlValue.Null -> ()
        | other -> failwithf "NULL ではありません: %A" other)

[<Fact>]
let ``SqlReference: 集約があるのにGROUP BYに無い列を選ぶとエラー`` () =
    // 上のテストの逆（集約式のORDER BY自体は使えるようになった）。
    withSession "order-by-agg2" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1), (2)"
        expectErrorKind ErrorKind.NameError "ORDER BY COUNT(*)" (execSql db2 "SELECT id FROM t ORDER BY COUNT(*)"))

[<Fact>]
let ``SqlReference: ORDER BYは非有限REALと他型の混在を検出する`` () =
    // 代表値が有限REALだとINTEGER vs ±Infinityの比較不能を見逃し、
    // 比較エラーを0として扱って誤った順序を返していた。
    withSession "order-by-mixed-inf" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "INSERT INTO t VALUES (1)"

        expectErrorKind
            ErrorKind.TypeError
            "混在型の ORDER BY"
            (execSql db2 "SELECT 1.5 AS x UNION ALL SELECT 1 UNION ALL SELECT 1e999 ORDER BY x")

        // 有限の数値同士は従来どおり並べ替えられる。
        let _, finite =
            ok (execSql db2 "SELECT 1.5 AS x UNION ALL SELECT 1 UNION ALL SELECT 0.5 ORDER BY x")

        Assert.Equal<SqlValue>(SqlValue.Real 0.5, finite.Rows.[0].[0])
        Assert.Equal<SqlValue>(SqlValue.Int 1L, finite.Rows.[1].[0])
        Assert.Equal<SqlValue>(SqlValue.Real 1.5, finite.Rows.[2].[0]))

[<Fact>]
let ``SqlReference: ORDER BYの序数は範囲外だとエラー`` () =
    // §7.3: 序数は1始まり。範囲外は黙って切らずにSyntaxError。
    withSession "order-by-ordinal" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a'), (2, 'b')"

        let _, ok2 = ok (execSql db2 "SELECT id, v FROM t ORDER BY 2 DESC")
        Assert.Equal<int64>(2L, asInt ok2.Rows.[0].[0])

        expectErrorKind ErrorKind.SyntaxError "序数 0" (execSql db2 "SELECT id, v FROM t ORDER BY 0")
        expectErrorKind ErrorKind.SyntaxError "序数 99" (execSql db2 "SELECT id, v FROM t ORDER BY 99"))

[<Fact>]
let ``SqlReference: 主キーの重複INSERTはエラー（upsertしない）`` () =
    // §8: 主キー重複はエラーになる（複数列の主キーも同じ）。
    withSession "pk-duplicate" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a')"

        expectErrorKind ErrorKind.ConstraintViolation "主キーの重複 INSERT" (execSql db2 "INSERT INTO t VALUES (1, 'b')")

        // 覆っていないこと（upsertしない）
        let _, rows = ok (execSql db2 "SELECT v FROM t WHERE id = 1")
        Assert.Equal<int>(1, rows.Rows.Length)
        Assert.Equal<string>("a", asText rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 同じINSERT文内の主キー重複はエラー`` () =
    // 文の途中で同じ主キーを書いても、後の行で上書きしない。
    withSession "pk-duplicate-same-stmt" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, u TEXT UNIQUE, v INTEGER)"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "同一文内の主キー重複"
            (execSql db1 "INSERT INTO t VALUES (1,'a',10),(1,'b',20)")

        let _, count = ok (execSql db1 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(0L, asInt count.Rows.[0].[0])

        // 失敗した文の索引エントリも残らない。
        let _, byIndex = ok (execSql db1 "SELECT id, u, v FROM t WHERE u = 'a'")
        Assert.Empty byIndex.Rows)

[<Fact>]
let ``SqlReference: INSERT ... SELECTの生成行が主キー重複ならエラー`` () =
    withSession "pk-duplicate-select" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE s (x INTEGER PRIMARY KEY)"
        let db3 = exec db2 "INSERT INTO s VALUES (10), (20)"

        expectErrorKind
            ErrorKind.ConstraintViolation
            "INSERT ... SELECT の生成行の主キー重複"
            (execSql db3 "INSERT INTO t (id, v) SELECT 1, x FROM s")

        let _, count = ok (execSql db3 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(0L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: UPDATEは主キー列を変えられない`` () =
    // §9: 主キー列をSETするとエラーになり、何も更新されない。
    withSession "pk-update" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a'), (2, 'b')"

        expectErrorKind ErrorKind.ConstraintViolation "主キー列の UPDATE" (execSql db2 "UPDATE t SET id = 100 WHERE id = 1")

        let _, rows = ok (execSql db2 "SELECT id FROM t ORDER BY id")
        Assert.Equal<int64 array>([| 1L; 2L |], rows.Rows |> Array.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: UPDATEの式は更新前の行に対して評価する`` () =
    // §9: 式は更新前の行に対して評価される。
    withSession "update-pre-row" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, n INTEGER, v TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10, 'x')"

        let db3, upd =
            ok (execSql db2 "UPDATE t SET n = n + 1, v = CAST(n AS TEXT) WHERE id = 1")

        Assert.Equal<int>(1, upd.RowsAffected)

        let _, rows = ok (execSql db3 "SELECT n, v FROM t WHERE id = 1")
        // vは「更新前」のn = 10を見る
        Assert.Equal<int64>(11L, asInt rows.Rows.[0].[0])
        Assert.Equal<string>("10", asText rows.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: DELETEはWHEREを省略すると全行を消す`` () =
    // §10
    withSession "delete-all" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a'), (2, 'b'), (3, 'c')"
        let db3, del = ok (execSql db2 "DELETE FROM t")
        Assert.Equal<int>(3, del.RowsAffected)

        let _, rows = ok (execSql db3 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(0L, asInt rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 主キーの無いCREATE TABLEはエラー`` () =
    // §11.1: 主キーは省略できない。
    withSession "pk-required" (fun db0 ->
        expectErrorKind ErrorKind.ConstraintViolation "主キー無しの CREATE TABLE" (execSql db0 "CREATE TABLE t (a INTEGER)")
        Assert.Empty(ok (db0.TableNames())))

[<Fact>]
let ``SqlReference: PRIMARY KEYの定義は1テーブルに1つだけ`` () =
    // §11.1: 列レベルとテーブルレベルの併用、複数列への列レベル、
    // 複数のテーブルレベルはいずれもConstraintViolation。
    withSession "pk-once" (fun db0 ->
        expectErrorKind
            ErrorKind.ConstraintViolation
            "列レベルとテーブルレベルの併用"
            (execSql db0 "CREATE TABLE k1 (id INTEGER PRIMARY KEY, n TEXT, PRIMARY KEY (id))")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "複数列への列レベル PRIMARY KEY"
            (execSql db0 "CREATE TABLE k2 (a INTEGER PRIMARY KEY, b TEXT PRIMARY KEY)")

        expectErrorKind
            ErrorKind.ConstraintViolation
            "複数のテーブルレベル PRIMARY KEY"
            (execSql db0 "CREATE TABLE k3 (a INTEGER, b TEXT, PRIMARY KEY (a), PRIMARY KEY (b))")

        // 複数列のテーブルレベルは1定義なら通る
        let db1 = exec db0 "CREATE TABLE k4 (a INTEGER, b TEXT, PRIMARY KEY (a, b))"
        Assert.Equal<string list>([ "k4" ], ok (db1.TableNames())))

[<Fact>]
let ``SqlReference: 型を省略した列定義はTEXTになる`` () =
    // §11.1: 型を書かずに制約だけを書く構文も受け付ける（型はTEXT）。
    withSession "column-type-omitted" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, name NOT NULL)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'zz')"
        // TEXT列なので数値も文字列表現へ変換される
        let db3 = exec db2 "INSERT INTO t VALUES (2, 123)"

        let _, rows = ok (execSql db3 "SELECT name FROM t ORDER BY id")
        Assert.Equal<string>("zz", asText rows.Rows.[0].[0])
        Assert.Equal<string>("123", asText rows.Rows.[1].[0]))

[<Fact>]
let ``SqlReference: CREATE TABLE IF EXISTSは エラー（IF NOT EXISTSを使う）`` () =
    // §11.1: CREATEはIF NOT EXISTS、DROPはIF EXISTSだけを受理する。
    // 逆の綴りを黙って受け入れるとDROP TABLE IF NOT EXISTSが削除を実行してしまう。
    withSession "create-table-if-exists" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"

        expectErrorKind
            ErrorKind.SyntaxError
            "CREATE TABLE IF EXISTS"
            (execSql db1 "CREATE TABLE IF EXISTS t (id INTEGER PRIMARY KEY, v TEXT)")

        expectErrorKind ErrorKind.SyntaxError "DROP TABLE IF NOT EXISTS" (execSql db1 "DROP TABLE IF NOT EXISTS t")

        // 逆の綴りがエラーでも、正しい綴りは従来どおり効く。
        let db2 = exec db1 "CREATE TABLE IF NOT EXISTS t (id INTEGER PRIMARY KEY, v TEXT)"
        Assert.Equal<string list>([ "t" ], ok (db2.TableNames())))

[<Fact>]
let ``SqlReference: テーブルレベルUNIQUEの列を検証する`` () =
    // §11.1: 存在しない列・重複列はNameErrorで拒否する。
    withSession "table-unique-columns" (fun db0 ->
        expectErrorKind
            ErrorKind.NameError
            "UNIQUE の存在しない列"
            (execSql db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a TEXT, UNIQUE (nope))")

        expectErrorKind
            ErrorKind.NameError
            "UNIQUE の重複列"
            (execSql db0 "CREATE TABLE u (id INTEGER PRIMARY KEY, a TEXT, UNIQUE (a, a))")

        let db1 =
            exec db0 "CREATE TABLE v (id INTEGER PRIMARY KEY, a TEXT, b TEXT, UNIQUE (a, b))"

        Assert.Equal<string list>([ "v" ], ok (db1.TableNames())))

[<Fact>]
let ``SqlReference: SQLのBEGINとROLLBACKで書き込みを取り消す`` () =
    // §12の例どおり。BEGIN / COMMIT / ROLLBACKは暗黙のtransactionを制御する。
    withSession "sql-txn" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a')"

        let db3 = exec db2 "BEGIN"
        let db4 = exec db3 "INSERT INTO t VALUES (2, 'b')"
        let db5 = exec db4 "ROLLBACK"
        let _, rolled = ok (execSql db5 "SELECT id FROM t ORDER BY id")
        Assert.Equal<int64 array>([| 1L |], rolled.Rows |> Array.map (fun r -> asInt r.[0]))

        let db6 = exec db5 "BEGIN"
        let db7 = exec db6 "INSERT INTO t VALUES (3, 'c')"
        let db8 = exec db7 "COMMIT"
        let _, committed = ok (execSql db8 "SELECT id FROM t ORDER BY id")
        Assert.Equal<int64 array>([| 1L; 3L |], committed.Rows |> Array.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: サブクエリ（スカラー・IN・EXISTS）`` () =
    withSession "subquery" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20),(3,30)"

        // スカラーサブクエリ（SELECT項目 / WHERE）
        let _, rows =
            ok (
                execSql
                    db2
                    "SELECT id, (SELECT MAX(v) FROM t) AS mx FROM t WHERE v > (SELECT AVG(v) FROM t) ORDER BY id"
            )

        Assert.Equal<int>(1, rows.Rows.Length)
        Assert.Equal<int64>(3L, asInt rows.Rows.[0].[0])
        Assert.Equal<int64>(30L, asInt rows.Rows.[0].[1])

        // 0行のスカラーサブクエリはNULL
        let _, none =
            ok (execSql db2 "SELECT id, (SELECT v FROM t WHERE id = 99) AS x FROM t WHERE id = 1")

        Assert.True(SqlValue.isNull none.Rows.[0].[1])

        // IN / NOT IN
        let _, inRows =
            ok (execSql db2 "SELECT id FROM t WHERE id IN (SELECT id FROM t WHERE v >= 20) ORDER BY id")

        Assert.Equal<int>(2, inRows.Rows.Length)
        Assert.Equal<int64>(2L, asInt inRows.Rows.[0].[0])

        let _, emptyIn =
            ok (execSql db2 "SELECT id FROM t WHERE id IN (SELECT id FROM t WHERE id = 99)")

        Assert.Equal<int>(0, emptyIn.Rows.Length)

        let _, emptyNotIn =
            ok (execSql db2 "SELECT id FROM t WHERE id NOT IN (SELECT id FROM t WHERE id = 99) ORDER BY id")

        Assert.Equal<int>(3, emptyNotIn.Rows.Length)

        // NULLを含むIN / NOT INはUNKNOWN（どちらも0行）
        let _, nullIn = ok (execSql db2 "SELECT id FROM t WHERE id IN (SELECT NULL FROM t)")
        Assert.Equal<int>(0, nullIn.Rows.Length)

        let _, nullNotIn =
            ok (execSql db2 "SELECT id FROM t WHERE id NOT IN (SELECT NULL FROM t)")

        Assert.Equal<int>(0, nullNotIn.Rows.Length)

        // EXISTS / NOT EXISTS
        let _, exists =
            ok (execSql db2 "SELECT id FROM t WHERE EXISTS (SELECT 1 FROM t WHERE v > 25) ORDER BY id")

        Assert.Equal<int>(3, exists.Rows.Length)

        let _, notExists =
            ok (execSql db2 "SELECT id FROM t WHERE NOT EXISTS (SELECT 1 FROM t WHERE v > 25)")

        Assert.Equal<int>(0, notExists.Rows.Length)

        let _, missing =
            ok (execSql db2 "SELECT id FROM t WHERE EXISTS (SELECT 1 FROM t WHERE id = 99)")

        Assert.Equal<int>(0, missing.Rows.Length)

        let _, notMissing =
            ok (execSql db2 "SELECT id FROM t WHERE NOT EXISTS (SELECT 1 FROM t WHERE id = 99)")

        Assert.Equal<int>(3, notMissing.Rows.Length)

        // 入れ子のサブクエリ
        let _, nested =
            ok (
                execSql
                    db2
                    "SELECT id FROM t WHERE id IN (SELECT id FROM t WHERE v > (SELECT MIN(v) FROM t)) ORDER BY id"
            )

        Assert.Equal<int>(2, nested.Rows.Length)
        Assert.Equal<int64>(2L, asInt nested.Rows.[0].[0])

        // LIMIT / OFFSETの非相関サブクエリは定数へ解決される
        let _, limited = ok (execSql db2 "SELECT id FROM t ORDER BY id LIMIT (SELECT 2)")
        Assert.Equal<int>(2, limited.Rows.Length)

        // HAVING / JOINのONでも使える
        let _, having =
            ok (execSql db2 "SELECT id FROM t GROUP BY id HAVING id > (SELECT MIN(id) FROM t) ORDER BY id")

        Assert.Equal<int>(2, having.Rows.Length)
        Assert.Equal<int64>(2L, asInt having.Rows.[0].[0])

        let _, joined =
            ok (
                execSql
                    db2
                    "SELECT a.id FROM t AS a JOIN t AS b ON a.id = b.id AND EXISTS (SELECT 1 FROM t WHERE v > 25) ORDER BY a.id"
            )

        Assert.Equal<int>(3, joined.Rows.Length)

        // DML内のサブクエリ
        let db3 = exec db2 "UPDATE t SET v = v + (SELECT MIN(v) FROM t) WHERE id = 1"
        let _, updated = ok (execSql db3 "SELECT v FROM t WHERE id = 1")
        Assert.Equal<int64>(20L, asInt updated.Rows.[0].[0])

        let db4 = exec db3 "INSERT INTO t VALUES (4, (SELECT MAX(v) FROM t))"
        let _, inserted = ok (execSql db4 "SELECT v FROM t WHERE id = 4")
        Assert.Equal<int64>(30L, asInt inserted.Rows.[0].[0])

        let db5 = exec db4 "DELETE FROM t WHERE id IN (SELECT id FROM t WHERE v >= 30)"
        let _, count = ok (execSql db5 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(2L, asInt count.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 相関サブクエリ`` () =
    withSession "correlated" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE emp (id INTEGER PRIMARY KEY, dept TEXT, salary INTEGER)"

        let db2 = exec db1 "CREATE TABLE dept (name TEXT PRIMARY KEY, budget INTEGER)"
        let db3 = exec db2 "INSERT INTO emp VALUES (1,'a',10),(2,'a',20),(3,'b',30)"
        let db4 = exec db3 "INSERT INTO dept VALUES ('a',0),('b',100)"

        // EXISTS（外側の列を参照）
        let _, exists =
            ok (
                execSql
                    db4
                    "SELECT e.id FROM emp AS e WHERE EXISTS (SELECT 1 FROM emp AS x WHERE x.dept = e.dept AND x.salary > 25) ORDER BY e.id"
            )

        Assert.Equal<int64 array>([| 3L |], exists.Rows |> Array.map (fun r -> asInt r.[0]))

        // スカラー（外側の値ごとに集約）
        let _, scalar =
            ok (
                execSql
                    db4
                    "SELECT d.name, (SELECT MAX(e.salary) FROM emp AS e WHERE e.dept = d.name) AS mx FROM dept AS d ORDER BY d.name"
            )

        Assert.Equal<int>(2, scalar.Rows.Length)
        Assert.Equal<string>("a", asText scalar.Rows.[0].[0])
        Assert.Equal<int64>(20L, asInt scalar.Rows.[0].[1])
        Assert.Equal<string>("b", asText scalar.Rows.[1].[0])
        Assert.Equal<int64>(30L, asInt scalar.Rows.[1].[1])

        // IN（外側の行ごとに対象が変わる）
        let _, inRows =
            ok (
                execSql
                    db4
                    "SELECT e.id FROM emp AS e WHERE e.salary + 10 IN (SELECT x.salary FROM emp AS x WHERE x.dept = e.dept) ORDER BY e.id"
            )

        Assert.Equal<int64 array>([| 1L |], inRows.Rows |> Array.map (fun r -> asInt r.[0]))

        // 相関INでもNULLはUNKNOWN（どちらも0行）
        let _, nullIn =
            ok (execSql db4 "SELECT e.id FROM emp AS e WHERE e.id IN (SELECT NULL WHERE e.id = e.id)")

        Assert.Equal<int>(0, nullIn.Rows.Length)

        // 集約クエリのWHEREでは相関を使える（集約後ではないため）
        let _, grouped =
            ok (
                execSql
                    db4
                    "SELECT dept, COUNT(*) FROM emp AS e WHERE EXISTS (SELECT 1 FROM emp AS x WHERE x.dept = e.dept AND x.salary > 15) GROUP BY dept ORDER BY dept"
            )

        Assert.Equal<int>(2, grouped.Rows.Length)
        Assert.Equal<int64>(2L, asInt grouped.Rows.[0].[1])
        Assert.Equal<int64>(1L, asInt grouped.Rows.[1].[1])

        // NOT EXISTS（外側の列を参照）
        let _, notExists =
            ok (
                execSql
                    db4
                    "SELECT e.id FROM emp AS e WHERE NOT EXISTS (SELECT 1 FROM emp AS x WHERE x.dept = e.dept AND x.salary > 25) ORDER BY e.id"
            )

        Assert.Equal<int64 array>([| 1L; 2L |], notExists.Rows |> Array.map (fun r -> asInt r.[0]))

        // 修飾子なしの外側列（内側に無い列は外側へフォールバックする）
        let _, unqualified =
            ok (
                execSql
                    db4
                    "SELECT e.id FROM emp AS e WHERE EXISTS (SELECT 1 FROM dept AS d WHERE d.name <> 'x' AND salary > 15) ORDER BY e.id"
            )

        Assert.Equal<int64 array>([| 2L; 3L |], unqualified.Rows |> Array.map (fun r -> asInt r.[0]))

        // 押し下げ禁止: 相関参照がJOINの2番目のテーブルを指す
        let _, joined =
            ok (
                execSql
                    db4
                    "SELECT a.id FROM emp AS a JOIN dept AS b ON b.name = a.dept WHERE EXISTS (SELECT 1 FROM emp AS c WHERE c.salary > b.budget) ORDER BY a.id"
            )

        Assert.Equal<int64 array>([| 1L; 2L |], joined.Rows |> Array.map (fun r -> asInt r.[0]))

        // 入れ子（内側がさらに内側の外側を参照）
        let _, nested =
            ok (
                execSql
                    db4
                    "SELECT d.name FROM dept AS d WHERE EXISTS (SELECT 1 FROM emp AS e WHERE e.dept = d.name AND EXISTS (SELECT 1 FROM emp AS x WHERE x.dept = e.dept AND x.salary > 25)) ORDER BY d.name"
            )

        Assert.Equal<string array>([| "b" |], nested.Rows |> Array.map (fun r -> asText r.[0]))

        // 入れ子（内側が2段上の外側を直接参照）
        let _, grandparent =
            ok (
                execSql
                    db4
                    "SELECT d.name FROM dept AS d WHERE EXISTS (SELECT 1 FROM emp AS e WHERE e.dept = d.name AND EXISTS (SELECT 1 FROM emp AS x WHERE x.dept = d.name AND x.salary > 25)) ORDER BY d.name"
            )

        Assert.Equal<string array>([| "b" |], grandparent.Rows |> Array.map (fun r -> asText r.[0]))

        // ORDER BYでも使える
        let _, ordered =
            ok (execSql db4 "SELECT e.id FROM emp AS e ORDER BY (SELECT x.salary FROM emp AS x WHERE x.id = e.id)")

        Assert.Equal<int64 array>([| 1L; 2L; 3L |], ordered.Rows |> Array.map (fun r -> asInt r.[0]))

        // UPDATEの外側の行を参照する
        let db5 =
            exec db4 "UPDATE emp SET salary = salary + (SELECT COUNT(*) FROM emp AS x WHERE x.dept = emp.dept)"

        let _, updated = ok (execSql db5 "SELECT id, salary FROM emp ORDER BY id")
        Assert.Equal<int64>(12L, asInt updated.Rows.[0].[1])
        Assert.Equal<int64>(22L, asInt updated.Rows.[1].[1])
        Assert.Equal<int64>(31L, asInt updated.Rows.[2].[1])

        // DELETEの外側の行を参照する
        let db6 =
            exec db5 "DELETE FROM emp WHERE salary < (SELECT AVG(x.salary) FROM emp AS x WHERE x.dept = emp.dept)"

        let _, remaining = ok (execSql db6 "SELECT id FROM emp ORDER BY id")
        Assert.Equal<int64 array>([| 2L; 3L |], remaining.Rows |> Array.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: EXISTSの等値相関はNULLとNOT EXISTSを保つ`` () =
    withSession "exists-decorrelation" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,1,10),(2,2,NULL),(3,NULL,30),(4,4,3)"

        let idsOf db sql =
            let _, rows = ok (execSql db sql)
            rows.Rows |> Array.map (fun r -> asInt r.[0])

        let ids = idsOf db2

        // 内側にNULLがあり、外側に一致する値が無い → EXISTSはFALSE
        Assert.Equal<int64 array>(
            [||],
            ids "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.v)"
        )

        // NOT EXISTSはTRUE（INのUNKNOWNをCOALESCEでFALSEにしている）
        Assert.Equal<int64 array>(
            [| 1L; 2L; 3L; 4L |],
            ids "SELECT id FROM t AS o WHERE NOT EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.v)"
        )

        // 外側がNULLでもNOT EXISTSはTRUE
        Assert.Equal<int64 array>(
            [| 3L |],
            ids "SELECT id FROM t AS o WHERE o.k IS NULL AND NOT EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k)"
        )

        // 内側の式をキーにできる
        Assert.Equal<int64 array>(
            [| 4L |],
            ids "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k + 1 = o.v)"
        )

        // 外側の式をキーにできる
        Assert.Equal<int64 array>(
            [| 4L |],
            ids "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.v - 1)"
        )

        // SELECT句でもEXISTSはBOOLEAN（NULLではない）
        let _, sel =
            ok (execSql db2 "SELECT id, EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k) FROM t AS o ORDER BY id")

        let boolAt i =
            match sel.Rows.[i].[1] with
            | SqlValue.Bool b -> b
            | other -> failwithf "BOOLEAN ではない: %A" other

        Assert.True(boolAt 0)
        Assert.True(boolAt 1)
        Assert.False(boolAt 2)
        Assert.True(boolAt 3)

        // 複数の相関等値はセミ結合（ハッシュ）で処理する
        Assert.Equal<int64 array>(
            [| 1L; 4L |],
            ids "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k AND x.v = o.v)"
        )

        // 投影に集約があるEXISTSは常に1行返るので、キー集合へ置き換えない
        Assert.Equal<int64 array>(
            [| 1L; 2L; 3L; 4L |],
            ids "SELECT id FROM t AS o WHERE EXISTS (SELECT COUNT(*) FROM t AS x WHERE x.k = o.k AND 1 = 0)"
        )

        Assert.Equal<int64 array>(
            [||],
            ids "SELECT id FROM t AS o WHERE NOT EXISTS (SELECT COUNT(*) FROM t AS x WHERE x.k = o.k AND 1 = 0)"
        )

        // 投影の未知の列は、EXISTSが投影を評価しなくてもエラーにする
        expectErrorKind
            ErrorKind.NameError
            "EXISTS の未知の投影列"
            (execSql db2 "SELECT id FROM t AS o WHERE EXISTS (SELECT nope FROM t AS x WHERE x.k = o.k)")

        // 数値型が違ってもSQLの等値で一致する
        let db3 = exec db2 "CREATE TABLE d (id INTEGER PRIMARY KEY, x DECIMAL)"
        let db4 = exec db3 "CREATE TABLE i (id INTEGER PRIMARY KEY, y INTEGER)"
        let db5 = exec db4 "INSERT INTO d VALUES (1, 1.0)"
        let db6 = exec db5 "INSERT INTO i VALUES (1, 1)"

        Assert.Equal<int64 array>(
            [| 1L |],
            idsOf db6 "SELECT id FROM d WHERE EXISTS (SELECT 1 FROM i WHERE i.y = d.x)"
        )

        // 内側のLEFT JOINとNULLも保つ
        let db7 = exec db6 "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db8 = exec db7 "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db9 = exec db8 "INSERT INTO a VALUES (1,1),(2,2)"
        let db10 = exec db9 "INSERT INTO b VALUES (1,1)"

        let _, leftRows =
            ok (
                execSql
                    db10
                    "SELECT id FROM a WHERE EXISTS (SELECT 1 FROM a AS x LEFT JOIN b AS y ON y.id = x.id WHERE y.k = a.k) ORDER BY id"
            )

        Assert.Equal<int64 array>([| 1L |], leftRows.Rows |> Array.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: 相関EXISTS / NOT EXISTSはセミ・アンチ結合へ書き換えられる`` () =
    withSession "exists-semi-anti" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,1,10),(2,2,NULL),(3,NULL,30),(4,4,3)"

        let ids sql =
            let _, rows = ok (execSql db2 sql)
            rows.Rows |> Array.map (fun r -> asInt r.[0])

        let planOf sql =
            let _, r = ok (execSql db2 ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        let hasNode (prefix: string) (lines: string array) =
            lines |> Array.exists (fun l -> l.Trim().StartsWith prefix)

        // 複数等値のEXISTSはハッシュのセミ結合になる
        let multiExists =
            "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k AND x.v = o.v)"

        let existsPlan = planOf multiExists
        Assert.True(hasNode "SemiJoin" existsPlan, sprintf "SemiJoin が計画に出ません: %A" existsPlan)
        Assert.Equal<int64 array>([| 1L; 4L |], ids multiExists)

        // NOT EXISTSはアンチ結合になる
        let multiNotExists =
            "SELECT id FROM t AS o WHERE NOT EXISTS (SELECT 1 FROM t AS x WHERE x.k = o.k AND x.v = o.v)"

        let antiPlan = planOf multiNotExists
        Assert.True(hasNode "AntiJoin" antiPlan, sprintf "AntiJoin が計画に出ません: %A" antiPlan)
        Assert.Equal<int64 array>([| 2L; 3L |], ids multiNotExists)

        // 非等値の相関は入れ子ループのセミ結合になる
        let rangeExists =
            "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.k > o.k)"

        let rangePlan = planOf rangeExists
        Assert.True(hasNode "SemiJoin(NestedLoop" rangePlan, sprintf "NestedLoop の SemiJoin が計画に出ません: %A" rangePlan)
        Assert.Equal<int64 array>([| 1L; 2L |], ids rangeExists)

        // 相関INは従来の集合経路のまま
        Assert.Equal<int64 array>(
            [| 1L; 4L |],
            ids "SELECT id FROM t AS o WHERE o.k IN (SELECT x.k FROM t AS x WHERE x.v = o.v)"
        )

        // 内側のLEFT JOINと複数等値（セミ結合）でもNULL拡張の意味が変わらない
        let db3 = exec db2 "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db4 = exec db3 "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db5 = exec db4 "INSERT INTO a VALUES (1,1),(2,2),(3,3)"
        let db6 = exec db5 "INSERT INTO b VALUES (1,1),(2,NULL)"

        let _, leftRows =
            ok (
                execSql
                    db6
                    "SELECT id FROM a WHERE EXISTS (SELECT 1 FROM a AS x LEFT JOIN b AS y ON y.id = x.id WHERE y.k = a.k AND x.id >= a.id)"
            )

        Assert.Equal<int64 array>([| 1L |], leftRows.Rows |> Array.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: スカラー相関集約はLeftJoin + Aggregateへ書き換えられる`` () =
    withSession "scalar-agg-decorrelation" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE emp (id INTEGER PRIMARY KEY, dept TEXT, salary INTEGER)"

        let db2 = exec db1 "CREATE TABLE dept (name TEXT PRIMARY KEY)"
        let db3 = exec db2 "INSERT INTO emp VALUES (1,'a',10),(2,'a',20),(3,'b',30)"
        let db4 = exec db3 "INSERT INTO dept VALUES ('a'),('b'),('c')"

        let planOf sql =
            let _, r = ok (execSql db4 ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        let maxSql =
            "SELECT d.name, (SELECT MAX(e.salary) FROM emp AS e WHERE e.dept = d.name) AS mx FROM dept AS d ORDER BY d.name"

        // 生成列は `__corr<n>_key` / `__corr<n>_val`（内部名）で、派生テーブルの集約と結合する。
        let plan = planOf maxSql
        Assert.True(plan |> Array.exists (fun l -> l.Trim().StartsWith "Join(LEFT"), sprintf "plan: %A" plan)
        Assert.True(plan |> Array.exists (fun l -> l.Contains "__corr0_key"), sprintf "plan: %A" plan)
        Assert.True(plan |> Array.exists (fun l -> l.Contains "__corr0_val"), sprintf "plan: %A" plan)
        Assert.True(plan |> Array.exists (fun l -> l.Trim() = "Derived"), sprintf "plan: %A" plan)
        Assert.True(plan |> Array.exists (fun l -> l.Contains "Aggregate"), sprintf "plan: %A" plan)

        // 2つ目のスカラーは別名（__corr1_*）になる。
        let multiPlan =
            planOf
                "SELECT d.name, (SELECT MAX(e.salary) FROM emp AS e WHERE e.dept = d.name) AS mx, (SELECT COUNT(*) FROM emp AS e WHERE e.dept = d.name) AS c FROM dept AS d"

        Assert.True(multiPlan |> Array.exists (fun l -> l.Contains "__corr1_val"), sprintf "plan: %A" multiPlan)

        let _, rows = ok (execSql db4 maxSql)
        Assert.Equal<int64>(20L, asInt rows.Rows.[0].[1])
        Assert.Equal<int64>(30L, asInt rows.Rows.[1].[1])

        match rows.Rows.[2].[1] with
        | SqlValue.Null -> ()
        | other -> failwithf "一致なしのスカラーは NULL であるべきです: %A" other

        // COUNTは一致なしで0（NULLではない）
        let _, counts =
            ok (
                execSql
                    db4
                    "SELECT d.name, (SELECT COUNT(*) FROM emp AS e WHERE e.dept = d.name) AS c FROM dept AS d ORDER BY d.name"
            )

        Assert.Equal<int64>(0L, asInt counts.Rows.[2].[1])

        // 同じ文に複数のスカラー集約（名前の衝突をしない）
        let _, multi =
            ok (
                execSql
                    db4
                    "SELECT d.name, (SELECT MAX(e.salary) FROM emp AS e WHERE e.dept = d.name) AS mx, (SELECT COUNT(*) FROM emp AS e WHERE e.dept = d.name) AS c FROM dept AS d ORDER BY d.name"
            )

        Assert.Equal<int64>(20L, asInt multi.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt multi.Rows.[0].[2])
        Assert.Equal<int64>(0L, asInt multi.Rows.[2].[2])

        // WHEREの中のスカラー集約も同じ
        let _, whereRows =
            ok (
                execSql
                    db4
                    "SELECT id FROM emp AS e WHERE e.salary > (SELECT AVG(x.salary) FROM emp AS x WHERE x.dept = e.dept) ORDER BY id"
            )

        Assert.Equal<int64 array>([| 2L |], whereRows.Rows |> Array.map (fun r -> asInt r.[0]))

        // 内側にHAVINGがある形は従来のApplyにフォールバックし、結果は同じ
        let _, havingRows =
            ok (
                execSql
                    db4
                    "SELECT COUNT(*) FROM dept AS d WHERE (SELECT MAX(e.salary) FROM emp AS e WHERE e.dept = d.name HAVING MAX(e.salary) > 100) IS NULL"
            )

        Assert.Equal<int64>(3L, asInt havingRows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 相関NOT INはNULL-awareアンチ結合へ書き換えられる`` () =
    withSession "correlated-not-in" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE emp (id INTEGER PRIMARY KEY, dept TEXT)"
        let db2 = exec db1 "INSERT INTO emp VALUES (1,'a'),(2,'a'),(3,'b'),(4,NULL),(5,'z')"

        let planOf sql =
            let _, r = ok (execSql db2 ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        let ids sql =
            let _, rows = ok (execSql db2 (sql + " ORDER BY id"))
            rows.Rows |> Array.map (fun r -> asInt r.[0])

        // 相関NOT INはアンチ結合になり、NULLの三値論理を保つ。
        let notInSql =
            "SELECT id FROM emp AS e WHERE e.dept NOT IN (SELECT x.dept FROM emp AS x WHERE x.id < e.id)"

        let plan = planOf notInSql
        Assert.True(plan |> Array.exists (fun l -> l.Trim().StartsWith "AntiJoin"), sprintf "plan: %A" plan)
        // e=1は空集合でTRUE、e=2は一致でFALSE、e=3はNULLを含まない不一致でTRUE、
        // e=4（左がNULL）とe=5（内側にNULLを含む）はUNKNOWNで落ちる。
        Assert.Equal<int64 array>([| 1L; 3L |], ids notInSql)

        // 内側が空になる外側行は、左がNULLでもTRUE（`NULL NOT IN (空集合)`）。
        Assert.Equal<int64 array>(
            [| 5L |],
            ids "SELECT id FROM emp AS e WHERE e.dept NOT IN (SELECT x.dept FROM emp AS x WHERE x.id > e.id)"
        )

        // 内側からNULLを除けば、左がNULLの行だけが落ちる。
        Assert.Equal<int64 array>(
            [| 3L; 5L |],
            ids
                "SELECT id FROM emp AS e WHERE e.dept NOT IN (SELECT x.dept FROM emp AS x WHERE x.id <> e.id AND x.dept IS NOT NULL)"
        )

        // `NOT (x IN (...))` も `x NOT IN (...)` と同じアンチ結合になる。
        Assert.Equal<int64 array>(
            [| 1L; 3L |],
            ids "SELECT id FROM emp AS e WHERE NOT (e.dept IN (SELECT x.dept FROM emp AS x WHERE x.id < e.id))"
        )

        // 相関が等値でない形もアンチ結合（入れ子ループ）で意味が同じ。
        Assert.Equal<int64 array>(
            [| 2L; 5L |],
            ids
                "SELECT id FROM emp AS e WHERE e.dept NOT IN (SELECT x.dept FROM emp AS x WHERE x.id > e.id AND x.id < e.id + 2)"
        ))

[<Fact>]
let ``SqlReference: 非等値相関のNOT INはまとめて照合しても三値論理を保つ`` () =
    withSession "not-in-nested-hash" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE ck (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO ck VALUES (1,10),(2,20),(3,30),(4,10)"

        let ids db sql =
            let _, rows = ok (execSql db (sql + " ORDER BY id"))
            rows.Rows |> Array.map (fun r -> asInt r.[0])

        let sql =
            "SELECT id FROM ck AS o WHERE o.v NOT IN (SELECT x.v FROM ck AS x WHERE x.id <> o.id)"

        // o.v=10は別行に同じ値があるので落ち、20と30は残る。
        Assert.Equal<int64 array>([| 2L; 3L |], ids db2 sql)

        // 内側にNULLが入ると、残る外側行は無い（UNKNOWN）。
        let db3 = exec db2 "INSERT INTO ck VALUES (5,NULL)"
        Assert.Equal<int64 array>([||], ids db3 sql)

        // 内側が空になるなら、左がNULLでもNOT INはTRUE。
        let db4 = exec db0 "CREATE TABLE one (id INTEGER PRIMARY KEY, v INTEGER)"
        let db5 = exec db4 "INSERT INTO one VALUES (1,NULL)"

        let _, rows =
            ok (execSql db5 "SELECT id FROM one AS o WHERE o.v NOT IN (SELECT x.v FROM one AS x WHERE x.id <> o.id)")

        Assert.Equal<int64 array>([| 1L |], rows.Rows |> Array.map (fun r -> asInt r.[0])))

[<Fact>]
let ``SqlReference: 式を含む等値JOINはハッシュ結合で同じ結果を返す`` () =
    withSession "expr-hash-join" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE l (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE r (id INTEGER PRIMARY KEY, v INTEGER)"
        let db3 = exec db2 "INSERT INTO l VALUES (1,10),(2,20),(3,NULL),(4,10),(5,30)"
        let db4 = exec db3 "INSERT INTO r VALUES (1,0),(2,10),(3,NULL),(4,0)"

        let count db sql =
            let _, rows = ok (execSql db sql)
            asInt rows.Rows.[0].[0]

        let planOf db sql =
            let _, rows = ok (execSql db ("EXPLAIN " + sql))
            rows.Rows |> Array.map (fun row -> asText row.[0])

        let sql = "SELECT COUNT(*) FROM l JOIN r ON l.v = r.v + 10"
        let plan = planOf db4 sql

        Assert.True(
            plan |> Array.exists (fun line -> line.Trim().StartsWith "Join(INNER, HashJoin"),
            sprintf "plan: %A" plan
        )

        // 式が右側でも左側でも、式キーでハッシュ結合する。
        Assert.Equal<int64>(5L, count db4 sql)
        Assert.Equal<int64>(5L, count db4 "SELECT COUNT(*) FROM l JOIN r ON r.v + 10 = l.v")
        Assert.Equal<int64>(5L, count db4 "SELECT COUNT(*) FROM l JOIN r ON l.v + 10 = r.v + 20")
        Assert.Equal<int64>(5L, count db4 "SELECT COUNT(*) FROM l JOIN r ON l.v = r.v + 10.0")
        // 残差の連言も評価する。
        Assert.Equal<int64>(1L, count db4 "SELECT COUNT(*) FROM l JOIN r ON l.v = r.v + 10 AND l.id > r.id")
        // LEFT JOINは一致5行 + NULL拡張2行（l.id=3と5）。
        Assert.Equal<int64>(7L, count db4 "SELECT COUNT(*) FROM l LEFT JOIN r ON l.v = r.v + 10")

        // 右を大きくしてANALYZEし、左buildのハッシュ結合も式キーで動くことを確認する。
        let db5 = exec db4 "INSERT INTO r VALUES (5,100),(6,101),(7,102),(8,103)"
        let db6 = exec db5 "ANALYZE l"
        let db7 = exec db6 "ANALYZE r"
        let buildLeftPlan = planOf db7 sql

        Assert.True(
            buildLeftPlan |> Array.exists (fun line -> line.Contains "HashJoin(left)"),
            sprintf "plan: %A" buildLeftPlan
        )

        Assert.Equal<int64>(5L, count db7 sql))

[<Fact>]
let ``SqlReference: 式キーのハッシュ結合は退避しても同じ結果を返す`` () =
    withTightMemory "expr-hash-join-spill" (fun session ->
        ok (session.Execute "CREATE TABLE l (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        ok (session.Execute "CREATE TABLE r (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        let leftValues = [ for i in 1..60 -> sprintf "(%d, 7)" i ] |> String.concat ", "
        let rightValues = [ for i in 1..60 -> sprintf "(%d, 6)" i ] |> String.concat ", "
        ok (session.Execute(sprintf "INSERT INTO l VALUES %s" leftValues)) |> ignore
        ok (session.Execute(sprintf "INSERT INTO r VALUES %s" rightValues)) |> ignore

        // 全部同じキーなので再分割しても分かれず、入れ子ループのフォールバックになる。
        let r = ok (session.Execute "SELECT COUNT(*) FROM l JOIN r ON l.v = r.v + 1")
        Assert.Equal<int64>(3600L, asInt r.Rows.[0].[0])

        let none = ok (session.Execute "SELECT COUNT(*) FROM l JOIN r ON l.v = r.v + 100")
        Assert.Equal<int64>(0L, asInt none.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: SELECT句とOR配下の相関サブクエリはマーク結合になる`` () =
    withSession "mark-join" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE emp (id INTEGER PRIMARY KEY, dept TEXT, salary INTEGER)"

        let db2 =
            exec db1 "INSERT INTO emp VALUES (1,'a',10),(2,'a',20),(3,'b',30),(4,NULL,40),(5,'z',50)"

        let planOf sql =
            let _, r = ok (execSql db2 ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        let textOf (v: SqlValue) =
            match v with
            | SqlValue.Bool true -> "TRUE"
            | SqlValue.Bool false -> "FALSE"
            | SqlValue.Null -> "NULL"
            | other -> failwithf "BOOLEAN ではありません: %A" other

        // SELECT句のINはMarkJoinになる。
        let inSql =
            "SELECT id, e.dept IN (SELECT x.dept FROM emp AS x WHERE x.id <> e.id) AS m FROM emp AS e ORDER BY id"

        let plan = planOf inSql
        Assert.True(plan |> Array.exists (fun l -> l.Trim().StartsWith "MarkJoin"), sprintf "plan: %A" plan)

        let _, rows = ok (execSql db2 inSql)

        Assert.Equal<string list>(
            [ "TRUE"; "TRUE"; "NULL"; "NULL"; "NULL" ],
            rows.Rows |> Array.map (fun r -> textOf r.[1]) |> Array.toList
        )

        // NOT (x IN (...)) はマーカーの否定（NULLはNULLのまま）。
        let _, negated =
            ok (
                execSql
                    db2
                    "SELECT id, NOT (e.dept IN (SELECT x.dept FROM emp AS x WHERE x.id <> e.id)) AS m FROM emp AS e ORDER BY id"
            )

        Assert.Equal<string list>(
            [ "FALSE"; "FALSE"; "NULL"; "NULL"; "NULL" ],
            negated.Rows |> Array.map (fun r -> textOf r.[1]) |> Array.toList
        )

        // 非等値のEXISTSは2値マーカー（NULLにはならない）。
        let existsSql =
            "SELECT id, EXISTS (SELECT 1 FROM emp AS x WHERE x.salary > e.salary) AS m FROM emp AS e ORDER BY id"

        let existsPlan = planOf existsSql

        Assert.True(
            existsPlan |> Array.exists (fun l -> l.Trim().StartsWith "MarkJoin"),
            sprintf "plan: %A" existsPlan
        )

        let _, existsRows = ok (execSql db2 existsSql)

        Assert.Equal<string list>(
            [ "TRUE"; "TRUE"; "TRUE"; "TRUE"; "FALSE" ],
            existsRows.Rows |> Array.map (fun r -> textOf r.[1]) |> Array.toList
        )

        // WHEREのOR配下でもマーク結合になり、行は落ちない。
        let _, orRows =
            ok (
                execSql
                    db2
                    "SELECT id FROM emp AS e WHERE e.id = 5 OR EXISTS (SELECT 1 FROM emp AS x WHERE x.dept = e.dept AND x.id = 99) ORDER BY id"
            )

        Assert.Equal<int64 array>([| 5L |], orRows.Rows |> Array.map (fun r -> asInt r.[0]))

        // CASEの中でも使える。
        let _, caseRows =
            ok (
                execSql
                    db2
                    "SELECT id, CASE WHEN EXISTS (SELECT 1 FROM emp AS x WHERE x.salary > e.salary) THEN 1 ELSE 0 END AS f FROM emp AS e ORDER BY id"
            )

        Assert.Equal<int64 list>(
            [ 1L; 1L; 1L; 1L; 0L ],
            caseRows.Rows |> Array.map (fun r -> asInt r.[1]) |> Array.toList
        )

        // 式中の等値はマーク結合のハッシュキーにせず、入れ子ループで正しく判定する。
        let _, exprMarkRows =
            ok (
                execSql
                    db2
                    "SELECT id, EXISTS (SELECT 1 FROM emp AS x WHERE x.salary + 10 = e.salary) AS m FROM emp AS e ORDER BY id"
            )

        Assert.Equal<string list>(
            [ "FALSE"; "TRUE"; "TRUE"; "TRUE"; "TRUE" ],
            exprMarkRows.Rows |> Array.map (fun r -> textOf r.[1]) |> Array.toList
        ))

[<Fact>]
let ``SqlReference: decorrelationの有無で相関サブクエリの結果が一致する`` () =
    let queries =
        [
            // EXISTS / NOT EXISTS（内側が空・全NULL・複合キー）
            "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM e AS x WHERE x.k = o.k) ORDER BY id"
            "SELECT id FROM t AS o WHERE NOT EXISTS (SELECT 1 FROM n AS x WHERE x.k = o.k) ORDER BY id"
            "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM c AS x WHERE x.k1 = o.k1 AND x.k2 = o.k2) ORDER BY id"
            "SELECT id FROM t AS o WHERE NOT EXISTS (SELECT 1 FROM c AS x WHERE x.k1 = o.k1) ORDER BY id"
            // 型違い（INTEGERとDECIMAL）の等値
            "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM d AS x WHERE x.v = o.v) ORDER BY id"
            // スカラー集約（空グループのNULL / COUNTの0）
            "SELECT id, (SELECT MAX(x.v) FROM c AS x WHERE x.k1 = o.k1) AS mx FROM t AS o ORDER BY id"
            "SELECT id, (SELECT COUNT(*) FROM c AS x WHERE x.k1 = o.k1) AS c FROM t AS o ORDER BY id"
            "SELECT id, (SELECT SUM(x.v) FROM c AS x WHERE x.k1 = o.k1) AS s FROM t AS o ORDER BY id"
            // 正のINとNOT IN
            "SELECT id FROM t AS o WHERE o.k IN (SELECT x.k FROM c AS x WHERE x.k1 = o.k1) ORDER BY id"
            "SELECT id FROM t AS o WHERE o.k NOT IN (SELECT x.k FROM c AS x WHERE x.k1 = o.k1) ORDER BY id"
            "SELECT id FROM t AS o WHERE o.k NOT IN (SELECT x.k FROM c AS x WHERE x.k1 = o.k1 AND x.k IS NOT NULL) ORDER BY id"
            // WHERE / ORDER BYの中のスカラー
            "SELECT id FROM t AS o WHERE (SELECT MAX(x.v) FROM c AS x WHERE x.k1 = o.k1) > 15 ORDER BY id"
            "SELECT id FROM t AS o ORDER BY (SELECT COUNT(*) FROM c AS x WHERE x.k1 = o.k1), id"
            // SELECT句・OR配下のマーク結合（INとEXISTS）
            "SELECT id, o.k IN (SELECT x.k FROM c AS x WHERE x.k1 = o.k1) AS m FROM t AS o ORDER BY id"
            "SELECT id, NOT (o.k IN (SELECT x.k FROM c AS x WHERE x.k1 = o.k1)) AS m FROM t AS o ORDER BY id"
            "SELECT id, EXISTS (SELECT 1 FROM c AS x WHERE x.v > o.v) AS m FROM t AS o ORDER BY id"
            "SELECT id FROM t AS o WHERE o.id = 1 OR EXISTS (SELECT 1 FROM c AS x WHERE x.k1 = o.k1) ORDER BY id"
            // 非等値相関のマーク結合（INのキーでハッシュを引く経路）
            "SELECT id, o.k IN (SELECT x.k FROM c AS x WHERE x.k1 <> o.k1) AS m FROM t AS o ORDER BY id"
            "SELECT id, EXISTS (SELECT 1 FROM c AS x WHERE x.v <> o.v) AS m FROM t AS o ORDER BY id"
            // 型違い（INTEGERとDECIMAL）のINマーカー
            "SELECT id, o.v IN (SELECT x.v FROM d AS x WHERE x.id > o.id) AS m FROM t AS o ORDER BY id"
        ]

    withDbHost "decorrelation-diff" (fun host owner ->
        let onSession = Session.Create(host, SessionOptions.Default, false)

        let offSession =
            Session.Create(
                host,
                { SessionOptions.Default with
                    Decorrelate = false
                },
                false
            )

        try
            let seed =
                [
                    "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, k1 INTEGER, k2 TEXT, v INTEGER)"
                    "INSERT INTO t VALUES (1,1,1,'a',10),(2,2,1,'b',20),(3,NULL,2,'a',30),(4,4,3,'c',NULL),(5,5,9,'z',50)"
                    "CREATE TABLE e (id INTEGER PRIMARY KEY, k INTEGER)"
                    "CREATE TABLE n (id INTEGER PRIMARY KEY, k INTEGER)"
                    "INSERT INTO n VALUES (1,NULL),(2,NULL)"
                    "CREATE TABLE c (id INTEGER PRIMARY KEY, k1 INTEGER, k2 TEXT, k INTEGER, v INTEGER)"
                    "INSERT INTO c VALUES (1,1,'a',1,15),(2,1,'a',NULL,25),(3,2,'b',2,NULL),(4,2,'b',4,35)"
                    "CREATE TABLE d (id INTEGER PRIMARY KEY, v DECIMAL)"
                    "INSERT INTO d VALUES (1, CAST(10 AS DECIMAL)),(2, CAST(20 AS DECIMAL)),(3, CAST(NULL AS DECIMAL))"
                    "CREATE INDEX ix_c_k1 ON c (k1)"
                    "CREATE INDEX ix_c_v ON c (v)"
                ]

            for sql in seed do
                ok (onSession.Execute sql) |> ignore

            let rowsOf (s: Session) (sql: string) =
                (ok (s.Execute sql)).Rows
                |> Array.map (fun row -> SqlLiteral.toSqlLiteral row.[0])

            // 行を丸ごと比べる（列数・順序も含む）。
            let shapeOf (s: Session) (sql: string) =
                let r = ok (s.Execute sql)

                Array.append [| sprintf "cols=%d" r.Columns.Length |] r.Columns
                |> Array.append [| r.Rows.Length |> sprintf "rows=%d" |]

            let textOf (s: Session) (sql: string) =
                let r = ok (s.Execute sql)

                [|
                    yield "cols=" + String.concat "," r.Columns
                    yield "rows=" + string r.Rows.Length
                    for row in r.Rows do
                        yield row |> Array.map SqlLiteral.toSqlLiteral |> String.concat ","
                |]

            // どちらのセッションも同じデータを見ていることを確かめる
            // （両方0行で一致しても意味がない）。
            Assert.Equal<string array>([| "cols=COUNT(*)"; "rows=1"; "5" |], textOf onSession "SELECT COUNT(*) FROM t")

            Assert.Equal<string array>(
                textOf onSession "SELECT COUNT(*) FROM t",
                textOf offSession "SELECT COUNT(*) FROM t"
            )

            for sql in queries do
                Assert.Equal<string array>(textOf onSession sql, textOf offSession sql)
                ignore (shapeOf onSession sql)
                ignore (rowsOf offSession sql)

            // 索引の有無でも結果は変わらない（同じ文を索引なしの別スキーマで比べる）。
            ok (
                onSession.Execute "CREATE TABLE c2 (id INTEGER PRIMARY KEY, k1 INTEGER, k2 TEXT, k INTEGER, v INTEGER)"
            )
            |> ignore

            ok (onSession.Execute "INSERT INTO c2 SELECT id, k1, k2, k, v FROM c") |> ignore

            Assert.Equal<string array>(
                textOf
                    onSession
                    "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM c AS x WHERE x.k1 = o.k1) ORDER BY id",
                textOf
                    onSession
                    "SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM c2 AS x WHERE x.k1 = o.k1) ORDER BY id"
            )
        finally
            offSession.Close() |> ignore
            onSession.Close() |> ignore
            owner |> ignore)

[<Fact>]
let ``SqlReference: 正の相関INはセミ結合へ、NOT INはNULL-awareアンチ結合へ書き換えられる`` () =
    withSession "in-semi-join" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE emp (id INTEGER PRIMARY KEY, dept TEXT, salary INTEGER)"

        let db2 = exec db1 "INSERT INTO emp VALUES (1,'a',10),(2,'a',20),(3,'b',30)"

        let planOf sql =
            let _, r = ok (execSql db2 ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        let inSql =
            "SELECT id FROM emp AS e WHERE e.dept IN (SELECT x.dept FROM emp AS x WHERE x.salary > e.salary)"

        let plan = planOf inSql
        Assert.True(plan |> Array.exists (fun l -> l.Trim().StartsWith "SemiJoin"), sprintf "plan: %A" plan)

        let _, rows = ok (execSql db2 (inSql + " ORDER BY id"))
        Assert.Equal<int64 array>([| 1L |], rows.Rows |> Array.map (fun r -> asInt r.[0]))

        // NOT INはSemiJoinではなくNULL-awareなAntiJoinになる
        let notInSql =
            "SELECT COUNT(*) FROM emp AS e WHERE e.dept NOT IN (SELECT x.dept FROM emp AS x WHERE x.salary > e.salary)"

        let notInPlan = planOf notInSql
        Assert.False(notInPlan |> Array.exists (fun l -> l.Contains "SemiJoin"), sprintf "plan: %A" notInPlan)
        Assert.True(notInPlan |> Array.exists (fun l -> l.Contains "AntiJoin"), sprintf "plan: %A" notInPlan)

        let _, cnt = ok (execSql db2 notInSql)
        Assert.Equal<int64>(2L, asInt cnt.Rows.[0].[0])

        // 内側にNULLを含むNOT INはUNKNOWNになり0行（三値論理を保つ）
        let db3 = exec db2 "INSERT INTO emp VALUES (4, NULL, 40)"

        let _, nullCnt =
            ok (execSql db3 "SELECT COUNT(*) FROM emp AS e WHERE e.dept NOT IN (SELECT x.dept FROM emp AS x)")

        Assert.Equal<int64>(0L, asInt nullCnt.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 退避した右を持つセミ・アンチ結合も同じ結果を返す`` () =
    withTightMemory "exists-semi-spill" (fun session ->
        ok (session.Execute "CREATE TABLE big (id INTEGER PRIMARY KEY, k INTEGER)")
        |> ignore

        let values =
            [ for i in 1..200 -> sprintf "(%d, %d)" i (i % 7) ] |> String.concat ", "

        ok (session.Execute(sprintf "INSERT INTO big VALUES %s" values)) |> ignore

        let count sql =
            let r = ok (session.Execute sql)
            asInt r.Rows.[0].[0]

        // 右（同表）が作業メモリを超えて退避しても、左ブロックごとの走査で同じ結果になる
        Assert.Equal<int64>(
            200L,
            count
                "SELECT COUNT(*) FROM big AS o WHERE EXISTS (SELECT 1 FROM big AS x WHERE x.k = o.k AND x.id <> o.id)"
        )

        Assert.Equal<int64>(
            0L,
            count
                "SELECT COUNT(*) FROM big AS o WHERE NOT EXISTS (SELECT 1 FROM big AS x WHERE x.k = o.k AND x.id <> o.id)"
        ))

[<Fact>]
let ``SqlReference: 型が違うINマーカーもキーで引く`` () =
    withSession "mark-join-mixed-types" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE o (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE d (id INTEGER PRIMARY KEY, k INTEGER, v DECIMAL)"
        let db3 = exec db2 "INSERT INTO o VALUES (0,999),(1,10),(2,20),(3,NULL),(4,30)"

        let db4 =
            exec
                db3
                "INSERT INTO d VALUES (1,10,CAST(100 AS DECIMAL)),(2,5,CAST(10 AS DECIMAL)),(3,2,NULL),(4,0,CAST(200 AS DECIMAL))"

        let planOf sql =
            let _, r = ok (execSql db4 ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        let markers sql =
            let _, r = ok (execSql db4 sql)

            r.Rows
            |> Array.map (fun row ->
                match row.[1] with
                | SqlValue.Bool true -> "TRUE"
                | SqlValue.Bool false -> "FALSE"
                | SqlValue.Null -> "NULL"
                | other -> failwithf "BOOLEAN ではありません: %A" other)

        let inSql =
            "SELECT o.id, o.v IN (SELECT d.v FROM d WHERE d.k > o.id) AS m FROM o ORDER BY o.id"

        // INTEGERとDECIMALが混ざっても、正規化キー（`keyNormalize`）でハッシュを引く。
        let plan = planOf inSql
        Assert.True(plan |> Array.exists (fun l -> l.Contains "HashJoin(in)"), sprintf "plan: %A" plan)
        Assert.Equal<string array>([| "NULL"; "TRUE"; "FALSE"; "NULL"; "FALSE" |], markers inSql))

[<Fact>]
let ``SqlReference: EXPLAINは派生テーブルと集合演算の行数を内側の統計で見積る`` () =
    withSession "derived-estimate" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db3, _ = ok (execSql db2 "INSERT INTO a VALUES (1,1),(2,2),(3,3)")

        let db4, _ =
            ok (execSql db3 "INSERT INTO b VALUES (1,1),(2,2),(3,3),(4,4),(5,5),(6,6)")

        let db5, _ = ok (execSql db4 "ANALYZE")

        let planOf sql =
            let _, r = ok (execSql db5 ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        // 派生テーブルの行数は内側（別名の統計）で見積る。以前は `inf` だった。
        let derived = planOf "SELECT q.id FROM (SELECT id FROM a) AS q"
        Assert.True(derived |> Array.exists (fun l -> l.Contains "Derived rows=3"), sprintf "plan: %A" derived)

        // 集合演算は枝の合計。
        let unionPlan = planOf "SELECT COUNT(*) FROM a UNION ALL SELECT COUNT(*) FROM b"
        Assert.True(unionPlan |> Array.exists (fun l -> l.Contains "UnionAll rows=2"), sprintf "plan: %A" unionPlan))

[<Fact>]
let ``SqlReference: DMLは候補を集めてから適用するので文内の更新は見えない`` () =
    // `UPDATE` / `DELETE` は候補行を文の開始時点の状態で評価してから書き込む。
    // 自己参照のサブクエリも先行行の更新を見ない（候補絞り込みの前提）。
    withSession "dml-self-reference" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,5,0),(2,6,0)"

        let _, r =
            ok (
                execSql
                    db2
                    "UPDATE t SET k = 6, v = 9 WHERE v = 0 AND EXISTS (SELECT 1 FROM t AS x WHERE x.k = 6 AND x.id <> t.id)"
            )

        Assert.Equal<int64>(1L, r.RowsAffected)

        let _, rows = ok (execSql db2 "SELECT id, k, v FROM t ORDER BY id")
        // id=1はid=2のk=6に一致して更新される。
        // id=2のWHEREは文の開始時点で評価され、id=1の更新後に見ることはない。
        Assert.Equal<string array>(
            [| "1,6,9"; "2,6,0" |],
            rows.Rows
            |> Array.map (fun row -> row |> Array.map SqlLiteral.toSqlLiteral |> String.concat ",")
        ))

[<Fact>]
let ``SqlReference: DMLの相関サブクエリはdecorrelationの有無で結果が変わらない`` () =
    // 候補走査をセミ/アンチ結合で絞っても、WHEREは行ごとに再評価される（INV-48）。
    // 自己参照は文内の先行行の更新が見えるので絞らない。
    let statements =
        [
            "DELETE FROM t WHERE EXISTS (SELECT 1 FROM u WHERE u.k = t.k)"
            "UPDATE t SET v = 7 WHERE t.k IN (SELECT u.k FROM u)"
            "UPDATE t SET v = 1 WHERE v = 0 AND EXISTS (SELECT 1 FROM t AS x WHERE x.k = t.k AND x.v = 1)"
            "DELETE FROM t WHERE NOT EXISTS (SELECT 1 FROM u WHERE u.k = t.k)"
            "UPDATE t SET v = v + (SELECT MAX(u.k) FROM u WHERE u.k = t.k)"
            "DELETE FROM t WHERE t.k IN (SELECT u.k FROM u) OR t.id = 5"
            // 自己参照（候補を集めてから適用するので絞ってよい）
            "UPDATE t SET v = v + 1 WHERE v = 0 AND EXISTS (SELECT 1 FROM t AS x WHERE x.k = t.k AND x.id <> t.id)"
            // 絞る連言と行ごとに評価する連言が混ざる
            "DELETE FROM t WHERE v = 0 AND NOT EXISTS (SELECT 1 FROM u WHERE u.k = t.k)"
        ]

    let seed =
        [
            "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
            "CREATE TABLE u (id INTEGER PRIMARY KEY, k INTEGER)"
            "INSERT INTO u VALUES (1,1),(2,3)"
            "INSERT INTO t VALUES (1,1,1),(2,1,0),(3,2,0),(4,3,0),(5,NULL,0),(6,4,1)"
        ]

    let runOffline () =
        let store = openStoreWith "" (memoryEngine ())

        let session =
            ok (Session.OpenWithStore("mem:" + System.Guid.NewGuid().ToString "N", SessionOptions.Default, store))

        session

    let sessionOn = runOffline ()

    let sessionOff =
        let store = openStoreWith "" (memoryEngine ())

        ok (
            Session.OpenWithStore(
                "mem:" + System.Guid.NewGuid().ToString "N",
                { SessionOptions.Default with
                    Decorrelate = false
                },
                store
            )
        )

    try
        for sql in seed do
            ok (sessionOn.Execute sql) |> ignore
            ok (sessionOff.Execute sql) |> ignore

        let state (s: Session) =
            let r = ok (s.Execute "SELECT id, k, v FROM t ORDER BY id")

            r.Rows
            |> Array.map (fun row -> row |> Array.map SqlLiteral.toSqlLiteral |> String.concat ",")

        for sql in statements do
            ok (sessionOn.Execute sql) |> ignore
            ok (sessionOff.Execute sql) |> ignore
            Assert.Equal<string array>(state sessionOff, state sessionOn)
    finally
        ok (sessionOn.Close()) |> ignore
        ok (sessionOff.Close()) |> ignore

[<Fact>]
let ``SqlReference: 型が違う相関INはセミ結合でハッシュになる`` () =
    withSession "semi-mixed-types" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE o (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE d (id INTEGER PRIMARY KEY, k INTEGER, v DECIMAL)"
        let db3 = exec db2 "INSERT INTO o VALUES (0,9),(1,10),(2,20),(3,30),(4,40)"

        let db4 =
            exec
                db3
                "INSERT INTO d VALUES (1,10,CAST(100 AS DECIMAL)),(2,5,CAST(10 AS DECIMAL)),(3,2,NULL),(4,0,CAST(200 AS DECIMAL))"

        let sql =
            "SELECT o.id FROM o WHERE o.v IN (SELECT d.v FROM d WHERE d.k <> o.id) ORDER BY o.id"

        let _, plan = ok (execSql db4 ("EXPLAIN " + sql))
        let planText = plan.Rows |> Array.map (fun row -> asText row.[0])
        // 相関は非等値で、キーの型はINTEGERとDECIMAL。
        // 同型でなくても正規化キーでハッシュ結合にする。
        Assert.True(planText |> Array.exists (fun l -> l.Contains "SemiJoin(HashJoin"), sprintf "plan: %A" planText)

        let _, rows = ok (execSql db4 sql)
        Assert.Equal<int64 array>([| 1L |], rows.Rows |> Array.map (fun row -> asInt row.[0])))

[<Fact>]
let ``SqlReference: 統計がある相関セミ結合は索引で引く`` () =
    withSession "semi-index-nested-loop" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE o (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE d (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
        let db3 = exec db2 "INSERT INTO o VALUES (0,9),(1,10),(2,20),(3,30),(4,40)"
        let db4 = exec db3 "INSERT INTO d VALUES (1,10,5),(2,10,0),(3,2,7),(4,30,1)"

        let sql =
            "SELECT o.id FROM o WHERE EXISTS (SELECT 1 FROM d WHERE d.k = o.id AND d.id < o.v) ORDER BY o.id"

        let planOf (s: Session) =
            let _, r = ok (execSql s ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        let idsOf (s: Session) =
            let _, r = ok (execSql s sql)
            r.Rows |> Array.map (fun row -> asInt row.[0])

        // 索引が無ければ右をbuildするハッシュ結合。
        Assert.True(
            planOf db4 |> Array.exists (fun l -> l.Contains "SemiJoin(HashJoin"),
            sprintf "plan: %A" (planOf db4)
        )

        Assert.Equal<int64 array>([| 2L |], idsOf db4)

        let db5 = exec db4 "CREATE INDEX ix_d_k ON d (k)"
        let db6 = exec db5 "ANALYZE"

        // 索引と統計があれば、相関キーで1行ずつ引く（右をbuildしない）。
        Assert.True(
            planOf db6
            |> Array.exists (fun l -> l.Contains "SemiJoin(IndexNestedLoop(ix_d_k)"),
            sprintf "plan: %A" (planOf db6)
        )

        let indexed = idsOf db6
        Assert.Equal<int64 array>([| 2L |], indexed)

        // 索引を落とすとハッシュへ戻り、結果は同じ。
        let db7 = exec db6 "DROP INDEX ix_d_k"
        Assert.Equal<int64 array>(indexed, idsOf db7))

[<Fact>]
let ``SqlReference: 退避した右を持つマーク結合も同じ結果を返す`` () =
    withTightMemory "mark-join-spill" (fun session ->
        ok (session.Execute "CREATE TABLE big (id INTEGER PRIMARY KEY, k INTEGER)")
        |> ignore

        let values =
            [ for i in 1..200 -> sprintf "(%d, %d)" i (i % 7) ] |> String.concat ", "

        ok (session.Execute(sprintf "INSERT INTO big VALUES %s" values)) |> ignore

        let markers sql =
            let r = ok (session.Execute sql)

            r.Rows
            |> Array.map (fun row ->
                match row.[1] with
                | SqlValue.Bool true -> "TRUE"
                | SqlValue.Bool false -> "FALSE"
                | SqlValue.Null -> "NULL"
                | other -> failwithf "BOOLEAN ではありません: %A" other)

        // 右（同表）が作業メモリを超えて退避しても、ブロック単位の走査で同じマーカーになる。
        Assert.Equal<string array>(
            [| for _ in 1..200 -> "TRUE" |],
            markers "SELECT o.id, o.k IN (SELECT x.k FROM big AS x WHERE x.id = o.id) AS m FROM big AS o ORDER BY o.id"
        )

        // 相関が非等値（キー引きの経路）でも、退避した右は同じ結果になる。
        Assert.Equal<string array>(
            [| for _ in 1..200 -> "FALSE" |],
            markers
                "SELECT o.id, o.k IN (SELECT x.k FROM big AS x WHERE x.id = o.id + 1000) AS m FROM big AS o ORDER BY o.id"
        ))

[<Fact>]
let ``SqlReference: 非等値相関のINマーカーはキーで引く`` () =
    withSession "mark-join-keyed" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE o (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE i (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
        let db3 = exec db2 "INSERT INTO o VALUES (0,999),(1,10),(2,20),(3,NULL),(4,30)"
        let db4 = exec db3 "INSERT INTO i VALUES (1,10,100),(2,5,10),(3,2,NULL),(4,0,200)"

        let planOf sql =
            let _, r = ok (execSql db4 ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        let markers sql =
            let _, r = ok (execSql db4 sql)

            r.Rows
            |> Array.map (fun row ->
                match row.[1] with
                | SqlValue.Bool true -> "TRUE"
                | SqlValue.Bool false -> "FALSE"
                | SqlValue.Null -> "NULL"
                | other -> failwithf "BOOLEAN ではありません: %A" other)

        let inSql =
            "SELECT o.id, o.v IN (SELECT i.v FROM i WHERE i.k > o.id) AS m FROM o ORDER BY o.id"

        // 相関（i.k > o.id）は非等値だが、INのキー（o.v = i.v）が同型なのでハッシュで引く。
        let plan = planOf inSql
        Assert.True(plan |> Array.exists (fun l -> l.Contains "HashJoin(in)"), sprintf "plan: %A" plan)
        // 内側にNULLがある不一致はNULL、左辺がNULLで集合が空でなければNULL。
        Assert.Equal<string array>([| "NULL"; "TRUE"; "FALSE"; "NULL"; "FALSE" |], markers inSql)

        // 内側が空なら左辺がNULLでもFALSE。
        Assert.Equal<string array>(
            [| "FALSE"; "FALSE"; "FALSE"; "FALSE"; "FALSE" |],
            markers "SELECT o.id, o.v IN (SELECT i.v FROM i WHERE i.k > o.id + 100) AS m FROM o ORDER BY o.id"
        )

        // 否定はマーカーの否定（NULLはNULLのまま）。
        Assert.Equal<string array>(
            [| "NULL"; "FALSE"; "TRUE"; "NULL"; "TRUE" |],
            markers "SELECT o.id, NOT (o.v IN (SELECT i.v FROM i WHERE i.k > o.id)) AS m FROM o ORDER BY o.id"
        ))

[<Fact>]
let ``SqlReference: UNION ALLの枝を持つ相関サブクエリは枝ごとに外側参照を判定する`` () =
    // 枝2に外側と同じ名前の別名（o）があると、全枝の入力を連結したスキーマでは
    // 枝1のo.idを「内側」と誤判定し、実行時にNameErrorになっていた。
    withSession "correlated-union-branches" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "CREATE TABLE u (id INTEGER PRIMARY KEY)"
        let db3, _ = ok (execSql db2 "INSERT INTO t VALUES (1),(2)")
        let db4, _ = ok (execSql db3 "INSERT INTO u VALUES (1),(2)")

        let ids sql =
            let _, rows = ok (execSql db4 sql)
            rows.Rows |> Array.map (fun row -> asInt row.[0])

        let inRows =
            ids
                "SELECT o.id FROM t AS o WHERE o.id IN (SELECT x.id FROM u AS x WHERE x.id = o.id UNION ALL SELECT o.id FROM u AS o WHERE o.id = 2) ORDER BY o.id"

        Assert.Equal<int64 array>([| 1L; 2L |], inRows)

        let existsRows =
            ids
                "SELECT o.id FROM t AS o WHERE EXISTS (SELECT 1 FROM u AS x WHERE x.id = o.id UNION ALL SELECT 1 FROM u AS o WHERE o.id = 100) ORDER BY o.id"

        Assert.Equal<int64 array>([| 1L; 2L |], existsRows)

        // UNION / INTERSECTの項（優先順位で入れ子になる）でも枝ごとの入力スキーマで判定する。
        let unionRows =
            ids
                "SELECT o.id FROM t AS o WHERE o.id IN (SELECT x.id FROM u AS x WHERE x.id = o.id UNION SELECT o.id FROM u AS o WHERE o.id = 2) ORDER BY o.id"

        Assert.Equal<int64 array>([| 1L; 2L |], unionRows)

        let intersectRows =
            ids
                "SELECT o.id FROM t AS o WHERE o.id IN (SELECT x.id FROM u AS x WHERE x.id = o.id INTERSECT SELECT o.id FROM u AS o WHERE o.id = 2) ORDER BY o.id"

        Assert.Equal<int64 array>([| 2L |], intersectRows))

[<Fact>]
let ``SqlReference: 相関サブクエリの未対応形`` () =
    withSession "correlated-errors" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20)"

        // LIMIT / OFFSETは外側の行を持たない
        expectErrorKind
            ErrorKind.SyntaxError
            "LIMIT の相関サブクエリ"
            (execSql db2 "SELECT id FROM t AS o LIMIT (SELECT o.id FROM t AS x)")

        // 集約後のSELECT / HAVING / ORDER BYも外側の行を持たない
        expectErrorKind
            ErrorKind.SyntaxError
            "集約クエリの SELECT の相関サブクエリ"
            (execSql db2 "SELECT (SELECT MAX(x.v) FROM t AS x WHERE x.v = o.v) FROM t AS o GROUP BY o.id")

        // GROUP BYも外側の行を持たない
        expectErrorKind
            ErrorKind.SyntaxError
            "GROUP BY の相関サブクエリ"
            (execSql db2 "SELECT o.id FROM t AS o GROUP BY (SELECT x.v FROM t AS x WHERE x.id = o.id)")

        // 相関スカラーが外側行ごとに2行以上を返す
        expectErrorKind
            ErrorKind.ConstraintViolation
            "相関スカラーが 2 行以上"
            (execSql db2 "SELECT (SELECT x.v FROM t AS x WHERE x.id >= o.id) FROM t AS o")

        // 後からJOINするテーブルをONから参照するとNameError（範囲外アクセスにしない）
        expectErrorKind
            ErrorKind.NameError
            "後続 JOIN の相関参照"
            (execSql
                db2
                "SELECT a.id FROM t AS a JOIN t AS b ON EXISTS (SELECT 1 FROM t AS x WHERE x.id = d.id) JOIN t AS d ON d.id = a.id"))

[<Fact>]
let ``SqlReference: サブクエリの未対応形とエラー`` () =
    withSession "subquery-errors" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20)"

        // スカラーサブクエリが2行以上
        expectErrorKind
            ErrorKind.ConstraintViolation
            "2 行以上のスカラーサブクエリ"
            (execSql db2 "SELECT id, (SELECT v FROM t) FROM t")

        // 1列でないサブクエリ
        expectErrorKind
            ErrorKind.TypeError
            "2 列のスカラーサブクエリ"
            (execSql db2 "SELECT id, (SELECT id, v FROM t WHERE id = 1) FROM t")

        expectErrorKind
            ErrorKind.TypeError
            "2 列の IN サブクエリ"
            (execSql db2 "SELECT id FROM t WHERE id IN (SELECT id, v FROM t)")

        // 派生テーブルは §7.10で対応。別名が無いとSyntaxError。
        expectErrorKind ErrorKind.SyntaxError "派生テーブルの別名" (execSql db2 "SELECT id FROM (SELECT id FROM t)")

        // 派生テーブルは相関できない（内側から外側の別名は見えない）
        expectErrorKind
            ErrorKind.NameError
            "相関派生テーブル"
            (execSql db2 "SELECT id FROM t AS o JOIN (SELECT o.id AS x FROM t) AS d ON d.x = o.id"))

[<Fact>]
let ``SqlReference: 集約結果はDATEの型を保つ`` () =
    // 集約後の値をLiteralに落とすとDATE / TIMESTAMP / UUIDがTEXTになり、
    // 外側のDATE列と比較できなくなる（サブクエリで顕在化した）。
    withSession "agg-date" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE d (id INTEGER PRIMARY KEY, dt DATE)"
        let db2 = exec db1 "INSERT INTO d VALUES (1,'2026-11-03'),(2,'2026-11-04')"

        let _, rows = ok (execSql db2 "SELECT id FROM d WHERE dt = (SELECT MAX(dt) FROM d)")

        Assert.Equal<int>(1, rows.Rows.Length)
        Assert.Equal<int64>(2L, asInt rows.Rows.[0].[0])

        // GROUP BYのキーも型を保つ
        let _, grouped =
            ok (execSql db2 "SELECT dt, COUNT(*) FROM d GROUP BY dt ORDER BY dt")

        match grouped.Rows.[0].[0] with
        | SqlValue.Date _ -> ()
        | v -> failActual "DATE ではありません" v)

[<Fact>]
let ``SqlReference: 深いサブクエリの入れ子も実行できる`` () =
    // `Plan.planSelect` / `resolveSelect` / `resolveExpr` / `resolveLeaf` は相互再帰するが、
    // 継続を末尾で呼ぶので入れ子段数に依存せずスタックは一定。
    // Parser側もCPSなので、式・サブクエリの深さ上限はない。
    let run () =
        withSession "subquery-depth" (fun db0 ->
            let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
            let db2 = exec db1 "INSERT INTO t VALUES (1,10)"

            let nested depth =
                [ 1..depth ]
                |> List.fold (fun e _ -> sprintf "(SELECT %s FROM t WHERE id = 1)" e) "v"

            let _, rows =
                ok (execSql db2 (sprintf "SELECT %s AS x FROM t WHERE id = 1" (nested 4000)))

            Assert.Equal<int>(1, rows.Rows.Length)
            Assert.Equal<int64>(10L, asInt rows.Rows.[0].[0]))

    // Windowsのワーカースレッドは既定で1MiBスタック。Linuxの8MiBでは
    // 1段ごとにフレームが残る退行を見逃すため、同じ1MiBの専用スレッドで実行する。
    // 継続`k`を共有ジェネリックのヘルパーへ渡すと portable tailcall 経由になり
    // 1段ごとにフレームが残る。
    let mutable failure: exn = null

    let thread =
        System.Threading.Thread(
            System.Threading.ThreadStart(fun () ->
                try
                    run ()
                with e ->
                    failure <- e),
            1024 * 1024
        )

    thread.Start()
    Assert.True(thread.Join(System.TimeSpan.FromMinutes 2.0), "深いサブクエリの実行が2分以内に終わりません")

    if not (isNull failure) then
        raise failure

[<Fact>]
let ``SqlReference: 引用した "cast" はCAST構文として扱わない`` () =
    // 引用識別子（`"cast"(...)`）は通常の関数呼び出しになる（関数 `CAST` は存在しない）。
    withSession "quoted-cast" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a TEXT)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1,'2')")
        expectMessage "未知のスカラー関数 'CAST' です" "SELECT \"cast\"(a) FROM t" db2

        // 通常のCASTは動く。
        let _, cast = ok (execSql db2 "SELECT CAST(a AS INTEGER) FROM t")
        Assert.Equal<int64>(2L, asInt cast.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: ORDER BYの * は句に依存しないメッセージで拒否する`` () =
    withSession "order-by-star" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY)"
        let db2, _ = ok (execSql db1 "INSERT INTO t VALUES (1)")
        expectMessage "'*' はここでは使えません" "SELECT id FROM t ORDER BY *" db2)

[<Fact>]
let ``SqlReference: 派生テーブル（FROM / JOIN）`` () =
    withSession "derived" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20),(3,30)"
        let db3 = exec db2 "CREATE TABLE u (id INTEGER PRIMARY KEY, w INTEGER)"
        let db4 = exec db3 "INSERT INTO u VALUES (2,200),(3,300),(4,400)"

        // FROMの派生テーブル。列は別名で修飾できる。
        let _, rows =
            ok (execSql db4 "SELECT x.id, x.v FROM (SELECT id, v FROM t WHERE v >= 20) AS x ORDER BY x.id")

        Assert.Equal<int>(2, rows.Rows.Length)
        Assert.Equal<int64>(2L, asInt rows.Rows.[0].[0])
        Assert.Equal<int64>(20L, asInt rows.Rows.[0].[1])

        // 列別名と * 展開（ヘッダは派生列の名前）
        let _, all =
            ok (execSql db4 "SELECT * FROM (SELECT id AS k, v * 2 AS d FROM t) x ORDER BY k")

        Assert.Equal<string array>([| "k"; "d" |], all.Columns)
        Assert.Equal<int>(3, all.Rows.Length)
        Assert.Equal<int64>(60L, asInt all.Rows.[2].[1])

        // 外側WHEREは派生列を参照できる
        let _, filtered =
            ok (execSql db4 "SELECT x.v FROM (SELECT * FROM t) x WHERE x.v > 10 ORDER BY x.v")

        Assert.Equal<int>(2, filtered.Rows.Length)

        // 内側のORDER BY / LIMITが先に効く
        let _, limited =
            ok (execSql db4 "SELECT x.v FROM (SELECT v FROM t ORDER BY v DESC LIMIT 2) x ORDER BY x.v")

        Assert.Equal<int>(2, limited.Rows.Length)
        Assert.Equal<int64>(20L, asInt limited.Rows.[0].[0])
        Assert.Equal<int64>(30L, asInt limited.Rows.[1].[0])

        // JOINの右側（INNER / LEFT）
        let _, joined =
            ok (
                execSql
                    db4
                    "SELECT t.id, d.w FROM t JOIN (SELECT id, w FROM u WHERE w >= 300) AS d ON d.id = t.id ORDER BY t.id"
            )

        Assert.Equal<int>(1, joined.Rows.Length)
        Assert.Equal<int64>(3L, asInt joined.Rows.[0].[0])
        Assert.Equal<int64>(300L, asInt joined.Rows.[0].[1])

        let _, leftJoined =
            ok (
                execSql db4 "SELECT t.id, d.w FROM t LEFT JOIN (SELECT id, w FROM u) AS d ON d.id = t.id ORDER BY t.id"
            )

        Assert.Equal<int>(3, leftJoined.Rows.Length)
        Assert.True(SqlValue.isNull leftJoined.Rows.[0].[1])
        Assert.Equal<int64>(300L, asInt leftJoined.Rows.[2].[1])

        // 派生が左（FROM）で実テーブルと結合する
        let _, joinedLeft =
            ok (
                execSql
                    db4
                    "SELECT d.id, u.w FROM (SELECT id FROM t WHERE id >= 2) AS d JOIN u ON u.id = d.id ORDER BY d.id"
            )

        Assert.Equal<int>(2, joinedLeft.Rows.Length)

        // 派生が左のLEFT JOIN（右がNULLになる行を含む）
        let _, outerLeft =
            ok (execSql db4 "SELECT d.id, u.w FROM (SELECT id FROM t) AS d LEFT JOIN u ON u.id = d.id ORDER BY d.id")

        Assert.Equal<int>(3, outerLeft.Rows.Length)
        Assert.True(SqlValue.isNull outerLeft.Rows.[0].[1])
        Assert.Equal<int64>(300L, asInt outerLeft.Rows.[2].[1])

        // 派生同士の結合
        let _, bothDerived =
            ok (
                execSql
                    db4
                    "SELECT a.id FROM (SELECT id FROM t) AS a JOIN (SELECT id FROM u) AS b ON b.id = a.id ORDER BY a.id"
            )

        Assert.Equal<int>(2, bothDerived.Rows.Length)

        // 集約を含む派生 / 外側の集約 / 集約結果へのWHERE
        let _, counted =
            ok (execSql db4 "SELECT COUNT(*) FROM (SELECT id, SUM(w) AS s FROM u GROUP BY id) x")

        Assert.Equal<int64>(3L, asInt counted.Rows.[0].[0])

        let _, aggFiltered =
            ok (
                execSql
                    db4
                    "SELECT x.s FROM (SELECT id, SUM(w) AS s FROM u GROUP BY id) x WHERE x.s >= 300 ORDER BY x.s"
            )

        Assert.Equal<int>(2, aggFiltered.Rows.Length)

        // 入れ子の派生
        let _, nested =
            ok (execSql db4 "SELECT y.v FROM (SELECT x.v FROM (SELECT v FROM t) x WHERE x.v >= 20) y ORDER BY y.v")

        Assert.Equal<int>(2, nested.Rows.Length)

        // 派生内の式サブクエリ
        let _, withSub =
            ok (
                execSql
                    db4
                    "SELECT x.id FROM (SELECT id FROM t WHERE v > (SELECT MIN(w) - 190 FROM u)) x ORDER BY x.id"
            )

        Assert.Equal<int>(2, withSub.Rows.Length)

        // 修飾付きスター
        let _, qualified =
            ok (execSql db4 "SELECT x.* FROM (SELECT id, v FROM t) x ORDER BY x.id")

        Assert.Equal<int>(3, qualified.Rows.Length)

        // 内側のテーブル解決は計画時（未存在ならNameError）
        expectErrorKind ErrorKind.NameError "派生内の未存在テーブル" (execSql db4 "SELECT * FROM (SELECT id FROM missing) x")

        // 別名の重複
        expectErrorKind
            ErrorKind.NameError
            "派生テーブルの別名重複"
            (execSql db4 "SELECT * FROM t JOIN (SELECT id FROM u) AS t ON t.id = t.id")

        // 自己参照（相関は未対応なので内側から外側の別名は見えない）
        expectErrorKind ErrorKind.NameError "派生テーブルの自己参照" (execSql db4 "SELECT * FROM (SELECT * FROM x) x"))

[<Fact>]
let ``SqlReference: 派生テーブルの別名は実表名と衝突しない`` () =
    // 派生の引き当てを実表名で行っていたため、実表に別名を付けても派生の別名と衝突し、
    // 同じ走査ノードが2回現れてInternalErrorになっていた。
    withSession "derived-alias-real" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE foo (id INTEGER PRIMARY KEY, w INTEGER)"
        let db2, _ = ok (execSql db1 "INSERT INTO foo VALUES (1, 100), (2, 200)")

        // 派生の別名fooと、実表foo（別名f）を同時に使える。
        let _, rows =
            ok (
                execSql
                    db2
                    "SELECT foo.id, f.w FROM (SELECT id FROM foo WHERE id = 1) AS foo JOIN foo AS f ON f.id = foo.id"
            )

        Assert.Equal<int>(1, rows.Rows.Length)
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[0])
        Assert.Equal<int64>(100L, asInt rows.Rows.[0].[1])

        // 存在しない列はInternalErrorではなくNameErrorになる。
        expectErrorKind
            ErrorKind.NameError
            "派生別名と実表名の衝突"
            (execSql
                db2
                "SELECT d.id, f.w FROM (SELECT id FROM foo WHERE id = 1) AS foo JOIN foo AS f ON f.id = foo.id"))

[<Fact>]
let ``SqlReference: EXPLAINはEXISTSのValueSet書き換えを示す`` () =
    withSession "explain-exists-set" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,1),(2,2)"

        let _, r =
            ok (execSql db2 "EXPLAIN SELECT id FROM t AS o WHERE EXISTS (SELECT 1 FROM t AS x WHERE x.v = o.v)")

        let lines = r.Rows |> Array.map (fun row -> asText row.[0])
        Assert.True(lines |> Array.exists (fun line -> line.Contains "EXISTS->IN-SET"), sprintf "plan: %A" lines))

[<Fact>]
let ``SqlReference: EXPLAINは実行せずに計画を返す`` () =
    withSession "explain" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a'), (2, 'b'), (3, 'c')"
        let db3 = exec db2 "CREATE INDEX ix ON t (v)"

        let planOf sql =
            let _, r = ok (execSql db3 sql)
            Assert.Equal<string list>([ "plan" ], r.Columns |> Array.toList)
            r.Rows |> Array.map (fun row -> asText row.[0]) |> Array.toList

        // 主キー等値 → PkLookup（述語は走査で吸収しFilterは残らない）
        Assert.Equal<string list>(
            [ "Project(*)"; "  Scan(t, PkLookup(2))" ],
            planOf "EXPLAIN SELECT * FROM t WHERE id = 2"
        )

        // 索引の等値 → IndexLookup（述語は走査で吸収しFilterは残らない）
        Assert.Equal<string list>(
            [ "Project(t.id)"; "  Scan(t, IndexLookup(ix, 'a'))" ],
            planOf "EXPLAIN SELECT id FROM t WHERE v = 'a'"
        )

        // 前方一致 → IndexRangeScan
        Assert.Equal<string list>(
            [
                "Project(*)"
                "  Filter((t.v LIKE 'a%'))"
                "    Scan(t, IndexRangeScan(ix, 'a'..'b'))"
            ],
            planOf "EXPLAIN SELECT * FROM t WHERE v LIKE 'a%'"
        )

        // 最初のワイルドカードの手前までは索引範囲で絞る。
        Assert.Equal<string list>(
            [
                "Project(*)"
                "  Filter((t.v LIKE 'a_c%'))"
                "    Scan(t, IndexRangeScan(ix, 'a'..'b'))"
            ],
            planOf "EXPLAIN SELECT * FROM t WHERE v LIKE 'a_c%'"
        )

        Assert.Equal<string list>(
            [
                "Project(*)"
                "  Filter((t.v LIKE 'abc%def'))"
                "    Scan(t, IndexRangeScan(ix, 'abc'..'abd'))"
            ],
            planOf "EXPLAIN SELECT * FROM t WHERE v LIKE 'abc%def'"
        )

        // 集約・DISTINCT・ORDER BY / LIMITの適用順
        Assert.Equal<string list>(
            [
                "Project(t.v, COUNT(*))"
                "  Aggregate(group by [t.v], aggregates [COUNT(*)])"
                "    Scan(t, SeqScan)"
            ],
            planOf "EXPLAIN SELECT v, COUNT(*) FROM t GROUP BY v"
        )

        Assert.Equal<string list>(
            [ "Distinct"; "  Project(t.v)"; "    Scan(t, IndexRangeScan(ix, ..*))" ],
            planOf "EXPLAIN SELECT DISTINCT v FROM t"
        )

        Assert.Equal<string list>(
            [ "Limit(offset=0, count=2)"; "  Project(t.id)"; "    Scan(t, RangeScanDesc)" ],
            planOf "EXPLAIN SELECT id FROM t ORDER BY id DESC LIMIT 2"
        )

        // 主キーの範囲 → RangeScan
        Assert.Equal<string list>(
            [ "Project(*)"; "  Filter((t.id > 1))"; "    Scan(t, RangeScan(1..*))" ],
            planOf "EXPLAIN SELECT * FROM t WHERE id > 1"
        )

        // FROMなしと派生テーブル
        Assert.Equal<string list>([ "Project(1)"; "  Values" ], planOf "EXPLAIN SELECT 1")

        Assert.Equal<string list>(
            [
                "Project(x.id)"
                "  Derived"
                "    Project(t.id)"
                "      Scan(t, PkLookup(1))"
            ],
            planOf "EXPLAIN SELECT x.id FROM (SELECT id FROM t WHERE id = 1) AS x"
        )

        // 派生テーブル内の結合も、内側の文脈でアルゴリズムが決まる
        Assert.Equal<string list>(
            [
                "Project(x.id)"
                "  Derived"
                "    Project(a.id)"
                "      Join(INNER, MergeJoin, right=b, on=(a.id = b.id))"
                "        Scan(a, SeqScan)"
                "        Scan(b, SeqScan)"
            ],
            planOf "EXPLAIN SELECT x.id FROM (SELECT a.id FROM t AS a JOIN t AS b ON a.id = b.id) AS x"
        )

        // EXPLAINはSELECTだけ
        expectErrorKind ErrorKind.SyntaxError "EXPLAIN は SELECT のみ" (execSql db3 "EXPLAIN DELETE FROM t"))

[<Fact>]
let ``SqlReference: 未対応の構文は明示的なSyntaxError`` () =
    // §14「構文が未対応のもの」。集合演算とRIGHT / FULL JOINはParserExprTestsが担当。
    withSession "unsupported-syntax" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 'a')"

        // サブクエリ（式の中）は §7.9、FROMの派生テーブルは §7.10で対応済み。
        expectErrorKind ErrorKind.SyntaxError "WITH 句" (execSql db2 "WITH c AS (SELECT id FROM t) SELECT id FROM c")

        expectErrorKind
            ErrorKind.SyntaxError
            "ウィンドウ関数"
            (execSql db2 "SELECT id, ROW_NUMBER() OVER (ORDER BY id) FROM t")

        // DDL / 実行計画
        // ALTER TABLEのADD / DROP / RENAMEは対応済み。列型の変更は明示エラー。
        expectErrorKind ErrorKind.SyntaxError "列の型変更" (execSql db2 "ALTER TABLE t ALTER COLUMN v TYPE INTEGER")
        expectErrorKind ErrorKind.SyntaxError "TRUNCATE" (execSql db2 "TRUNCATE TABLE t")

        // DMLの未対応形
        expectErrorKind ErrorKind.SyntaxError "DELETE ... USING" (execSql db2 "DELETE FROM t USING t")

        // どれも文が実行されていないこと
        let _, rows = ok (execSql db2 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: よく見るエラーメッセージはsql-reference §13と一致する`` () =
    // §13の一覧は「実測」した文言そのもの。種別（ErrorKind）だけでは文言の劣化を検出できない。
    withSession "error-messages" (fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, n TEXT NOT NULL, num INTEGER, active BOOLEAN)"

        let db2 = exec db1 "INSERT INTO t (id, n, num, active) VALUES (1, 'a', 10, TRUE)"

        expectMessage "JOINにはFROMが必要です" "SELECT 1 JOIN t ON 1 = 1" db2
        expectMessage "LATERALは未対応です" "SELECT * FROM t JOIN LATERAL (SELECT 1) AS x ON 1 = 1" db2
        expectMessage "カンマ結合は未対応です" "SELECT * FROM t, u" db2
        expectMessage "FROMのないSELECTでは '*' を使えません" "SELECT *" db2
        expectMessage "式が必要ですが見つかりませんでした" "SELECT id FROM t WHERE id > 1 AND;" db2
        expectMessage "unclosed string" "SELECT 'abc;" db2
        expectMessage "テーブル 'nosuchtable' が存在しません" "SELECT * FROM nosuchtable" db2
        expectMessage "'nosuchcol' は列でも関数でもありません" "SELECT nosuchcol FROM t" db2
        expectMessage "テーブルnopkに主キーがありません" "CREATE TABLE nopk (a INTEGER)" db2
        expectMessage "テーブルtは既に存在します" "CREATE TABLE t (id INTEGER PRIMARY KEY)" db2
        expectMessage "テーブルtに列nosuchcolがありません" "CREATE INDEX ix ON t (nosuchcol)" db2
        expectMessage "テーブルtが重複しています（エイリアスを付けてください）" "SELECT id FROM t JOIN t ON t.id = t.id" db2
        expectMessage "テーブルnosuchが存在しません" "DROP TABLE nosuch" db2
        expectMessage "INSERTの列数(1)と値の数(2)が合いません" "INSERT INTO t (id) VALUES (1, 2)" db2
        expectMessage "NOT NULL制約に違反: t.n" "INSERT INTO t (id) VALUES (2)" db2
        expectMessage "''abc'' は 'INTEGER' に変換できません" "INSERT INTO t (id, n, num) VALUES (5, 'z', 'abc')" db2
        expectMessage "0での除算は定義されていません" "SELECT (id) / 0 FROM t" db2
        expectMessage "LENGTH関数は1個の引数が必要ですが、2個渡されました" "SELECT LENGTH(id, num) FROM t" db2
        expectMessage "未知のスカラー関数 'NOSUCHFN' です" "SELECT NOSUCHFN(id) FROM t" db2
        expectMessage "サブクエリ（派生テーブル）には別名が必要です（例: AS x）" "SELECT id FROM (SELECT id FROM t)" db2
        expectMessage "型 'BOOLEAN' と 'INTEGER' は比較できません" "SELECT active = 1 FROM t" db2
        expectMessage "ROUNDは数値を受け付けますが" "SELECT ROUND(n) FROM t" db2

        // 失敗したINSERTは何も残っていない
        let _, rows = ok (execSql db2 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(1L, asInt rows.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: WHEREに書いた結合述語はONと同じ結果になる`` () =
    // 複数テーブルを参照するWHEREの述語はINNERのONへ昇格する
    // （INNERではONとWHEREは同値。昇格しないと結合キーに使えず入れ子ループになる）。
    withSession "join-promote" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, g INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, g INTEGER)"
        let db3, _ = execRes db2 "INSERT INTO a VALUES (1,10),(2,20),(3,10)"
        let db4, _ = execRes db3 "INSERT INTO b VALUES (1,10),(2,30),(3,10)"

        let _, onForm =
            ok (execSql db4 "SELECT a.id, b.id FROM a JOIN b ON a.id > b.id AND a.g = b.g ORDER BY a.id, b.id")

        let _, whereForm =
            ok (execSql db4 "SELECT a.id, b.id FROM a JOIN b ON a.id > b.id WHERE a.g = b.g ORDER BY a.id, b.id")

        Assert.Equal<int>(1, onForm.Rows.Length)
        Assert.Equal<int>(onForm.Rows.Length, whereForm.Rows.Length)

        for i in 0 .. onForm.Rows.Length - 1 do
            Assert.Equal<int64>(asInt onForm.Rows.[i].[0], asInt whereForm.Rows.[i].[0])
            Assert.Equal<int64>(asInt onForm.Rows.[i].[1], asInt whereForm.Rows.[i].[1]))

[<Fact>]
let ``SqlReference: 結合順が並べ替えられても結果は同じ`` () =
    // cの主キー等値でcが先に結合される（FROMに書いた順とは違う計画になる）。
    withSession "join-order" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, av INTEGER)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY, bv INTEGER)"
        let db4, _ = execRes db3 "INSERT INTO a VALUES (1,10),(2,20)"
        let db5, _ = execRes db4 "INSERT INTO b VALUES (1,10),(2,20)"
        let db6, _ = execRes db5 "INSERT INTO c VALUES (1,10),(2,99)"

        let _, reordered =
            ok (execSql db6 "SELECT a.v, b.av, c.bv FROM a JOIN b ON a.id = b.id JOIN c ON a.id = c.id WHERE c.id = 1")

        let _, fromOrder =
            ok (execSql db6 "SELECT a.v, b.av, c.bv FROM c JOIN a ON a.id = c.id JOIN b ON a.id = b.id WHERE c.id = 1")

        Assert.Equal<int>(1, reordered.Rows.Length)
        Assert.Equal<int>(fromOrder.Rows.Length, reordered.Rows.Length)
        Assert.Equal<int64>(10L, asInt reordered.Rows.[0].[0])
        Assert.Equal<int64>(10L, asInt reordered.Rows.[0].[1])
        Assert.Equal<int64>(10L, asInt reordered.Rows.[0].[2]))

[<Fact>]
let ``SqlReference: 貪欲な結合順でもDPと同じ結果になる`` () =
    // A/B用の戦略切り替え（DP / 貪欲）が結果を変えないことを固定する。
    withSession "join-order-greedy" (fun db ->
        let db = exec db "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE c (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "INSERT INTO a VALUES (1,10),(2,20),(3,30)"
        let db = exec db "INSERT INTO b VALUES (1,10),(2,25),(3,30)"
        let db = exec db "INSERT INTO c VALUES (1,10),(2,20),(3,30)"

        let stmt =
            match parseOneOk "SELECT a.id, b.id, c.id FROM a JOIN b ON a.k = b.k JOIN c ON a.k = c.k" with
            | Statement.Select s -> s
            | other -> failwithf "SELECT ではありません: %A" other

        let run (plan: PlannedQuery) =
            try
                let op = ok (PlanExec.exec plan.Context plan.Tree plan.Input)

                op
                |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
                |> ok
                |> Array.map (Array.map SqlLiteral.toSqlLiteral >> String.concat ",")
            finally
                plan.Context.Scope.DisposeAll()

        let dp = run (ok (db.PrepareSelect stmt))
        let greedy = run (ok (db.PrepareSelectWith(JoinOrderStrategy.Greedy, stmt)))
        Assert.Equal<int>(2, dp.Length)
        Assert.Equal<string list>(dp |> Array.toList, greedy |> Array.toList))

[<Fact>]
let ``SqlReference: bushy計画でもDPと同じ結果になる`` () =
    // 入れ替えの自由度が高い4テーブルで、bushy（右が部分木）の結果を固定する。
    withSession "join-order-bushy" (fun db ->
        let db = exec db "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE c (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE d (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "INSERT INTO a VALUES (1,10),(2,20),(3,30)"
        let db = exec db "INSERT INTO b VALUES (1,10),(2,20),(3,35)"
        let db = exec db "INSERT INTO c VALUES (1,10),(2,20),(3,30)"
        let db = exec db "INSERT INTO d VALUES (1,10),(2,20),(3,30)"

        let stmt =
            match
                parseOneOk
                    "SELECT a.id, b.id, c.id, d.id FROM a JOIN b ON a.k = b.k JOIN c ON b.k = c.k JOIN d ON c.k = d.k"
            with
            | Statement.Select s -> s
            | other -> failwithf "SELECT ではありません: %A" other

        let run (plan: PlannedQuery) =
            try
                let op = ok (PlanExec.exec plan.Context plan.Tree plan.Input)

                op
                |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
                |> ok
                |> Array.map (Array.map SqlLiteral.toSqlLiteral >> String.concat ",")
                |> Array.sort
            finally
                plan.Context.Scope.DisposeAll()

        let dp = run (ok (db.PrepareSelect stmt))
        let bushy = run (ok (db.PrepareSelectWith(JoinOrderStrategy.Bushy, stmt)))
        Assert.Equal<int>(2, dp.Length)
        Assert.Equal<string array>(dp, bushy))

[<Fact>]
let ``SqlReference: 結合順は中間行数の見積りで決まる`` () =
    // cはaとの結合述語を2本持つ（ONと昇格したWHERE）。
    // bは1本だけなので、cを先に結合した方が中間行数が小さい。
    withSession "join-order-edges" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, k1 INTEGER, k2 INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, k1 INTEGER)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY, k1 INTEGER, k2 INTEGER)"
        let db4 = exec db3 "INSERT INTO a VALUES (1,10,100),(2,20,200)"
        let db5 = exec db4 "INSERT INTO b VALUES (1,10),(2,20)"
        let db6 = exec db5 "INSERT INTO c VALUES (1,10,100),(2,20,200)"

        let sql =
            "SELECT a.id FROM a JOIN b ON a.k1 = b.k1 JOIN c ON a.k1 = c.k1 WHERE a.k2 = c.k2"

        let _, rows = ok (execSql db6 sql)
        Assert.Equal<int>(2, rows.Rows.Length)

        let _, plan = ok (execSql db6 ("EXPLAIN " + sql))

        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])

        let indexOf (text: string) =
            lines |> Array.findIndex (fun (line: string) -> line.Contains text)

        // 左深木では最後に結合したテーブルが外側（先に出力）になる。
        // cを先に結合するので、外側がb、内側がcになる。
        Assert.True(indexOf "right=c" > indexOf "right=b", String.concat "\n" lines))

[<Fact>]
let ``SqlReference: 同じ列どうしの等値は行を減らさない見積りになる`` () =
    // `t.a = t.a` を独立な2列として1/NDVで見積もると、行数が1/10になる。
    // NULLでない行すべてで真なので、NULL率だけを掛ける。
    withSession "stats-same-column" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"

        let values =
            [ 1..10 ] |> List.map (fun i -> sprintf "(%d,%d)" i i) |> String.concat ","

        let db2 = exec db1 (sprintf "INSERT INTO t VALUES %s" values)
        let db3 = exec db2 "ANALYZE t"
        let _, plan = ok (execSql db3 "EXPLAIN SELECT id FROM t WHERE a = a")
        let text = plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        let filterRows =
            text.Split '\n'
            |> Array.find (fun line -> line.Contains "Filter")
            |> plannedRows

        Assert.Equal(10.0, filterRows, 1))

[<Fact>]
let ``SqlReference: bushy計画でも区間外を参照するWHEREが使える`` () =
    // 最初のINNER区間（a,b,c,d）の外にあるe（LEFTの右）とf（LEFTの後のINNER）を
    // 参照するWHEREは区間木の上に置かず、未使用のまま外側のFilterで評価する。
    withSession "join-order-bushy-leftover" (fun db ->
        let db = exec db "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE c (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE d (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE e (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "CREATE TABLE f (id INTEGER PRIMARY KEY, k INTEGER)"
        let db = exec db "INSERT INTO a VALUES (1,10),(2,20)"
        let db = exec db "INSERT INTO b VALUES (1,10),(2,20)"
        let db = exec db "INSERT INTO c VALUES (1,10),(2,20)"
        let db = exec db "INSERT INTO d VALUES (1,10),(2,20)"
        let db = exec db "INSERT INTO e VALUES (1,10)"
        let db = exec db "INSERT INTO f VALUES (1,10)"

        let stmt =
            match
                parseOneOk
                    "SELECT a.k FROM a JOIN b ON b.k = a.k JOIN c ON c.k = b.k JOIN d ON d.k = c.k LEFT JOIN e ON e.k = d.k JOIN f ON f.k = e.k WHERE a.k = f.k"
            with
            | Statement.Select s -> s
            | other -> failwithf "SELECT ではありません: %A" other

        let plan = ok (db.PrepareSelectWith(JoinOrderStrategy.Bushy, stmt))

        // テストの前提: bushy（右が部分木の結合）が実際に選ばれている。
        let rec hasBushyJoin =
            function
            | Logical.Join(_, _, _, _, Logical.Join _) -> true
            | Logical.Join(_, _, _, left, right) -> hasBushyJoin left || hasBushyJoin right
            | Logical.Filter(_, child)
            | Logical.Sort(_, child)
            | Logical.Limit(_, _, child)
            | Logical.Distinct child
            | Logical.Project(_, child)
            | Logical.Aggregate(_, _, child)
            | Logical.Having(_, _, _, child) -> hasBushyJoin child
            | _ -> false

        Assert.True(hasBushyJoin plan.Tree, sprintf "%A" plan.Tree)

        try
            let op = ok (PlanExec.exec plan.Context plan.Tree plan.Input)

            let rows =
                (op |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue |> ok)
                |> Array.map (Array.map SqlLiteral.toSqlLiteral >> String.concat ",")
                |> Array.sort

            Assert.Equal<string array>([| "10" |], rows)
        finally
            plan.Context.Scope.DisposeAll())

[<Fact>]
let ``SqlReference: ヒストグラムは偏った分布でも範囲の行数を見積もる`` () =
    // 99行が0、1行が1000。min/maxの線形補間ならv < 500は50行になるが、
    // 等頻度ヒストグラムなら97行前後になる。
    withSession "stats-histogram" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        let values =
            [ 1..99 ] |> List.map (fun i -> sprintf "(%d,0)" i) |> String.concat ","

        let db2 = exec db1 (sprintf "INSERT INTO t VALUES %s" values)
        let db3 = exec db2 "INSERT INTO t VALUES (100,1000)"
        let db4 = exec db3 "ANALYZE t"

        let _, plan = ok (execSql db4 "EXPLAIN SELECT id FROM t WHERE v < 500")
        let text = plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"
        Assert.True(plannedRows text > 90.0, text))

[<Fact>]
let ``SqlReference: REALとDECIMALの等値もfloat modeのハッシュ結合になる`` () =
    // REALとDECIMALは比較できるので、丸めの再検査を residual に持つハッシュ結合にする。
    withSession "join-key-type" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, r REAL)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, d DECIMAL)"
        let db3 = exec db2 "INSERT INTO a VALUES (1,1.5),(2,2.5)"
        let db4 = exec db3 "INSERT INTO b VALUES (1,1.5),(2,3.5)"

        let sql = "SELECT a.id, b.id FROM a JOIN b ON a.r = b.d"
        let _, plan = ok (execSql db4 ("EXPLAIN " + sql))
        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])
        Assert.Contains("HashJoin", String.concat "\n" lines)

        let _, res = ok (execSql db4 (sql + " ORDER BY a.id"))
        Assert.Equal<int>(1, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: INTEGERとDECIMALの等値結合は正規化キーのハッシュ結合になる`` () =
    // `keyNormalize` が整数値のDECIMALをINTEGERへ寄せる組み合わせ。
    withSession "join-hash-normalized" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, d DECIMAL)"
        let db3 = exec db2 "INSERT INTO a VALUES (1,1),(2,2),(3,3)"
        let db4 = exec db3 "INSERT INTO b VALUES (1,1.0),(2,2.5),(3,3.00)"
        let sql = "SELECT a.id, b.id FROM a JOIN b ON a.k = b.d"
        let _, plan = ok (execSql db4 ("EXPLAIN " + sql))
        let text = plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"
        Assert.Contains("HashJoin", text)
        Assert.DoesNotContain("NestedLoop", text)

        // INTEGER 1 / 2 / 3 と DECIMAL 1.0 / 3.00 が一致する（2.5は一致しない）。
        let _, res = ok (execSql db4 (sql + " ORDER BY a.id"))
        Assert.Equal<int64 list>([ 1L; 3L ], res.Rows |> Array.map (fun r -> asInt r.[0]) |> List.ofArray))

[<Fact>]
let ``SqlReference: REALと数値型の等値結合はfloat modeのハッシュ結合になる`` () =
    // compareRealValue は REAL を decimal（15桁）へ丸めて比較する。
    // 1.0000000000000002 は DECIMAL 1 と等しく、1e-29 は DECIMAL 0 と等しくない。
    // float mode の丸めで一致しただけの組は residual が除外し、
    // 丸めで不一致になる組を取りこぼさない。
    withSession "join-hash-real" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE r (id INTEGER PRIMARY KEY, v REAL)"
        let db2 = exec db1 "CREATE TABLE d (id INTEGER PRIMARY KEY, v DECIMAL)"

        let db3 =
            exec
                db2
                "INSERT INTO r VALUES (1, 1.5), (2, CAST('1.0000000000000002' AS REAL)), (3, CAST('1e-29' AS REAL))"

        let db4 = exec db3 "INSERT INTO d VALUES (1, 1.5), (2, 1), (3, 0)"
        let sql = "SELECT r.id, d.id FROM r JOIN d ON r.v = d.v"
        let _, plan = ok (execSql db4 ("EXPLAIN " + sql))
        let text = plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"
        Assert.Contains("HashJoin", text)
        Assert.DoesNotContain("NestedLoop", text)

        let _, res = ok (execSql db4 (sql + " ORDER BY r.id"))
        Assert.Equal<string list>([ "1,1"; "2,2" ], rowText res)

        // NaN と INTEGER/DECIMAL の比較は TypeError（ハッシュでも同じ）。
        let nanDb =
            db4
            |> fun d -> exec d "CREATE TABLE rn (id INTEGER PRIMARY KEY, v REAL)"
            |> fun d -> exec d "INSERT INTO rn VALUES (1, CAST('NaN' AS REAL))"
            |> fun d -> exec d "CREATE TABLE dn (id INTEGER PRIMARY KEY, v DECIMAL)"
            |> fun d -> exec d "INSERT INTO dn VALUES (1, 1)"

        expectErrorKind
            ErrorKind.TypeError
            "NaN と DECIMAL の結合"
            (execSql nanDb "SELECT rn.id FROM rn JOIN dn ON rn.v = dn.v"))

[<Fact>]
let ``SqlReference: EXPLAIN ANALYZEは走査と結合の実測行数を返す`` () =
    withSession "explain-analyze" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db3 = exec db2 "INSERT INTO a VALUES (1,10),(2,20),(3,30)"
        let db4 = exec db3 "INSERT INTO b VALUES (1,10),(2,25),(3,30)"

        let sql = "SELECT a.id, b.id FROM a JOIN b ON a.k = b.k"
        let _, plan = ok (execSql db4 ("EXPLAIN ANALYZE " + sql))
        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])
        let text = String.concat "\n" lines

        // 走査と結合に実測行数が付く（aは3行、結合は2行）。
        Assert.Contains("Scan(a, SeqScan) actual=3", text)
        Assert.Contains("Join(INNER, HashJoin, right=b", text)
        Assert.Contains("actual=2", text)

        // 実測行数のあるノードにはノード別の実測時間も付く（包括時間）。
        let scanLine = lines |> Array.find (fun line -> line.Contains "Scan(a, SeqScan)")
        Assert.Contains("elapsed=", scanLine)

        // 末尾に件数と経過時間の1行が付く。
        Assert.StartsWith("Execution: rows=2 elapsed=", lines.[lines.Length - 1])
        // 実行は結果を返さない（計画の行だけ）。
        Assert.Equal<int>(lines.Length, plan.Rows.Length)

        // 通常のEXPLAINは実行しないのでactual= が付かない。
        let _, plain = ok (execSql db4 ("EXPLAIN " + sql))

        let plainText =
            plain.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        Assert.DoesNotContain("actual=", plainText)
        Assert.DoesNotContain("Execution:", plainText))

[<Fact>]
let ``SqlReference: EXPLAIN ANALYZEは4つの結合アルゴリズムで実測行数を返す`` () =
    withSession "explain-analyze-algorithms" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db3 = exec db2 "INSERT INTO a VALUES (1,10),(2,20),(3,30)"
        let db4 = exec db3 "INSERT INTO b VALUES (1,10),(2,25),(3,30)"

        let linesOf db sql =
            let _, plan = ok (execSql db ("EXPLAIN ANALYZE " + sql))

            plan.Rows |> Array.map (fun row -> asText row.[0])

        let joinLineOf (lines: string array) =
            lines |> Array.find (fun line -> line.Contains "Join(INNER")

        let check algorithm actual sql =
            let lines = linesOf db4 sql
            let joinLine = joinLineOf lines

            Assert.Contains(sprintf "Join(INNER, %s," algorithm, joinLine)
            Assert.Contains(sprintf "actual=%d " actual, joinLine + " ")
            Assert.StartsWith(sprintf "Execution: rows=%d " actual, lines.[lines.Length - 1])
            lines

        // 主キー同士の等値は両側が主キー順に走査できるのでマージ結合。
        let mergeLines =
            check "MergeJoin" 3 "SELECT a.id, b.id FROM a JOIN b ON a.id = b.id"

        let mergeText = String.concat "\n" mergeLines
        Assert.Contains("Scan(a, SeqScan) actual=3", mergeText)
        Assert.Contains("Scan(b, SeqScan) actual=3", mergeText)

        // 非主キーの等値はハッシュ結合（一致は2行）。
        let hashLines = check "HashJoin" 2 "SELECT a.id, b.id FROM a JOIN b ON a.k = b.k"
        Assert.Contains("Scan(a, SeqScan) actual=3", String.concat "\n" hashLines)

        // 非等値のONは入れ子ループ（a.k < b.kの一致は4行）。
        check "NestedLoop" 4 "SELECT a.id, b.id FROM a JOIN b ON a.k < b.k" |> ignore

        // 左が1行なら右を索引で引く。右部分木は実行しないのでactual= が付かない。
        let inlLines =
            check "IndexNestedLoop(pk)" 1 "SELECT a.id, b.id FROM a JOIN b ON a.id = b.id WHERE a.id = 1"

        let inlText = String.concat "\n" inlLines
        Assert.Contains("Scan(a, PkLookup(1)) actual=1", inlText)
        Assert.DoesNotContain("Scan(b, SeqScan) actual=", inlText))

[<Fact>]
let ``SqlReference: EXPLAINの推定行数はEXPLAIN ANALYZEの実測と近い`` () =
    // コスト較正の根拠: 統計ありの推定が実測から大きく外れないことを固定する。
    withSession "explain-estimate-vs-actual" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER)"
        let db2 = exec db1 "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER)"
        let db3 = exec db2 "INSERT INTO a VALUES (1,10),(2,20),(3,30)"
        let db4 = exec db3 "INSERT INTO b VALUES (1,10),(2,25),(3,30)"
        let db5 = exec db4 "ANALYZE"

        let joinLineOf db prefix sql =
            let _, plan = ok (execSql db (prefix + sql))

            plan.Rows
            |> Array.map (fun row -> asText row.[0])
            |> Array.find (fun line -> line.Contains "Join(INNER")

        let compare estimated actual sql =
            let e = joinLineOf db5 "EXPLAIN " sql
            let a = joinLineOf db5 "EXPLAIN ANALYZE " sql

            Assert.Contains(estimated, e)
            Assert.Contains(actual, a)
            e, a

        // 等値（NDV=3, 3行ずつ）: 推定3行、実測2行。
        let hashEstimate, hashActual =
            compare "rows=3" "actual=2" "SELECT a.id, b.id FROM a JOIN b ON a.k = b.k"

        Assert.Contains("HashJoin", hashEstimate)
        Assert.Contains("HashJoin", hashActual)

        // 非等値: 等値キーが無いので行ペアの一致確率（min/maxの一様分布）で推定し、実測は4行。
        let nlEstimate, nlActual =
            compare "rows=4" "actual=4" "SELECT a.id, b.id FROM a JOIN b ON a.k < b.k"

        Assert.Contains("NestedLoop", nlEstimate)
        Assert.Contains("NestedLoop", nlActual)

        // 主キー1行のINL: 推定も実測も1行。
        let inlSql = "SELECT a.id, b.id FROM a JOIN b ON a.id = b.id WHERE a.id = 1"
        let inlEstimate, inlActual = compare "rows=1" "actual=1" inlSql
        Assert.Contains("IndexNestedLoop(pk)", inlEstimate)
        Assert.Contains("IndexNestedLoop(pk)", inlActual))

[<Fact>]
let ``SqlReference: EXPLAINはANALYZE以降の更新行数を示す`` () =
    // 統計はDMLで自動更新しないので、推定が古いことをEXPLAINで示す。
    // 数えるのはコミットした行数だけ（ROLLBACKした分は数えない）。
    withSession "stats-stale" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20)"
        let db3 = exec db2 "ANALYZE t"

        let planOf db sql =
            let _, res = ok (execSql db ("EXPLAIN " + sql))
            res.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        Assert.DoesNotContain("Stats stale", planOf db3 "SELECT * FROM t")

        let db4 = exec db3 "INSERT INTO t VALUES (3,30)"
        Assert.Contains("Stats stale: t(+1)", planOf db4 "SELECT * FROM t")

        let db5 = exec db4 "INSERT INTO t VALUES (4,40)"
        Assert.Contains("Stats stale: t(+2)", planOf db5 "SELECT * FROM t")

        // ROLLBACKしたDELETEは数えない。
        let db6 = exec db5 "BEGIN"
        let db7 = exec db6 "DELETE FROM t"
        let db8 = exec db7 "ROLLBACK"
        Assert.Contains("Stats stale: t(+2)", planOf db8 "SELECT * FROM t")

        // ANALYZEし直すと消える。
        let db9 = exec db8 "ANALYZE t"
        Assert.DoesNotContain("Stats stale", planOf db9 "SELECT * FROM t"))

[<Fact>]
let ``SqlReference: 明示transactionのDMLもCOMMITした分だけ統計の鮮度に積まれる`` () =
    withSession "stats-stale-txn" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20)"
        let db3 = exec db2 "ANALYZE t"

        let planOf db sql =
            let _, res = ok (execSql db ("EXPLAIN " + sql))
            res.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        // BEGINしてからINSERTしても、COMMITすれば鮮度に積まれる。
        let db4 = exec db3 "BEGIN"
        let db5 = exec db4 "INSERT INTO t VALUES (3,30)"
        let db6 = exec db5 "COMMIT"
        Assert.Contains("Stats stale: t(+1)", planOf db6 "SELECT * FROM t")

        // ROLLBACKした分は数えない。
        let db7 = exec db6 "BEGIN"
        let db8 = exec db7 "DELETE FROM t"
        let db9 = exec db8 "ROLLBACK"
        Assert.Contains("Stats stale: t(+1)", planOf db9 "SELECT * FROM t")
        let _, remaining = ok (execSql db9 "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(3L, asInt remaining.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 並べ替えてもLEFT JOINのNULL拡張は変わらない`` () =
    withSession "join-order-left" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE l (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE r (id INTEGER PRIMARY KEY, lv INTEGER)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY, rv INTEGER)"
        let db4, _ = execRes db3 "INSERT INTO l VALUES (1,10),(2,20)"
        let db5, _ = execRes db4 "INSERT INTO r VALUES (1,10)"
        let db6, _ = execRes db5 "INSERT INTO c VALUES (1,7),(2,8)"

        // LEFTの右（r）に一致しないl.id=2はNULL拡張されたまま残る
        let _, res =
            ok (execSql db6 "SELECT l.id, r.id FROM l LEFT JOIN r ON l.id = r.id JOIN c ON l.id = c.id ORDER BY l.id")

        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[0])
        Assert.Equal<SqlValue>(SqlValue.Null, res.Rows.[1].[1]))

[<Fact>]
let ``SqlReference: LEFT JOINを跨ぐINNERはLEFTより前に繰り上げる`` () =
    // cのONはlだけを見るので、LEFTの前へ動かしても同じ行が残る。
    withSession "join-hoist-left" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE l (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "CREATE TABLE r (id INTEGER PRIMARY KEY, lv INTEGER)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY, lv INTEGER)"
        let db4 = exec db3 "INSERT INTO l VALUES (1),(2),(3)"
        let db5 = exec db4 "INSERT INTO r VALUES (1,1),(2,2),(3,2)"
        let db6 = exec db5 "INSERT INTO c VALUES (1,1),(2,2)"

        let sql =
            "SELECT l.id, r.lv, c.lv FROM l LEFT JOIN r ON l.id = r.lv JOIN c ON l.id = c.lv"

        let _, plan = ok (execSql db6 ("EXPLAIN " + sql))
        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])

        let indexOf (text: string) =
            lines |> Array.findIndex (fun (line: string) -> line.Contains text)

        // 繰り上げると根がLEFTになる（繰り上げないと根はINNERのc）。
        Assert.True(indexOf "LEFT" < indexOf "right=c", String.concat "\n" lines)

        // l.id=3はcに無いのでINNERで落ちる。r.lv=2は2行あるのでl.id=2は2行残る。
        let _, res = ok (execSql db6 (sql + " ORDER BY l.id, r.id"))
        Assert.Equal<int>(3, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[0])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[1])
        Assert.Equal<int64>(2L, asInt res.Rows.[2].[0])
        Assert.Equal<int64>(2L, asInt res.Rows.[2].[1]))

[<Fact>]
let ``SqlReference: LEFTの右を参照するINNERは繰り上げない`` () =
    // cのONがrを見るので、rがNULL拡張される前に結合すると結果が変わる。
    withSession "join-hoist-left-blocked" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE l (id INTEGER PRIMARY KEY)"
        let db2 = exec db1 "CREATE TABLE r (id INTEGER PRIMARY KEY, lv INTEGER)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY, lv INTEGER)"
        let db4 = exec db3 "INSERT INTO l VALUES (1),(2)"
        let db5 = exec db4 "INSERT INTO r VALUES (1,10)"
        let db6 = exec db5 "INSERT INTO c VALUES (1,10)"

        let sql =
            "SELECT l.id, r.lv, c.id FROM l LEFT JOIN r ON l.id = r.id JOIN c ON r.lv = c.lv"

        let _, plan = ok (execSql db6 ("EXPLAIN " + sql))
        let lines = plan.Rows |> Array.map (fun row -> asText row.[0])

        let indexOf (text: string) =
            lines |> Array.findIndex (fun (line: string) -> line.Contains text)

        // 繰り上げないので根はINNERのc、LEFTはその内側。
        Assert.True(indexOf "right=c" < indexOf "LEFT", String.concat "\n" lines)

        // l.id=2はrがNULL拡張されるのでcと一致せず落ちる。
        let _, res = ok (execSql db6 (sql + " ORDER BY l.id"))
        Assert.Equal<int>(1, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(10L, asInt res.Rows.[0].[1]))

[<Fact>]
let ``SqlReference: JOINの後に続くLEFT JOINも実行される`` () =
    withSession "join-inner-then-left" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE e (id INTEGER PRIMARY KEY, d INTEGER)"
        let db2 = exec db1 "CREATE TABLE d (id INTEGER PRIMARY KEY, c INTEGER)"
        let db3 = exec db2 "CREATE TABLE c (id INTEGER PRIMARY KEY)"
        let db4, _ = execRes db3 "INSERT INTO e VALUES (1,1),(2,2),(3,9)"
        let db5, _ = execRes db4 "INSERT INTO d VALUES (1,10),(2,20)"
        let db6, _ = execRes db5 "INSERT INTO c VALUES (10)"

        // e.id=3はdに無いのでINNERで落ち、d.id=2はcに無いのでNULL拡張される
        let _, res =
            ok (
                execSql
                    db6
                    "SELECT e.id, d.id, c.id FROM e JOIN d ON e.d = d.id LEFT JOIN c ON d.c = c.id ORDER BY e.id"
            )

        Assert.Equal<int>(2, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[1])
        Assert.Equal<int64>(10L, asInt res.Rows.[0].[2])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[0])
        Assert.Equal<int64>(2L, asInt res.Rows.[1].[1])
        Assert.Equal<SqlValue>(SqlValue.Null, res.Rows.[1].[2]))

[<Fact>]
let ``SqlReference: 未知の列は行が0件でも実行前にエラー`` () =
    // 列解決は演算子の構築時に検査する。入力が0行で述語・射影が一度も評価されなくても
    // 未知の列・関数名はNameError（黙って0行を返さない）。
    withSession "unknown-column-empty" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE e (id INTEGER PRIMARY KEY, v INTEGER)"
        expectErrorKind ErrorKind.NameError "空テーブルの射影" (execSql db1 "SELECT nope FROM e")
        expectErrorKind ErrorKind.NameError "空テーブルの修飾列" (execSql db1 "SELECT e.nope FROM e")
        expectErrorKind ErrorKind.NameError "空テーブルの WHERE" (execSql db1 "SELECT * FROM e WHERE nope = 1")
        expectErrorKind ErrorKind.NameError "空テーブルの COUNT" (execSql db1 "SELECT COUNT(*) FROM e WHERE nope = 1")
        expectErrorKind ErrorKind.NameError "空テーブルの ORDER BY" (execSql db1 "SELECT id FROM e ORDER BY nope")
        expectErrorKind ErrorKind.NameError "空テーブルの UPDATE" (execSql db1 "UPDATE e SET v = 1 WHERE nope = 1")
        expectErrorKind ErrorKind.NameError "空テーブルの DELETE" (execSql db1 "DELETE FROM e WHERE nope = 1")

        // 行があっても同じエラー（検出が早くなるだけで、エラーの種類は変わらない）。
        let db2 = exec db1 "INSERT INTO e VALUES (1, 10)"
        expectErrorKind ErrorKind.NameError "1 行ありの WHERE" (execSql db2 "SELECT * FROM e WHERE nope = 1"))

[<Fact>]
let ``SqlReference: テーブル名の重複は大小文字を区別せずにエラー`` () =
    // 識別子はカタログと同じく大小文字を区別しない。
    // 重複したまま計画すると列が曖昧になるので、計画前にNameErrorにする。
    withSession "duplicate-table-case" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 10)"
        expectErrorKind ErrorKind.NameError "実名と大文字" (execSql db2 "SELECT * FROM t JOIN T ON t.id = T.id")
        expectErrorKind ErrorKind.NameError "別名の大小文字" (execSql db2 "SELECT * FROM t AS x JOIN t AS X ON x.id = X.id")

        // 別名を付ければ同じテーブルの自己結合はできる。
        let _, res =
            ok (execSql db2 "SELECT a.id, b.v FROM t AS a JOIN t AS b ON a.id = b.id")

        Assert.Equal<int>(1, res.Rows.Length)
        Assert.Equal<int64>(1L, asInt res.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: 比較できない型は行が0件でも計画時にTypeError`` () =
    // 列の宣言型とリテラルの型から比較可能性が分かるので、行の有無に関係なく
    // TypeErrorにする（1行入れると実行時に落ちる、という差を作らない）。
    withSession "static-type-check" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE e (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "CREATE TABLE f (s TEXT PRIMARY KEY, n INTEGER)"

        expectMessage "型 'INTEGER' と 'TEXT' は比較できません" "SELECT COUNT(*) FROM e WHERE id = '1'" db2
        expectErrorKind ErrorKind.TypeError "空テーブルの等値結合" (execSql db2 "SELECT COUNT(*) FROM e JOIN f ON e.id = f.s")

        expectErrorKind
            ErrorKind.TypeError
            "空テーブルのBETWEEN"
            (execSql db2 "SELECT COUNT(*) FROM e WHERE id BETWEEN 'a' AND 'z'")

        expectErrorKind ErrorKind.TypeError "空テーブルのIN" (execSql db2 "SELECT COUNT(*) FROM e WHERE id IN (1, 'x')")
        expectErrorKind ErrorKind.TypeError "空テーブルのUPDATE" (execSql db2 "UPDATE e SET v = 'x' WHERE id = 'a'")
        expectErrorKind ErrorKind.TypeError "空テーブルのDELETE" (execSql db2 "DELETE FROM e WHERE id = 'a'")

        // 数値同士（INTEGER / DECIMAL / REAL）とNULLは比較できる。
        let _, res =
            ok (execSql db2 "SELECT COUNT(*) FROM e WHERE id = 1.5 AND id > -1e3 AND id = NULL")

        Assert.Equal<int64>(0L, asInt res.Rows.[0].[0]))

[<Fact>]
let ``SqlReference: ORDER BYの式に含まれる未知の列も0件でエラー`` () =
    withSession "order-by-expr-ref" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE e (id INTEGER PRIMARY KEY)"

        expectErrorKind ErrorKind.NameError "式の中の未知の列" (execSql db1 "SELECT id FROM e ORDER BY nope + 1")

        // 正当な式は通る（0行のまま）。
        let _, res = ok (execSql db1 "SELECT id FROM e ORDER BY id + 1 DESC")
        Assert.Equal<int>(0, res.Rows.Length))

[<Fact>]
let ``SqlReference: 相関INの左辺の未知の列も0件でエラー`` () =
    withSession "correlated-in-left" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE e (id INTEGER PRIMARY KEY, k INTEGER)"
        let db2 = exec db1 "CREATE TABLE f (x INTEGER PRIMARY KEY, k INTEGER)"

        expectErrorKind
            ErrorKind.NameError
            "相関 IN の左辺"
            (execSql db2 "SELECT nope IN (SELECT f.x FROM f WHERE f.k = e.k) FROM e"))

[<Fact>]
let ``SqlReference: EXPLAINは退避するハッシュ結合にspillを付ける`` () =
    // 作業メモリを1KBにして、広い行のビルド側が収まらない状態を作る。
    // 表示するのは「あふれた分」で、結合順のコストと同じ式を使う。
    withDir "explain-spill" (fun dir ->
        let options =
            { SessionOptions.Default with
                WorkMemBytes = 1024L
            }

        let session = ok (Session.OpenWith(dir, options))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

            let padding = String.replicate 600 "a"

            let values =
                [ 1..100 ]
                |> List.map (fun i -> sprintf "(%d,'%s')" i padding)
                |> String.concat ","

            ok (session.Execute(sprintf "INSERT INTO t VALUES %s" values)) |> ignore

            // idで結ぶと両側が主キー順になりマージ結合になるので、順序の無いvで結ぶ。
            let plan =
                ok (session.Execute "EXPLAIN SELECT * FROM t AS a JOIN t AS b ON a.v = b.v")

            let text = plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"
            Assert.Contains("spill=", text)
        finally
            ok (session.Close()) |> ignore)

[<Fact>]
let ``SqlReference: 頻出値（MCV）は等値の行数見積りに使う`` () =
    // 100行のうち90行がv=1、残り10行が2..11。
    // NDVだけで割るとv=1は約9行になるが、MCVなら90行になる。
    withSession "stats-mcv" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        let values =
            ([ 1..90 ] |> List.map (fun i -> sprintf "(%d,1)" i))
            @ ([ 91..100 ] |> List.map (fun i -> sprintf "(%d,%d)" i (i - 89)))
            |> String.concat ","

        let db2 = exec db1 (sprintf "INSERT INTO t VALUES %s" values)
        let db3 = exec db2 "ANALYZE t"

        let planOf db where =
            let _, plan = ok (execSql db ("EXPLAIN SELECT id FROM t WHERE " + where))
            plan.Rows |> Array.map (fun row -> asText row.[0]) |> String.concat "\n"

        // 頻出値は実測の割合（90/100）。
        let frequent = planOf db3 "v = 1"
        Assert.Equal(90.0, plannedRows frequent, 1)

        // 未知の値はMCVの分を除いた残り（10行 / 10値）を使う。
        let rare = planOf db3 "v = 99"
        Assert.True(plannedRows rare < 5.0, rare))

[<Fact>]
let ``SqlReference: 相関セミ結合は主キーで引く`` () =
    withSession "semi-pk-nested-loop" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE o (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE d (id INTEGER PRIMARY KEY, k INTEGER)"
        let db3 = exec db2 "INSERT INTO o VALUES (1,10),(2,20),(3,30)"
        let db4 = exec db3 "INSERT INTO d VALUES (1,5),(3,7)"
        let db5 = exec db4 "ANALYZE"

        let planOf (s: Session) (sql: string) =
            let _, r = ok (execSql s ("EXPLAIN " + sql))
            r.Rows |> Array.map (fun row -> asText row.[0])

        let idsOf (s: Session) (sql: string) =
            let _, r = ok (execSql s sql)
            r.Rows |> Array.map (fun row -> asInt row.[0])

        let sql =
            "SELECT o.id FROM o WHERE EXISTS (SELECT 1 FROM d WHERE d.id = o.id AND d.k < o.v) ORDER BY o.id"

        let plan = planOf db5 sql
        Assert.True(plan |> Array.exists (fun l -> l.Contains "SemiJoin(IndexNestedLoop(pk)"), sprintf "plan: %A" plan)
        Assert.Equal<int64 array>([| 1L; 3L |], idsOf db5 sql)

        let antiSql =
            "SELECT o.id FROM o WHERE NOT EXISTS (SELECT 1 FROM d WHERE d.id = o.id AND d.k < o.v) ORDER BY o.id"

        let antiPlan = planOf db5 antiSql

        Assert.True(
            antiPlan |> Array.exists (fun l -> l.Contains "AntiJoin(IndexNestedLoop(pk)"),
            sprintf "plan: %A" antiPlan
        )

        Assert.Equal<int64 array>([| 2L |], idsOf db5 antiSql))

[<Fact>]
let ``SqlReference: 集合演算のORDER BYは序数で出力列を参照でき範囲外はエラー`` () =
    withSession "setop-order-ordinal" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1, 30), (2, 20)"
        let db3 = exec db2 "CREATE TABLE u (id INTEGER PRIMARY KEY, v INTEGER)"
        let db4 = exec db3 "INSERT INTO u VALUES (3, 10)"

        let _, rows =
            ok (execSql db4 "SELECT id, v FROM t UNION ALL SELECT id, v FROM u ORDER BY 2 DESC")

        Assert.Equal<int64 list>([ 30L; 20L; 10L ], rows.Rows |> Array.toList |> List.map (fun r -> asInt r.[1]))

        // 序数が出力列数を超えたらSyntaxError。
        expectErrorKind
            ErrorKind.SyntaxError
            "集合演算ORDER BYの範囲外序数"
            (execSql db4 "SELECT id, v FROM t UNION ALL SELECT id, v FROM u ORDER BY 3"))

[<Fact>]
let ``SqlReference: SHOW CREATE TABLEは複合主キー・UNIQUE・外部キーを再現する`` () =
    withSession "meta-create-constraints" (fun db0 ->
        let db1 = exec db0 "CREATE TABLE p (a INTEGER, b INTEGER, PRIMARY KEY (a, b))"

        let db2 =
            exec db1 "CREATE TABLE u (id INTEGER PRIMARY KEY, a INTEGER, b INTEGER, UNIQUE (a, b))"

        let db3 =
            exec
                db2
                "CREATE TABLE c (id INTEGER PRIMARY KEY, pa INTEGER, pb INTEGER, FOREIGN KEY (pa, pb) REFERENCES p (a, b))"

        let db4 = exec db3 "CREATE TABLE p1 (id INTEGER PRIMARY KEY)"

        let db5 =
            exec db4 "CREATE TABLE c1 (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p1)"

        let db6 =
            exec db5 "CREATE TABLE c2 (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p1 (id))"

        let ddlOf db table =
            let _, rows = ok (execSql db (sprintf "SHOW CREATE TABLE %s" table))
            asText rows.Rows.[0].[1]

        let ddlP = ddlOf db6 "p"
        let ddlU = ddlOf db6 "u"
        let ddlC = ddlOf db6 "c"
        let ddlP1 = ddlOf db6 "p1"
        let ddlC1 = ddlOf db6 "c1"
        let ddlC2 = ddlOf db6 "c2"

        Assert.Contains("PRIMARY KEY (a, b)", ddlP)
        Assert.Contains("UNIQUE (a, b)", ddlU)
        Assert.Contains("FOREIGN KEY (pa, pb) REFERENCES p(a, b)", ddlC)
        Assert.Contains("pid INTEGER REFERENCES p1", ddlC1)
        Assert.Contains("REFERENCES p1(id)", ddlC2)

        // 出力したDDLで作り直しても同じ定義になる。
        let db7 =
            [ "c2"; "c1"; "c"; "u"; "p1"; "p" ]
            |> List.fold (fun d table -> exec d (sprintf "DROP TABLE %s" table)) db6

        let db8 =
            [ ddlP; ddlU; ddlP1; ddlC1; ddlC2; ddlC ]
            |> List.fold (fun d ddl -> exec d ddl) db7

        Assert.Equal<string>(ddlP, ddlOf db8 "p")
        Assert.Equal<string>(ddlU, ddlOf db8 "u")
        Assert.Equal<string>(ddlC, ddlOf db8 "c")
        Assert.Equal<string>(ddlC1, ddlOf db8 "c1")
        Assert.Equal<string>(ddlC2, ddlOf db8 "c2"))

[<Fact>]
let ``SqlReference: 相関サブクエリのdecorrelation対象外はApplyへフォールバックして同結果`` () =
    // decorrelationの対象外になる形（逆順の等値・非等値相関・残り述語に外側参照・
    // 非列の集約引数・LIMIT/派生テーブルを含むEXISTS・3枝以上のUNION ALL）でも
    // 結果がdecorrelation無効時と一致する。
    let queries =
        [
            // 外側キーが左辺、内側キーが右辺。
            "SELECT o.id, (SELECT SUM(x.v) FROM c AS x WHERE o.id = x.k1) AS s FROM t AS o ORDER BY o.id"
            // 等値の相関が無い（非等値だけ）。
            "SELECT o.id, (SELECT SUM(x.v) FROM c AS x WHERE x.v > o.v) AS s FROM t AS o ORDER BY o.id"
            // 残りの述語に内側と外側が混在する参照がある。
            "SELECT o.id, (SELECT SUM(x.v) FROM c AS x WHERE x.k1 = o.id AND x.v > o.v) AS s FROM t AS o ORDER BY o.id"
            // 集約引数が列参照でない（結果型が不明）。
            "SELECT o.id, (SELECT SUM(x.v + 1) FROM c AS x WHERE x.k1 = o.id) AS s FROM t AS o ORDER BY o.id"
            // スカラー集約のSELECT DISTINCT（isPlainScalarAggregateの対象外）。
            "SELECT o.id, (SELECT DISTINCT SUM(x.v) FROM c AS x WHERE x.k1 = o.id) AS s FROM t AS o ORDER BY o.id"
            // EXISTSの内側にLIMITがある（木にLimitが残る）。
            "SELECT o.id FROM t AS o WHERE EXISTS (SELECT 1 FROM c AS x WHERE x.k1 = o.id LIMIT 1) ORDER BY o.id"
            // EXISTSの内側に派生テーブルがある（木にDerivedが残る）。
            "SELECT o.id FROM t AS o WHERE EXISTS (SELECT 1 FROM (SELECT k1, v FROM c) AS q WHERE q.k1 = o.id) ORDER BY o.id"
            // 入れ子の相関EXISTS。
            "SELECT o.id FROM t AS o WHERE EXISTS (SELECT 1 FROM c AS x WHERE x.k1 = o.id AND EXISTS (SELECT 1 FROM d AS y WHERE y.v = x.v)) ORDER BY o.id"
            // 3枝以上のUNION ALLを含む相関サブクエリ。
            "SELECT o.id FROM t AS o WHERE EXISTS (SELECT 1 FROM c AS x WHERE x.k1 = o.id UNION ALL SELECT 1 FROM c AS x WHERE x.k1 = o.id AND x.v = 25 UNION ALL SELECT 1 FROM c AS x WHERE x.k1 = o.id AND x.v = 35) ORDER BY o.id"
        ]

    withDbHost "decorrelation-fallback" (fun host _owner ->
        let onSession = Session.Create(host, SessionOptions.Default, false)

        let offSession =
            Session.Create(
                host,
                { SessionOptions.Default with
                    Decorrelate = false
                },
                false
            )

        let seed =
            [
                "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
                "INSERT INTO t VALUES (1, 10), (2, 20), (3, 30)"
                "CREATE TABLE c (id INTEGER PRIMARY KEY, k1 INTEGER, v INTEGER)"
                "INSERT INTO c VALUES (1, 1, 15), (2, 1, 25), (3, 2, 35)"
                "CREATE TABLE d (id INTEGER PRIMARY KEY, v INTEGER)"
                "INSERT INTO d VALUES (1, 15), (2, 25), (3, 35)"
            ]

        for sql in seed do
            ok (onSession.Execute sql) |> ignore

        let textOf (s: Session) (sql: string) =
            let r = ok (s.Execute sql)

            [|
                yield "cols=" + String.concat "," r.Columns
                yield "rows=" + string r.Rows.Length
                for row in r.Rows do
                    yield row |> Array.map SqlLiteral.toSqlLiteral |> String.concat ","
            |]

        for sql in queries do
            let onText = textOf onSession sql
            Assert.Equal<string array>(onText, textOf offSession sql)
            // 全問で0行になっていないことを確かめる（比較が無意味にならない）。
            Assert.True(onText.Length > 2, sprintf "%s の結果が0行です" sql))
