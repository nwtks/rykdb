# SQLリファレンス

RykDbが受け付けるSQLの文法と意味を示す。
標準SQLとの主な相違点も併記する。

設計は[`architecture.md`](architecture.md)を参照する。

## 目次

1. [文](#1-文)
2. [字句](#2-字句)
3. [データ型](#3-データ型)
4. [リテラルとパラメータ](#4-リテラルとパラメータ)
5. [識別子と名前解決](#5-識別子と名前解決)
6. [式](#6-式)
7. [SELECT](#7-select)
8. [INSERT](#8-insert)
9. [UPDATEとDELETE](#9-updateとdelete)
10. [DDL](#10-ddl)
11. [トランザクション](#11-トランザクション)
12. [エラー](#12-エラー)
13. [既知の制限](#13-既知の制限)
14. [例](#14-例)

## 1. 文

文は次の形式を受け付ける。

```ebnf
statement ::= select | explain | insert | update | delete | ddl | transaction | show | describe | maintenance

select_core ::= SELECT [DISTINCT | ALL] select_item { "," select_item }
                [ FROM table_ref { join_clause } ]
                [ WHERE expr ]
                [ GROUP BY expr { "," expr } ]
                [ HAVING expr ]

select ::= select_intersect { ( UNION [ALL] | EXCEPT ) select_intersect }
           [ ORDER BY sort_key { "," sort_key } ]
           [ LIMIT expr ] [ OFFSET expr ]

select_intersect ::= select_core { INTERSECT select_core }

table_ref  ::= ident [ [AS] ident ]
             | "(" select ")" [AS] ident
join_clause ::= [ INNER | LEFT [OUTER] ] JOIN table_ref ON expr
             | CROSS JOIN table_ref
sort_key   ::= expr [ ASC | DESC ]

explain    ::= EXPLAIN [ANALYZE] SELECT ...

conflict_clause ::= ON CONFLICT [ "(" column_list ")" ]
                    ( DO NOTHING | DO UPDATE SET assignment { "," assignment } )

insert     ::= INSERT INTO ident [ "(" column_list ")" ]
               ( VALUES row { "," row } | SELECT ... )
               [ conflict_clause ] [ RETURNING expr { "," expr } ]
             | INSERT INTO ident DEFAULT VALUES
               [ conflict_clause ] [ RETURNING expr { "," expr } ]

update     ::= UPDATE ident SET assignment { "," assignment } [ WHERE expr ]
               [ RETURNING expr { "," expr } ]
delete     ::= DELETE FROM ident [ WHERE expr ] [ RETURNING expr { "," expr } ]

ddl        ::= CREATE TABLE [IF NOT EXISTS] ident "(" table_element { "," table_element } ")"
             | CREATE [UNIQUE] INDEX [IF NOT EXISTS] ident ON ident "(" column_list ")"
             | DROP TABLE [IF EXISTS] ident
             | DROP INDEX [IF EXISTS] ident
             | ALTER TABLE ident ( ADD [COLUMN] column_def
                                  | DROP [COLUMN] ident
                                  | RENAME [COLUMN] ident TO ident
                                  | RENAME TO ident
                                  | ALTER [COLUMN] ident ( SET DEFAULT expr
                                                        | DROP DEFAULT
                                                        | SET NOT NULL
                                                        | DROP NOT NULL ) )
             | ALTER INDEX ident RENAME TO ident
             | ANALYZE [TABLE] [ident] [SAMPLE n]

transaction ::= BEGIN [TRANSACTION] [READ ONLY] [ISOLATION LEVEL { SNAPSHOT | SERIALIZABLE }]
              | START TRANSACTION [READ ONLY] [ISOLATION LEVEL { SNAPSHOT | SERIALIZABLE }]
              | COMMIT [WORK] [TRANSACTION] | END
              | ROLLBACK [WORK] [TRANSACTION] [TO [SAVEPOINT] ident]
              | SAVEPOINT ident
              | RELEASE [SAVEPOINT] ident

show       ::= SHOW TABLES
             | SHOW INDEXES FROM ident
             | SHOW CREATE TABLE ident
             | SHOW STATUS
describe   ::= DESCRIBE [TABLE] ident
maintenance ::= CHECKPOINT | VACUUM
```

複数の文は`;`で区切る。
末尾の`;`は省略でき、区切りなしは`SyntaxError`になる。

`Session.Execute`は複数文を順に実行する。

- 結果を返す文（`SELECT` / `EXPLAIN` / `EXPLAIN ANALYZE` / `SHOW` / `DESCRIBE` / `RETURNING`付きDML）が1つだけなら、その結果を返す。
- 結果を返す文が複数、または0なら、`RowsAffected`の合計を返す。
- 結果を返さない文では`Columns`と`Rows`が空になる。

`EXPLAIN`と`EXPLAIN ANALYZE`は`SELECT`だけを受け付ける。
`EXPLAIN ANALYZE`は実行を伴うが、`SELECT`なので読み取り専用として扱う。

## 2. 字句

### コメント

- `--`は行末までコメントになる。
- `/* ... */`はブロックコメントになる。入れ子にできる。

```sql
/* 外側 /* 内側 */ 外側もコメント */
```

### 識別子

通常の識別子は先頭が文字または`_`、以降が文字・数字・`_`で構成される。

- Unicode文字を使える。数字から始めることはできない。
- テーブル名と索引名はUTF-8で128バイト以内。
- 大小文字は区別しない。
- 引用識別子は`"..."`で囲む。`""`で`"`を表現する。

```sql
SELECT "Order Id" FROM "My Table";
SELECT _u FROM t;
```

予約語の例は次のとおり。

```text
SELECT  FROM    WHERE   INSERT  INTO    VALUES  UPDATE  SET     DELETE
CREATE  TABLE   INDEX    DROP    ON      AND     OR      NOT     NULL
IS      IN      BETWEEN  LIKE    GROUP   BY      HAVING  ORDER   ASC
DESC    LIMIT   OFFSET   JOIN    INNER   LEFT    AS      DISTINCT
BEGIN   COMMIT  ROLLBACK PRIMARY KEY     UNIQUE  DEFAULT CASE    WHEN
THEN    ELSE    END      EXISTS  IF      TRUE    FALSE
```

予約語（`ORDER`など）を別名にするには引用識別子を使う。
`AS`を付けても予約語は識別子にならない（`SELECT 1 AS order`は`SyntaxError`）。
予約語でない語は`AS`を付けば別名にできる。
`RIGHT` / `UNION`などはFROM / JOINの表別名の位置で特別扱いされるため、`AS`が必要。

```sql
SELECT 1 AS right FROM t AS union;
SELECT 1 AS "order" FROM t;
```

### 記号と数値

演算子と区切り記号は次のとおり。

```text
<>   !=   <=   >=   ||   =   <   >   +   -   *   /   %   ;   ,   .   (   )
```

整数は`INTEGER`、小数点または指数部を持つ数値は`REAL`になる。
数値の直後に識別子を続けることはできない
（`0x1F` / `1_000` / `1e5x`は`SyntaxError`）。

```sql
0 42 -7       -- INTEGER
1.5 .5 1e3    -- REAL
```

`DECIMAL`リテラルはない。
厳密な小数は文字列リテラルを列の型へ変換して渡す。

### 文字列とバイナリ

文字列リテラルはシングルクォートで囲み、`'`は`''`で表す。

```sql
'abc'
'it''s'
```

バイナリリテラルは偶数桁の16進文字列を使う。

```sql
X'0A1B'
x'0a1b'
```

奇数桁や16進以外の文字を含むバイナリリテラルは構文エラーになる。

## 3. データ型

| 型          | 宣言名                     | 内部表現              | 表示                                   |
| ----------- | -------------------------- | --------------------- | -------------------------------------- |
| `BOOLEAN`   | `BOOLEAN`、`BOOL`          | 真偽値                | `TRUE` / `FALSE`                       |
| `INTEGER`   | `INTEGER`、`INT`、`BIGINT` | 64ビット符号付き整数  | `42`                                   |
| `REAL`      | `REAL`、`DOUBLE`           | IEEE 754倍精度        | `1.5`                                  |
| `DECIMAL`   | `DECIMAL`、`NUMERIC`       | 固定小数点数          | `150.25`                               |
| `TEXT`      | `TEXT`                     | UTF-16文字列          | `'abc'`                                |
| `BLOB`      | `BLOB`                     | バイト列              | `X'0A1B'`                              |
| `DATE`      | `DATE`                     | 日付                  | `2024-01-15`                           |
| `TIMESTAMP` | `TIMESTAMP`、`DATETIME`    | UTCオフセット付き時刻 | `2024-01-15T10:30:00.0000000Z`         |
| `UUID`      | `UUID`                     | GUID                  | `0f8fad5b-d9cb-469f-a165-70867728950e` |

`NULL`はリテラル専用で、列の型として宣言できない。

### 型引数

`DECIMAL(p, s)`の型引数は精度と位取りとして検証し、カタログに保存する。
`p`は1から28、`s`は0から`p`の範囲。
値が精度を超えるか、位取りより細かい桁を持つ場合は`ConstraintViolation`になる（丸めない）。
`DECIMAL`以外に型引数を付けるとエラー。
ただし`(`の直後が整数リテラルまたは識別子でない場合は型引数として読まず、`SyntaxError`になる。
型引数として読まれた要素のうち整数リテラルでないもの（`DECIMAL(nope)`など）は無視される。

```sql
CREATE TABLE t (v DECIMAL(3, 1));
INSERT INTO t VALUES (12.3);      -- 成功
INSERT INTO t VALUES (12345.6789); -- ConstraintViolation
```

### 型への自動変換

`INSERT`と`UPDATE`は値を列の型へ変換する。
変換できない場合は`TypeError`になる。

| 目標型      | 受け付ける値                                                     |
| ----------- | ---------------------------------------------------------------- |
| `INTEGER`   | `INTEGER`、`BOOLEAN`、小数部が0でint64範囲内の`REAL` / `DECIMAL` |
| `REAL`      | `REAL`、`INTEGER`、`BOOLEAN`、`DECIMAL`                          |
| `DECIMAL`   | `DECIMAL`、`INTEGER`、`REAL`、`BOOLEAN`                          |
| `BOOLEAN`   | `BOOLEAN`、0または1の`INTEGER` / `REAL`                          |
| `TEXT`      | すべての値（`NULL`は`NULL`のまま）                               |
| `BLOB`      | `BLOB`、UTF-8へ変換できる`TEXT`                                  |
| `DATE`      | `DATE`、`TIMESTAMP`、`yyyy-MM-dd`形式の`TEXT`                    |
| `TIMESTAMP` | `TIMESTAMP`、`DATE`、解析できる`TEXT`                            |
| `UUID`      | `UUID`、`Guid.TryParse`が通る`TEXT`                              |

`DECIMAL`への変換では`NaN`、無限大、decimal範囲外を拒否する。
`REAL`が`7.9e28`を超える場合も拒否する。

```sql
CREATE TABLE t (id INTEGER PRIMARY KEY, hired DATE, uid UUID);
INSERT INTO t VALUES (1, '2024-01-15', '0f8fad5b-d9cb-469f-a165-70867728950e');
```

### 比較規則

| 型                   | 比較規則                                                      |
| -------------------- | ------------------------------------------------------------- |
| 数値                 | `INTEGER`と`DECIMAL`はdecimal比較。`REAL`同士は浮動小数点比較 |
| `REAL`の`NaN`        | `REAL`同士では最大値。`NaN = NaN`は真                         |
| `TEXT`               | UTF-8バイト列の辞書順（Unicodeコードポイント順）              |
| `BLOB`               | バイト列の辞書順。短い方が先                                  |
| `DATE` / `TIMESTAMP` | 相互比較可。`DATE`はUTC午前0時として扱う                      |
| `UUID`               | GUIDの比較規則                                                |
| `BOOLEAN`            | `FALSE < TRUE`                                                |

`INTEGER` / `REAL` / `DECIMAL`をまたぐ比較は、値がdecimalで表せる範囲ならdecimalで比較し、
範囲外の有限値はfloatで比較する。
decimalで比較する場合、`REAL`は15桁のdecimalへ丸められる（例: `1.0000000000000002`は`DECIMAL 1`と等しい）。
絶対値が`1e-28`未満の極小値（0を除く）はdecimalでは0に潰れるためfloatで比較する。
異なる型の組み合わせ、`NaN`または`±Infinity`と整数・`DECIMAL`の比較は`TypeError`。
`BOOLEAN`と`INTEGER`は比較できない。

## 4. リテラルとパラメータ

### リテラル

| 値       | 書き方                                   |
| -------- | ---------------------------------------- |
| NULL     | `NULL`                                   |
| 真偽     | `TRUE` / `FALSE`                         |
| 整数     | `42`                                     |
| 実数     | `1.5` `1e3`                              |
| 文字列   | `'abc'`                                  |
| バイナリ | `X'0A1B'`                                |
| 日付     | `'2024-01-15'`（`DATE`列へ入れると変換） |
| 時刻     | `'2024-01-15T10:30:00Z'`                 |
| UUID     | `'0f8fad5b-…'`                           |

`DECIMAL` / `DATE` / `TIMESTAMP` / `UUID`の専用リテラルはない。
文字列リテラルを列の型へ変換するか、パラメータで渡す。

### 位置パラメータ

`?`は位置パラメータ。
出現順が引数配列の添字になる。

```fsharp
let sql = "SELECT id FROM people WHERE age >= ? AND name LIKE ? LIMIT ?"
let parameters =
    [| SqlValue.Int 20L
       SqlValue.Text "a%"
       SqlValue.Int 10L |]

session.Execute(sql, parameters)
```

- `VALUES`、述語、`HAVING`、`LIMIT`、`OFFSET`、`LIKE`パターンなどに使える。
- 値をSQL文字列へ連結しないため、SQLインジェクションを防ぐ。
- 個数不一致、`SqlValue.Unloaded`、nullの`TEXT` / `BLOB`、null配列は`TypeError`。
- `EXPLAIN`でも定数パラメータを計画に使える。

### 名前付きパラメータ

`:name`は名前付きパラメータ。
`Session.Execute(sql, Map<string, SqlValue>)`と`Session.TryOpenReader(sql, Map<string, SqlValue>)`で値を渡す。

```fsharp
session.Execute("SELECT id FROM people WHERE age >= :min", Map [ "min", SqlValue.Int 20L ])
```

- `?`と`:name`は混在できない。
- 値を渡さなかった名前は`SyntaxError`。
- 名前付きパラメータの名前は大小文字を区別する（`:ID`と`"id"`は一致しない）。
- 位置パラメータと同じく値は式として埋め込む。

### 文字数

文字数はUnicodeコードポイント単位で数える。

- `LENGTH`はコードポイント数を返す。
- `LIKE`の`_`はコードポイント1個に一致する。
- `ESCAPE`文字はコードポイント1個で指定する。

サロゲートペアは1文字、結合文字は別々のコードポイントとして数える。

## 5. 識別子と名前解決

```sql
SELECT p.id, p.name FROM people p;
SELECT id FROM people p;
SELECT people.id FROM people;
SELECT "Order Id" FROM "My Table";
```

- 修飾なしの列名は、一致する列が1つだけのとき解決する。
- 同名の列が複数ある場合は曖昧として`NameError`になるため、修飾が必要。
- 別名を付けた場合は別名で修飾する（実名では解決しない）。
- 名前の比較は大小文字を区別しない。
- 重複したテーブル名・別名は大小文字違いでも`NameError`
  （同じテーブルの自己結合には別名が必要）。

## 6. 式

### 6.1演算子の優先順位

優先順位が高いものから示す。

| 優先順位 | 演算子                                                                                            | 意味                                       |
| -------: | ------------------------------------------------------------------------------------------------- | ------------------------------------------ |
|        1 | `.`                                                                                               | 修飾                                       |
|        2 | `()`                                                                                              | 関数呼び出し・グループ化                   |
|        3 | `-` `+`                                                                                           | 単項符号（`+x`はそのまま、`-x`は符号反転） |
|        4 | `*` `/` `%`                                                                                       | 乗除算                                     |
|        5 | `+` `-` `\|\|`                                                                                    | 加減算・文字列連結                         |
|        6 | `=`, `<>`, `!=`, `<`, `<=`, `>`, `>=`, `IS [NOT] NULL`, `[NOT] IN`, `[NOT] BETWEEN`, `[NOT] LIKE` | 述語                                       |
|        7 | `NOT`                                                                                             | 論理否定                                   |
|        8 | `AND`                                                                                             | 論理積                                     |
|        9 | `OR`                                                                                              | 論理和                                     |

算術演算と文字列連結は左結合する。

### 6.2 3値論理

述語の結果は`TRUE` / `FALSE` / `UNKNOWN`のいずれかになる。

| 式                                        | 結果      |
| ----------------------------------------- | --------- |
| `NULL = NULL`、`NULL <> NULL`、`1 = NULL` | `UNKNOWN` |
| `NULL AND FALSE`                          | `FALSE`   |
| `NULL AND TRUE`                           | `UNKNOWN` |
| `NULL OR TRUE`                            | `TRUE`    |
| `NOT NULL`                                | `UNKNOWN` |
| `x IS NULL`、`x IS NOT NULL`              | 常に真偽  |

`WHERE`と`HAVING`では`UNKNOWN`を偽として扱う。
算術と`ABS`では`NULL`が伝播する。
`CASE`の条件も3値論理で判定し、`NULL` / `UNKNOWN`は偽として扱う。

### 6.3算術

| 式              | 結果                          |
| --------------- | ----------------------------- |
| `1 + 2`         | `3`                           |
| `10 / 4`        | `2`。整数同士の除算は切り捨て |
| `10 % 4`        | `2`                           |
| `1 + NULL`      | `NULL`                        |
| `1 / 0`         | `0での除算`エラー             |
| `1.5 + 1`       | `REAL`                        |
| `'a' \|\| 'b'`  | `'ab'`                        |
| `'a' \|\| NULL` | `NULL`                        |

`REAL`が含まれれば結果は`REAL`。
`INTEGER`同士は`INTEGER`、`DECIMAL`同士は`DECIMAL`、混合は`DECIMAL`。
片方が`NULL`なら結果も`NULL`。
数値以外（`TEXT` / `BOOLEAN` / `DATE`など）が混ざる場合もエラーにはならず`NULL`を返す。
ただし`/`と`%`は0除算を先に検査するため、右辺が0なら他方が数値以外でも`ConstraintViolation`になる。
実数除算には`10 / 4.0`のように小数を使う。

### 6.4述語

```sql
x = 1  x <> 1  x != 1
x < 1  x <= 1  x > 1  x >= 1
x IS NULL  x IS NOT NULL
x IS TRUE  x IS NOT TRUE
x IS FALSE  x IS NOT FALSE
x IS UNKNOWN  x IS NOT UNKNOWN
x IN (1, 2, 3)
x NOT IN (1, 2, 3)
x BETWEEN 1 AND 10
x NOT BETWEEN 1 AND 10
name LIKE 'a%'
name NOT LIKE 'a%'
```

`BETWEEN`は両端を含む。
`IN`には式のリストまたはサブクエリを指定できる。

`LIKE`のワイルドカードは次のとおり。

| 記号 | 意味            |
| ---- | --------------- |
| `%`  | 0文字以上       |
| `_`  | 1コードポイント |

エスケープ文字を指定できる。

```sql
name LIKE 'a!%' ESCAPE '!'
```

`!%`の`!`をエスケープとして解釈し、末尾の`%`をリテラルとして扱う。

- パターン末尾にエスケープ文字だけが残る場合は`TypeError`。
  定数パターンの検証とコンパイルは計画時に行うため、対象が0行でもエラーになる。
- `ILIKE`や既定の`\`エスケープはない。
- `NULL`に対する`LIKE`の結果は`NULL`。
  ただし`ESCAPE`付きの場合は、エスケープ文字だけが`NULL`検査の対象で、対象・パターンが`NULL`でも表示文字列として照合される。

`IS TRUE` / `IS FALSE` / `IS UNKNOWN`は`WHERE`と同じ規則で真偽を判定する。
`BOOLEAN`はそのまま、`INTEGER`は`0`が`FALSE`・非`0`が`TRUE`、それ以外は`UNKNOWN`。
`NOT` / `AND` / `OR` / `CASE WHEN`も同じ規則を使う。

### 6.5集約関数

| 関数       | 戻り値                | 空のグループ | `NULL`   |
| ---------- | --------------------- | ------------ | -------- |
| `COUNT(*)` | `INTEGER`             | `0`          | 数える   |
| `COUNT(x)` | `INTEGER`             | `0`          | 数えない |
| `SUM(x)`   | `DECIMAL`または`REAL` | `NULL`       | 無視     |
| `AVG(x)`   | 常に`REAL`            | `NULL`       | 無視     |
| `MIN(x)`   | 入力と同じ型          | `NULL`       | 無視     |
| `MAX(x)`   | 入力と同じ型          | `NULL`       | 無視     |

```sql
SELECT dept_id,
       COUNT(*) AS c,
       SUM(salary) AS total,
       AVG(salary) AS mean,
       MIN(name) AS lo,
       MAX(name) AS hi
FROM people
GROUP BY dept_id
HAVING COUNT(*) > 1
ORDER BY dept_id;
```

- `GROUP BY`を省略した集約は表全体を1グループとして計算する。
  `FROM`がない集約は1行を入力とする。
- `SUM`と`AVG`に数値以外を渡すと`TypeError`。
- 集約引数には`DISTINCT`を指定できる。
- `*`を使えるのは`COUNT(*)`だけ。
  `MIN(*)` / `SUM(*)` / `COUNT(t.*)`は`SyntaxError`。
- 集約と`GROUP BY`を使うクエリでは`SELECT *`を使えない。
  集約も`GROUP BY`もない`HAVING`は構文エラー。
- 集約呼び出しは`WHERE` / `JOIN ... ON` / `GROUP BY` / `UPDATE`の`SET`に書けない。
  行が0行でも計画時に`NameError`。
- 集約後の`SELECT` / `HAVING` / `ORDER BY`の参照は識別子の大小文字を区別しない。
  リテラルは型で区別する（`1`と`1e0`は別の式）。

### 6.6スカラー関数

関数名の大小文字は区別しない。

| 関数                  |  引数 | 戻り値             | `NULL`                 |
| --------------------- | ----: | ------------------ | ---------------------- |
| `UPPER(x)`            |     1 | `TEXT`             | `NULL`                 |
| `LOWER(x)`            |     1 | `TEXT`             | `NULL`                 |
| `TRIM(x)`             |     1 | `TEXT`             | `NULL`                 |
| `LENGTH(x)`           |     1 | `INTEGER`          | `NULL`                 |
| `ABS(x)`              |     1 | 入力と同じ数値型   | `NULL`                 |
| `ROUND(x)`            |     1 | 入力と同じ数値型   | `NULL`                 |
| `COALESCE(a, b, ...)` | 1以上 | 最初の非`NULL`の型 | すべて`NULL`なら`NULL` |
| `CAST(x AS type)`     |     1 | 変換後の型         | `NULL`                 |

`CAST`は型引数を無視して変換する。
`TEXT`から数値・真偽値への変換もできる。
`COALESCE`は最初の非`NULL`が見つかった時点で残りの引数を評価しない（`CASE`と等価）。

```sql
CAST('42' AS INTEGER)
CAST('TRUE' AS BOOLEAN)
CAST(3.14 AS TEXT)
```

未知の関数、引数不足、引数過多はエラー。
空の引数リストは構文エラー。

### 6.7 CASE式

```sql
CASE
  WHEN 条件 THEN 値
  [WHEN 条件 THEN 値 ...]
  [ELSE 値]
END
```

条件を上から順に評価し、最初に真となった`THEN`を返す。
`ELSE`を省略し、真となる条件がない場合は`NULL`。
条件が`NULL` / `UNKNOWN`のときは次の分岐へ進む。

```sql
CASE WHEN age > 30 THEN 'senior'
     WHEN age > 20 THEN 'mid'
     ELSE 'junior'
END
```

単純`CASE`（`CASE 式 WHEN 値 THEN ...`）は未対応で`SyntaxError`。
式とサブクエリの入れ子には深さ制限を設けない。

## 7. SELECT

### 7.1基本文法

```sql
SELECT [DISTINCT | ALL] select_item [, ...]
FROM table_ref [ [AS] alias ]
     [join_clause ...]
[WHERE expr]
[GROUP BY expr [, ...]]
[HAVING expr]
[{ UNION [ALL] | INTERSECT | EXCEPT } select_core ...]
[ORDER BY expr [ASC | DESC] [, ...]]
[LIMIT expr]
[OFFSET expr]
```

`FROM`は省略できる。
`SELECT 1`は1行1列を返し、列名は式の表示文字列になる。
`FROM`がないクエリでは`*`と`t.*`を使えない。

`ALL`は既定と同じく重複を残す。
`ALL`は予約語ではないが、`SELECT`直後ではこの綴りとして消費される
（`ALL`という列名は`"ALL"`で参照する）。
`DISTINCT`と`ALL`は同時に書けない（`SELECT DISTINCT ALL`は`SyntaxError`）。

`GROUP BY`の整数リテラルは序数ではなく定数式（`GROUP BY 1`は全行を1グループ）。
序数を使えるのは`ORDER BY`だけ。

`JOIN`は次の形式を受け付ける。

```sql
INNER JOIN table ON expr
JOIN table ON expr
LEFT JOIN table ON expr
LEFT OUTER JOIN table ON expr
CROSS JOIN table
```

`CROSS JOIN`以外は`ON`を省略できない。
`CROSS JOIN`は`INNER JOIN ... ON TRUE`と同じ直積で、`ON` / `USING`は書けない
（`CROSS JOIN ... ON`は`SyntaxError`）。
意味と計画は`INNER JOIN ... ON TRUE`と同じだが、`EXPLAIN`では`Join(CROSS, ...)`と表示される。
`RIGHT` / `FULL` / `NATURAL` / `USING` / `LATERAL`、カンマ結合は未対応で、
いずれも明示的な`SyntaxError`（`AS`を付ければ同じ語を別名として使える）。

### 7.2評価順

```text
FROM → JOIN → WHERE → GROUP BY → 集約 → HAVING → ORDER BY
→ 射影 → DISTINCT → LIMIT / OFFSET
```

`OFFSET`の後に`LIMIT`を適用する。

### 7.3結果の列名

| 記述             | 列名         |
| ---------------- | ------------ |
| `SELECT id`      | `id`         |
| `SELECT id AS x` | `x`          |
| `SELECT (1 + 2)` | `(1 + 2)`    |
| `SELECT *`       | 各列名       |
| `SELECT t.*`     | 修飾付き列名 |

クライアントで列名を参照する場合は`AS`を付ける。

`ORDER BY` / `GROUP BY` / `HAVING`では`SELECT`項目の別名を参照できる。
入力に同名の列がある場合は列が優先される。
入力で曖昧な名前（複数テーブルに同名の列）は列として解決できないため、別名が優先される。
別名が重複した場合（`SELECT a AS x, b AS x`）はエラーにせず、後ろの項目を優先する。

### 7.4索引と走査

`WHERE`の列比較が索引に使える場合は索引走査を選ぶ。

| 条件                                             | 走査                |
| ------------------------------------------------ | ------------------- |
| 主キー全列が定数と等しい                         | `PkLookup`          |
| 複合主キーの先頭から連続する列が定数と等しい     | `PkPrefixScan`      |
| その次の主キー列が`IN`リスト                     | `PkPrefixInLookup`  |
| その次の主キー列に範囲がある                     | `PkPrefixRangeScan` |
| 単一主キー列が`IN`リスト（または同じ列の`OR`）   | `PkInLookup`        |
| 索引の先頭から連続する列が定数と等しい           | `IndexLookup`       |
| 索引の先頭列が`IN`リスト（または同じ列の`OR`）   | `IndexInLookup`     |
| 索引の先頭列の範囲、または前置等値の次の列の範囲 | `IndexRangeScan`    |
| 単一主キー列の範囲（下限のみ・上限のみ・両方）   | `RangeScan`         |
| 使用可能な条件がない                             | `SeqScan`           |

`ORDER BY` / `LIMIT` / `OFFSET`が無く、必要な列が「索引列 + 主キー」に収まる場合でも、
索引の全走査へは置き換えない。
列マスクを適用した`SeqScan`のほうが速いため、
行本体の復号を省略したい場合は索引で絞る（`IndexLookup` / `IndexRangeScan`）形で使う。
主キー列だけが必要な場合も`SeqScan`のまま。

`ANALYZE`の統計があるテーブルでは、候補ごとに推定行数を比べ、
十分に絞れない場合（既定では推定行数が表の1/4を超える場合）は`SeqScan`を選ぶ。
この判定は索引候補だけでなく主キー前置・範囲・`IN`候補にも適用される（`PkLookup`は対象外）。
候補の推定行数は走査の種類で求め方が異なり、等値はMCV→索引prefix NDV→行数/10の順で、
範囲・前置範囲・前置`IN`は`WHERE`全体の選択性から求める。
`EXPLAIN`の`rows=`はこれとは別の式で見積もるため、選択時の推定と表示が食い違うことがある。
統計が無いときの優先順は`PkLookup` > `PkPrefixInLookup` > `PkPrefixRangeScan` > `PkPrefixScan` > `IN`引き > 単一主キー範囲 > 索引等値/範囲。
索引が複数ある場合はMCV（単一列）・索引prefix NDVの小さい候補を優先する。
同じ列への範囲比較が2つ以上ある場合（`v >= 100 AND v < 200`）は、独立な積ではなく
下限/上限の交差1回で選択性を見積もる。
同じ列の等値がある場合は範囲を等値の値で判定し、矛盾（`x = 0 AND x > 0`）は0行扱い、
等値が含む範囲（`x = 5 AND x >= 0`）は等値だけを見積もる。
ワイルドカードの無い`LIKE 'abc'`は等値として見積もる。
`prefix%`の`LIKE`は`ANALYZE`が保存するテキスト列の値標本（最大128件）の
前方一致の割合で見積もる（標本に無い場合も1標本分の下限を残す）。

複合索引では先頭列から順に条件が必要になる。

```sql
CREATE INDEX ix_pair ON t (a, b);

SELECT * FROM t WHERE a = 1 AND b > 2; -- IndexRangeScan
SELECT * FROM t WHERE a > 2;           -- IndexRangeScan
SELECT * FROM t WHERE b > 2;           -- SeqScan
SELECT * FROM t WHERE a = 1;           -- IndexLookup
SELECT * FROM t WHERE a = 1 AND b = 2; -- IndexLookup
```

走査に使う等値・範囲は列の宣言型と定数の型が一致する場合だけ選ぶ。
型が異なる述語は`SeqScan`で評価する
（評価自体は数値同士や`DATE` / `TIMESTAMP`間でも可能）。

範囲走査は下限・上限のどちらか一方だけでも使う。
`<` / `<=`だけでも索引範囲になる。
`LIKE`は最初のワイルドカード（`%` / `_`）の手前までを索引範囲へ変換する
（例: `LIKE 'ab_c%'`は`['ab', 'ac')`、`LIKE 'abc%def'`は`['abc', 'abd')`）。
上限は前置の末尾の文字を1つ進めたもので、末尾が`U+FFFF`の場合は上限なしになる。
変換するのは正の`LIKE`（`ESCAPE`なし）だけであり、`NOT LIKE`は変換しない。
先頭がワイルドカードのパターン（`LIKE '%abc'`）は`SeqScan`とFilterで評価する。
`ESCAPE`付きの`LIKE`は索引範囲にしない。
列参照を含まない定数式（`1 + 1`、`CAST(1 AS INTEGER)`など）も等値・範囲の値に使える。
`IN`リストと、同じ列の等値だけを`OR`で並べた条件は、キーごとの等値引きを連結して読む。
キーは`IN`の並び順に引き、重複するキーは1回にまとめる（`ORDER BY`が無ければ行順は保証されない）。
`IN`に`NULL`が含まれる場合や、列・型が合わない場合は`SeqScan`とFilterで評価する。
複合主キーでは、等値前置の次の列の`IN` / 範囲も前置走査のまま読める。
前置範囲の上限が無い場合も等値前置の外へはみ出さない。
走査が保証する等値・`IN`リスト・同一列の等値`OR`は上の`Filter`から除く
（走査が保証しない残りの述語だけを再評価する）。
複合主キー前置の`BETWEEN`も除く。
単一列の`RangeScan` / `IndexRangeScan`は等値も`BETWEEN`も吸収せず`Filter`に残す
（範囲選択性の見積りに使うため。`>= 5 AND <= 5`のような等値相当の範囲も残る）。

```sql
SELECT * FROM t WHERE id IN (1, 3);    -- PkInLookup(1; 3)
SELECT * FROM t WHERE id = 1 OR id = 3; -- PkInLookup(1; 3)
SELECT * FROM t WHERE a IN (1, 3);     -- 索引があれば IndexInLookup
```

`UPDATE` / `DELETE`の`WHERE`も同じ規則で候補行を選ぶ。
走査は候補の十分条件にだけ使い、行の可否は`WHERE`の再評価で決まる
（相関`EXISTS` / `IN`があればセミ/アンチ結合で候補を絞り、その述語は行ごとに評価しない。
評価順は「候補を集めてから適用」なので、文内の先行行の更新は見えない）
（範囲の閉区間など、候補が広めでも結果は変わらない）。

索引エントリの値は空。
キーは索引列と主キーから復元し、被覆していない列は主キーlookupで取得する。

### 7.5結合

| 条件                                                 | アルゴリズム      |
| ---------------------------------------------------- | ----------------- |
| 左の見積りが32行以下で、右を主キーまたは索引で引ける | Index Nested Loop |
| 両方を結合キー順に走査できる                         | Merge Join        |
| 等値結合キーがあるが上記でない                       | Hash Join         |
| 等値結合キーがない                                   | Nested Loop       |

INLとマージ結合は、型が一致する列どうしの等値キーがある場合だけ候補になる（型が違う等値はハッシュ結合へ直行する）。
マージ結合は結合キーの並びが両側で正確に揃う場合だけ選ぶ。
INLは右部分木が`Scan`（または`Filter`越しの`Scan`）で、吸収した述語を再構成でき、引き方がキー集合をちょうど被覆する場合だけ選ぶ。

`CROSS JOIN`は内部では`INNER JOIN ... ON TRUE`として計画するため、等値キーが無ければ`Nested Loop`（直積）になる。
ただし`WHERE`の等値が`ON`へ昇格すると、ハッシュ結合・マージ結合・INLにもなり得る。
結合順の並べ替えは`INNER JOIN`と同じ扱いで、`LEFT JOIN`を境界にした区間の内側でだけ動かす。

相関`EXISTS` / `NOT EXISTS`は、書き換えられる形ならセミ結合 / アンチ結合として実行する。
`EXPLAIN`では`SemiJoin(HashJoin, on=...)` / `AntiJoin(HashJoin, on=...)`として現れる。
セミ/アンチ結合は出力が左のみで、結合順の並べ替えの対象にはしない。

右部分木が`PkLookup` / `IndexLookup`の場合は、走査が吸収した等値をresidualへ戻してINLを使う。
再構成できない場合はINLにしない。

等値キーは原則として列の型が一致する場合に使う。
比較できない型の等値（`INTEGER` = `TEXT`など）は計画時に`TypeError`。
`INTEGER`と`DECIMAL`、`DATE`と`TIMESTAMP`の等値は、`keyNormalize`で
同じキーに寄せられるためハッシュ結合のキーにする
（`1`と`1.0`、`DATE`列の`2024-01-01`とその日付の深夜UTCの`TIMESTAMP`が一致する）。
`REAL`と`INTEGER` / `DECIMAL`の等値も、decimalで表せる範囲の`REAL`を15桁のdecimalへ丸めたキーでハッシュ結合する。
範囲外の`REAL`は丸めずそのままキーにする。
丸めだけで一致した組は元の等値をresidualで再検査して除外する。
`NaN` / `±Infinity`と整数・DECIMALの比較は従来どおり`TypeError`（ただし浮動小数キーを持つ行が実際に符号化される場合だけ）。

等値キー以外のON句（residual）は、結合キーが一致した候補ペアにだけ評価する。
そのため静的には型が決まらない比較（演算結果どうしなど）の型エラーは、
候補ペアが0組なら報告せず0行になる。
列参照どうしの比較など型が静的に決まる比較は、行の有無に関係なく計画時に`TypeError`。

ONの等値は列参照どうしに限らず、片側または両側がそのテーブルの列だけを参照する式（数値演算・CASTなど）でも、
型が静的に分かって比較可能ならハッシュ結合のキーにする
（例: `c.v = b.v + 1000`）。
ただし両側とも列を参照している必要があり、定数だけの側はキーにできない。
式キーでは元のON全体を候補ごとに再評価し、正規化の丸めだけで一致した組を除く。
式キーの型推論は列・リテラル・CAST・数値演算に限り（深さ32まで）、
関数呼び出しなど型が決まらない式は従来どおり入れ子ループで評価する。

`NULL`は`=`で一致しない。
`LEFT JOIN`では一致しない左行へ`NULL`を補う。

ハッシュ結合は`INNER JOIN`では推定行数の小さい側をbuildする
（左をbuildするときは`EXPLAIN`で`HashJoin(left)`と表示し、スピル見積りは付けない）。
右をbuildするときだけ、作業メモリを超える見込みなら`HashJoin(spill=…KB)`と表示する。
同点の場合は右をbuildする。
`LEFT JOIN`は常に右をbuildする。

結合順はSelinger DP（左深）で決める。
ハッシュ結合のコストはbuild行数 + probe行数 + 新しい行数 + build行数×0.1 + スピルペナルティ
（スピル1行あたり2 + パーティション1つあたり8）+ ブロック読み換算（0.5行訪問/ブロック）。
マージ結合・INL・入れ子ループのコスト式はそれぞれ異なる（INLのprobe重みは一意索引0.5・非一意0.8など）。
同点なら`FROM`で先に書かれたテーブルを優先し、同じ出力順の状態は最大16個残す。
DPが使えない場合は貪欲法に落とす。
12表を超える結合も貪欲法になり、`EXPLAIN`の末尾に`Join order: 13 tables, greedy fallback (DP limit 12)`と注記する。

`LEFT JOIN`を境界にINNER区間だけを並べ替える。
ただし`LEFT JOIN`より後ろに書いたINNERでも、ONの参照がそれより前の表だけで閉じているものは
`LEFT JOIN`の前へ繰り上げる（結果は変わらない）。
繰り上げの判定にはONの列参照がすべて修飾付きである必要があり、裸の列名や相関サブクエリを含むONは繰り上げない。
先頭の`INNER JOIN`区間では、後ろに`LEFT JOIN`があっても`FROM`の先頭テーブルをDPで選ぶ
（`LEFT JOIN`の左側は固定する）。
このときON述語は参照先が揃った結合へ昇格して評価する。

`ANALYZE`の統計があれば行数・列NDV・NULL率・ヒストグラムを使う。
統計が無い場合は等値結合述語1本ごとに選択性を1/10と見積もり、述語で繋がらない候補は直積として見積もる。
`IN (SELECT ...)`は内側の値集合の個数（NULLを除く）を外側列のNDVで割って見積もる。
内側にNULLを含む`NOT IN`はTRUEが無いためそれ以外の行は0行になる。
相関`EXISTS`は`COALESCE(IN集合, FALSE)`として現れるが、同じく内側の値集合の個数で見積もる。
複合主キー前置の範囲は、範囲幅の割合に両端包含の1値分（1/NDV）を足して見積もる。
等値キーが無い`CROSS JOIN`は `左 * 右`。
`INNER JOIN` / `LEFT JOIN`は、行ペアの一致確率（min/maxの一様分布）で内部結合の行数を見積もる。
派生テーブルとの結合は、内側の別名を派生計画の走査元テーブルの統計で解決する。
セミ/アンチ結合は、等値キーが無い場合に異なるテーブルの列比較（範囲）をmin/maxの一様分布で
行ペアの一致確率に変換し、内側の行数で「少なくとも1回一致する」確率へ直す。
結合順の見積りも実行時と同じ条件でアルゴリズムを選ぶ。
型が違う等値は結合キーにせず（入れ子ループ）、右が走査でないINLと、左が走査でないマージ結合は候補にしない。

`SELECT *`の列順は結合順を並べ替えても`FROM`に書いた論理順を維持する。

```sql
SELECT p.id, p.name, d.dname
FROM people p
JOIN depts d ON p.dept_id = d.id
ORDER BY p.id;

SELECT p.id, d.dname
FROM people p
LEFT JOIN depts d ON p.dept_id = d.id;
```

### 7.6 ORDER BY

ソートは外部マージソートを使う。
既定の管理メモリ64MiBを超える入力は一時ファイルへ退避する。

- `NULL`は`ASC`で先頭、`DESC`で末尾。
  `NULLS FIRST` / `NULLS LAST`は未対応。
- `LIMIT`付きで`ORDER BY`の全キーが降順かつ主キー/索引の先頭列に一致する場合、
  `Scan(t, RangeScanDesc)` / `Scan(t, IndexRangeScanDesc(ix))`で末尾から読む（`Sort`なし）。
  `WHERE`の上限・下限があれば`RangeScanDesc(*..100)` / `RangeScanDesc(90..*)` / `RangeScanDesc(20..30)`のように
  その範囲内だけを逆順に読み、下限を下回ったら止める。
  transaction中の`INSERT` / `DELETE` / `UPDATE`は、未確定の行も含めて逆順にマージして返す。
  非UNIQUE索引は主キー列をtie-breakerに含めるため、`ORDER BY v DESC, id DESC`も索引順で満たせる。
- `LIMIT`付きの昇順`ORDER BY`も同じ tie-breaker を使う。
  `ORDER BY v, id`は非UNIQUE索引`(v)`の順（`v`の同値内は主キー順）で`Sort`なしに読める。
- `WHERE`の等値前置（複合主キー/索引の先頭列の等値）で先頭が固定されている場合、
  その後の列の`ORDER BY`も昇順・降順とも索引順で満たせる（`Sort`なし）。
  例: `WHERE a = 1 ORDER BY b`は主キー`(a,b,c)`順、`WHERE v = 5 ORDER BY id`は索引`(v)`の後ろの主キー順。
  等値前置に続く範囲列から始まる`ORDER BY`も対象
  （`WHERE a = 1 AND b BETWEEN 2 AND 5 ORDER BY b DESC`）。
  範囲（`a > 1`など）だけでは先頭が固定されないため対象外。
  ただし索引の範囲走査で上限が無い場合（`WHERE a = 1 AND b > 2 ORDER BY b`など）は先頭固定とみなされず`Sort`が残る。
- `DISTINCT` + `ORDER BY` + `LIMIT`も、射影が単純な列参照なら索引順のストリーミング重複除去で`Sort`を省く。
  `DISTINCT`だけ（`ORDER BY` / `LIMIT`なし）の場合は索引の全走査へは置き換えない。
  ただし`ORDER BY`が射影列順に一致する場合や、参照列が被覆されて`WHERE`が絞らない場合は、`LIMIT`が無くても置き換える。
- `MAX(主キー先頭列)`と`MAX(索引先頭列)`は逆順端点の先頭1行で求める。
  対象は`INTEGER` / `DECIMAL` / `TEXT` / `DATE` / `TIMESTAMP`列だけであり、`REAL`（`NaN`の順序）・`BOOLEAN`・`BLOB`・`UUID`は対象外。
- 同値行の順序は保証しない。
- 列参照、式、序数（1始まり）を指定できる。
  序数として扱うのは1以上の整数リテラルだけ（`ORDER BY 2`）。
  `ORDER BY 0`は範囲外エラー、`ORDER BY -1` / `ORDER BY 1.0`は定数式（全行同値で並び替えは起きない）。
- 列参照の修飾子は実際のテーブル名・別名に一致させる。
  存在しない修飾付きの列（`ORDER BY u.v`で`u`はあるが`u.v`が無い）を裸の名前に落として解決しない。
- 比較できない型（`INTEGER`と`TEXT`、非有限`REAL`と他型など）が同じキーに混ざると`TypeError`。
- 集約クエリ（`GROUP BY` / 集約関数）の`ORDER BY`では`GROUP BY`の式と集約呼び出しを参照できる。
  集約の別名・序数（集約の選択項目を指すもの）も同じ規則で解決する。
  集約していない列を書くと`NameError`。

```sql
SELECT dept_id, COUNT(*) FROM people GROUP BY dept_id ORDER BY COUNT(*) DESC;
SELECT dept_id, COUNT(*) AS c FROM people GROUP BY dept_id ORDER BY c;
SELECT age / 10, COUNT(*) FROM people GROUP BY age / 10 ORDER BY age / 10;
```

単一テーブル（集約・`DISTINCT`・`JOIN`なし）で、すべての`ORDER BY`キーが列参照であり、
走査の自然順（主キーまたは索引）の先頭と昇順で一致する場合はソートを省略する。
主キー/索引の先頭列だけでも、その列で走査順が決まるため省略できる。
`LIMIT`がある場合は、`ORDER BY`を満たす主キー/索引の全走査を選び、先頭から必要な行だけを読む。
`WHERE`の等値・範囲は走査の下限・上限として引き継ぎ、昇順は下限から、降順は上限から読む
（範囲外の先頭行を読み飛ばさない）。

```sql
CREATE INDEX ix_people_age ON people (age);
SELECT * FROM people ORDER BY age LIMIT 10; -- ix_people_age を先頭から10行
```

`LIMIT`付きの`Sort`はtop-Nとして先頭n行だけを保持する。
`OFFSET + LIMIT`が64を超える場合は通常の外部ソートを使う。
top-Nが効くのは`Sort`の直上（射影越しを含む）に`Limit`がある場合だけであり、`DISTINCT`や集約が間にあると効かない。
別の索引で絞っている場合も、`ORDER BY`の列に索引があれば、LIMIT件に届くまでに
読むと見積れる行数が元の索引引きより少ないときに限り索引順の走査へ差し替える
（例: `w = 5`（2%）の400行をソートするより、`v`の索引順に読んで`w = 5`で絞る方が少ない）。
昇順・降順とも同じ規則で、降順は既存の索引引きを境界付きの逆順走査へ変換する。
この差し替えには`ANALYZE`の統計とリテラルの`LIMIT` / `OFFSET`が必要であり、統計が無いテーブルでは行わない。
`LIMIT`が無い場合も、参照列（SELECT・WHERE・ORDER BY）が索引列 + 主キーで被覆され、
かつWHEREが全体の1/4未満には絞らないときは、索引順に読んで`Sort`を省く
（被覆されない列や選択的な索引引きがあるときは`Sort`を残す）。
統計が無い場合は`WHERE`の選択性を0.1と見積もるため、通常は差し替えない。

`GROUP BY`の列が`ORDER BY`の先頭（昇順）と一致し、`LIMIT`がある場合は、
`GROUP BY`の列を先頭とする主キー/索引の全走査を選び、
索引順のストリーミング集約で先頭のグループだけを計算する（`Sort`は省く）。
`LIMIT`が無くても、被覆などの条件を満たせば同じ差し替えが起きる。
実行時も、走査順が`GROUP BY`列の集合と一致すれば`ORDER BY` / `LIMIT`の有無にかかわらずストリーミング集約を使う。

```sql
CREATE INDEX ix_g_v ON g (v);
SELECT v, COUNT(*) FROM g GROUP BY v ORDER BY v LIMIT 2; -- ix_g_v を先頭から読み、2グループで打ち切る
```

単一テーブルで`GROUP BY`も集約も無い`SELECT MIN(列) FROM t`（集約が1つだけ）は、
その列を先頭とする主キー/索引の端点から`IS NOT NULL`を満たす`1`行を読む。
`MAX`は同じ列の逆順端点から`1`行読む。
`WHERE`の範囲で既に索引走査が選ばれている場合も、
MINは昇順走査の先頭1行、MAXは上限を引き継いだ降順走査の先頭1行で打ち切る。
`MIN(列), MAX(列)`のようにMIN/MAXだけを同時に集約する場合は、
列（と方向）ごとの端点走査を`UnionAll`で1行ずつまとめ、その上で集約する
（`WHERE`の範囲は端点走査の境界として引き継ぐ。`COUNT(*)`など他の集約が混ざると対象外）。
このまとめ方は元の走査が`SeqScan`の場合だけであり、既に範囲走査が選ばれている場合は対象外。
単一の端点最適化も`DISTINCT`付きの集約には使わない。
`REAL`列は索引キーの順序と比較順が一致しない場合があるためどちらも対象外。

### 7.7 LIMITとOFFSET

- 値は0以上の定数式。
  リテラル、パラメータ、定数式を受け付ける。
  整数として評価され、`LIMIT 1.0`のような`REAL` / `DECIMAL`はエラー。
- 負数、列参照、範囲外の値はエラー。
- `OFFSET`単独、`LIMIT`単独を指定できる。
  `OFFSET`を先に、次に`LIMIT`を適用する。
- `LIMIT 0`は、ヒントが走査まで届く形（`Limit` / 射影越しの単純な走査）ではスキャンを実行せず0行を返す。
  `Filter` / 結合 / 集約 / `Sort` / `DISTINCT`が間にある場合はヒントが落ちて走査は実行される（結果は0行）。

```sql
SELECT id FROM people ORDER BY id LIMIT 2;
SELECT id FROM people ORDER BY id LIMIT 2 OFFSET 1;
```

単純な全走査では`OFFSET + LIMIT`をストレージへ渡せる。
`GROUP BY` / `DISTINCT` / 結合、または`ORDER BY`がソートを必要とする場合はヒントを使わない
（主キー/索引の走査順でソートを省略した場合は渡る）。
`WHERE`が走査に完全に吸収されて`Filter`ノードが無い場合（`PkPrefixScan`など）はヒントが渡るが、実際の`Filter`ノードがある場合は落ちる。
`ORDER BY ... LIMIT`では、先頭から読める索引/主キー走査を選び、
`OFFSET + LIMIT`件だけを読む。

### 7.8サブクエリ

| 形                        | 結果                                     |
| ------------------------- | ---------------------------------------- |
| `(SELECT ...)`            | スカラー値。0行は`NULL`、2行以上はエラー |
| `x IN (SELECT ...)`       | 1列の値を含むか判定                      |
| `EXISTS (SELECT ...)`     | 1行以上なら`TRUE`                        |
| `NOT EXISTS (SELECT ...)` | 1行もなければ`TRUE`                      |

```sql
SELECT id, (SELECT MAX(v) FROM t) AS mx FROM t;

SELECT id FROM t WHERE v > (SELECT AVG(v) FROM t);

SELECT id FROM t WHERE EXISTS (
  SELECT 1 FROM t AS x WHERE x.v > t.v
);
```

サブクエリは相関、または非相関にできる。

- 非相関サブクエリは出現ごとに計画時に評価する。
  値の使い回しは同一文の非相関`IN`の`ValueSet`だけ。
  `IN`の値集合は作業メモリを超えると退避し、Bloom filterで候補を絞る。
- 相関サブクエリは外側の行ごとに計算する。
  ただし`EXISTS`の相関が単一の`内側式 = 外側式`等値で、内側の投影に集約を含まず、
  `GROUP BY`・`HAVING`・`LIMIT`/`OFFSET`・集合演算を持たず、
  外側式が`FROM`の先頭テーブルだけで閉じるときは、
  内側キーの集合を1回だけ構築して評価する。
  `EXISTS`は集合の結果が`UNKNOWN`のとき`FALSE`として扱い、
  `NOT EXISTS`はその否定（`TRUE`）になる。
- 深さ1の相関`EXISTS`は、外側行をキーに結果を最大1024件メモ化する。
  スカラー・`IN`の相関サブクエリは行ごとにキャッシュを作り直すため、行をまたいだメモ化は効かない。
  深さ2以上（外側の外側を参照する）は外側行だけでは結果が決まらないためメモ化しない。
- `EXISTS` / `NOT EXISTS`は、`GROUP BY`・`HAVING`・`LIMIT`/`OFFSET`・集合演算を持たず、
  内側の木が相関参照を含まない（入れ子の相関が残らない）場合に限り、
  セミ結合 / アンチ結合（右は派生テーブル）として実行する。
  `EXPLAIN`では`SemiJoin(HashJoin, on=...)` / `AntiJoin(...)`として表示される。
  書き換えの対象は深さ1の相関だけで、内側の木に派生テーブルや集合演算ノードを含む場合も対象外になる。
  内側の`ORDER BY`は、ソートキーが内側の列で解決できる場合に限り剥がして無視する。
- 単一の集約呼び出しを投影するスカラー相関サブクエリは、`Aggregate` + `LeftJoin`として実行する
  （`EXPLAIN`では`Join(LEFT, ...)` と `Aggregate` が出る）。
  一致するグループが無いとき、`COUNT`は`0`、`SUM`/`AVG`/`MIN`/`MAX`は`NULL`になる。
  書き換えには相関等値がちょうど1つで、残りの述語と集約引数が内側だけで閉じる必要がある。
- 正の相関`IN`はセミ結合として実行する。
  キーの等値は`DISTINCT`と同じ正規化（`INTEGER 1`と`DECIMAL 1.0`は一致）で、
  型が違ってもハッシュ結合になる。
  外側の推定行数が32行以下で内側の相関キーに索引があれば、索引で1行ずつ引く
  （`EXPLAIN`では`SemiJoin(IndexNestedLoop(ix_...), ...)`）。
  ただし索引引きには型が一致するキーが必要であり、型が違う比較可能なキーはハッシュ結合のままになる。
- 相関`NOT IN`はNULL-awareなアンチ結合として実行する。`ON`は
  `内側WHERE AND (左辺IS NULL OR内側列IS NULL OR左辺 = 内側列)`で、
  アンチ結合が「一致が1つも無い」行を残す性質で三値論理を再現する。
  `EXPLAIN`では`AntiJoin(...)`として表示される。
  外側行ごとに次の意味になる。
  - 内側の集合が空: `TRUE`（左辺がNULLでも残る）
  - 左辺がNULLで集合が空でない: `UNKNOWN`（落ちる）
  - 集合にNULLがあり一致しない: `UNKNOWN`（落ちる）
  - NULLを含まず一致しない: `TRUE`（残る）
  - 一致する: `FALSE`（落ちる）

  相関が非等値でも、内側`WHERE`自体に比較可能な等値の連言があればハッシュ型アンチ結合で候補を絞る
  （NULL-aware部分の左辺と内側列の等値はキーとして取り出さないため、それだけではハッシュ化しない）。
  NULLキーと相関は候補ごとに評価する。

- `WHERE`をセミ/アンチ結合へ潰せない位置（`SELECT`項目、`OR`配下、`CASE`の条件）の
  相関`EXISTS` / `IN`は、マーク結合として実行する。
  サブクエリの位置はマーカー列の参照に置き換わり、`EXPLAIN`では
  `MarkJoin(HashJoin, as __mark0, where=..., in=..., null=...) [EXISTS/IN->MARK]`として表示される。
  相関が非等値でも`IN`のキーが比較できる型の列どうしの等値なら、
  `MarkJoin(HashJoin(in), ...)`としてキーで内側を引く
  （`INTEGER`と`DECIMAL`のように型が違っても、値が等しければ一致する）。
  - `EXISTS`: 一致すれば`TRUE`、無ければ`FALSE`（`NULL`にはならない）
  - `IN`: 一致すれば`TRUE`、一致せず内側に`NULL`があるか左辺が`NULL`なら`UNKNOWN`、
    それ以外は`FALSE`
  - `NOT (x IN (...))`はマーカーの否定なので、`UNKNOWN`は`UNKNOWN`のまま
- `SessionOptions.Decorrelate = false`でこの書き換えと結果メモ化を無効にできる
  （結果は変わらない。A/B・差分テスト用）。
- 内側で解決できない列だけ外側へフォールバックする。
  内側に同じ修飾子のテーブルがあれば、列が無くても外側へフォールバックしない。
- 1列制約はスカラーと`IN`のみ。`EXISTS`は列数自由。

相関サブクエリは次の場所で使える。

- `WHERE`
- `JOIN`の`ON`
- 集約を使わない`SELECT`項目
- `ORDER BY`
- `UPDATE`の`SET`
- `UPDATE`と`DELETE`の`WHERE`

`GROUP BY`または集約関数を使うクエリの`SELECT` / `HAVING` / `ORDER BY`、`LIMIT` / `OFFSET`、
派生テーブルでは相関サブクエリを使えない。
`GROUP BY`の式そのものにも相関サブクエリは使えない（`SyntaxError`）。
非相関の`IN (SELECT ...)`は`GROUP BY`の式にも書ける。
`SELECT` / `HAVING` / `ORDER BY`と`GROUP BY`に同じ構文で書いたサブクエリは同じグループキーになる。

サブクエリの入れ子には深さ制限を設けない。

### 7.9派生テーブル

`FROM`と`JOIN`にはサブクエリを使える。
別名は必須。

```sql
SELECT x.id, x.v
FROM (SELECT id, v FROM t WHERE v >= 20) AS x
WHERE x.v < 100;

SELECT t.id, d.w
FROM t JOIN (SELECT id, w FROM u) AS d ON d.id = t.id;
```

派生テーブルの列名は内側の射影の参照名（修飾付き列参照は修飾子を落とした名前）。
別名を付けない式の列名は式の表示名になる。
派生テーブルの別名は参照名として扱い、実表名とは独立する
（実表に別名を付ければ、同じ名前の派生と同時に使える）。
列別名リスト`AS x(a, b)`、相関派生テーブル、カンマ結合は未対応。

### 7.10 EXPLAIN

```sql
EXPLAIN SELECT id FROM t WHERE id = 2;
```

実行計画を表示する。
クエリ本体は実行しないが、非相関サブクエリは計画時に評価され、エラーも伝播する。

```text
plan
----
  Project(t.id)
    Scan(t, PkLookup(2))
```

`PkLookup`が吸収した等値述語は`Filter`に残らない。

カタログに1つでも`ANALYZE`の統計があれば、各ノードの行末に推定行数`rows=`を付ける（未解析テーブルも対象）。
結合ノードには等値結合の選択性`sel=`も付く。
`sel=`は片側だけに列統計がある場合も出て、統計が欠けた等値は既定の0.1で穴埋めする。
セミ/アンチ/マーク結合には`sel=`を付けない。
統計が全く無いときは`rows=` / `sel=` / `cost=` / `io=`を表示しない。

`cost=`はそのノード以下の推定行訪問数
（子ノードの`cost=`の和と自身の推定行数の和。結合のbuild/probeやスピルは加味しない）。
`Scan`でも子を持たないため、`cost=`はその走査の推定行数になる。
`io=`はそのノード以下の推定ブロック読み数（SSTableの1ブロック128エントリ）。
`Scan`は推定行数をブロック数へ換算し、`Join`は子の合計にアルゴリズムごとの繰り返しを加える
（入れ子ループは`(左行数-1)×右のブロック読み`、INLは左行数回の点検索、ハッシュはスピルの書き出し・読み直し）。
マージ結合とセミ/アンチ/マーク結合は繰り返しを加えない（子の合計だけ）。
ブロック読みを0.5行訪問/ブロックで換算するのは結合順のDP内部コストであり、`EXPLAIN`の`cost=`には反映しない。
`Limit`は子を`OFFSET + LIMIT`行までしか読まないものとして、子のコストをその行数で頭打ちにするため、
親の`cost=`が子より小さくなることがある。

```text
  Join(INNER, HashJoin, right=u, on=(t.k = u.k)) rows=3 sel=0.3333 cost=9 io=1
```

`ANALYZE`の後にコミットしたDMLがあるテーブルは、推定が古いことを末尾の1行で示す。
`ANALYZE`を実行し直すと消える。

```text
  Scan(t, SeqScan) rows=3
  Stats stale: t(+2)
```

12表を超える結合でSelinger DPを使えず貪欲法に落ちたときは、同じ位置に`Join order:`の注記を出す。

右をbuildするとき、build側が推定で作業メモリを超えるときは`HashJoin(spill=…KB)`になる。
数値は作業メモリを超えた分（退避する推定バイト数）で、結合順のコストと同じ式で出す。
左をbuildするときは常に`HashJoin(left)`であり、スピル見積りは付けない。

`EXPLAIN ANALYZE`はクエリを実行し、走査と結合に実際の出力行数を`actual=`で添える。
同じノードに`elapsed=`（ノードの実行時間）も添える。
`elapsed=`は子ノードの時間を含む包括時間で、並列化していないため親は子の合計以上になる。
最後に`Execution: rows=<結果行数> elapsed=<経過時間>`の1行を返す。

```text
plan
----
  Project(t.id)
    Join(INNER, HashJoin, right=u, on=(t.k = u.k)) actual=2 elapsed=0.381ms
      Scan(t, SeqScan) actual=3 elapsed=0.012ms
      Scan(u, SeqScan) actual=3 elapsed=0.011ms
  Execution: rows=2 elapsed=0.412ms
```

- 実測行数と実測時間は`Scan`と`Join`（セミ/アンチ/マーク結合を含む）に付く。
  `Aggregate`にも実測行数と時間が付く（他のノードは推定`rows=`のみ）。
- `IndexNestedLoop`は右部分木を実行しないため、右の`Scan`に`actual=`は付かない。
- `LIMIT`などで途中終了した場合は、実際に取り出された行数になる。
- 書き換えで作ったノードには`[EXISTS->SEMI]` / `[IN->SEMI]` / `[NOT-IN->ANTI]` /
  `[NOT-EXISTS->ANTI]` / `[SCALAR->LEFT]` / `[EXISTS/IN->MARK]`を付ける（`EXPLAIN`でも同じ）。
  相関`EXISTS`を取り出して値集合へ置き換えた`Filter`には`[EXISTS->IN-SET]`を付ける。
- 結果はmaterializeするが返さず、件数だけを`Execution`行に出す。
  `SessionOptions`の結果上限は通常の`SELECT`と同じように効く。

主なノードは次のとおり。

| ノード                               | 内容                                                                                                                                                                                                                                                                          |
| ------------------------------------ | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `Scan`                               | `SeqScan`、`PkLookup`、`PkPrefixScan`、`PkPrefixRangeScan`、`PkPrefixInLookup`、`PkInLookup`、`IndexLookup`、`IndexInLookup`、`RangeScan`、`RangeScanDesc`、`IndexRangeScan`、`IndexRangeScanDesc`。主キーfetchが必要な索引走査には` + Fetch`を付ける（降順走査には付けない） |
| `Filter`                             | 検査条件                                                                                                                                                                                                                                                                      |
| `Project`                            | 射影                                                                                                                                                                                                                                                                          |
| `Join`                               | 結合種類とアルゴリズム                                                                                                                                                                                                                                                        |
| `SemiJoin` / `AntiJoin` / `MarkJoin` | 相関サブクエリの書き換えで作る結合                                                                                                                                                                                                                                            |
| `Aggregate`                          | グループと集約                                                                                                                                                                                                                                                                |
| `Having`                             | 集約後の述語                                                                                                                                                                                                                                                                  |
| `Distinct`                           | 重複除去                                                                                                                                                                                                                                                                      |
| `Sort`                               | 並び替え                                                                                                                                                                                                                                                                      |
| `Limit`                              | 件数制限                                                                                                                                                                                                                                                                      |
| `Values`                             | `FROM`なしの入力                                                                                                                                                                                                                                                              |
| `Derived`                            | 派生テーブル                                                                                                                                                                                                                                                                  |
| `UnionAll`                           | UNION ALL                                                                                                                                                                                                                                                                     |
| `Union`                              | UNION                                                                                                                                                                                                                                                                         |
| `Intersect`                          | INTERSECT                                                                                                                                                                                                                                                                     |
| `Except`                             | EXCEPT                                                                                                                                                                                                                                                                        |

### 7.11集合演算（UNION / INTERSECT / EXCEPT）

```sql
SELECT ... { UNION [ALL] | INTERSECT | EXCEPT } SELECT ...
[{ UNION [ALL] | INTERSECT | EXCEPT } SELECT ...]
[ORDER BY ...] [LIMIT ...] [OFFSET ...];
```

全枝の列数は一致させる必要がある（不一致は`SyntaxError`）。
列名と値の型は先頭の`SELECT`のもの。
値は型変換せず、行の重複判定は`DISTINCT`と同じSQLの等値（符号化キー）で行う。

| 演算        | 結果                                           |
| ----------- | ---------------------------------------------- |
| `UNION ALL` | すべての行を連結する（重複を除かない）         |
| `UNION`     | 連結して重複を除く                             |
| `INTERSECT` | 両方に現れる行を返す                           |
| `EXCEPT`    | 左にだけ現れる行を返す（右にも現れる行は除く） |

`INTERSECT`は`UNION` / `EXCEPT`より強く結合する。
同じ優先順位の`UNION` / `EXCEPT`は左から順に適用する（標準SQLと同じ）。
`INTERSECT ALL` / `EXCEPT ALL`は未対応（`SyntaxError`）。

```sql
SELECT id, name FROM people WHERE age >= 30
UNION ALL
SELECT id, name FROM people WHERE age < 30
ORDER BY id;

SELECT id FROM a INTERSECT SELECT id FROM b;

-- a UNION (b INTERSECT c) と解釈する
SELECT id FROM a UNION SELECT id FROM b INTERSECT SELECT id FROM c;
```

`NULL`どうしは集合演算では同じ行として扱う
（`SELECT NULL UNION SELECT NULL`は1行）。
`ORDER BY` / `LIMIT` / `OFFSET`は複合文全体に掛かり、枝ごとには書けない
（枝の後ろに書くと`SyntaxError`）。
`INTERSECT` / `EXCEPT`は両入力を符号化キーで整列して突き合わせ、
作業メモリを超えた整列は一時ファイルへ退避する。
`EXPLAIN`の行数見積りは、各枝の出力列NDV（異なり行数の上限）で重複除去を見積もる
（`UNION`は上限の合計、`INTERSECT`は最小、`EXCEPT`は左の異なり行数から右を引く）。
ただし`UNION`は枝の行数合計との小さい方を取り、異なり上限を持たない枝（結合・集約・集合演算の枝や統計なし）は上限なしとして行数のまま扱う。

### 7.12 DISTINCT

`DISTINCT`は射影後の行に適用する。
`SELECT ALL`は既定（重複を残す）の明示で、`DISTINCT`と逆。
等値の判定はSQLの比較に従う（`DECIMAL`の`1.0`と`1.00`は同じ値、`REAL`の`-0.0`と`0.0`も同じ）。
`COUNT(DISTINCT)` / `GROUP BY` / ハッシュ結合のキーも同じ等値を使う。
単一テーブルで`DISTINCT`の射影が主キーまたは索引の先頭列に一致する場合、
その順で走査して隣接する重複だけを捨てる（ハッシュ集合と退避を使わない）。
実行時の判定は列の集合一致であり、射影の列順が走査順と違ってもよい（`SELECT DISTINCT b, a`でも索引`(a, b)`順で読める）。
計画時の走査差し替えは列順の一致を要求し、降順走査ではストリーミング重複除去を使わない。
複合索引が非UNIQUEなら主キー列をtie-breakerとして順序に含める。

```sql
SELECT DISTINCT dept_id, name FROM people;
```

結果は`(dept_id, name)`の組で重複を除去する。

## 8. INSERT

```sql
INSERT INTO table [(column, ...)]
VALUES (expr, ...)[, (expr, ...) ...] [RETURNING expr, ...];

INSERT INTO table [(column, ...)] SELECT ... [RETURNING expr, ...];
INSERT INTO table DEFAULT VALUES [RETURNING expr, ...];
```

- 列リストを省略するとテーブル定義順に値を並べる。
- 列リストにない列には`DEFAULT`、または`NULL`を入れる。
- `IDENTITY`列を省略すると、その列の既存行の最大値に増分を足した値で採番する。
- `VALUES`の要素には定数式とサブクエリを使える。
  列参照は使えない。
- 値は列の型へ変換する。
  `NOT NULL`違反や型変換失敗は文全体を取り消す。

```sql
INSERT INTO people VALUES
  (1, 'alice', 30),
  (2, 'bob', 25);

INSERT INTO people (name, id) VALUES ('carol', 3);
```

### 主キーとUNIQUE

主キーの重複はエラー。複合主キーも値の組で判定する。
`UNIQUE`制約と索引は重複を検査し、`NULL`を含む場合は重複とみなさない。

複数行の更新は文全体の最終状態で一意性を検査するため、一意値の交換は成功する。
同時実行では、別々のtransactionが同じ`UNIQUE`値を挿入すると、
先にcommitした側が成功し、後の側は`ConflictError`になる。

### INSERT ... SELECT

選択結果の列数は挿入先の列数または列リストの列数と一致させる。
列数の検査は選択結果が0行でも行う。
選択は文の開始時点のsnapshotを読む。

```sql
INSERT INTO people (id, name)
SELECT id + 100, UPPER(name)
FROM people
WHERE age >= 30;

INSERT INTO stats (name, total)
SELECT name, SUM(salary)
FROM people
GROUP BY name;
```

`INSERT INTO t SELECT * FROM t`は開始時点の行だけを複製し、無限に増殖しない。

### ON CONFLICT

`INSERT`の末尾（`RETURNING`の前）に`ON CONFLICT [(列, ...)] DO NOTHING`または
`ON CONFLICT [(列, ...)] DO UPDATE SET 列 = 式, ...`を付ける。

```sql
INSERT INTO people VALUES (1, 'alice', 30)
ON CONFLICT (id) DO UPDATE SET age = excluded.age;

INSERT INTO people VALUES (1, 'alice', 30) ON CONFLICT DO NOTHING;
```

- 対象列を省略すると、主キーとすべての`UNIQUE`制約の衝突を扱う。
- 対象列は主キーまたは`UNIQUE`制約の列と一致する必要がある
  （一致しなければ`ConstraintViolation`）。
  複合主キーは`PRIMARY KEY (...)`の宣言順ではなく列定義順で指定する。
- 衝突元が対象と一致しない場合は通常の制約違反になる（`PRIMARY KEY` / `UNIQUE`）。
- `DO NOTHING`は衝突する行をスキップし、`RowsAffected`に数えない。
- `DO UPDATE`は衝突した既存行を代入式で更新する。
  代入式の列参照は既存行を指し、`excluded.列`は挿入しようとした行の値を指す。
  主キーの変更はできない。
  `NOT NULL` / `CHECK` / `UNIQUE` / 外部キーを再検査する。
- `DO UPDATE`は影響行数を1と数える。
- `INSERT ... SELECT`でも同じように使える。
- `DO UPDATE ... WHERE`と`ON DUPLICATE KEY UPDATE`は未対応。

### RETURNING

`INSERT` / `UPDATE` / `DELETE`の末尾に`RETURNING expr, ...`を付けると、
変更された行に対して式を評価した結果を返す。

```sql
INSERT INTO people VALUES (4, 'dave', 20) RETURNING id, name;
UPDATE people SET age = age + 1 WHERE id = 1 RETURNING id, age;
DELETE FROM people WHERE id = 4 RETURNING id;
```

- `INSERT`は挿入した行、 `UPDATE`は更新後の行、 `DELETE`は削除前の行を返す。
- 列名は式の表示文字列（`id`、`COUNT(*)`など）。
- `RETURNING`の式は変更後の行に対して評価する（`UPDATE`の`SET`結果を参照できる）。

## 9. UPDATEとDELETE

### UPDATE

```sql
UPDATE table SET column = expr [, ...] [WHERE expr] [RETURNING expr, ...];
```

- 式は更新前の行に対して評価する。
  サブクエリと外側の列参照を使える。
- `WHERE`を省略すると全行を更新する。
  テーブル別名は使えない。
- 主キーの変更はできない。
  同じ値を代入する場合は成功する。

```sql
UPDATE people SET age = age + 1 WHERE id = 1;
UPDATE people SET salary = salary * 1.1;
```

索引のあるテーブルでは、更新した行の索引エントリだけを更新する
（変わらない索引はそのまま）。

### DELETE

```sql
DELETE FROM table [WHERE expr] [RETURNING expr, ...];
```

- `WHERE`を省略すると全行を削除する。
  テーブル別名は使えない。
- 対象が0行でもエラーにはならない。
- 主キーとすべての索引へ墓標を追加する。

```sql
DELETE FROM people WHERE age < 18;
DELETE FROM people;
```

`UPDATE ... FROM` / `UPDATE ... LIMIT` / `DELETE ... USING` / `DELETE ... LIMIT`は未対応。

## 10. DDL

### 10.1 CREATE TABLE

```sql
CREATE TABLE [IF NOT EXISTS] table (
  column_def [, ...]
  [, PRIMARY KEY (column [, ...])]
  [, UNIQUE (column [, ...])]
  [, FOREIGN KEY (column [, ...])
     REFERENCES table [(column [, ...])]]
  [, CHECK (expr)]
  [, CONSTRAINT name CHECK (expr)]
);
```

```sql
CREATE TABLE people (
  id INTEGER PRIMARY KEY,
  name TEXT NOT NULL,
  email TEXT UNIQUE,
  age INTEGER DEFAULT 0,
  UNIQUE (name, email)
);
```

#### 制約

| 制約          | 効果                                                    |
| ------------- | ------------------------------------------------------- |
| `NOT NULL`    | `NULL`の挿入を拒否                                      |
| `PRIMARY KEY` | 主キーを定義。テーブルに1つだけ。各列を`NOT NULL`にする |
| `UNIQUE`      | 重複を拒否。`NULL`は重複とみなさない                    |
| `DEFAULT`     | 値省略時に定数式を使う                                  |
| `REFERENCES`  | 外部キーを定義                                          |
| `FOREIGN KEY` | 複合外部キーを定義                                      |
| `CHECK`       | 条件が`FALSE`の行を拒否（`NULL` / UNKNOWNは通す）       |
| `IDENTITY`    | 値省略時に列の最大値 + 増分を採番（`INTEGER`列のみ）    |

主キーは省略できない。
列レベルとテーブルレベルの併用、複数の主キー定義は拒否する。
列制約は任意の順序で書ける（`DEFAULT 0 NOT NULL`も`NOT NULL DEFAULT 0`も同じ）。

`DEFAULT`に指定できるのは定数式だけとする。
サブクエリ・`EXISTS`・実行時値は指定できない。
`DEFAULT`の`REAL`リテラルは型を保つ形（`1.0`など）で保存する。
非有限の`REAL`リテラル（`1e999` / `-1e999`）は指定できない。
既定式は保存後に式として読み戻せることを検査し、
`CAST('NaN' AS REAL)`のような式なら保存できる。
`DEFAULT`は`CREATE TABLE` / `ALTER TABLE ... ADD COLUMN`の時点で一度評価し、
評価エラー・列型へ変換できない値・`NOT NULL`列の`NULL`を拒否する。
ただし`DECIMAL(p, s)`の精度・位取りはDDL時には検査せず、挿入時に検査する
（`ADD COLUMN`は既存行へ範囲外の値を書き込むことがある）。
実際の値は挿入時に再評価する。
`NOT NULL`列（主キーを含む）の既定値が`NULL`になる場合は拒否する。

列名の重複、テーブルレベル制約の存在しない列、重複列はエラー。
型を省略できるのは制約だけを書いた列（`name NOT NULL`）で、その場合は`TEXT`。
型も制約もない列（`CREATE TABLE t (v)`）は型名が必要でエラー。
同じ列に`DEFAULT`を2回書くと`SyntaxError`。

`IF NOT EXISTS`はこの綴りだけを受理する。
`IF EXISTS`は`SyntaxError`（`CREATE`と`DROP`の取り違えを防ぐ）。

`CHECK (expr)`は列制約・テーブル制約のどちらにも書ける。
`CONSTRAINT name CHECK (expr)`の名前付き制約は`CHECK`だけが対応する（名前は違反メッセージに使う）。
式はサブクエリを含めない。
列参照がテーブルの列に解決できるかは`CREATE TABLE`時点では検査せず、解決できない列や集約を含む式は作成できてしまう（エラーは後の`INSERT` / `UPDATE`の評価時に出る）。
`CHECK`は`FALSE`のときだけ違反（`TRUE` / UNKNOWNは通過）。
`INSERT`と`UPDATE`で行ごとに検査する。

`IDENTITY`は`INTEGER`列にだけ付けられ、`DEFAULT`とは併用できない。
`IDENTITY(seed, increment)`で初期値と増分を指定する（既定は`1, 1`）。
値を省略した行は、その列の既存行の最大値に増分を足した値で採番する。
増分に`0`は指定できない。
初期値と増分は整数リテラルで書く必要があり、負数は`SyntaxError`になる。

```sql
CREATE TABLE t (
  id INTEGER PRIMARY KEY IDENTITY,
  name TEXT NOT NULL,
  CHECK (id > 0)
);
```

### 10.2 CREATE INDEX

```sql
CREATE [UNIQUE] INDEX [IF NOT EXISTS] index_name
ON table_name (column [, ...]);
```

- 既存行を索引へ投入する。
- 索引エントリのキーは索引列と主キー、値は空。
  被覆しない列は主キーlookupで取得する。
- `UNIQUE`は重複を検査する。
  `NULL`は除外する。
- バックフィル中は書き込みとBEGINをプロセス内で排他する。
  読み取りは並行できる。
  明示transaction中の索引作成は拒否する。

```sql
CREATE INDEX idx_dept ON people (dept_id);
CREATE UNIQUE INDEX idx_email ON people (email);
```

`__unique_`で始まる索引名は`UNIQUE`制約用に予約される。

### 10.3 DROP

```sql
DROP TABLE [IF EXISTS] table_name;
DROP INDEX [IF EXISTS] index_name;
```

テーブルと索引の削除は論理定義を先に外し、エントリへ順次tombstoneを追加する。
失敗時の後始末は再オープン時に再開する。
暗黙の`UNIQUE`索引は個別に`DROP`できない。

`IF EXISTS`はこの綴りだけを受理する。
`DROP TABLE IF NOT EXISTS`は`SyntaxError`（削除を実行しない）。

### 10.4 ALTER TABLE

```sql
ALTER TABLE table ADD [COLUMN] column_def;
ALTER TABLE table DROP [COLUMN] column_name;
ALTER TABLE table RENAME [COLUMN] old_name TO new_name;
ALTER TABLE table RENAME TO new_table_name;
ALTER TABLE table ALTER [COLUMN] column_name SET DEFAULT expr;
ALTER TABLE table ALTER [COLUMN] column_name DROP DEFAULT;
ALTER TABLE table ALTER [COLUMN] column_name SET NOT NULL;
ALTER TABLE table ALTER [COLUMN] column_name DROP NOT NULL;
```

#### ADD COLUMN

- 列を末尾へ追加する。
  既存行には`DEFAULT`、または`NULL`を設定する。
- `NOT NULL`には`DEFAULT`が必要。
  既定値の評価結果が`NULL`になる場合は拒否する。
  主キー、UNIQUE、外部キー、CHECK、IDENTITY制約の追加はできない。

#### DROP COLUMN

- 既存行から列を削除する。
- 主キー列、索引列、外部キー列は削除できない。
  子テーブルから参照されている親側の列も削除できない。
- 削除列が索引列でない場合は索引keyspaceを書き換えない。

#### RENAME COLUMN

- 列名を変更し、主キー、索引、外部キーの定義へ反映する。
- 統計の列名も追随する（行の形は変わらないため統計を捨てない）。
  ただし永続化されるのは列名変更後の定義だけで、統計自体は書き戻されないため、再オープンすると統計は失われる。
- 新しい名前が既存列と重複する場合はエラー。

#### RENAME TO

- テーブルの論理名を変更する。行と索引エントリは物理keyspaceごとそのまま使う。
- 暗黙の`UNIQUE`索引は新しいテーブル名の連番へ改名する。
- 外部キーの参照先と統計のキーが新しい名前に追随する。
- 旧名は自由に再作成できる（物理keyspaceは衝突しない）。
- 既存のテーブル名との重複はエラー（索引名とは別名前空間であり、索引名と重なってもよい）。

#### ALTER COLUMN

行を書き換えず、カタログの列制約だけを更新する。

- `SET DEFAULT`は既定値を設定する。
  保存形・評価・型変換・`NOT NULL`を`CREATE TABLE`と同じ規則で検査する。
  ただし`IDENTITY`列との併用は検査されず、採番では`IDENTITY`が優先されて`DEFAULT`は使われない。
- `DROP DEFAULT`は既定値を外す（以後の省略値は`NULL`）。
- `SET NOT NULL`は既存行に`NULL`が無いことを1列だけの走査で確かめる。
  `DEFAULT`が`NULL`になる列は拒否する。
- `DROP NOT NULL`は主キー列には使えない。

ALTER TABLEの行変更は1 transactionで行い、失敗時はカタログと行を巻き戻す。
`ANALYZE`の統計から見積もった行数と行幅が1 transactionの上限（256MiB）以上なら、
走査を始めずに`CapacityError`を返す。
RENAME COLUMN / RENAME TOと、`SET` / `DROP DEFAULT`・`SET` / `DROP NOT NULL`は行を書き換えないためこの判定の対象外（`SET NOT NULL`の1列走査も事前判定しない）。
判定の対象は`ADD COLUMN` / `DROP COLUMN`だけであり、統計がある場合に限る。
明示transaction中はDDLを実行できない。
列型の変更は未対応。

### 10.4b ALTER INDEX

```sql
ALTER INDEX index_name RENAME TO new_index_name;
```

索引の論理名だけを変更する。索引エントリは物理keyspaceごとそのまま使う。
暗黙の`UNIQUE`索引は名前を変更できない。
既存の索引名との重複はエラー（テーブル名とは別名前空間であり、テーブル名と重なってもよい）。

### 10.5 ANALYZE

```sql
ANALYZE [TABLE] [table_name] [SAMPLE n];
```

テーブルの行数、列ごとの異なり値数（NDV）、`NULL`数、数値列の最小/最大、索引のprefix NDVを収集し、
カタログへ保存する。
テーブル名を省略すると全テーブルが対象。
`SAMPLE n`だけを書いてテーブル名を省略できる（全テーブルが対象）。

`SAMPLE`の直後が整数・実数リテラル・`-`なら節として扱うため、
`sample`という名前のテーブルは`ANALYZE TABLE sample`か`ANALYZE "sample"`で指定する
（`ANALYZE SAMPLE`のように整数が続かなければテーブル名のまま）。
実数や負数を`SAMPLE`に渡すと`SyntaxError`。

- 結合順、結合アルゴリズム、走査基数、Filter選択性の見積りに使う。
- 結果は`table` / `rows` / `columns` / `ndv` / `nulls` / `ranges` / `indexes` / `histograms` / `mcv` / `pairs` / `row_bytes` / `analyzed_at`の1行
  （全テーブルならテーブルごとに1行）。
  - `ndv`は`列=異なり値数`、`nulls`は`列=NULL数`の並び。
  - `ranges`は数値列の`列=[最小,最大]`、`indexes`は`索引名=[prefix NDV…]`。
  - 主キー先頭k列のprefix NDVも収集し、`PkPrefixScan`の行数推定に使う（列NDVの積より相関を反映する）。
  - `pairs`は2列の組の異なり数`左,右=NDV`（主キー・索引列を優先した最大8列で最大28組）。
    2列の等値条件（`x=1 AND y=2`）と2列の等値結合の選択性に使い、列間の相関を反映する。
    列ペアは4096行の一様標本から推定し、全体へスケールする。
- `histograms`は数値列の等頻度ヒストグラムの`列:境界数`（標本を持たない列は出さない）。
  - `mcv`は頻出値の`列:件数`（2回以上現れた値を多い順に最大32個）。
  - `row_bytes`は1行の管理メモリ概算の平均（バイト）。
  - `analyzed_at`は収集したUTC時刻（ISO 8601）。
- `SAMPLE n`はreservoir samplingで最大n行を標本にする。
  nは100,000で打ち切られる。
  行数は全体を数え、NDV・範囲・NULL率・数値ヒストグラム・索引prefix NDV・MCVを標本から推定する。
  NDV・索引prefix NDVは、全値が1回ずつ観測されたら
  `標本値 × 全体行数 ÷ 標本行数`の線形スケール（上限は全体行数）、
  重複があればChao1推定量（1回だけ現れた値と2回だけ現れた値の件数）を使う。
  例: 全行が異なる1,000行から100行を標本にすると、NDVは1,000になる。
  NULL数とMCVの件数は標本の割合に応じて全体へ線形スケールする。
  標本の最小/最大・ヒストグラムの外側は0行/全行にせず、1標本分（`1/(SAMPLE+1)`）を未観測の裾として残す
  （`ANALYZE`全件では従来どおり厳密）。
- 数値列のヒストグラムは最大1024標本から33個の等頻度境界（0..32。標本が少なければ全標本）を作る。
  値の分布が偏っていても範囲の行数を見積もりやすい。
  CDFは境界の間を線形補間する（同じバケットに入る狭い範囲でも0行にならない）。
- 頻出値（MCV）は2回以上現れた値を多い順に最大32個残す。
  等値の選択性はMCVを優先し、MCVに無い値は残りの行を均等に割る。
- `row_bytes`は行ごとの管理メモリ概算の平均で、`SAMPLE`のときは標本の平均。
  結合順のコスト（スピル判定）はこの値を使う。
- 進捗は`SessionOptions.OnAnalyzeProgress`、キャンセルは`SessionOptions.Cancel`（または`ANALYZE`を実行する呼び出しのトークン）で扱う。
  中断すると`Cancelled`を返し、統計は更新しない。
  コールバックはテーブルごとに開始（0行）と終了（全行）で呼ばれ、8192行ごとにも中間通知する。
  開始の0行は2回呼ばれ、空テーブルでは終了の0行も含めて3回呼ばれる。
  行数が8192の倍数のときは、最終行数が走査中と終了時で2回呼ばれる。
- 列統計（NDV・min/max・ヒストグラム・MCV）は原則として`ANALYZE`でしか作らない。
  DMLのCOMMIT時に次の範囲で増分更新する（`ROLLBACK`した分は数えない）。
  - 数値列のmin/maxは、コミットする行の値で外側へ広げる（`INSERT` / `UPDATE`どちらでも）。
    ヒストグラムの外側の境界も同じ値まで広げる（内側の等頻度境界はそのまま）。
  - 行数が増える`INSERT`だけは、`NULL`数と既存MCVの件数も加算する（新しい値はMCVに追加しない）。
    ただし`ON CONFLICT DO UPDATE`の行も影響行数1として`RowCount`に加算されるため、衝突更新のたびに統計の行数が1ずつ増えてしまう。
    また「行数が増える`INSERT`だけ」の判定はtransaction単位であり、同じtransactionに`UPDATE`が混ざると、その`INSERT`分の`NULL`数・MCV加算も行われない。
  - NDVは完全な値集合を持たないため更新しない（`ANALYZE`まで古いまま）。
    確定したINSERT/DELETEは`RowCount`を増減し、`Changes`に変更行数を積む。
    `EXPLAIN`は推定が古いテーブルを`Stats stale: t(+12)`のように示す。
    `ANALYZE`でそのテーブルの行数は0に戻る（収集開始後にcommitされた分だけは残る）。
- `SessionOptions.AutoAnalyzeMinChanges`（既定1000、0で無効）以上の変更があり、
  かつ行数の20%以上が変わったテーブルは、DML/COMMITの後に1テーブルだけ自動で`ANALYZE`する
  （統計上の行数が0のテーブルは20%条件を満たしたものとして扱う）。
  （ライブラリAPIの`Session.Commit()`も同じ）。
  自動解析は`SAMPLE 10000`で行い、失敗（`OnAnalyzeProgress`の例外を含む）しても文の結果は変えない。
  自動解析の走査も全件を読むため、大きな表ではその文の応答時間が伸びる。
  自動解析は接続のtransaction状態（BEGIN / COMMIT）を変更しない。
- `ANALYZE`は二相で動く。
  走査は読み取りsnapshot上で行い、その間の書き込みとDDLを待たない。
  統計の適用だけが短い書き込み排他の内側になる。
  収集の間にテーブルが消えた、または列が変わった統計は適用しない
  （古い列名の統計で最適化を誤らせない）。
- `ALTER TABLE`の`ADD COLUMN` / `DROP COLUMN`は行の形が変わるため、対象テーブルの統計を削除する。
  `RENAME COLUMN`と`ALTER COLUMN`は行を書き換えないため統計を保持する（`RENAME`は列名を追随）。
  ただし`RENAME COLUMN`の統計は永続化されず、再オープンすると失われる（§10.4）。
  明示transaction中は実行できない（DDLと同じ扱い）。

統計が無いテーブルは、走査方法から得る粗い定数で見積もる。

### 10.6外部キー

```sql
CREATE TABLE orders (
  id INTEGER PRIMARY KEY,
  person_id INTEGER REFERENCES people (id)
);

CREATE TABLE order_lines (
  id INTEGER PRIMARY KEY,
  oid INTEGER,
  line_no INTEGER,
  FOREIGN KEY (oid, line_no)
    REFERENCES order_items (oid, line_no)
);
```

参照先は親テーブルの主キーだけ。
親の列を省略すると主キー全列を参照する。
列を指定する場合は主キーと同じ列数・列順で、子と親の列の型も一致させる（不一致は`TypeError`）。
型の一致は型名だけで判定し、`DECIMAL`の型引数（精度・位取り）は比較しない（`DECIMAL(10, 2)`と`DECIMAL(5, 1)`でも一致する）。

子の検査は即時に行う。

- 子の`INSERT`または`UPDATE`で親行がない場合は`ConstraintViolation`。
- 外部キーに`NULL`を含む行は参照検査をスキップする。

参照アクションは`ON DELETE` / `ON UPDATE`で指定する（既定は`NO ACTION`）。

```sql
CREATE TABLE order_lines (
  id INTEGER PRIMARY KEY,
  oid INTEGER REFERENCES order_items (oid) ON DELETE CASCADE
);
```

| アクション               | 親の削除時の動作                                       |
| ------------------------ | ------------------------------------------------------ |
| `NO ACTION` / `RESTRICT` | 参照中の子があれば`ConstraintViolation`（削除しない）  |
| `CASCADE`                | 参照中の子を削除し、その子を参照する孫にも再帰的に適用 |
| `SET NULL`               | 子の外部キー列を`NULL`にする（列制約違反はエラー）     |

- `SET DEFAULT`は未対応。
- `ON UPDATE`は構文として受理しカタログに保存するが、親の主キー更新自体ができないため現在は動作しない。
- 親の主キーは更新できない。
- `MATCH`、`DEFERRABLE`は未対応（名前付き制約は`CHECK`のみ対応）。
  参照されている親テーブルは`DROP TABLE`できない。
  外部キー列は`DROP COLUMN`できない。

自己参照も可能。
参照アクションを指定しなければ、参照する行が残る間は親行を削除できない
（`ON DELETE CASCADE`なら参照行もまとめて削除する）。

参照検査は行を書いた後の状態で行う。

- 自分自身の主キーを参照する行は`INSERT` / `UPDATE`できる（`(1, 1)` / `SET mgr = id`）。
- 同じ文の先行行は参照できるが、後続行はまだ書かれていないので参照できない
  （`VALUES (2, 1), (1, NULL)`は`(2, 1)`の時点で違反）。
- 複数行の`UPDATE`も行の順に検査するので、別の行の新しい値を親にする更新は順序によっては失敗する。

### 10.7メタデータ参照

```sql
SHOW TABLES;
SHOW INDEXES FROM table_name;
DESCRIBE [TABLE] table_name;
SHOW CREATE TABLE table_name;
SHOW STATUS;
```

いずれも読み取り専用で、書き込みtransactionを開かない。
`BEGIN READ ONLY`の中でも実行できる。

- `SHOW TABLES`は`table`列にテーブル名を名前順で返す。
- `SHOW STATUS`は`name` / `value`（いずれもTEXT）で診断値を返す。
  `active_write_transactions`・`last_commit_seq`・`history_keys`・`memtable_bytes`・
  `memtable_limit_bytes`・`wal_files`・`wal_bytes`・`level_files`（L0..L6のカンマ区切り）・
  `level_bytes`・`orphan_files`・`cache_hits`・`cache_misses`・`cache_bytes`・
  `cache_capacity_bytes`を返す。transactionの中でも実行できる。
- `SHOW INDEXES FROM t`は`index` / `unique`（BOOLEAN） / `columns`（カンマ区切り）を返す。
  暗黙の`UNIQUE`索引も含む。存在しないテーブルは`NotFound`。
- `DESCRIBE t`は`column` / `type` / `nullable` / `primary_key` / `unique` / `default`を列の宣言順で返す。
  `default`は保存形の文字列（なければ`NULL`）。
- `SHOW CREATE TABLE t`は`table` / `create`を1行返す。
  `create`は再実行できる`CREATE TABLE`文で、
  列制約（`NOT NULL` / `PRIMARY KEY` / `UNIQUE` / `DEFAULT` / `REFERENCES` / `IDENTITY`）と
  テーブル制約（複合主キー・テーブル`UNIQUE`・`FOREIGN KEY`・`CHECK`）を含む。
  外部キーには`ON DELETE` / `ON UPDATE`の参照アクション（既定以外）も含む。
  同じ列に列レベル`REFERENCES`とテーブルレベル`FOREIGN KEY`が両方ある場合は列レベルだけを出力し、テーブルレベルの参照アクションは落ちる。
  型引数（`DECIMAL(10, 2)`など）も含む。
  `IDENTITY`は初期値と増分が既定の`(1, 1)`なら`IDENTITY`、それ以外なら`IDENTITY(seed, increment)`と出力する。
  出力したDDLは再実行でき、型引数とIDENTITYの指定もそのまま再現される
  （列レベル`REFERENCES`とテーブルレベル`FOREIGN KEY`の併用、`IDENTITY`列への`SET DEFAULT`を除く）。
  ユーザが作った索引は含まない（`SHOW INDEXES`を使う）。

### 10.8運用文（CHECKPOINT / VACUUM）

```sql
CHECKPOINT;
VACUUM;
```

いずれも書き込みtransactionの外でだけ実行でき、transactionの中では`SyntaxError`になる。
確定済みmemtableはそのままでは影響を受けない（未commitのtransactionはflushしない）。

- `CHECKPOINT`は確定済みmemtableをSSTableへflushする（`Session.Flush()`と同じ）。
  WALをローテートし、以降の読み取りはflush後のSSTableを見る。
- `VACUUM`はflushしたうえで、閾値に関係なく全レベルのファイルを強制compactionして最下位レベルへ寄せる。
  最下位レベル（L6）に残ったファイルも自己compactionし、古い版とtombstoneを回収して削除済みの行の領域を空ける。
  保持期間を過ぎた検疫済みの孤児（`.orphans`）も削除する。
  background compactionと入力を予約で共有するため、workerの完了を待って続きを行う
  （競合時は1ミリ秒間隔で最大5000回待つが、この回数はinstallが成功するたびにリセットされるため、待ち時間の合計に上限はない。workerが処理中の間は部分的に寄せた状態で返る）。
  強制compactionのinstallに失敗した場合はエラーを返す
  （並行installとの競合によるスキップは再試行する）。
  VACUUMは実行中`WriteGate`を保持し、他の接続の書き込みをブロックする。
  同期オープン（テスト・ベンチ用の`Session.OpenWithSync`）では強制compactionは行わず、flushだけを行う。
- いずれも`SessionResult`の列・行は空（`RowsAffected = 0`）を返す。

## 11. トランザクション

### 11.1 SQLによる制御

```sql
BEGIN;
INSERT INTO t VALUES (1, 'a');
INSERT INTO t VALUES (2, 'b');
COMMIT;

BEGIN;
DELETE FROM t WHERE id = 1;
ROLLBACK;
```

分離レベルとsavepointを使う例。

```sql
BEGIN ISOLATION LEVEL SERIALIZABLE;
SELECT COUNT(*) FROM t;
COMMIT;

BEGIN;
INSERT INTO t VALUES (1, 'a');
SAVEPOINT s1;
INSERT INTO t VALUES (2, 'b');
ROLLBACK TO s1;
INSERT INTO t VALUES (3, 'c');
COMMIT;
```

別綴りは次のとおり。

- `BEGIN TRANSACTION`、`START TRANSACTION`
- `COMMIT WORK`、`COMMIT TRANSACTION`、`END`（`COMMIT WORK TRANSACTION`も受理）
- `ROLLBACK WORK`、`ROLLBACK TRANSACTION`（`ROLLBACK WORK TRANSACTION`も受理）
- `ROLLBACK [WORK|TRANSACTION] TO [SAVEPOINT] s`
- `RELEASE [SAVEPOINT] s`

`BEGIN`を重ねても新しいtransactionは開始しない。
明示transaction中にはDDLを実行できない（同一接続では`SyntaxError`）。

`ISOLATION LEVEL`は`BEGIN` / `START TRANSACTION`の後ろにだけ書ける。
省略時は`SNAPSHOT`（Snapshot Isolation）。
`SERIALIZABLE`は読み取り依存をcommit時に検証する直列化可能なtransactionになる（§11.5）。
`SET TRANSACTION`は未対応。

`BEGIN READ ONLY`（および`START TRANSACTION READ ONLY`）は読み取り専用のtransactionを開始する。

- 開始時点のsnapshotを固定し、COMMIT / ROLLBACKまで同じ版を見る（repeatable read）。
- 同一接続のDML（`INSERT` / `UPDATE` / `DELETE`）と`ANALYZE` / `CHECKPOINT` / `VACUUM`は`SyntaxError`になる。
  DDLは通常のtransaction中と同じく`SyntaxError`。
  `SELECT` / `EXPLAIN`とメタデータ参照（`SHOW` / `DESCRIBE`）は実行できる。
- 書き込まないので、他の接続のDDLを拒否しない（`ConflictError`にならない）。
  長いレポート用のtransactionがDDLを止めない。
- 他の接続の書き込みを待たず、COMMITも他の接続の書き込みを待たない。
- `READ WRITE` / 修飾なしの`READ`は`SyntaxError`。
  `END`と`COMMIT WORK`は読み取り専用でも使える。

transactionが無い状態の`ROLLBACK`は何もしない（成功する）。
`COMMIT`は`InternalError`になる。

`SAVEPOINT s`はtransaction内にセーブポイントを作る。

- `ROLLBACK TO [SAVEPOINT] s`はs時点のバッファ・UNIQUE予約・外部キー依存を復元し、
  sより後に作ったsavepointを捨てる。
  s自体は残る。
- `RELEASE [SAVEPOINT] s`はsとsより後に作ったsavepointを捨てる。
- 同名のsavepointは新しい方が優先され、新しい方を解放すると古い方が見える。
- transactionの外や読み取り専用transactionでは`SyntaxError`。
- SERIALIZABLEの読み取り足跡はROLLBACK TOでも戻さない
  （transactionが観測した以上、直列化検証には含める必要がある）。

1 transactionの書き込みバッファ上限は256MiB。
`UPDATE` / `DELETE`の対象行を溜め込む作業メモリも同じ上限へ計上する。
`ALTER TABLE`のADD / DROP COLUMNも全行を同じ上限へ溜めるので、
`ANALYZE`の統計が上限超過を示すときは事前に`CapacityError`になる。
`DELETE`は外部キーの親検査をまとめるため候補を全件揃えてから消すので、収集の段階で上限を検査する。
超過時は`CapacityError`（行は書き換えない）。

### 11.2暗黙のtransaction

`Begin`を呼ばない`Execute`は文ごとにtransactionを開始し、自動commitする。
複数文を渡した場合も、明示transaction中でなければ文ごとにcommitする。

autocommitのDML（`INSERT` / `UPDATE` / `DELETE`）は、暗黙transactionのsnapshot上で
文を実行してからcommitする。

- 文の実行はホストのgateを取らない。
  BEGINは`ManagerGate`、COMMITはcommit queueで待機し、先頭のleaderが最大64件をまとめて
  1回のWALバッチで適用する（グループコミット）。
  長い走査のUPDATE / DELETEが他の接続の書き込みを止めない。
- commitが競合した場合は文全体を新しいsnapshotで再試行する（最大`MaxAutoRetries`回、既定5）。
  再試行で成功しなければ`ConflictError`になる。
- 文自体がエラー（制約違反など）になった場合は暗黙transactionをrollbackし、
  部分的な変更を残さない。
- 開始時にDDLが待機・実行中なら`ConflictError`になる（必要なら再試行する）。

### 11.3ライブラリAPI

```fsharp
let session = ok (Session.OpenWith "./mydata")
ok (session.Begin())
ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
ok (session.Commit())
ok (session.Close())
```

読み取り専用のtransactionは`session.Begin(true)`で始める
（SQLの`BEGIN READ ONLY`と同じ）。
分離レベルを指定する場合は`session.Begin(IsolationLevel.Serializable)`
または`session.Begin(false, IsolationLevel.Serializable)`を使う。
`WithTransaction`はtransactionを開始し、`ConflictError`のときに全体を再試行する。

```fsharp
let result =
    session.WithTransaction(IsolationLevel.Serializable, 3, fun () ->
        session.Execute "UPDATE t SET v = v + 1 WHERE id = 1"
        |> Result.map ignore)
```

`body`は再試行で複数回呼ばれるので、DB外の副作用を持たせないこと。

破棄する場合は`Rollback()`を呼ぶ。

- `Close()`後の`Execute` / `Begin` / `Commit` / `Rollback` / `TableNames` / `TryOpenReader` / `Flush` / `BackupTo` / `Verify` / `RecoverDurability`は`InternalError`になる。
  `Diagnostics()` / `StorageDiagnostics()` / `DiagnosticsSnapshot()` / `InTransaction` / `LastFlushError` / `LastCompactionError`は閉じた後も読める（最後に確定した状態を返す）。
  二重の`Close()`は成功する。
- 読み取り専用transactionの`Commit()` / `Rollback()`もDBを閉じた後はエラーになる
  （接続ローカルは閉じる）。
- `Close()`は進行中のtransactionをrollbackする。
- `RecoverDurability()`はfsync失敗を回復する。
  成功すると以後の`Execute` / `TryOpenReader`が再び受け付けられる。
- `SessionOptions.DurabilityMode`はcommitの永続化方式を選ぶ
  （`Full`既定はcommitごとにfsync、`Normal`はClose時の1回だけ、`Off`はfsyncしない）。
  `CommitBatchDelayMicros`（既定0）でグループコミットのリーダーがfsync前に待つ時間を指定できる。
- `MaxFrozenCount`（既定8）と`MaxFrozenBytes`（既定256MiB）は凍結memtableの上限。
  上限に達すると書き込みはflushの完了を待ち、待てない経路は`CapacityError`になる（0で無効）。
- `CompactionWorkers`（既定1）は並列compactionのworker数。
  2以上で独立入力を並列にcompactionする。
- `Flush()`は確定済みmemtableをSSTableへ明示的に書き出す。
  接続の未commit transactionは変更しない。
- `StorageDiagnostics()`はレベル構成・memtable・凍結memtable（件数・バイト数）・WAL・compaction状態の診断値を返す。
- `Diagnostics()`は書き込みtransaction数・snapshotの古さ・競合履歴・
  範囲競合検査が走査したキー数（`RangeConflictScannedKeys`）・再取得/commit/競合/DDL待機の回数を返す。
- `Verify()`は現行Versionの全SSTableの全データブロックを検証する（読み取り専用・修復なし）。
  破損はファイル名付きの`CorruptionError`、ファイル消失は`IoError`になる。
- `BackupTo(targetDir)`は確定済み内容を新しいディレクトリへオンラインバックアップする。
  確定済みVersionのSSTableだけをコピーし、単一スナップショットのMANIFESTとCURRENTを作る。
  未commit transactionは含めず、接続の未commit状態も変更しない。
  バックアップ先が既に存在する場合は`IoError`になる。
  戻り値の`BackupReport`は`SnapshotSeqNo` / `FilesCopied` / `BytesCopied`を持つ。
- `Backup.restoreFrom(backupDir, targetDir)`はバックアップから新しいDBディレクトリへリストアする。
  リストア先は存在してはならない。一時ディレクトリへコピーしてからDBを開き、
  全SSTableの全データブロックを検証してからrenameする。
  検証に失敗した場合はリストア先を公開せず、一時ディレクトリを削除する。
- `Close()`せずに参照を失った`Session`のtransactionは、GC後に破棄される
  （二度とcommitできない。放置すると古いsnapshotがGC境界を止め続けるため）。
  snapshot登録の解除はGC時のfinalizerで行い、`TransactionManager.Active`からの除去は次の書き込み・snapshot取得・DDL待機のいずれかの機会に行う。
- `Session`は`IDisposable`で、`Dispose()`と`Close()`は同じ経路。
- 複数スレッドで同じtransactionを共有しない。

### 11.4 SessionとSessionPool

同じDBを別プロセスから開くことはできない。
同じプロセスで同じrootを二度開くこともできない。
複数接続では`SessionPool.OpenWith`と`pool.CreateSession()`を使う。

```fsharp
let pool = ok (SessionPool.OpenWith "./mydata")
let session = ok (pool.CreateSession())
```

明示transactionは接続ごとに独立し、未commitの変更を別の接続からは見られない。

読み取りだけのSELECTは複数接続・スレッドから並行実行できる。
autocommit DMLは暗黙transactionで実行され、文の実行は他の書き込みを待たない。
BEGIN・ROLLBACKは`ManagerGate`、COMMITはcommit queueで並行に受け付けてleaderがまとめて適用し（グループコミット）、DDL・Close・Backup・FlushはDB全体で直列化する。
明示transaction内のSELECT / DMLは接続内で直列化され、他接続の書き込みを待たない。

- 読み取りは呼び出し開始時点のsnapshotを見る。
  実行中の書き込みを待たない。
  明示transaction中のSELECTは自transactionの未commit書き込みが見え、
  他接続の書き込みを待たない。
- DMLは実行中の読み取りを待たない。
  DDL（CREATE / DROP / ALTER）は書き込みとBEGINの完了を待つ。
  `DdlWaitTimeoutMs`（既定5000ミリ秒）が0なら、書き込み可能なtransactionが残っているとき待たずに`ConflictError`になる。
  正なら最大そのミリ秒数待ち、`-1`なら無制限に待つ。
  待機中は新しい書き込みtransactionの開始を拒否し（`ConflictError`）、
  読み取り専用transactionは拒否しない。待機・実行中は`Session.Diagnostics().DdlPending`がtrueになる。
- 読み取り完了を待つのは`Session.Close()`と`SessionPool.Close()` / `DatabaseHost.Close()`。
  接続の`Session.Close()`はその接続の読み取りを、
  `SessionPool.Close()` / `DatabaseHost.Close()`は全接続の読み取りを待つ。

### 11.5隔離レベル

既定はSnapshot Isolationで、`BEGIN ... ISOLATION LEVEL SERIALIZABLE`で
直列化可能を選べる。

Snapshot Isolationの性質:

- 他のtransactionの未commit変更は見えない。
- transaction内で同じ行を読み直すと、後続のcommitは見えない。
- snapshot取得後に別transactionが先に同じキーをcommitした場合、自分のcommitは`ConflictError`。
- UNIQUEの予約はtransaction内の最終状態だけを対象にする。
  値を挿入後に別の値へ更新・削除した場合、その値は競合検査から外れる。
- 競合または書き込みバッファ上限超過でCOMMITが失敗したtransactionは自動的にrollbackされ、
  接続は自動コミット状態へ戻る。
  同じsnapshotでは再試行しても永久に競合し、上限は減らないため、transaction全体を最初からやり直す。
- 競合履歴（`LastCommitted`と`RangeHistory`）は上限（既定65,536キー）で有界にする。
  上限を超えると今回commitのキーだけを残して履歴を全て捨て、そのcommitのSeqNoを境界（`ConflictFloor`）とする。
  その境界より古いsnapshotの書き込みtransactionは`ConflictError`になる。
  長く開いたままの書き込みtransactionは、多くのcommitを挟むとcommitできなくなるので、必要なら新しいtransactionでやり直す。
  読み取り専用transactionは書き込まないので影響を受けない。

Snapshot Isolationは直列化可能ではない。
2つのtransactionが同じ行を読み、それぞれ別の行を更新すると、
両方commitできて「読んだ条件」を両方が破る状態（write skew）を作り得る。

### SERIALIZABLE

`SERIALIZABLE`は読み取り足跡を記録し、書き込みのあるtransactionのcommit時に後続の書き込みと交差しないことを検証する
（楽観的直列化）。

- 点読み（主キーlookup）は完全キー単位、表・索引の範囲走査・prefix走査・降順走査は
  エンコード済みキーの境界付き範囲（`ReadRange`）で記録する。
- 外部キー検査の親DELETEも、子の検査で読んだ主キー・索引の範囲を記録する
  （全走査する場合は全体範囲）。
- 自分のsnapshotより後に読み取り足跡のキー・範囲へ書き込みがcommitされていれば`ConflictError`
  （メッセージは「直列化の競合」）。
- write skewとphantomを防ぐ。
  書き込みが無いtransaction（`BEGIN READ ONLY`を含む）はcommit時に検証しない。
- 範囲外への無関係な並行書き込みとは競合しない。
  範囲の競合判定は`RangeHistory`（`LastCommitted`をkeyspaceで分けた順序付き副索引・永続Treap）を
  読み取り足跡のkeyspaceについて境界付きで走査する
  （`KeyHistory.rangeScan`、O(log n + 範囲内キー数)）。
  走査したキー数は`Session.Diagnostics().RangeConflictScannedKeys`で観測できる。
- 読み取り足跡はsavepointのROLLBACK TOでは戻さない。

### 外部キーの参照整合性

Snapshot Isolationでも、外部キー検査の読み取り依存はcommit時に検証して守る。

- 子のINSERT / UPDATEは読んだ親行のキーを記録する。
  snapshotより後にその親行が書き換え・削除されていれば`ConflictError`。
- 親のDELETEは検査で読んだ子の範囲を記録する。
  子を索引（または主キー）で引ける場合は親行ごとの索引prefix範囲（または主キー点）、
  全走査する場合と`CASCADE` / `SET NULL`は子テーブルまたは索引全体の範囲を記録する。
  snapshotより後にその範囲へ書き込みがcommitされていれば`ConflictError`。
- 親キー単位の依存は、無関係な親行への書き込みと競合しない。
  子の範囲依存は、範囲外への無関係な並行書き込みと競合しない。
  全走査時の全体範囲は、同じ子テーブルへの並行書き込みと競合する（保守的）。
- 競合したtransactionは自動的にrollbackされ、接続は自動コミット状態へ戻る。
  新しいtransactionでやり直す。

競合以外の理由（WALのI/Oなど）でCOMMITが失敗した場合、transactionは開いたまま残る。
WALは書きかけの末尾を切り捨ててから再追記するため、同じtransactionをそのまま再COMMITできる。

WALへの追記が成功してもfsyncが失敗した場合、COMMITは適用済みだが永続化は保証されない。
この場合もtransactionは閉じ、`IoError`を返す
（メッセージは「COMMITは適用されましたが、WALのfsyncに失敗しました…」）。
適用済みなのに失敗だけを返すと接続の状態が壊れるため、適用済みであることを結果で伝える。

fsyncの失敗後はSQLの`Execute` / `TryOpenReader`が同じエラーで拒否される
（SQLの`ROLLBACK`だけはtransactionを閉じるために受け付ける）。
ライブラリAPIの`Begin()` / `Commit()` / `Rollback()` / `TableNames()` / `Close()`はこのゲートを受けない。
autocommitの文（DML / DDL）も同じ理由で「適用済みだがエラー」になり得るため、
エラーを受け取ってもその文が適用されていないとは限らない。

`Session.RecoverDurability()`が成功すると失敗状態を解除できる。
失敗状態ではWALが変わらないため、最後に失敗した位置をfsyncし直す。
失敗位置が不明な場合はエラーになる。

`SET TRANSACTION`は未対応（分離レベルは`BEGIN`句で指定する）。

### 11.6複数文の実行

複数文を`Session.Execute`へ渡した場合、途中の文でエラーになっても、成功した文は確定済みのまま残る。
明示transaction中のエラーはtransactionを開いたままにするので、必要に応じて`Rollback()`する。

ただしCOMMIT自体が競合または書き込みバッファ上限超過（`CapacityError`）で失敗した場合は例外で、
そのtransactionは閉じる（§11.5）。
バッチはそこで止まる。

## 12. エラー

失敗は例外ではなく`DbError`で返す。

| 分類                  | 意味                                                |
| --------------------- | --------------------------------------------------- |
| `SyntaxError`         | 文法エラー。同一接続のtransaction中DDLもこれになる  |
| `NameError`           | 名前解決・未知の関数・SELECTのテーブル/列参照の不在 |
| `TypeError`           | 型不一致・変換失敗                                  |
| `ConstraintViolation` | NOT NULL、主キー、外部キー、0除算など               |
| `NotFound`            | DDL対象のテーブル・索引の不在                       |
| `AlreadyExists`       | 重複作成                                            |
| `CapacityError`       | memtable、バッファ、結果件数の上限                  |
| `CorruptionError`     | チェックサム不一致やデータ破損                      |
| `ConflictError`       | MVCCのwrite-write競合、他接続のDDLとの競合          |
| `IoError`             | ファイルI/O失敗                                     |
| `Cancelled`           | 呼び出し側のキャンセル要求による中断                |
| `InternalError`       | 内部不整合                                          |

字句・構文解析エラーには行・列の位置を付ける。

```text
エラー: JOINにはFROMが必要です (位置 1行 10列)
```

主なエラー例を示す。

| SQLまたは操作                      | メッセージ                                                                                              |
| ---------------------------------- | ------------------------------------------------------------------------------------------------------- |
| 存在しないテーブルの参照           | `テーブル 'nosuch' が存在しません`                                                                      |
| 主キーなしのCREATE TABLE           | `テーブルtに主キーがありません`                                                                         |
| 重複したテーブル名                 | `テーブルtは既に存在します`                                                                             |
| NOT NULL違反                       | `NOT NULL制約に違反: t.n`                                                                               |
| 型変換失敗                         | `''abc'' は 'INTEGER' に変換できません`                                                                 |
| 0除算                              | `0での除算は定義されていません`                                                                         |
| BOOLEANとINTEGERの比較             | `型 'BOOLEAN' と 'INTEGER' は比較できません`                                                            |
| スカラーサブクエリが複数行         | `スカラーサブクエリが2行以上を返しました`                                                               |
| 列数の違う集合演算                 | `UNION ALLの列数が一致しません（1番目: 2列、2番目: 1列）`（種類名と列数が入る）                         |
| テーブル別名付きDML                | `INSERT / UPDATE / DELETEの対象テーブルに別名は使えません（別名を外してください）`                      |
| 逆向きの`IF`句                     | `CREATE TABLEではIF NOT EXISTSを使ってください` / `DROP TABLEではIF EXISTSを使ってください`             |
| 数値直後の識別子                   | `numeric literal is followed by an identifier: 0x`                                                      |
| COUNT以外の集約の`*`               | `MINに '*' は使えません（'*' を使えるのはCOUNT(*)だけです）`                                            |
| SAMPLEに整数以外                   | `SAMPLEには正の整数が必要です`                                                                          |
| REALの結果が無限大                 | `数値演算の結果が表現可能な範囲を超えました` / `SUMの結果がREALの範囲を超えました`                      |
| LATERAL                            | `LATERALは未対応です（LATERAL JOINは使えません。別名にする場合はASを付けてください）`                   |
| CROSS JOINのON                     | `CROSS JOINにONは書けません（条件を付けるならINNER JOIN ... ONを使ってください）`                       |
| カンマ結合                         | `カンマ結合は未対応です（JOIN ... ONまたはCROSS JOINを使ってください）`                                 |
| 単純CASE                           | `単純CASE（CASE 式 WHEN ...）は未対応です（CASE WHEN 条件 THEN ...を使ってください）`                   |
| 集約の引数が2個以上                | `SUMの引数は1個です（2個渡されました）`                                                                 |
| 引用した`"cast"`                   | `未知のスカラー関数 'CAST' です`（引用識別子はCAST構文にならない）                                      |
| 3部名（`a.b.c`）                   | `3部名（a.b.c）は未対応です（テーブル別名または列の別名を使ってください）`                              |
| ORDER BYの`*`                      | `'*' はここでは使えません`                                                                              |
| `DEFAULT`の重複                    | `DEFAULTは1回だけ指定できます`                                                                          |
| `DISTINCT ALL`                     | `SELECTにDISTINCTとALLは同時に書けません`                                                               |
| 読み取り専用transaction中のDML     | `読み取り専用のtransactionでは書き込みできません。COMMITまたはROLLBACKしてから実行してください`         |
| transaction外のSAVEPOINT           | `transactionの外ではセーブポイントを使えません`                                                         |
| 読み取り専用transactionのSAVEPOINT | `読み取り専用transactionではセーブポイントを使えません`                                                 |
| 存在しないSAVEPOINT                | `セーブポイント 's1' が存在しません`                                                                    |
| 古いsnapshot                       | `transactionのsnapshotが古すぎます（上限 N commit）。ROLLBACKして新しいtransactionでやり直してください` |
| SERIALIZABLEの読み取り競合         | `Transaction Nが直列化の競合を検出しました（例: ...）`                                                  |
| DDL待機中の書き込み開始            | `DDLを実行中のためtransactionを開始できません。DDLの完了後にやり直してください`                         |
| DDL待機タイムアウト                | `実行中のtransactionが終わるのを待ちましたがタイムアウトしました`                                       |

未対応の後置句は専用エラーにならず、文の区切りエラーとして報告される場合がある。
`TEXT`値の変換エラーは値を引用符付きで表示するため引用符が二重になる。
未知の列は対象テーブルが0行でも実行前に`NameError`（列解決は実行演算子の構築時）。
比較できない型（`INTEGER`と`TEXT`など）も対象が0行でも計画時に`TypeError`
（演算・関数・集約の結果は型を決めないため実行時の判定）。

### キャンセルとタイムアウト

実行中のSELECT・`EXPLAIN ANALYZE`・`UPDATE` / `DELETE`の候補走査・`ANALYZE`・DDLは`CancellationToken`で中断できる。
中断すると`Cancelled`を返し、部分結果は返さない。

```fsharp
use cts = new System.Threading.CancellationTokenSource(System.TimeSpan.FromSeconds(5))
match session.Execute("SELECT COUNT(*) FROM big_table", cts.Token) with
| Ok r -> printfn "%A" r.Rows
| Error e when e.Kind = ErrorKind.Cancelled -> printfn "タイムアウト"
| Error e -> printfn "%s" (DbError.toDisplayString e)
```

- `Execute(sql, cancel)` / `Execute(sql, parameters, cancel)` /
  `TryOpenReader(sql, cancel)` は呼び出し単位のトークンを受け取る。
  キャンセル可能なトークンを渡した場合のみ`SessionOptions.Cancel`より優先され、その呼び出しだけに効く。
- `SessionOptions.Cancel`はセッション全体の既定になる。
  キャンセル後は同じトークンを使う限り、上記の中断対象の実行は`Cancelled`になる。
  `INSERT ... VALUES`やtransaction制御など、走査を伴わない文は中断されない。
- 確認は走査が行を返す境界で行う。
  `UPDATE` / `DELETE`は候補を集めてから書き込むため、中断しても部分更新は残らない。
  構文解析と計画の途中では中断できない。
- `ANALYZE`の進捗は`SessionOptions.OnAnalyzeProgress`で受け取れる。

## 13. 既知の制限

### 未対応構文

- 相関派生テーブル（LATERAL）
- `INTERSECT ALL` / `EXCEPT ALL`
- CTE、再帰クエリ
- ウィンドウ関数、`FILTER`句
- 単純CASE
  （`CASE 式 WHEN 値 THEN ...`。`CASE WHEN 条件 THEN ...`を使う）
- `COLLATE` / `GENERATED` / `TABLESAMPLE`
- 式索引・部分索引・降順/`INCLUDE`列（`CREATE INDEX`の列は識別子のみ）
- `IS DISTINCT FROM`
- `RIGHT JOIN` / `FULL JOIN`
- 自然結合、`JOIN ... USING`、カンマ結合
- `ON DUPLICATE KEY UPDATE`、`ON CONFLICT ... DO UPDATE ... WHERE`
- 外部キーの`MATCH`、`DEFERRABLE`、`SET DEFAULT`（名前付き制約は`CHECK`のみ対応）
- `UPDATE ... FROM`、`UPDATE / DELETE`のLIMIT、`DELETE ... USING`
- DMLの対象テーブル別名
  （`INSERT INTO t AS x` / `UPDATE t AS x` / `DELETE FROM t AS x`）
- DMLの対象テーブルへのサブクエリ
- `SET TRANSACTION`（分離レベルは`BEGIN`句で指定する）
- `END TRANSACTION` / `END WORK`（`END`だけが受理される）
- 列型の変更（`ALTER TABLE ... ALTER COLUMN ... TYPE`）
- `TRUNCATE`
- ユーザ定義関数、トリガー、ビュー、ストアドプロシージャ
- パーティショニング、暗号化

### 演算の注意

- 整数除算は切り捨てる。
- `DATE`と`TIMESTAMP`は相互比較できる。
- `REAL`の`NaN`は`REAL`同士でのみ最大値として扱う。
- `NaN` / `±Infinity`と整数・decimalの比較、無限大とdecimalへの変換はエラー。
- 有限の`REAL`から`NaN` / `±Infinity`を作る演算（`1e308 * 10`など）と、
  `SUM` / `AVG`の途中結果が`REAL`の範囲を超える場合は`ConstraintViolation`。
- `1e999`のようなREALリテラルは`±Infinity`として受理する。
  非有限のREALリテラルは`DEFAULT`に使えないが、式で作った非有限値（`CAST('NaN' AS REAL)`など）は保存できる。
  `1e-9999`のようなアンダーフローは`0.0`になる。
- `-0.0`と`+0.0`は同じ値として扱う。
  主キーとUNIQUE索引も同じキーになる。

### 実装上の制約

ソート・DISTINCT・結合・GROUP BY・INサブクエリは作業メモリを超えると一時ファイルへ退避する。
最終結果が上限を超えると`CapacityError`になる。
上限の既定値と`SessionOptions`による変更方法は[`architecture.md`](architecture.md) §7.3を参照。

## 14. 例

### スキーマ作成

```sql
CREATE TABLE depts (
  id INTEGER PRIMARY KEY,
  name TEXT NOT NULL
);

CREATE TABLE people (
  id INTEGER PRIMARY KEY,
  name TEXT NOT NULL,
  dept_id INTEGER,
  age INTEGER,
  salary DECIMAL,
  hired DATE,
  active BOOLEAN DEFAULT TRUE
);

INSERT INTO depts VALUES (1, 'eng'), (2, 'sales');

INSERT INTO people VALUES
  (1, 'alice', 1, 30, 100.5,  '2024-01-15', TRUE),
  (2, 'bob',   1, 25, 200.25, '2023-06-01', FALSE),
  (3, 'carol', 2, 41, 150.0,  '2022-03-10', TRUE);

CREATE INDEX idx_people_dept ON people (dept_id);
CREATE INDEX idx_people_name ON people (name);
```

### SELECTと集約

```sql
SELECT id, name
FROM people
WHERE dept_id = 2;

SELECT p.name, d.name AS dept
FROM people p
JOIN depts d ON p.dept_id = d.id
ORDER BY p.name;

SELECT d.name AS dept,
       COUNT(*) AS headcount,
       AVG(p.salary) AS mean
FROM depts d
JOIN people p ON p.dept_id = d.id
GROUP BY d.name
HAVING COUNT(*) >= 1
ORDER BY d.name;
```

### 更新と削除

```sql
UPDATE people SET age = age + 1 WHERE id = 1;
DELETE FROM people WHERE id = 3;
```

### エラー

```sql
CREATE TABLE t (a INTEGER);
-- エラー: テーブルtに主キーがありません

SELECT * FROM nosuch;
-- エラー: テーブル 'nosuch' が存在しません

CREATE TABLE u (id INTEGER PRIMARY KEY, n TEXT NOT NULL);
INSERT INTO u VALUES (1, NULL);
-- エラー: NOT NULL制約に違反: u.n

INSERT INTO u VALUES (1, 'x');
SELECT (id) / 0 FROM u;
-- エラー: 0での除算は定義されていません
```
