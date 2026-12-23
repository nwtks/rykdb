# RykDb

.NET 10 / F# 10で書かれた、LSM-Treeストレージ + MVCC + WALを備えた組込みRDBMS。

テーブル本体も索引もB-Treeではなく、DBごとの単一LSMツリーにkeyspace接頭辞付きで保持する。
ライブラリAPI・SQL REPL・TCPサーバの3つのインターフェースを提供する。

1つのDBディレクトリを開けるのは同時に1プロセスだけ。
マルチプロセスでの同時更新は目標としない。
DBを開いている間は`.rykdb.format`を`FileShare.None`でロックし、他プロセスからの更新を拒否する。

## クイックスタート

### 必要なもの

- .NET 10 SDK

### ビルドとテスト

ビルド・テスト・品質ゲートの手順は[`development.md`](docs/development.md)を参照。

### SQL REPLを起動

```bash
dotnet run --project src/RykDb.Cli -- ./mydata
```

```
RykDb REPL
DB: ./mydata
`.help` でコマンド一覧、`.exit` で終了

db> CREATE TABLE people (id INTEGER PRIMARY KEY, name TEXT NOT NULL, age INTEGER);
(0 rows)
db> INSERT INTO people VALUES (1, 'alice', 30), (2, 'bob', 25);
(2 rows)
db> SELECT id, name FROM people ORDER BY id;
id | name
---------
  1, 'alice'
  2, 'bob'
db> SELECT age, COUNT(*) FROM people GROUP BY age ORDER BY age;
age | COUNT(*)
--------------
  25, 1
  30, 1
db> .tables
  people
db> .exit
```

- ドットコマンド:

| コマンド                | 説明                                                       |
| ----------------------- | ---------------------------------------------------------- |
| `.tables`               | テーブル一覧                                               |
| `.schema`               | `CREATE TABLE`文の一覧                                     |
| `.indexes` [table]      | 索引一覧（省略時は全テーブル）                             |
| `.stats`                | 診断スナップショットを表示（ストレージ＋トランザクション） |
| `.flush`                | 確定済みmemtableをSSTableへflush                           |
| `.verify`               | SSTableの全データブロックを検証                            |
| `.backup <dir>`         | オンラインバックアップを作成                               |
| `.restore <src> <dst>`  | バックアップからリストア（dstは存在しないこと）            |
| `.begin`                | transactionを開始                                          |
| `.commit` / `.rollback` | 開いているtransactionを確定／ロールバック                  |
| `.help`                 | コマンド一覧                                               |
| `.exit` / `.quit`       | 終了（`Close`してmemtableをflushする）                     |

- スクリプト実行:

```bash
dotnet run --project src/RykDb.Cli -- -f schema.sql ./mydata
```

スクリプト実行のSELECTも結果セットを保持せず1行ずつ表示し、最初のエラーで停止する。

- 運用SQL文:

```sql
CHECKPOINT;  -- 確定済みmemtableをSSTableへflush
VACUUM;      -- flushし、全レベルを強制compactionして古い版とtombstoneを回収
SHOW STATUS; -- 診断値（name / value）を返す
```

- 設定ファイルと環境変数:

```bash
dotnet run --project src/RykDb.Cli -- --config rykdb.json ./mydata
RYKDB_MEM_LIMIT_BYTES=134217728 dotnet run --project src/RykDb.Cli -- ./mydata
```

設定ファイルはフラットなJSON（キーは`SessionOptions`のcamelCase名、例: `{"memLimitBytes": 134217728}`）。
環境変数は`RYKDB_` + UPPER_SNAKE（例: `RYKDB_MEM_LIMIT_BYTES`）で、設定ファイルより優先される。

### TCPサーバを起動

```bash
dotnet run --project src/RykDb.Server -- -p 7090 ./mydata
```

```
RykDb Server listening on 127.0.0.1:7090
DB: ./mydata
Ctrl+C / SIGTERMで終了します。
```

待ち受けアドレスは`-a <アドレス>`で変更できる（既定は`127.0.0.1`）。
`-a 0.0.0.0`は全インターフェースで待ち受ける。
接続上限は`--max-connections N`で指定できる（既定は無制限）。
設定ファイルは`--config <JSON>`、環境変数は`RYKDB_*`で指定する（CLIと同じ）。
サーバコマンドとして`.ping`・`.tables`・`.stats`・`.verify`・`.connections`・`.disconnect <ID>`・`.stream <SQL>`・`.exit`を受け付ける。
エラー応答は`ERR <コード> <メッセージ>`形式で、コードは`RYKDB_*`の安定コードである。
複数のクライアントが同時に接続でき、SELECTは接続間で並行に実行される。
明示transaction（`BEGIN` / `COMMIT` / `ROLLBACK`）は接続ごとに独立しており、他接続の未commitの行は見えない。
切断時はその接続のtransactionだけがrollbackされる。
commitの採番・競合検出（first-committer-wins）・WAL・memtableは全接続で共有される。
大きなSELECTは`.stream <SQL>`で`STREAM`応答（`END`終端）を要求でき、
`RykDb.Client`のクライアント型`RykDbClient`の`SendStream`で行ごとに受け取れる。

### ライブラリAPI

```fsharp
open RykDb.Core

// Resultから値を取り出すための説明用ヘルパー。
let ok =
    function
    | Ok v -> v
    | Error e -> failwith (DbError.toDisplayString e)

let session = ok (Session.OpenWith "./mydata")

ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
|> ignore
ok (session.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
let result = ok (session.Execute "SELECT id, v FROM t ORDER BY id")
printfn "%A" result.Rows          // [|[|Int 1L; Int 10L|]; [|Int 2L; Int 20L|]|]
printfn "%A" result.Columns       // [|"id"; "v"|]
printfn "%A" result.RowsAffected  // 2

result.ToDisplayLines()           // [ "id | v"; "------"; "  1, 10"; "  2, 20" ]
ok (session.TableNames())         // [ "t" ]

// パラメータ化クエリ: SQL中の?は出現順に渡した値へ置き換えられる。
let filtered = ok (session.Execute("SELECT id, v FROM t WHERE v > ?", [| SqlValue.Int 10L |]))
printfn "%A" filtered.Rows        // [|[|Int 2L; Int 20L|]|]

// 名前付きパラメータ: SQL中の:nameはMapの同じ名前の値へ置き換えられる。
let named = ok (session.Execute("SELECT id, v FROM t WHERE v > :min", Map [ "min", SqlValue.Int 10L ]))
printfn "%A" named.Rows           // [|[|Int 2L; Int 20L|]|]

// 単一SELECTを1行ずつ読む場合はTryOpenReaderを使う（結果上限の対象外）。
// TryOpenReader(sql, parameters)も同じように?を使える。
// 複数文・非SELECT・transaction中はNoneが返る。
match ok (session.TryOpenReader "SELECT id, v FROM t ORDER BY id") with
| Some reader ->
    use reader = reader
    // reader.TryRead()がOk(Some row) / Ok None / Errorを返す。
    ()
| None -> ()

// SELECTだけのExecuteは複数スレッドから並行に呼べる（transaction外の書き込みは直列化される）。

// ストレージ保全: 確定済みmemtableの明示flush、診断、全ブロック検証（読み取り専用・修復なし）。
ok (session.Flush())
let diagnostics = session.StorageDiagnostics()
let verifyReport = ok (session.Verify())
let txnDiagnostics = session.Diagnostics()  // 書き込みtransaction数・snapshotの古さ・競合履歴
let snapshot = session.DiagnosticsSnapshot()  // 両診断を1つの取得時刻でまとめたもの（ディスク使用量・成功時刻を含む）

// オンラインバックアップ（未commitは含めない）と検証付きリストア。
// バックアップ先・リストア先は存在しないディレクトリを指定する。
let backup = ok (session.BackupTo "./mydata.bak")
printfn "%d files, %d bytes, seq=%d" backup.FilesCopied backup.BytesCopied backup.SnapshotSeqNo
ok (Backup.restoreFrom "./mydata.bak" "./restored")

ok (session.Close())
```

## 性能

性能は[`tools/RykDb.Bench`](tools/RykDb.Bench)で測定する
（手順は[`development.md`](docs/development.md)を参照）。
数値はマシン・ビルド構成・データ量に依存する。

## 付属ドキュメント

| ファイル                                              | 内容                                                      |
| ----------------------------------------------------- | --------------------------------------------------------- |
| [`sql-reference.md`](docs/sql-reference.md)           | 対応SQLの文法一覧・型・関数・エラー・既知の制限           |
| [`architecture.md`](docs/architecture.md)             | 内部設計（レイヤ構成・実行モデル・LSM・MVCC・既知の制約） |
| [`coding-conventions.md`](docs/coding-conventions.md) | コーディング規約（例外・不変・末尾再帰）                  |
| [`development.md`](docs/development.md)               | ビルド・テスト・品質ゲート・実装時チェックリスト          |
| [`invariants.md`](docs/invariants.md)                 | 型で守れない不変条件の一覧と担保方法                      |
| [`crash-consistency.md`](docs/crash-consistency.md)   | クラッシュ整合性の保証レベル・復旧手順・検証方法          |
| [`gotchas.md`](docs/gotchas.md)                       | 実際に踏んだ落とし穴と対策                                |
