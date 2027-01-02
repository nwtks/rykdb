# コーディング規約

RykDbの実装で守る規約を示す。
設計は[`architecture.md`](architecture.md)を参照する。

## 1. 失敗を値として扱う

制御フローに例外を使わない。
失敗は原則として`Result<'T, DbError>`を返し、例外型を定義しない。
本番経路では`failwith`を使わない。

### Resultの合成

合成関数は`Errors.fs`の`ResultOps`に集約する。

| 構文・関数       | 用途                               |
| ---------------- | ---------------------------------- |
| `(>>=)`          | `Result`を連結する                 |
| `ret` / `err`    | 成功値・エラーを作る               |
| `all` / `foldOk` | 複数項目を短絡評価する             |
| `result { ... }` | `DbResultBuilder`の計算式          |
| `protect`        | 外部I/Oの例外を`DbError`に変換する |

`all`は列を1回列挙し、最初の`Error`を返す。
`foldOk`は状態付きの走査で、最初の`Error`で終了する。
いずれも複数のエラーを集約せず、発生順で先のエラーだけを返す。

要素数に比例する反復では`result { ... }`を使わない。
計算式の`Delay`がクロージャを作るため、長い反復ではスタック安全性を担保しにくい。
末尾再帰または`all` / `foldOk`のような既存の短絡処理を使う。

### 例外境界

例外は外部APIとリソース管理の境界に限定する。
`protect`は次の例外を`DbError`に変換する。

| 例外                                                           | 変換先            |
| -------------------------------------------------------------- | ----------------- |
| `IOException`、`UnauthorizedAccessException`                   | `IoError`         |
| `InvalidDataException`、`FormatException`、`OverflowException` | `CorruptionError` |
| その他の例外                                                   | `InternalError`   |

`try ... with`を使う箇所は、`protect`、Manifestの追記失敗時の切り詰め、
base64等の外部形式の復号、workerループ・シャットダウン、`RowReader`の解放などに限定する。
`try ... finally`はリソース解放に使う。

ファイル内容の不整合は`InternalError`にせず、原則として`CorruptionError`にする。
壊れた形式やチェックサム不一致を検出できない層では、検証可能な`Result`と対応する`DbError`を返す。

### エラー分類

`DbError.Kind`は失敗の種類と回復方法を表す。

| 種類                  | 用途                                               |
| --------------------- | -------------------------------------------------- |
| `SyntaxError`         | 字句・構文エラー                                   |
| `NameError`           | 名前解決の失敗                                     |
| `TypeError`           | 型の不一致・不正な変換                             |
| `ConstraintViolation` | NOT NULL、UNIQUE、PRIMARY KEY等の制約違反          |
| `NotFound`            | 対象が存在しない                                   |
| `AlreadyExists`       | 同名の対象が既に存在する                           |
| `CapacityError`       | memtable、バッファ、結果件数の上限                 |
| `CorruptionError`     | チェックサム不一致、壊れた形式、範囲外のエンコード |
| `ConflictError`       | MVCCのwrite-write競合                              |
| `IoError`             | ファイルI/Oの失敗                                  |
| `InternalError`       | 内部不整合・実装のバグ                             |

分類の目的は、呼び出し側がエラーを表示するか再試行するか判断できる粒度に揃えること。

## 2. 可変状態を境界に閉じ込める

ロジック層では不変値と純粋関数を基本とし、可変状態を使用箇所ごとに閉じ込める。
完全に禁止するものではなく、ライフサイクル、同期、readerキャッシュ、構築中の状態に限定する。

### 可変状態の置き場所

既存の可変状態は次の境界に配置する。

| 境界                       | 状態                                                                                                                           |
| -------------------------- | ------------------------------------------------------------------------------------------------------------------------------ |
| `SessionRuntime`           | 接続の`LocalSession`、実行中のreader数、自動ANALYZEフラグ、解析・計画キャッシュ（`StateGate` / `WriteGate`で保護）             |
| `RowReader`                | `RowReaderState`                                                                                                               |
| `SessionPool`              | `PoolLifecycle`                                                                                                                |
| `HostRuntime`              | `HostLifecycle`、確定状態、放棄されたtransaction、reader数、公開世代、commit queue・leader選出、診断カウンタ、WALグループfsync |
| `RootRuntime`              | 書込み済みSeqNoの高水位（`Interlocked`のCAS）                                                                                  |
| `CommitDurability`         | グループfsyncの`SyncState`                                                                                                     |
| `ValueSet.IndexedValues`   | reader、直近ブロックのキャッシュ、破棄状態                                                                                     |
| `BloomFilter.BloomBuilder` | 追加済みハッシュ件数                                                                                                           |

可変フィールドには判別共用体を使う。
たとえば、`RowReader`は別々の`bool`を持たず、`Reading`、`Exhausted`、`Closed`の`RowReaderState`を使う。

状態遷移は副作用を1回だけ起こす関数に閉じる。
たとえば`RowReader.releaseTo`は`Reading`からの遷移だけリソースを解放し、解放済みの状態で再度呼ばれても何もしない。

### 実装パターン

ロジック層では、次の表現を優先する。

| 用途               | 表現                                      |
| ------------------ | ----------------------------------------- |
| 書き込み           | 不変チャンク列を受け取る`Writer`          |
| 読み取り位置       | 値として保持する`Cursor`、`PState`        |
| 走査・畳み込み     | `Result`を返す末尾再帰                    |
| ホットパスの成功値 | `[<Struct>] DbResult<'T>`                 |
| 平衡木の再構築     | `list`を明示スタックとして使う            |
| 行ごとの列解決     | 計画時に作る不変値、`ImmutableDictionary` |
| 遅延列挙           | `Op`、`OpStep`、`SstScan`                 |

`DbResult`は行単位や式評価などのホットパス専用とする。
公開境界では`DbResult.toResult`またはラップ関数を通して`Result`を返す。

関数名の末尾が`V`の場合は、参照型DUの`Result`ではなく、`[<Struct>] DbResult`を扱う値ベース版である。
ホットパスで参照型DUの`Ok`を行ごとに確保しない。

### 同期と可変コレクション

共有状態は短い`lock`または非同期プリミティブで保護する。

- `StateGate`: `SessionRuntime`の接続状態・Readers、`HostRuntime`のLifecycle・Readers・DdlPending・PublishGeneration（短いcritical sectionだけ）
- `WriteGate`: DDL・Close・Backup・Flushなどの保守操作とtransaction外のbatch管理
  （`SessionRuntime.WriteGate`と`HostRuntime.WriteGate`の二段。明示transaction内のSELECT / DMLとautocommit DMLの文実行はhostのgateを取らない）
- `CommitGate`: commitバッチの実行（leader）と、DDL・Close・Backup・Flushとの排他
- `ManagerGate`: `TransactionManager`を変更するBEGIN・ROLLBACK・commit leaderの検証と採番
- `gate`: `ValueSet.IndexedValues`のreaderとブロックキャッシュ
- `Monitor.Wait` / `PulseAll`: reader終了待ち、公開世代待ち、グループfsync
- `ConcurrentQueue`: `HostRuntime.Abandoned`が放棄されたtransactionの`TxnId`を、`HostRuntime.CommitQueue`がgroup commitの要求を回収する
- `HostRuntime.CommitLeader`: group commit leader選出（`Interlocked.CompareExchange`）
- `RootRuntime.SeqNoHighWater`: 書込みに成功したSeqNoの単調増加の最大値（`Interlocked`のCAS）
- `HostRuntime`の診断カウンタ（`SnapshotRetries` / `CommitCount` / `CommitConflictCount` / `CommitBatches` / `MaxCommitBatchSize` / `DdlWaitCount`）:
  `Interlocked`で更新し`Volatile.Read`で読む

ゲートの取得順は`WriteGate` → `CommitGate` → `ManagerGate` → `RootRuntime` → `StateGate`に固定する
（commit leaderは`CommitGate` → `ManagerGate` → `RootRuntime` → `StateGate`）。
fsync待ちやL0 backpressure待ちはgateの外で行う。

可変コレクションは、演算子、解析、統計、退避処理、同期台帳の作業領域に限定する。
一般的な蓄積には`list` / `array`を優先し、必要な可変コレクションだけを使う。

- `Dictionary` / `HashSet`: GROUP BY、DISTINCT、ハッシュ結合、ANALYZE
- `ResizeArray`: ハッシュ結合のバケット、退避ブロック、CLIの出力断片、`ReadTracker.ranges`
  （transaction所有の読み取り足跡で、savepointのROLLBACK TOでも減らさない）
- `ConcurrentDictionary`: 共有の実行・参照・ファイル台帳
- `ImmutableDictionary`: 計画時に確定した列マスクやJOIN計画

作業用コレクションは演算子の構築時に作り、その`Op`または局所的な処理だけで保持する。
モジュールスコープに置くと、連続実行や並行セッションで状態が共有される。

回帰テストでは、DISTINCT、GROUP BY、ハッシュ結合を繰り返し実行しても
前回の状態が残らないことを検査する。

## 3. 末尾再帰とスタック安全性を保つ

要素数や式の深さに比例する反復は、スタックフレームを積まない形で実装する。
深さの上限や深さカウンタでスタックオーバーフローを防ぐ設計にしない。
深い式、括弧、サブクエリ、IN、CASE、長いAND/ORは継続またはヒープ上のフレームで処理する。

### ビルド設定

`Directory.Build.props`の`Tailcalls=true`を維持する。
これにより、Debugビルドを含めて末尾呼び出しが`tail.`命令として生成される。

自己再帰がすべて末尾位置にある関数には`[<TailCall>]`を付ける。
属性は末尾性の検査だけを担い、コード生成の切り替えは`Tailcalls`が担う。
末尾でない再帰が1箇所でもあるとFS3569になり、`TreatWarningsAsErrors=true`によりビルドエラーになる。

構造上末尾再帰にできない箇所には属性を付けず、呼び出し直前に理由をコメントする。
主な例は、継続ラムダ内で次段を組み立てる演算子、遅延ブロック読取りを行うスキャン、
別の関数をrunnerとして渡すサブクエリ。

ローカルの頻繁な再帰は避け、モジュールレベルの`let rec`にする。
継続や走査フレームは関数値だけでなく、ヒープ上の値・リストとして保持する。

### 実装パターン

パーサーと式評価

- パーサーの状態は`PState`等の値で保持する。
- 式とSELECTはCPS（継続渡し）で実装し、継続は末尾位置で呼ぶ。
- Pratt parserの中置演算子はループで処理し、右結合が必要な右辺だけ再帰する。
- 式の書き換えは再帰でなく、`RewriteFrame`を積む反復処理にする。
- 式評価はタグ付きの`Kont`継続を使い、自己再帰だけを末尾再帰にする（`EvalCps`）。浅い式は`EvalCompile`が式ごとのクロージャに組む。
- `EvalCps.step`と`EvalCompile.evaluatorOf`はホットパスで`DbResult`を返し、`Eval`の公開入口で`Result`に変換する。

走査と演算子

- INの候補リストとCASEのWHEN節は`match`による末尾再帰で処理する。
- 行を返す遅延走査は継続を`Op.compute`内で遅延させる。
- `Op.next`は参照型DUの`Result`を返さず、`[<Struct>] OpStep`を返す。
- 左偏ヒープのマージは右スパインを明示的な`list`に移し、組み直す。
- 論理演算子木の実行は`ExecFrame` / `ExecStep`に分解して反復処理する。

品質ゲートとテストの確認方法は [`development.md`](development.md) のtail call監査を参照する。

## 4. 予約語との衝突を避ける

`key`、`base`、`begin`、`default`、`new`、`old`、`type`、`value`は
文脈によってF# の予約語または予約語候補と衝突する。
レコード、anonymous record、識別子として使わない。

衝突を避けられない名前はバッククォートで逃がさず、意味が明確な別名にする。

## 5. クロスプラットフォームのAPIを使う

特定のOSに依存する実装を避ける。
パス操作、ファイルI/O、プロセス間排他には、
`System.IO.Path`、`Environment`、`FileShare`等のクロスプラットフォームAPIを使う。

OS固有の区切り文字、シェルコマンド、レジストリ、ネイティブAPIを直接呼ばない。
Linux、Windows、macOSのCIが成功することをクロスプラットフォーム性の確認条件にする。

## 6. 型と所有権の境界を守る

不変条件の一覧と根拠は [`invariants.md`](invariants.md) を参照する。

### 異なる意味の番号を型で区別する

素の型が同じでも意味が異なる番号は型またはunits of measureで区別する。

- `ManifestNumber`と`FileNumber`
- `TxnId`と`SeqNo`

番号の型略記とunits of measureは`Types.fs`に集約する。
`ManifestNumber`は`int64<manifestNo>`、`TxnId`は`uint64<txnId>`で表す。
`FileNumber`と`SeqNo`は名前付きの型エイリアスとして表す。

直列化境界だけで素の型に変換する。
たとえば`ManifestNumber`は`int64`、`TxnId`は`uint64`に変換する。

### 行の型は`Row`で表す

行（1行分の`SqlValue`配列）は`Row`（[`LoadedRow.fs`](../src/RykDb.Core/Base/LoadedRow.fs)）で表す。
`SqlValue array`を直接書かない。

- 行を受ける・返す関数の引数と戻り値は`Row`を使う。
- 行の配列・リスト・スロットは`Row array` / `Row list` / `(キー * Row option)`と書く。
- キー・パラメータ・関数引数など、行ではない値列は`SqlValue array`のままにする。
- 結果境界で復号済みを保証する型は`LoadedRow`（`Row`の検証済みラッパー）を使う。

### 配列の所有権を明確にする

保持する側は、渡された配列を複製してから保持する。

- `Memtable.insert`は`Entry.takeOwnership`でキーと行を複製する。
- `Transaction.put` / `remove`は`setSlot`でキーと行を複製する。
- `Session.Execute(sql, parameters)` / `TryOpenReader(sql, parameters)`は、
  パラメータ配列とBlobを複製してASTに埋め込む（名前付きパラメータのMapも同様）。

保持してはいけない参照ビューは所有権を持たない。
`SstEntry`はSSTable読取り中の参照ビューとして扱う。
公開する行は`Row.copyRow`で呼び出し側と切り離す。

### 状態遷移を判別共用体で表す

状態を複数の`bool`で表さず、取りうる状態を判別共用体で列挙する。

たとえば`RowReader`は`Reading`、`Exhausted`、`Closed`のいずれかを持つ。
別々のフラグで終端後、Dispose後、エラー後を管理すると、二重解放や不正な遷移を防ぎにくい。

状態遷移を関数に閉じ込み、副作用は遷移関数から1回だけ行う。

## 7. モジュールヘッダーとファイル境界

ソースファイルの先頭には、モジュール名・責務1行・主な依存先を次の形式で揃える。

```fsharp
// ===========================================================================
// ModuleName — モジュールの責務を1行で表す。
// 依存: Foo / Bar / Baz
// ===========================================================================
```

補足説明が必要な場合は、依存先の行の後ろに続ける。
依存先は主な下位モジュールだけを書く。
1ファイル1主モジュールを原則とし、公開APIを維持するための薄いファサード以外は
責務の異なるモジュールを同居させない。

ファイル行数の目安は通常400行以下、データ・ディスパッチ・状態機械は600行以下とする。
これを超える場合は責務で分割する。
CPS・相互再帰・状態機械など、分割すると不変条件を保ちにくいグループだけは
800行以下で1ファイルに残し、ヘッダーに理由をコメントする。
