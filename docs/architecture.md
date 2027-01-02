# アーキテクチャ

RykDbは.NET 10とF# 10で実装した組込みRDBMSである。
ストレージにLSM-Tree、並行制御にMVCC、障害回復にWALとMANIFESTを使う。

実装上の背景は次の文書を参照する。

- [SQL対応範囲](sql-reference.md)
- [コーディング規約](coding-conventions.md)
- [開発ガイド](development.md)
- [不変条件](invariants.md)
- [クラッシュ整合性](crash-consistency.md)
- [既知の落とし穴と対策](gotchas.md)

## 目次

1. [全体像](#1-全体像)
2. [プロジェクト構成](#2-プロジェクト構成)
3. [SQL層](#3-sql層)
4. [型と順序保持エンコーディング](#4-型と順序保持エンコーディング)
5. [計画](#5-計画)
6. [最適化](#6-最適化)
7. [実行](#7-実行)
8. [式評価](#8-式評価)
9. [行ストア層](#9-行ストア層)
10. [トランザクション](#10-トランザクション)
11. [ストレージ層](#11-ストレージ層)
12. [データフロー](#12-データフロー)
13. [ファイルレイアウト](#13-ファイルレイアウト)
14. [インターフェース層](#14-インターフェース層)
15. [設計判断と既知の制約](#15-設計判断と既知の制約)

## 1. 全体像

RykDbは、SQLの構文解析からストレージへの永続化までを層構造で組み立てる。
依存は上位層から下位層へ流れ、下位層は上位層を参照しない。
keyspace消去も文実行層（L9）の`ExecState.clearSpaceChunksResult` / `DropCleanupRecovery`が
行ストア層（L5）の`RowStoreScan` / `RowStoreWrite`を呼ぶ経路である。

```mermaid
flowchart TB
    subgraph IF["インターフェース層"]
        CLI["RykDb.Cli\nSQL REPL"]
        SRV["RykDb.Server\nTCP"]
        LIB["F# ライブラリ利用者"]
    end

    SESS["Session / SessionPool"]
    HOST["DatabaseHost"]

    subgraph SQL["SQL層"]
        PARSER["Lexer / Parser / Ast"]
    end

    subgraph PLAN["計画・最適化"]
        BINDER["Binder / ScanPlanner / JoinStrategy / CostModel / CostRows* / JoinOrder / PlanBuilder / Plan"]
        PLANEXEC["PlanExec / Decorrelate"]
    end

    subgraph EXEC["実行"]
        OPS["Op / OpsFilter / OpsAggregate / OpsJoin* / RowAccess / RowPrimaryOverlay / RowPrimaryScan / RowPrimary / RowIndexScan / RowIndex"]
    end

    subgraph STMT["文実行"]
        ENGINE["Engine"]
    end

    subgraph EVAL["式評価"]
        EVALMOD["Eval / EvalCompile / EvalCps / EvalPrepare / EvalValue / Scalar / AggExpr"]
    end

    subgraph ROW["行ストア層"]
        RS["RowStoreTypes / RowStoreOpen / RowStoreWrite / RowStoreScan"]
        CAT["Catalog / CatalogStore / TableSchema"]
    end

    subgraph TXN["トランザクション"]
        TRANS["TransactionTypes / TransactionSavepoint / Transaction / TransactionConflict / TransactionHistory / TransactionManager / ReadTracker / KeyHistory"]
    end

    subgraph ST["ストレージ層"]
        SE["StorageEngine / Flush / Recovery"]
        MEM["Memtable"]
        SST["SSTable"]
        VS["VersionSet / MANIFEST"]
        WAL["WAL"]
        CO["Compaction"]
    end

    CLI --> SESS
    SRV --> SESS
    LIB --> SESS
    SESS --> PARSER
    SESS --> HOST
    SESS --> ENGINE
    HOST --> TRANS
    HOST --> CAT
    ENGINE --> BINDER
    BINDER --> PLANEXEC
    PLANEXEC --> OPS
    OPS --> EVALMOD
    OPS --> RS
    OPS --> TRANS
    RS --> SE
    RS --> TRANS
    SE --> MEM
    SE --> SST
    SE --> VS
    SE --> WAL
    SE --> CO
    RS -.->|"VersionCoordinator経由"| CO
```

### 設計原則

1. **不変性を基本にする**。
   `StorageEngine`、`Version`、`Memtable`、`Catalog`などのロジック層は不変値を受け取り新しい値を返す。
   可変状態は接続・ホスト・バックグラウンドワーカーの境界に閉じ込める。

2. **状態とロジックを分離する**。
   入力と状態が同じなら、計画・実行・ストレージの決定はスレッドのスケジュールに依存しない。

3. **失敗を値として扱う**。
   例外で制御せず、失敗は`Result<'T, DbError>`または内部ホットパス用の`DbResult<'T>`で返す。

4. **末尾再帰を用いる**。
   要素数に比例する反復、式の走査、パーサー、合成はスタックフレームを積まない。

5. **論理keyspaceを物理LSMツリー上で分離する**。
   テーブル・索引・カタログは論理キー空間を分け、物理キーに接頭辞を付ける。
   複数keyspaceへの書き込みは1回のWALバッチと1回のストレージバッチで原子的にコミットする。

6. **符号化バイト列の順序をSQL比較順に合わせる**。
   型タグ、整数、浮動小数点数、文字列、タプルの符号化がLSMのキー比較と範囲走査の前提になる。

7. **単一プロセスでの利用を前提にする**。
   同じDBディレクトリを同時に開けるプロセスは1つだけとする。
   プロセス間排他は`.rykdb.format`の`FileShare.None`で実装し、同一プロセス内の二重オープンも台帳で防ぐ。

### 採用している手法

| 領域                 | 手法                                                                      |
| -------------------- | ------------------------------------------------------------------------- |
| ストレージ           | LSM-Tree、leveled compaction、論理keyspace接頭辞                          |
| memtable             | 永続Treap。優先度は決定的ハッシュ                                         |
| SSTable              | ブロック、接頭辞共有、Bloom filter、Footer、部分読み                      |
| 一貫性               | CRC32C。SSTableブロック・Footer、MANIFEST・CURRENT、WALフレーム           |
| 障害回復             | 論理WAL、MANIFEST、2スロットCURRENT(A/B)                                  |
| 耐久性               | WAL追記とグループコミットfsync。複数keyspaceを1バッチで原子コミット       |
| ガベージコレクション | エントリ単位のSeqNo判定。tombstoneは既定で最下位レベルで回収              |
| 並行制御             | SELECTとtransaction内の文を並行化、書き込みを直列化、MVCC                 |
| 排他                 | DDLはRootRuntime（書き込みとBEGINだけ）、DBはFileShare.None（プロセス間） |
| compaction           | バックグラウンドworker。MANIFEST追記は排他ゲート、ファイル番号はCASで予約 |
| 符号化               | 型タグ、escape付きタプル、varint、順序保持エンコーディング                |
| ハッシュ             | FNV-1a 64bitとsplitmix64（Bloom filter・Treapの優先度）                   |
| 索引                 | 複合キーと主キーのprefix走査。索引値は空、非被覆列は主キーlookup          |
| 最適化               | Filter pushdown、Selinger DP・bushy、統計、Sort省略、top-N、LIMITヒント   |
| 実行                 | 不変`Op`によるpull型演算子。列マスクで不要列を復号しない                  |
| 結合                 | インデックス入れ子ループ、マージ、ハッシュ、入れ子ループ、セミ/アンチ     |
| ソート               | 外部マージソート。runへの退避とfan-in 32のmulti-pass k-way merge          |
| 外部処理             | JOIN・DISTINCT・GROUP BY・IN・INTERSECT / EXCEPTをSpillとValueSetへ退避   |
| 式評価               | 3値論理、計画時の準備値、コンパイル済み評価器とCPS、手書きLIKE照合        |
| 構文解析             | 手書きLexerと再帰下降Parser。式はPratt、SELECTはCPS                       |
| エラー処理           | `Result`／`DbResult`と`protect`。失敗を値として扱う                       |

### 不変性の役割

不変レコードは読み取り時のロックを不要にし、MVCCスナップショットを自然に固定する。
接続の入口は原則として`Session`と`SessionPool`とし、storeのopen/closeとcommitted stateは`DatabaseHost`が管理する。
例外として`Backup.restoreFrom`は`Session`を経由せず直接ストアを開閉する公開入口である。
可変状態は用途ごとに限定し、集約・DISTINCT・ハッシュ結合などの作業領域には演算子の構築時に作ったコレクションだけを保持する。

## 2. プロジェクト構成

`Directory.Build.props`が全プロジェクトの共通設定を定義する。
ビルド・テスト・品質ゲートは[development.md](development.md)を参照する。

### 主要モジュール（依存レイヤー別）

`src/RykDb.Core`は責務の下位から上位へ11層に分ける。
層はディレクトリと`RykDb.Core.fsproj`のコンパイル順（L0→L10）で表す。
依存は上位層から下位層へ流れ、上位層への逆依存はない（§1）。
namespaceは`RykDb.Core`のままで、ディレクトリだけで領域を表す。
各ファイルは先頭に「モジュール名 — 責務1行」「依存: ...」のヘッダーを置く（[coding-conventions.md](coding-conventions.md) §7）。

#### L0 Base（`Base/`） — 基盤

| モジュール                              | 役割                                                                           |
| --------------------------------------- | ------------------------------------------------------------------------------ |
| `Errors`                                | `DbError`（安定コード付き）、`ErrorKind`、`DbResult`、`ResultOps`（`protect`） |
| `Observability`                         | 運用観測の境界（`Meter`と構造化ログ。BCLのみ）                                 |
| `Types`                                 | 値型・番号型・3値論理・書式・名前比較・バイト順                                |
| `SqlValueCompare`                       | SQL値の型・正規化・順序比較                                                    |
| `SqlValue`                              | SQL値の型・変換・表示・行操作（比較は`SqlValueCompare`が担う）                 |
| `LoadedRow`                             | 結果境界の行（`Row`）と`Unloaded`を通さない`LoadedRow`                         |
| `StatementResult`                       | 文の実行結果（復号済み行だけを保持）                                           |
| `ScanScope`                             | クエリ単位の資源台帳                                                           |
| `Cursor`（`.fsi`） / `Writer`（`.fsi`） | 読み取りカーソル・不変チャンク書き込み                                         |
| `Reader`                                | カーソルからのプリミティブ読み取りと共通I/Oバッファ                            |
| `OrderPreserving`                       | 順序保持符号化（SQL比較順 = バイト順）                                         |
| `Hashing`                               | FNV-1a 64bit・splitmix64・CRC32C                                               |
| `KeyBuilder`                            | 複合キーの符号化・接頭辞判定                                                   |
| `ValueCodec`                            | 行ペイロードのコンパクト符号化                                                 |

#### L1 Storage（`Storage/`） — ストレージ

| モジュール                                                                                                       | 役割                                                                                                  |
| ---------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------- |
| `BlockCache` / `StorageSync`                                                                                     | ブロックキャッシュ、ファイル・ディレクトリ同期バックエンド                                            |
| `Memtable`（`.fsi`）                                                                                             | memtable（Entry・Treap・可視性探索）                                                                  |
| `Wal`                                                                                                            | 論理WAL v2（フレームCRC・torn tail）                                                                  |
| `BloomFilter`                                                                                                    | Bloom filterの構築・判定・直列化                                                                      |
| `SstEntry`（`.fsi`）                                                                                             | SSTableエントリ（値スライス・復号・比較）                                                             |
| `SstScan`（`.fsi`）                                                                                              | SSTableの遅延走査と`SstMerge`（k-way merge）                                                          |
| `SstFormat` / `SstWriter` / `SstBlock`                                                                           | SSTable形式、書き出し、ブロック復号（圧縮・検証）                                                     |
| `SstRange` / `SstLookupBlock` / `SstLookup` / `SstLookupMany` / `SstReader`                                      | 範囲走査、点検索のブロック解析、単一キー点検索、複数キー点検索、開梱・Footer/索引解析・公開ファサード |
| `VersionSet`                                                                                                     | レベル構成・`VersionEdit`                                                                             |
| `ManifestCodec` / `ManifestSnapshot` / `Manifest` / `ManifestOpen` / `ManifestGC`                                | MANIFEST符号化・CURRENT、スナップショット作成、オープン・復旧、追記・ロールバック、GC                 |
| `PublishedState`                                                                                                 | 公開状態と凍結memtable                                                                                |
| `CompactionPolicy` / `CompactionGC` / `CompactionOutput` / `Compaction` / `CompactionJobs` / `CompactionInstall` | 入力選択、GC、出力書き出し、leveled compaction、予約ジョブ実行、MANIFEST反映                          |
| `Flush` / `Recovery`                                                                                             | memtableのSSTable化、起動時の復元                                                                     |
| `EngineScan`                                                                                                     | memtableとSSTableのキー順マージ走査                                                                   |
| `StorageEngineTypes` / `StorageEngineRead` / `StorageEngineWrite` / `StorageEngine`                              | LSMツリー公開層の型・読み・書き・開閉と検証                                                           |
| `CoordinatorStorage`                                                                                             | background compactionのストレージ操作契約                                                             |

`StorageEngineOpenOptions`はmemtable上限・compaction設定・削除延期に加え、圧縮方式・ブロックキャッシュ上限・同期バックエンド・background flush・compaction worker・L0 slowdown/stopしきい値をまとめる。
`RowStoreOptions.EngineOptions`として`StorageEngine.openDatabaseWithOptions`へ渡す。

#### L2 Transaction（`Transaction/`） — トランザクション

| モジュール                | 役割                                                                            |
| ------------------------- | ------------------------------------------------------------------------------- |
| `ReadTracker`             | 読み取り足跡・競合キー・範囲境界                                                |
| `KeyHistory`              | keyspace内のキー履歴（永続Treap）                                               |
| `TransactionTypes`        | `Snapshot`・`SavepointState`・`TransactionState`（`Transaction`の実体型）       |
| `TransactionSavepoint`    | SAVEPOINTの保存・ロールバック・解放                                             |
| `Transaction`             | 接続ローカルのtransaction操作（バッファ・予約・読み取り依存・採番）             |
| `TransactionConflict`     | commit時の競合検出（write-write・範囲・読み取り依存・SERIALIZABLE）とエラー生成 |
| `TransactionHistory`      | commit履歴の更新・GC・上限超過時の破棄                                          |
| `TransactionManager`      | commit順序・採番・commit/abort                                                  |
| `TransactionRegistration` | snapshot登録の種別とリースの生存管理                                            |

#### L3 Runtime（`Runtime/`） — DBロック

| モジュール    | 役割                                       |
| ------------- | ------------------------------------------ |
| `RootRuntime` | root単位の読み書きロックとSeqNo高水位      |
| `ProcessLock` | 同一DBの二重オープンを防ぐプロセス間ロック |

#### L4 SqlSyntax（`SqlSyntax/`） — SQL構文

| モジュール                                   | 役割                                                                |
| -------------------------------------------- | ------------------------------------------------------------------- |
| `Ast` / `Expr`                               | SQL文・句・式の構文木と表示・走査                                   |
| `SubqueryKey`                                | サブクエリの出現ごとの構文キー                                      |
| `Lexer`                                      | 字句解析、予約語                                                    |
| `ParserShared`                               | パーサー共通の字句ヘルパー                                          |
| `ParserPratt`                                | 式の結合強度と中置演算子の表（Pratt）                               |
| `ParserExpr`                                 | 式（Pratt + CPS）とSELECTの構文規則                                 |
| `ParserDml` / `ParserDdlTypes` / `ParserDdl` | INSERT/UPDATE/DELETE、DDLの型・制約・REFERENCES、CREATE/DROP/ALTER  |
| `ParserTxnMeta`                              | トランザクション制御とEXPLAIN / ANALYZE / SHOW / DESCRIBEの構文規則 |
| `Parser`                                     | 文の分岐、公開API                                                   |

#### L5 Data（`Data/`） — スキーマ・カタログ・行ストア

| モジュール                                                                                                                       | 役割                                                                   |
| -------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------- |
| `Keyspace`                                                                                                                       | 物理keyspace名の生成と検証                                             |
| `CoordinatorTypes` / `CoordinatorPins` / `CoordinatorInstall` / `CoordinatorCycle` / `CoordinatorWorkers` / `VersionCoordinator` | VersionCoordinatorの型、pin/採番、install、cycle実行、worker、公開状態 |
| `RowStoreTypes` / `RowStoreOpen` / `RowStoreWrite` / `RowStoreScan`                                                              | RowStoreの型、open/close、write/commit/flush、scan/clear               |
| `TableSchema` / `Schema` / `RowKey`                                                                                              | テーブル・索引スキーマ、出力スキーマ、主キー・索引キー                 |
| `CatalogTypes` / `CatalogSchemaCodec` / `CatalogStatsCodec` / `Catalog` / `CatalogStore`                                         | カタログ型、定義・統計の符号化、モデルとスキーマ変換、永続化           |

#### L6 Eval（`Eval/`） — 式評価

| モジュール    | 役割                                                                |
| ------------- | ------------------------------------------------------------------- |
| `Scalar`      | LIKE照合、スカラー関数、型変換                                      |
| `EvalPrepare` | `Prepared`、`RowView`、列解決・LIKEコンパイル・比較可能性の静的検査 |
| `EvalValue`   | スカラー値の演算・比較・3値論理                                     |
| `EvalCps`     | CPS評価機（継続スタック上の相互再帰）                               |
| `EvalCompile` | コンパイル済み評価器（式ごとのクロージャと深さ判定）                |
| `Eval`        | 公開入口（式・WHERE・JOINの判定）                                   |
| `AggExpr`     | 集約式のスロット置換と正規化                                        |

#### L7 Exec（`Exec/`） — 実行演算子・実行状態

| モジュール                                                                                                                                                                                                                                                                                                                           | 役割                                                                                                              |
| ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ----------------------------------------------------------------------------------------------------------------- |
| `Op`（`.fsi`） / `SpillTypes` / `SpillRun` / `SpillPartition` / `SpillSpool` / `SpillGroup` / `ExtSort`                                                                                                                                                                                                                              | pull演算子、退避の共有契約、退避run入出力、パーティション、行の退避・読み戻し、外部グルーピング、外部マージソート |
| `ValueSetStorage` / `ValueSet`                                                                                                                                                                                                                                                                                                       | IN値集合のストレージ（配列・ブロック索引・Bloom）と構築                                                           |
| `RowAccess` / `RowPrimaryOverlay` / `RowPrimaryScan` / `RowPrimary` / `RowIndexScan` / `RowIndex`                                                                                                                                                                                                                                    | 行の読み取り（索引アクセス・主キーoverlay・主キー走査・主キー・索引スキャン状態機械・索引）                       |
| `JoinKeyCodec`                                                                                                                                                                                                                                                                                                                       | 結合キーの符号化・NULL判定・残差述語                                                                              |
| `OpsJoinMergeSpool` / `OpsJoinMerge` / `OpsJoinHashTypes` / `OpsJoinProbe` / `OpsJoinHashSpill` / `OpsJoinHashFallback` / `OpsJoinHash` / `OpsJoinNested` / `OpsJoinSemiTypes` / `OpsJoinSemiNullAware` / `OpsJoinSemiAnti` / `OpsJoinMarkBlock` / `OpsJoinMarkTypes` / `OpsJoinMarkNested` / `OpsJoinMarkHash` / `OpsJoinMarkKeyed` | 各結合演算子                                                                                                      |
| `OpsFilter` / `OpsProject` / `OpsSort` / `OpsDistinct` / `OpsSetOp`                                                                                                                                                                                                                                                                  | 葉演算子・ソート・DISTINCT・集合演算                                                                              |
| `AggregateState` / `AggregateDistinct` / `AggregateBucket` / `OpsAggregateSpill` / `OpsAggregate`                                                                                                                                                                                                                                    | 集約アキュムレータ、DISTINCT退避、グループバケット、グループ退避、GROUP BY / HAVINGの実行                         |
| `ExecContext` / `ExecAccess` / `ExecFetch`                                                                                                                                                                                                                                                                                           | 実行時の文脈（Catalog・Store・Transaction・統計・予算・scope）、主キー・索引アクセス、被覆フェッチ                |

#### L8 Plan（`Plan/`） — 論理計画・計画構築・物理計画・実行

| モジュール                                                                                                                                                                                                     | 役割                                                                                                                                               |
| -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------------------------- |
| `Binder` / `Alias` / `Predicate`                                                                                                                                                                               | 列参照の修飾、別名解決、述語の平坦化                                                                                                               |
| `Logical`                                                                                                                                                                                                      | 論理代数のノードと計画情報                                                                                                                         |
| `CostModel` / `CostPredicate` / `CostJoin` / `CostSelectivity` / `CostRowsScan` / `CostRowsContext` / `CostRows`                                                                                               | 見積りの共有部品、述語・結合・WHERE選択性、走査行数見積り、統計取得文脈、論理木の行数見積り                                                        |
| `ScanBounds` / `ScanMethodCandidates` / `ScanMethodStats` / `ScanMethodImplication` / `ScanMethod` / `ScanPlanner`                                                                                             | 走査境界・索引キー、走査候補生成、候補行数見積り、走査による述語含意、走査方法の選択、テーブル束縛                                                 |
| `JoinStrategyKeys` / `JoinStrategyLookup` / `JoinStrategyMerge` / `JoinStrategyInl` / `JoinStrategy` / `JoinOrderTypes` / `JoinOrderCost` / `JoinOrder` / `JoinOrderBushy`                                     | 結合キー抽出、Lookup選択、マージキー整列、右走査・INL、結合アルゴリズム選択、結合順データ型、遷移コスト・行数見積り、DP・貪欲法・入口、bushy結合順 |
| `JoinBuildSort` / `JoinBuildOrdered` / `JoinItem` / `JoinBuild` / `JoinBuildTypes` / `JoinBuildStep` / `JoinBuildOrder` / `JoinBuildBushy` / `JoinBuildPlan`                                                   | 結合計画の材料、順序走査・ON昇格・区間計画・bushy・統合                                                                                            |
| `PlanBuilderPredicates` / `PlanBuilderAggregate` / `PlanBuilderEndpoint` / `PlanBuilderOrder` / `PlanBuilderSelect` / `PlanBuilder`                                                                            | 述語・集約・端点走査・並び・SELECT句の構築と入口                                                                                                   |
| `OutputSchema` / `ScanNeeds` / `JoinPlan`                                                                                                                                                                      | 出力スキーマ、列マスクの後方伝播、結合実行計画                                                                                                     |
| `DecorrelateTypes` / `DecorrelateSemi` / `DecorrelateScalar` / `DecorrelateMark` / `Decorrelate`                                                                                                               | 相関サブクエリのメタデータと結合への書き換え                                                                                                       |
| `PlanExecScan` / `PlanExecJoinCorrelated` / `PlanExecJoinBasic` / `PlanExecJoinIndexed` / `PlanExecJoinSemiMark` / `PlanExecJoinFrames` / `PlanExecMetrics` / `PlanExecOrder` / `PlanExecPrepare` / `PlanExec` | 走査・結合のOp組み立て、相関向け行写像、通常結合、索引引き、セミ/マーク結合、実行フレーム、実測計測、走査順解析、実行前準備、実行状態機械          |
| `PlanScope` / `PlanCorrelated` / `PlanSetOp` / `PlanSubquery` / `PlanSources` / `PlanCps` / `PlanResolve` / `Plan`                                                                                             | 外側スコープ、相関実行、集合演算、サブクエリ、FROM/JOIN解決、CPS走査、計画解決、計画入口                                                           |
| `PlanExplainNodeTypes` / `PlanExplainNodeText` / `PlanExplainNodeJoin` / `PlanExplainNode` / `PlanExplain`                                                                                                     | EXPLAINの作業項目、一般表記、結合表記、振り分け、コスト・実測値の付加                                                                              |

#### L9 Statement（`Statement/`） — 文実行・統計・DML・DDL・エンジン

| モジュール                                                                                                               | 役割                                                                                                           |
| ------------------------------------------------------------------------------------------------------------------------ | -------------------------------------------------------------------------------------------------------------- |
| `TxnState` / `ExecState`                                                                                                 | 確定状態・接続ローカルtransaction、実行結果・上限・実行状態                                                    |
| `ForeignKeyShared` / `ForeignKeyDef` / `ForeignKeyCheckChild` / `ForeignKeyCheckScan` / `ForeignKeyCheckParent`          | 外部キーの共有型・列ヘルパー、定義検証、子行検査、スキャン補助、親削除検査、公開ファサード                     |
| `DmlWriteGuards` / `InsertValues` / `InsertUnique` / `InsertConflictTarget` / `InsertConflictResolve` / `InsertConflict` | DML共通検査、INSERT準備、UNIQUE検査、ON CONFLICT対象の照合・検証、衝突行の検索と動作適用、INSERT実行と公開入口 |
| `DmlUpdateRows` / `DmlUpdateUnique` / `DmlUpdate` / `DmlDelete` / `DmlCandidateScan`                                     | UPDATEの行評価・収集、UPDATEのUNIQUE検査、UPDATEの準備・適用・公開入口、DELETE、候補行選択                     |
| `StatsMath` / `StatsSampling` / `StatsCollector` / `StatsApply` / `AnalyzeResult`                                        | 統計計算、ANALYZE標本、収集・集計、カタログ適用、表示行                                                        |
| `DropCleanup` / `DdlDefault` / `DdlStorageName` / `DdlTable` / `DdlIndex`                                                | DROP後始末、既定値、物理名、TABLE/INDEXのDDL                                                                   |
| `DdlAlterShared` / `DdlAlterConstraint` / `DdlAlterColumn` / `DdlAlterRename` / `DdlAlter`                               | ALTER TABLEの行書き換え・commitと共通検査、列制約、列の追加・削除、RENAME、振り分け                            |
| `EngineMeta` / `EngineSelect` / `EnginePlanCache` / `EngineDml` / `EngineExplain` / `Engine`                             | メタデータ、SELECT実行と計画、計画キャッシュ、DML、EXPLAIN、文実行の入口                                       |

#### L10 Host（`Host/`） — 接続・ホスト

| モジュール                                                                                                         | 役割                                                                                                                                                  |
| ------------------------------------------------------------------------------------------------------------------ | ----------------------------------------------------------------------------------------------------------------------------------------------------- |
| `CommitDurability` / `Backup`                                                                                      | グループfsync、オンラインバックアップ                                                                                                                 |
| `HostTypes`                                                                                                        | ライフサイクル・commit結果・commit要求・診断型                                                                                                        |
| `HostRuntime`                                                                                                      | ゲート・ライフサイクル・queue・カウンタ・WALグループfsyncの共有状態と低層操作                                                                         |
| `HostSnapshot`                                                                                                     | 読み取りsnapshot・Version pin・lease・再試行                                                                                                          |
| `HostCommitBatch`                                                                                                  | group commitのbatch計画・書込み・結果確定                                                                                                             |
| `HostCommit`                                                                                                       | BEGIN / COMMIT / ROLLBACKとgroup commitのキュー・leader                                                                                               |
| `HostDdl`                                                                                                          | DDLの待機バリア・実行とANALYZEの二相実行                                                                                                              |
| `HostMaintenance`                                                                                                  | flush・backup・closeとWAL同期・transaction中断・回復                                                                                                  |
| `DatabaseHost`                                                                                                     | クラス殻と公開メンバの委譲、開くための静的関数                                                                                                        |
| `SessionOptions` / `SessionConfig` / `RowReader`                                                                   | 接続設定、設定ファイル・環境変数の読み込み、結果リーダー（公開型）                                                                                    |
| `SessionTypes` / `SessionHelpers` / `SessionExecExclusive` / `SessionExecRead` / `SessionExec` / `SessionServices` | 接続の実行状態、接続状態の読み書き・予算・パラメータ検証・解析キャッシュ、排他経路、読み取り経路、実行入口とトランザクション操作、診断・flush・verify |
| `Session`（`.fsi`） / `SessionPool`                                                                                | 公開エントリポイント（クラス殻と委譲）、接続プール                                                                                                    |

`DatabaseHost`の可変状態は`HostRuntime`、`Session`の接続ローカル状態は`SessionRuntime`に集約する。
ゲートの取得順は経路ごとに決まる。DDLは`DdlGate`を最外に取り、その内側で
`WriteGate` → `CommitGate` → `ManagerGate` → `RootRuntime` → `StateGate`の順に取る。
BEGINは`ManagerGate` → `RootRuntime`、commit leaderは`CommitGate` → `ManagerGate`の順に取る（§10.7）。

### F#コンパイル順

F#はファイルをプロジェクトの列挙順に評価する。
依存が下位から上位へ進むよう、`.fsproj`の`Compile`項目でコンパイル順を明示する。
`.fsi`は対応する`.fs`と同じ層に置く。

## 3. SQL層

SQL処理は次のパイプラインで進む。

```text
Ast -> Expr -> Lexer -> ParserExpr -> ParserDml / ParserDdl / ParserTxnMeta -> Parser -> PlanBuilder（Binder / ScanPlanner / JoinOrder を内包）
    -> Decorrelate -> Plan -> PlanExec
```

### 3.1 Lexer

`LexState`は`{ Index; Line; Column }`の不変レコードで、前進操作は新しい状態を返す。
スキャン中の可変インデックスは持たない。
`Position`と`TokenItem`はどちらも`[<Struct>]`レコードである（いずれもDUではない）。

予約語は`KeywordSpellings`に限定し、`FrozenDictionary<string, string>`で引く。
比較は大文字小文字を区別しない。
ASCII識別子は直接引き、非ASCII識別子は互換経路で大文字化して引く。

型名は予約語にしない。
Lexerは型名を識別子として返し、パーサーの型テーブルが解釈する。
このため列名や別名に`INTEGER`などを使える。

識別子・数値・文字列・引用識別子・バイナリリテラルは終端までスキャンしてから切り出す。
文字列は二重区切り`''`、引用識別子は`""`を畳む。
コメントは行コメント`--`と入れ子可能なブロックコメント`/* ... */`に対応する。

スキャンの再帰はモジュールレベルの`let rec`と`[<TailCall>]`で実装し、
トークンごとにローカルクロージャを作らない。

### 3.2 Parser

構文規則は責務ごとに分ける。

| モジュール      | 担当                                                              |
| --------------- | ----------------------------------------------------------------- |
| `ParserExpr`    | 式（Pratt）とSELECT                                               |
| `ParserDml`     | `INSERT` / `UPDATE` / `DELETE`                                    |
| `ParserDdl`     | `CREATE` / `DROP` / `ALTER`（列定義・制約を含む）                 |
| `ParserTxnMeta` | トランザクション制御と`EXPLAIN` / `ANALYZE` / `SHOW` / `DESCRIBE` |
| `Parser`        | 文の分岐、公開API                                                 |

式とSELECTは継続渡しの再帰下降パーサーで読む。
文やDML・DDL・TxnMetaは値を返す関数で実装する。

式の優先順位はPratt方式（precedence climbing）で処理する。
結合強度と中置演算子の表は`ParserPratt`に置き、`ParserExpr`から参照する。
継続は`Expr * PState -> Result<'r, DbError>`として渡し、必ず末尾位置で呼ぶ。
継続をヒープ上の値として保持するため、式やサブクエリの深さにスタックを依存させない。
深さ上限は設けない。

- 中置演算子は左結合でループ処理する。
- 比較、`IS`、`IN`、`BETWEEN`、`LIKE`は非結合として扱う。
- 前置演算子は`NOT`と単項`+`/`-`。
- サブクエリと式の相互再帰は継続を末尾で呼ぶ。
- `?`は字句解析時に出現順の`Token.Param`になる。
  `parseStatementsWith`は引数の値を`PState.Parameters`へ入れ、`ParserExpr`が`Token.Param`を`Expr.Value`へ変換する。
  実行はリテラル（`Expr.Literal`）ではなく値（`Expr.Value`）の経路を通る。
- `Session`は解析結果（AST）を最大512件キャッシュする（パラメータなし・位置パラメータ・名前付きパラメータの各形式）。
  計画は読み取り経路の単純なSELECTだけ別途キャッシュし（最大512件）、
  それ以外は毎回現在のカタログ・統計から組み立てる。
- `*`と`t.*`は別名を取らない。
  修飾子には列名または`*`だけが許可される。

トークン分類には、予約語判定用の通常関数とゼロ割当のアクティブパターンを使う。
リテラルと識別子の分解には`LiteralExpr`と`NameToken`を使う。

### 3.3 AST

式は`Expr`、文は`Statement`の判別共用体で表す。
式は束縛前の修飾子を保持し、`Binder.qualify`で解決する。

列参照の収集と集約判定は明示スタックで走査する。
`Expr.rewrite`は葉の書き換えと内部ノードの再構築を分離し、
深い式でもスタックを増やさない。
子ノードの列挙と再構築は`Expr.mapChildrenState`に集約する。

サブクエリは次の形で表す。

- `Expr.Subquery`
- `Expr.Exists`
- `Expr.InSubquery`
- `Expr.CorrelatedSubquery`

子ノードの列挙は構文上のスコープに従い、
外側の束縛や集約がサブクエリ内部へ混入しないようにする。
計画時に`Plan`がサブクエリを定数・値集合・相関実行へ置き換える。

読み取り経路（`Session.Execute`の各形式）と明示transaction内の単純なSELECTは、
`Session`が計画を最大512件キャッシュする
（`Engine.executeReadStatementWithPlanCache` / `DatabaseHost.ExecuteLocalWithPlanCache`）。
パラメータ付き`Execute`も`cacheableSelect`を満たせば対象になる。

- 対象はサブクエリ・派生テーブル・集合演算を含まないSELECTだけ。
  サブクエリは計画時に結果（`Expr.InSet`等）を抱えるため対象外。
- キーは解析キャッシュが返す`Statement`の参照。
  実行ごとに現在のsnapshot / Txn / Scope / 予算を差し替え、
  計画時に固定した`Schemas` / `ScanNeeds` / `JoinPlans` / `CorrelatedPlans` / `JoinOrder` / `Decorrelate`を再利用する。
- カタログ参照が変わると無効（DDL・統計更新・書き込みのcommitで入れ替わる）。
  上限を超えたら最も古い1件を追い出す（LRU）。解析キャッシュも同じ方式である。
- transaction内はBEGIN時のカタログ参照（`Txn.CatalogAtBegin`）が安定しているため、
  同じtransactionの反復SELECTで再利用される。
  BEGINは現在のカタログ参照をそのまま使うため、カタログ参照が変わっていなければtransactionを跨いでも再利用される。
- `ExecuteStatement`（テスト・ベンチ）と`RowReader`（ストリーミング）は対象外。

## 4. 型と順序保持エンコーディング

### 4.1型

型は次の10種類である。

- `NULL`
- `BOOLEAN`
- `INTEGER`
- `REAL`
- `DECIMAL`
- `TEXT`
- `BLOB`
- `DATE`
- `TIMESTAMP`
- `UUID`

実行時の値は`SqlValue`で表す。
`NULL`は型を持たず、式評価では`TruthValue.Unknown`に対応する。

### 4.2順序保持符号化

LSMはキーをバイト列として比較するため、
符号化後の順序をSQLの比較順と一致させる必要がある。

型タグはSQLの照合順に単調になるよう割り当てる。

| 型          |   タグ |
| ----------- | -----: |
| `NULL`      | `0x00` |
| `BOOLEAN`   | `0x10` |
| `INTEGER`   | `0x20` |
| `REAL`      | `0x21` |
| `DECIMAL`   | `0x22` |
| `DATE`      | `0x30` |
| `TIMESTAMP` | `0x40` |
| `TEXT`      | `0x50` |
| `BLOB`      | `0x60` |
| `UUID`      | `0x70` |

各型のペイロードは次の方法で符号化する。

| 型          | 符号化                                              |
| ----------- | --------------------------------------------------- |
| `BOOLEAN`   | 1バイト                                             |
| `INTEGER`   | 8バイトBE。`v + 2^63`を符号なし順序へ写像           |
| `REAL`      | 8バイトBE。負数は全ビット反転、正数は符号ビット反転 |
| `DECIMAL`   | 符号、指数、桁列を順序写像                          |
| `DATE`      | `DayNumber`を整数と同じ写像で符号化                 |
| `TIMESTAMP` | UTC ticksを整数と同じ写像で符号化                   |
| `TEXT`      | UTF-8バイト列を`0x00`を含む形でescape               |
| `BLOB`      | 生バイト列をescape                                  |
| `UUID`      | RFC 4122の16バイトBE                                |

`TEXT`と`BLOB`は埋め込みの`0x00`を`0x00 0xFF`へ変換し、末尾にも`0x00`を置く。
この終端方式で前方一致とテキスト比較を正しく表現できる。

複合キーは型ごとの値をタプルとして連結する。
たとえば`("a","bc") < ("ab","c")`はバイト列上でも成り立つ。

`TEXT`の比較はUTF-8の符号化順（Unicodeコードポイント順）に合わせる。
.NETの`StringComparer.Ordinal`はUTF-16コード単位順で
補助文字の扱いが逆転するので比較キーに使わない。

書き込みには不変の`Writer`、読み込みには値として保持する`Cursor`を使う。
ハッシュはFNV-1a 64bitとsplitmix64である。

## 5. 計画

### 5.1計画の流れとサブクエリ

```mermaid
flowchart LR
    AST["AST"] --> BIND["Binder: 名前束縛"]
    BIND --> LOGICAL["PlanBuilder: 論理代数"]
    LOGICAL --> ORDER["JoinOrder: INNER区間の結合順"]
    ORDER --> PHYSICAL["ScanPlanner / JoinStrategy / PlanExec: 走査と結合"]
    PHYSICAL --> OP["Op"]
```

計画は次の段階で進む。
束縛・修飾・走査選択・結合順はすべて`PlanBuilder.buildLogicalWith`の内部手順である。

1. `buildLogicalWith`がFROM/JOINのテーブルを束縛し（`bindTables`）、
   `Binder.qualify`で列参照を解決し、WHEREを`Predicate.splitConjuncts`でANDごとに分解する。
2. `ScanMethod.chooseScanMethod`が主キー・索引・範囲走査を選択する（結合順より先）。
3. `buildLogicalWith`が論理代数を組み立て、INNER区間は`JoinOrder`が並べ替える。
4. `Decorrelate.rewrite`が相関サブクエリを結合へ書き換える（`PlanSources.buildPlanFromResolved`）。
5. `PlanExec.exec`が論理代数を`Op`へ変換する。

#### サブクエリ

式中のサブクエリは原則として論理計画の前に解決し、
同じ`ExecContext`・snapshot・transactionを使う。

- `(SELECT ...)`は1列だけを受け付ける。
  0行は`NULL`、1行は定数、複数行はエラーになる。
- `IN (SELECT ...)`は結果を`ValueSet`へ格納し、`Expr.InSet`として評価する。
- `EXISTS (SELECT ...)`は`Op.next`を1回だけ呼ぶ。
- 相関サブクエリは外側の行ごとに内側の計画を再実行する。
  外側スコープの列は実行時に定数へ置換する。

相関サブクエリを含む述語はWHEREの下位へ押し下げない。
GROUP BYまたは集約関数を使うクエリのSELECT・ORDER BY・GROUP BY・HAVINGは相関サブクエリを受け付けない。
LIMIT・OFFSETの相関はすべてのクエリで拒否される（`evalCount`）。
派生テーブルは外側スコープなしで計画されるため、この検査の対象ではない。
LATERALは構文エラーである。

ヘッダーはサブクエリを解決する前の式から作る。
解決後は列名を示す式が定数になるためである。
DMLの式も`Plan.resolveDmlExprWith`で同じ方法を使う。

### 5.2派生テーブルと集合演算

FROM/JOINのサブクエリは派生テーブルとして計画し、
各枝は独立した入力スキーマと`ExecContext`で実行する。
派生テーブルは参照名（別名があれば別名）で引き当て、実表名とは独立させる。
実表名で引くと、実表に別名を付けても同じ名前の派生の計画を使う。

集合演算は枝ごとにSELECTを計画し、`Logical.SetOp`（演算の種類 + 枝の`PlannedQuery`）でまとめる。
列数は全枝で一致させ、出力スキーマ・列名・値の型は先頭枝を基準にする。
`INTERSECT`は`UNION` / `EXCEPT`より強く結合し、同じ優先順位の演算は左から順に適用する。
`Plan`は平坦な枝の列を項（連続する`INTERSECT`）にまとめ、項を左から`Logical.SetOp`へ畳み込む。
同じ種類の演算は1ノードにまとめて木を浅くする。

実行は`UNION ALL`が枝の連結、`UNION`が連結後の重複除去（`OpsDistinct`）である。
`INTERSECT` / `EXCEPT`は`OpsSetOp`が両入力を符号化キーで整列し、
重複を落としてから1行ずつ突き合わせる（`ExtSort`が上限超過を退避する）。
行の等値はDISTINCTと同じ`SqlValueCompare.keyNormalize`の符号化キーで判定する。

### 5.3論理代数

論理代数の組み立て順序は次のとおりである。

1. FROM、または省略時の1行0列の`Logical.Values`
2. JOIN
3. WHERE
4. GROUP BY / 集約
5. HAVING
6. ORDER BY
7. 射影
8. DISTINCT
9. LIMIT / OFFSET（1つの`Logical.Limit(offset, limit, tree)`ノード。実行時は`skip`の後に`take`）

FROMを省略しても式評価の基準になる1行を用意する。
JOINを使う場合はFROMが必要である。

集約はSELECT項目・ORDER BY・HAVINGから検出する。
GROUP BYまたは集約呼び出しがあれば`Aggregate`を作り、
HAVINGがあればその上に`Having`を置く。
ORDER BYは列参照・式・1始まりの序数を受け付ける。
列参照は実際の修飾子で解決し、存在しない修飾付きの列を裸の名前に落とさない。
集約を評価できない位置（`WHERE`・`JOIN ... ON`・`GROUP BY`・`UPDATE`の`SET`）に`AggCall`があれば、
`EvalPrepare.prepare`が行を評価する前に`NameError`にする。

単一テーブルで集約・DISTINCT・JOINがなく、
走査が自然順（主キー順、または索引順）を返し、
ORDER BYの先頭がその列順を昇順で含む場合は`Sort`を省略する。
降順走査でORDER BYの先頭がその列順の降順に一致する場合や、固定された等値prefixを落とした残りが一致する場合も省略する。
主キー/索引の先頭列だけでも、その列で走査順が決まるため省略できる。
LIMITがある場合は、ORDER BYを満たす主キー/索引の全走査を選び、先頭から必要な行だけを読む。
WHEREの等値・範囲は走査の下限・上限として引き継ぎ、昇順は下限から、降順は上限から読む
（`ScanPlanner.chooseOrderedScan` / `chooseOrderedScanDesc`。範囲外の先頭行を読み飛ばさない）。
別の索引で絞った既存の索引/範囲走査があるときも、ORDER BYの索引順で読む方が
LIMIT件に届くまでに読む行数が少ないと見積れるなら、索引順の走査へ差し替える
（`JoinBuildOrdered`の`alternateOrderedScanOf` / `alternateOrderedScanDescOf`）。
走査が吸収した等値はFilterへ戻して再評価し、
期待行数（`min(表行数, (LIMIT+OFFSET) ÷ 選択性)`）が元の走査の推定出力より小さいときだけ選ぶ。
この判断はLIMITがあるときだけ行い、LIMIT/OFFSETが整数リテラルでない場合は差し替えを行わない
（`pageSizeOf`はLIMITが無ければNone）。
LIMITが無い場合も、参照列（SELECT・WHERE・GROUP BY・HAVING・ORDER BY）が索引列 + 主キーで被覆され、
WHEREが全体の1/4未満には絞らないときに限り、SeqScanを索引順の走査へ差し替えてSortを省く
（`JoinBuildOrdered.allowsOrderedScanWithoutLimit`）。
未束縛の`Expr.Name`はテーブルの列名へ解決してから判定する。
GROUP BY / DISTINCT の索引順ストリーミングも同じ条件でLIMITなしに広げる。

LIMITとOFFSETは0以上の定数式で、整数として評価される。
負数や`REAL` / `DECIMAL`はエラーになる。
OFFSETを先に、LIMITを後に適用する。

### 5.4走査方法

走査方法はWHEREの等価・範囲述語から決める。
統計がある場合は候補を推定行数の小さい順に選び（同点は優先順位ランク）、固定の優先順位リストではない。
統計がない場合は次の順序で選ぶ。

1. 主キー全列が型一致の等値条件を満たす場合は`PkLookup`。
2. 複合主キーの等値前置の次の列が`IN`リストなら`PkPrefixInLookup`、範囲なら`PkPrefixRangeScan`。
   範囲は両端を包含で読み、`<` / `>` の厳密さは上の`Filter`が担う。
3. 複合主キーの先頭から連続する列が型一致の等値条件を満たす場合は`PkPrefixScan`。
4. 単一主キー列の`IN`リスト（または同じ列の等値`OR`）は`PkInLookup`、
   索引の先頭列の`IN`リストは`IndexInLookup`。
5. 単一列の主キーに範囲（下限のみ・上限のみ・両方）がある場合は`RangeScan`。
6. 単一列索引または複合索引の先頭連続列が型一致の等値条件を満たす場合は`IndexLookup`、
   先頭列または等値前置の次の列に範囲がある場合は`IndexRangeScan`。
7. それ以外は`SeqScan`。
   必要な列が「索引列 + 主キー」に収まる場合でも、索引の全走査へは置き換えない
   （列マスク付きの`SeqScan`のほうが速い。行本体の復号を省くのは索引で絞った走査だけ）。

`ORDER BY`降順 + `LIMIT`で主キー/索引の先頭が一致する場合は、
`ScanPlanner.chooseOrderedScanDesc` / `JoinBuildOrdered` / `PlanBuilderEndpoint`が
`RangeScanDesc` / `IndexRangeScanDesc`を選ぶ（上記の`chooseScanMethod`の優先順には含まない）。
WHEREの上限・下限があればその範囲内だけを末尾から読み、下限を下回ったら止める
（`RangeScanDesc(*..100)` / `RangeScanDesc(90..*)` / `RangeScanDesc(20..30)`）。
非UNIQUE索引の順序には主キー列をtie-breakerとして含める。
transaction中の書き込みは、未確定の行をキー降順にマージして返す。

定数側には、列参照を含まない定数式（`1 + 1` や `CAST(1 AS INTEGER)` など）も使える。
`ANALYZE`の統計があるテーブルでは、候補の索引ごとに推定行数を比べ、
索引で十分に絞れない場合は`SeqScan`を選ぶ
（既定では索引の推定行数が表の1/4以上で全走査。推定1行以下は例外で、主キーlookupはこの検査を迂回する）。
索引が複数ある場合はMCV（単一列）・索引prefix NDVの小さい候補を優先する。
上限だけの範囲は、その列より前の索引prefixから上限までを走査する。

`LIKE`は最初のワイルドカードの手前までを`[prefix, prefix+1)`の範囲走査へ変換する
（`LIKE 'ab_c%'`なら`ab..ac`。`ESCAPE`付きと先頭ワイルドカードは対象外）。
それ以外のLIKEは`SeqScan`とFilterで評価する。

索引の等値走査は符号化`prefix`に対して`[prefix, prefix ++ 0xFF)`を使う。
`TEXT`/`BLOB`はNULを`0x00 0xFF`へエスケープするため、
生の接頭辞一致だけでは`v`の検索が`v + NUL + 続き`の行まで含む。
索引キーの`prefix`の後ろには主キーの型タグ（`0xFF`未満）が続くので、
`0xFF`が次に来るキーを除外すれば等値になる。

主キー・索引は宣言型とリテラル型が一致する場合だけ使う。
静的に比較できない型の組み合わせは`Binder.qualify`の時点で`TypeError`になる。
比較可能な型違い（`INTEGER`/`DECIMAL`、`DATE`/`TIMESTAMP`など）は`SeqScan`へ落とし、通常の式評価で判定する。

非被覆索引のヒット行は主キーlookupで値を取得する。
`Logical.Filter`のconjunctのうち索引列と主キーだけを参照するものは
`PlanExecScan.execIndexScan`がfetchの前に適用し、捨てられる行のlookupを避ける
（降順索引走査`IndexRangeScanDesc`にはこの事前絞り込みを適用しない）。
DMLの候補走査（`DmlCandidateScan.indexCandidateScan`）も同じ規則を使う。

`PkInLookup`は1回のバッチlookup（1リース）で解決する。
`PkPrefixInLookup` / `IndexInLookup`は`IN`リストの各キーごとに独立した等値引きの`Op`を作り、`Op.append`で連結する。
連結は右結合にして、消費時の`next`の入れ子を浅く保つ。

#### 索引順の集約とMINの端点

`GROUP BY`の列が`ORDER BY`の先頭（昇順）と一致するときは、
`PlanBuilderOrder.orderedScanFor`が`GROUP BY`列を先頭とする主キー/索引の全走査へ差し替え、`Sort`を省略する。
`LIMIT`が無くても`allowsOrderedScanWithoutLimit`を満たせば差し替える。
実行側は`PlanExecOrder.groupOrderCovers`で子の走査順がグループキー順と判定したら
`OpsAggregate.aggregateOrdered`（隣接キーの比較だけでストリーミング集約）を選ぶ。
同一キーの行は`Op.compute` / `Op.next`の継続で畳み込み、再帰でスタックを伸ばさない。
`DISTINCT`も子の走査順が全列順なら`OpsDistinct.distinctOrdered`を使う。
`DISTINCT`の射影が単純な列参照なら、`LIMIT`があるか`ORDER BY`がその列順に一致するときに
索引順の全走査へ差し替え、ストリーミング重複除去で`Sort`を省く（`distinctOrderedTreeOf`）。
`LIMIT`も`ORDER BY`も無い場合でも、被覆条件と選択性（WHEREが全体の1/4未満に絞らない）を満たせば差し替える。

`SELECT MIN(列) FROM t`が単一集約でグループが無いときは、
その列を先頭とする主キー/索引の端点を`IS NOT NULL`＋`LIMIT 1`で読む（`minEndpointTreeOf`）。
対象型は`INTEGER` / `DECIMAL` / `TEXT` / `DATE` / `TIMESTAMP`に限る（`REAL`・`BOOLEAN`・`BLOB`・`UUID`は除く）。
`MAX`は同じ列の`RangeScanDesc` / `IndexRangeScanDesc`（下限なし）先頭1行で求める（`maxEndpointTreeOf`）。
既に索引の範囲走査が選ばれている場合も、MINは昇順走査を先頭1行で打ち切り、
MAXは既存の境界を引き継いで降順走査へ変換して先頭1行で打ち切る。
MIN/MAXだけを同時に集約するときは、列（と方向）ごとの端点走査を`UnionAll`で1行ずつまとめ、
その上で集約する（`endpointUnionTreeOf`）。
端点行は他の行より列の値が外側にあるため和集合の上でもMIN/MAXは変わらない。
単一集約の端点走査は境界なしで読み、WHEREは呼び出し側の`Filter`で再評価する。
WHEREの範囲を走査境界として引き継ぐのは和集合の経路だけである。
`COUNT(*)`など他の集約が混ざる場合は対象外。

### 5.5結合アルゴリズム

`JoinStrategy`はON句と昇格したWHERE述語から等値キーを取り出す。

| 優先度 | アルゴリズム             | 条件                                                           |
| -----: | ------------------------ | -------------------------------------------------------------- |
|      1 | インデックス入れ子ループ | 左の見積りが32行以下で、右を主キーまたは索引の左端一致で引ける |
|      2 | マージ結合               | 左右の走査順が結合キー順になり、連言の位置の対応も一致する     |
|      3 | ハッシュ結合             | 等値キーがあるが、マージ結合条件を満たさない                   |
|      4 | 入れ子ループ             | 等値キーがない                                                 |

型が一致する列どうしの等値を優先して結合キーにし、NULLキーは一致させない。
等値以外のON述語は結合時のresidualとして評価する。
型が一致する列キーが無い場合に限り、片側または両側がその側の列だけを参照する式で、
型が静的に決まる（列・リテラル・CAST・数値演算）比較可能な等値や型違いの等値をハッシュ結合のキーにする
（`JoinKeyCodec.exprSideTypeOf` / `joinKeyPairsHashNormalized`）。
式キーは正規化符号化で候補を絞り、元のON全体をresidualとして再評価する
（丸めによる誤一致を除く）。
式キーはハッシュ結合専用で、INL / マージ結合には使わない。

セミ結合 / アンチ結合（`Logical.SemiJoin` / `Logical.AntiJoin`）は
decorrelationが作る。出力は左のみなので結合順の並べ替え対象にはしない。
実行は比較可能な等値キーがあればハッシュ結合（右をbuild）、なければ入れ子ループ。
キーが混在する場合はハッシュ結合、そうでなければ入れ子ループであり、サイズによらず入れ子ループになる形もある。
マージ結合は選ばずハッシュ結合で代替する。
右が作業メモリを超えたときは左を64行ずつのブロックに溜め、
ブロックごとに右を1回流す（段数は左行数/64）。
NULLキーは一致しないので、アンチ結合でも左のNULLキー行はそのまま残る。
NULL-aware NOT INのアンチ結合は、相関が非等値でもNULL-aware部分の等値が式キーにできるとき、
左右のキーを正規化してバケット化し、NULLキー行を別に持って候補だけを残差で評価する
（`OpsJoinSemiNullAware`の専用経路。右が退避した場合はブロック単位の入れ子ループへ落とす）。

キーの等値は`SqlValueCompare.keyNormalize`（`DISTINCT` / `ValueSet`と同じ）で判定するので、
`INTEGER`と`DECIMAL`のように型が違っても同じ値なら一致する
（無相関の`IN`と同じ等値。キーは左右で同じ符号化を使う）。

外側の推定行数が32行以下で、右（派生テーブル）の内側を相関キーの索引で引けるときは、
インデックス入れ子ループにする（一致が1行見つかった時点で残りを読まない）。
外側がそれを超えるときは右をbuildするハッシュ結合のまま。
1行ずつのlookupは固定費が大きく、実測では外側1,000行×内側10,000行で
索引引き304ms / 204MBに対しハッシュ結合32ms / 35MBだった。
内側が極端に大きいときの索引引きは未計測（上限を上げるなら実測してから）。

マーク結合（`Logical.MarkJoin(marker, whereOn, keyOn, nullKey, left, right)`）は
`SELECT`句や`OR`配下など、セミ結合へ潰せない位置の相関`EXISTS` / `IN`が作る。
左の行にマーカー列を1列足して返し、式の中ではその列を参照する。
マーカーは「一致 = `TRUE`」「一致なし & `NULL`条件成立 = `NULL`」「それ以外 = `FALSE`」。

- `whereOn`: 内側の`WHERE`（相関を含む）。ハッシュキーはここから取り、残りはresidualにする。
- `keyOn`: `IN`の左辺と内側投影の等値（`EXISTS`では`None`）。
- `nullKey`: マーカーが`NULL`になる条件（`IN`では「内側がNULL」または「左辺がNULL」）。

`IN`のキー等値は相関ではないため、相関キーがある場合は候補ごとの残差として評価する。
キーに混ぜると非等値の相関でハッシュ表を引けなくなり、入れ子ループへ落ちる。

相関（`whereOn`）に等値キーが無いときは、`IN`のキー（`keyOn`）自体をハッシュキーにして内側を引く（`HashJoin(in)`経路）。
左右のキー列が比較できる型（`INTEGER` / `REAL` / `DECIMAL`、`DATE` と `TIMESTAMP` など）なら選ぶ。
キーの等値は前述の`SqlValueCompare.keyNormalize`で判定する。
内側はキーでハッシュ表に積み、キーがNULLの行は別に持つ。

- 一致 = 同じキーで`whereOn`を通る行がある
- `NULL` = 一致せず、キーがNULLの行が`whereOn`を通る（左辺がNULLなら全行が対象）
- それ以外 = `FALSE`

`EXPLAIN`は`MarkJoin(HashJoin(in), ...)`と表示する。
右が作業メモリを超えたときは、セミ/アンチ結合と同じく左64行ブロック×右ストリームへ落とす。

インデックス入れ子ループは右部分木を実行しない。
右が`PkLookup` / `IndexLookup`のときは、走査が吸収した等値を`Expr`へ再構成してresidualに戻す。
再構成できないとき（索引定義が見つからないなど）はINLを選ばず、
ハッシュ・マージ・入れ子ループへ回す。
再構成した述語の列は右側の列マスクへ追加する（`Unloaded`と比較しないため）。

ハッシュ結合は結合キーの順序保持符号化バイト列をキーにする。
符号化は前述の`keyNormalize`を通すので、
整数値の`DECIMAL` / `REAL`は`INTEGER`へ、深夜UTCの`TIMESTAMP`は`DATE`へ寄る。
型違いの等値キーは`INTEGER`/`DECIMAL`、`DATE`/`TIMESTAMP`、
および`REAL`と数値型の組み合わせをハッシュ結合のキーにする
（`JoinStrategyKeys.joinKeyPairsHashNormalized`）。
`REAL`が絡むキーは`keyNormalizeNumeric`でREALを15桁のdecimalへ寄せ、
元の等値をresidualで再検査して丸めだけの一致を除外する。
`NaN`/`±Infinity`と整数・DECIMALの比較は`TypeError`のまま。`FloatKeys`でキーごとに切り替える。
結合順の辺も`JoinStrategyKeys.isHashableEquality`で同じ「ハッシュ可能」判定を使い、
型違いの数値等値を直積ではなくハッシュコストで見積る（`KeyColumns`はマージ/INL専用）。
INNERでは推定行数の小さい側をbuildし、大きい側を1回だけ流す。
左をbuildしたときに左が退避した場合は右をbuildする通常の経路へフォールバックする。
LEFTは左行を保存するため常に右をbuildする。

### 5.6相関サブクエリの書き換え

相関サブクエリの外側行は、式を評価する演算子の行（結合順を並べ替えた物理順）ではなく
クエリの入力スキーマ（FROM順）へ詰め替えて渡す
（`PlanExecJoinCorrelated.rowRemap` / `adaptCorrelated`）。
結合順を変えても外側参照が別の列を読まない。
詰め替えは相関サブクエリを含む式にだけ行い、含まない式では行を複製しない。
外側行に存在しない列（結合途中の行から後続テーブルを参照した場合）は`SqlValue.Unloaded`で埋め、
外側参照として解決しない（評価時の`NameError`になる）。

`EXISTS`の相関が単一の等値で、内側の投影に集約を含まず、
`GROUP BY`・`HAVING`・`ORDER BY`・`LIMIT`/`OFFSET`・集合演算を持たない場合は、
内側キーの`ValueSet`を計画時に1回構築し、
`COALESCE(外側式IN (内側キー集合), FALSE)`へ置き換える
（`PlanCorrelated.tryExtractExistsCorrelation`）。
`NOT EXISTS`はこの式の否定なので、
内側`NULL`や外側`NULL`による`UNKNOWN`が`FALSE`へ畳まれても意味が保たれる。
書き換えは外側式が`FROM`の先頭テーブルだけで閉じる場合に限る。
後続JOINを参照する`ON`の`EXISTS`を先へ持ち上げると、
句の評価位置が変わって`NameError`が消えるため。

深さ1の相関サブクエリは、外側行を符号化したキーで結果を最大1024件メモ化する
（`PlanCorrelated.CorrelatedResultCache`）。
深さ2以上は外側行だけでは結果が決まらないのでメモ化しない。

ValueSetで表せない相関`EXISTS` / `NOT EXISTS`は、`Decorrelate.rewrite`が計画後の論理木で
`Logical.SemiJoin` / `Logical.AntiJoin`へ置き換える。
書き換えは`Filter` / `Project` / `Sort`ノードの式だけが対象で、`JOIN ... ON`・`GROUP BY`・`HAVING`・集約引数は対象外であり、
式リストの1つでも書き換えに失敗するとそのリスト全体を書き換えない。
右は内側の木を`Logical.Derived`として実行し、内側の別名と文脈を保つ。
出力は左のみで、セミは一致する左行を1回ずつ、アンチは一致しない左行を返す。
NULLキーは一致しない（ハッシュ結合のキーから外す）ので、`NOT EXISTS`の3値論理もそのまま保たれる。
実行は等値キーがあればハッシュ結合、なければ入れ子ループ。
右が作業メモリを超えたときは左を64行ずつのブロックに溜めて右をブロックごとに1回流す。
マージ結合はセミ/アンチ用の実行器を持たないのでハッシュ結合で代替する。
置き換えは意味を保存できる形だけに限り、置き換えない形は従来のApplyに残る（INV-72）。

単一の集約呼び出しを投影するスカラー相関サブクエリ（`(SELECT MAX(v) FROM u WHERE u.k = t.k)`）は、
`Aggregate(groupBy = 相関キー)` + `LeftJoin` へ置き換える（`DecorrelateScalar.scalarSourceOf`）。
相関キーがGROUP BYキーなので合致するグループは高々1つで、
スカラーサブクエリの「2行以上でエラー」は起こらない。
一致するグループが無いとき、`COUNT`は`COALESCE(結果, 0)`で0にし、
`SUM`/`AVG`/`MIN`/`MAX`は`NULL`のままにする。
生成した列名は`__corr<n>_key` / `__corr<n>_val`（`<n>`は式内の出現順）である。
決定的な名前であり、新鮮さの検査は行わないため、ユーザー列との衝突を構造的には保証しない。
集約結果の型は分かる範囲で埋め、相関キーの等値がハッシュ結合のキーになるようにする。

正の相関`IN`（`x IN (SELECT ...)`）は、内側の投影1列と左辺の等値、
内側のWHEREをセミ結合の`ON`にして置き換える（`DecorrelateSemi.semiInSourceOf`）。
`WHERE`では`UNKNOWN`と`FALSE`の区別が不要なので、セミ結合で意味が保たれる。

相関`NOT IN`はNULL-awareなアンチ結合へ置き換える（`DecorrelateSemi.antiInSourceOf`）。
`ON`は`内側WHERE AND (左辺IS NULL OR内側列IS NULL OR左辺 = 内側列)`。
アンチ結合は「`ON`がTRUEになる内側行が1つも無い」行を残すので、
集合が空なら左辺がNULLでも`TRUE`、左辺NULLで集合が空でなければ`UNKNOWN`、
内側にNULLがあり不一致なら`UNKNOWN`、NULLを含まず不一致なら`TRUE`になる。
相関が等値ならアンチ結合のハッシュキーになり、非等値でもNULL-aware部分の等値が
式キーにできれば専用のハッシュで候補を絞る
（相関とNULLキーは候補ごとに評価する）。
型が静的に決まらない式なら入れ子ループになる。

`SELECT`句や`OR`配下など、`WHERE`をセミ/アンチ結合へ潰せない位置の相関`EXISTS` / `IN`は、
`Logical.MarkJoin`へ置き換える（`DecorrelateMark.markSourceOf`）。
サブクエリの位置にマーカー列（`__mark<n>`）を参照する式を埋め、
木の同じ位置にマーク結合を差し込む。
`IN`は両辺が3値なので、`NULL`条件を`nullKey`に分けて残差で評価する。
`EXISTS`は2値なので`nullKey`を持たない。

`decorrelation`の有無で結果が変わらないことは、
同一ホストの2セッション（`Decorrelate = true/false`）を使った差分テストで固定する
（`SqlReference: decorrelationの有無で相関サブクエリの結果が一致する`）。
内側が空・全NULL・複合キー・型違い（INTEGERとDECIMAL）・索引あり/なしを含む。

相関サブクエリが集合演算の枝を持つときは、外側参照を枝ごとの入力スキーマで判定する
（`PlanCorrelated.branchSchemasOf`）。
全枝を連結したスキーマで判定すると、枝2に外側と同じ名前の表があるだけで枝1の外側参照を内側と誤判定し、
実行時に`NameError`になる。
枝の数と文が合わないときは全体の入力（保守的）で埋める。

### 5.7論理代数からOpへ

`Scan`は走査方法に応じて主キー・索引・範囲・全走査の実行関数へ振り分ける。
結合は実際の出力レイアウトと右テーブルのスキーマを別々に扱う。

`EXPLAIN ANALYZE`は`ExecContext.RowCounts`（ノード参照→出力行数）と
`ExecContext.RowTimes`（ノード参照→`Stopwatch`のタイマー値）を有効にし、
`PlanExecMetrics.countOutput`が`Scan`・`Join`・`Aggregate`・`SemiJoin`・`AntiJoin`・`MarkJoin`の`Op`を数える・計時する。
`RowTimes`は`Op.next`1回分の時間をノードごとに積む包括時間で、
`EXPLAIN ANALYZE`の`elapsed=`として出る。
通常の実行では`RowCounts = None`なので包まない。
推定は`EXPLAIN`と同じ規則で出し、`explainWithCounts`が実測だけを差し込む。

`Filter`と`Sort`は子の出力スキーマで列位置を解決する。
`Project`は`*`の展開にFROM順の論理スキーマ、列位置の解決に実際の行レイアウトを使う。
JOINを並べ替えても`SELECT *`の列順はFROM順を保つ。
集約後の行は「GROUP BY値 + 集約結果」のレイアウトになる。
集約後の式（`SELECT`・`HAVING`・`ORDER BY`）はGROUP BY式と集約呼び出しを
スロット参照へ計画時に1回だけ置き換えてから評価する
（行ごとに式を書き換えない）。
`ORDER BY COUNT(*)`・集約の別名・序数・`GROUP BY`式（`ORDER BY age + 1`）も同じ経路で解決する。
置換後に残った列参照は専用スキーマで解決できず、構築時に`NameError`になる。
対応付けは表示文字列ではなく、識別子を大小無視に畳み、リテラルに型タグを付けた正規化キーで行う。
表示が同じでも型が違う式（`1`と`1e0`）を取り違えない。

`UPDATE` / `DELETE`も`SELECT`と同じ規則で`WHERE`から候補行の走査方法を選ぶ
（主キー・索引・範囲）。
候補走査は十分条件にだけ使い、行の可否は`WHERE`の再評価で決める
（範囲の閉区間など、広めに返しても結果は変わらない）。

`WHERE`の連言に相関`EXISTS` / `IN`があり、セミ/アンチ結合へ置き換えられる形なら、
候補走査をその結合で絞り（`DmlCandidateScan`の`narrowDmlCandidates`）、
その連言は行ごとの再評価から外す。
セミ/アンチ結合の結果は元の連言と厳密に一致する
（アンチはNULL-awareなので`NOT IN`の三値も揃う）。
自己参照も絞ってよい。
`UPDATE` / `DELETE`は候補を文の開始時点の状態で評価してから書き込むので、
文内の先行行の更新は見えない。
絞り込みに成功した経路では型検査と列解決も絞った`WHERE`から作り、元の`WHERE`は修飾に失敗したときの予備として使う。
2000行の削除で、絞らない3.56秒が1.90秒になった（Release・CLI起動込み）。
絞るだけで再評価を残すと3.59秒で、効果は再評価を外したときに出る。
`SET`句の相関サブクエリは行ごとの評価のまま。

各ノードの出力スキーマは`OutputSchemaMemo`で求める（左深い結合木でもスキーマ計算がO(n²)にならない）。
`prepareContext`と`exec`は別々のメモを使うため、走査も結合も無いクエリでは`exec`のたびに再計算する。

プラン中に変わらない実行情報は`ExecContext`へ持たせ、同じプランの再実行で再利用する。

- `ScanNeeds`（各`Logical.Scan`の列マスク）と
  `JoinPlans`（各`Logical.Join`のアルゴリズム・結合キー・build側）を
  `PlanExecPrepare.prepareContext`が計画時に1回だけ求める。
- `PlanExec.exec`は両辞書が空なら求める（通常の1回実行の経路）。
  `EnginePlanCache.prepareSelect`は計画時に埋める。走査も結合も無いクエリでは毎回求める。
- `JoinPlans`は`Logical`ノードの参照をキーにした`obj`辞書として持つ
  （`JoinFrame`は`JoinPlan`の内部型で、`ExecContext`より後にコンパイルされるため）。

`LIMIT`は`Op.skip(OFFSET)`の後に`Op.take(LIMIT)`を適用する。
最終的な行の配列化は`Engine.runSelect`が行う。

## 6. 最適化

### 6.1最適化ルール

| ルール          | 動作                                                                                                           |
| --------------- | -------------------------------------------------------------------------------------------------------------- |
| Filter pushdown | 単一テーブルだけを参照するWHERE述語をスキャン直下へ移動                                                        |
| JOIN ONを保護   | LEFT JOINを跨ぐ述語や相関述語はJOIN上に残す                                                                    |
| 走査順ORDER BY  | 主キー/索引の昇順（降順走査では降順）と一致する先頭キーならSortを省略                                          |
| top-N           | LIMIT付きSortは先頭n行だけを保持してソートする（メモリ内top-Nは64行まで。超過は外部ソート）                    |
| 評価順固定      | 集約、Sort、射影、DISTINCT、LIMITの順を維持                                                                    |
| LIMIT伝播       | OFFSETとLIMITを件数ヒントとして渡す（`Limit`→`Project`経由でのみ走査へ届き、`Filter`・`Join`・集約では落ちる） |

`DISTINCT`を射影より前に置くと選択式ではなく元の列の組を重複排除するため、
射影後に適用する。

WHERE述語の配置は参照範囲で決まる。

| 述語                                    | 配置                 |
| --------------------------------------- | -------------------- |
| 単一テーブルを参照                      | スキャン直下のFilter |
| INNER JOINの右側だけを参照              | 右部分木のFilter     |
| LEFT JOINの右側だけを参照               | JOIN上のFilter       |
| 複数テーブルを参照し、左を跨ぐINNERだけ | INNERのONへ昇格      |
| LEFT JOINを跨ぐ述語                     | JOIN上のFilter       |

### 6.2統計とANALYZE

`ANALYZE [TABLE] [テーブル名] [SAMPLE n]`は
行数・列NDV・NULL数・数値列の最小/最大・索引prefix NDVをカタログへ保存する。
テーブル名を省略すると全テーブルが対象になる。
`SAMPLE n`はreservoir samplingで最大n行（上限10万行）を標本にし、行数は全体を数える。
標本は固定長配列に保持し、置換はO(1)で行う。
置換位置はLCGの下位ビットではなく`Hashing.mix`で攪拌した値から選ぶ
（昇順の主キーでヒストグラムが低値側に偏るのを防ぐ）。
主キー先頭k列のprefix NDVも収集し、`PkPrefixScan`の推定に使う。
NDVと索引/主キーprefix NDVは重複の有無で推定方法を変える。
標本が全体を覆う場合は標本値をそのまま使い、
全値が1回ずつ観測されたら`標本値 × 全体行数 ÷ 標本行数`の線形スケール、
重複があればChao1推定量（1回だけ現れた値と2回だけ現れた値の件数）を使う。
2回だけ現れた値が無く1回だけの値がある場合は`標本値 + f1(f1-1)/2`の第3の分岐になる。
NULL数とMCVの件数は標本の割合で全体へ線形スケールする。
数値ヒストグラムは等頻度境界（32バケット + 1境界）で、境界の間は線形補間する。
標本統計では最小/最大・ヒストグラムの外側を 1/(SAMPLE+1) の裾として残す
（`TableStats.SampleRows`で全件解析と区別する）。

列統計（NDV・min/max・ヒストグラム・MCV）は原則として`ANALYZE`が作る。
`ColumnPairs`（主キー・索引列を優先した最大8列の2列組NDV）は4096行の一様標本から推定し、2列等値の相関に使う。
テキスト列は前方一致見積り用に、異なる値の等間隔な標本（最大128件）を`TextSamples`として保存する（統計形式タグ8）。
ただしCOMMITする行を使った増分更新を行う。

- 数値列のmin/maxは、txnの行の値で外側へ広げる（INSERT/UPDATEどちらでも）。
  ヒストグラムの外側境界も同じ値に広げる。広げた境界列が64件を超えると先頭32件と末尾32件へ切り詰めるため、内側の境界が落ちることがある。
- 行数が増えるINSERTだけは`Nulls`と既存MCVの件数を加算する（新しい値はMCVに足さない）。
- NDVは全値集合を持たないため更新しない（`ANALYZE`まで古いまま）。

確定したINSERT/DELETEは`TableStats.RowCount`を増減し、UPDATEは行数を変えない。
COMMITしたDMLが触った行数は`TableStats.Changes`に積む。
`SessionOptions.AutoAnalyzeMinChanges`（既定1000）以上で行数の20%以上が変わったテーブルは、
DML/COMMITの後に1テーブルだけ`ANALYZE SAMPLE 10000`を自動実行する
（失敗や`OnAnalyzeProgress`の例外があっても文は成功のまま。ライブラリAPIの`Commit()`も対象）。
自動実行は`SessionRuntime.WriteGate`の外で走るが、接続ローカルの`TxnState`は書き換えない。
ANALYZE開始時に捕捉した状態を書き戻すと、走査中に同じ接続で始まったBEGINやCOMMIT、Closeを上書きしてしまう。
同じ接続の複数スレッドが同時に開始しないよう、`SessionRuntime.AutoAnalyzeRunning`フラグで1本化する（統計は冪等なので二重走査を避けるだけ）。

- 実行中の行数増減と変更行数は`TxnState.StatsDeltas`（接続ローカル）に持ち、
  明示transactionでもCOMMITまで文を跨いで残る
  （INSERTは+行数、DELETEは−行数、UPDATEは0）。
  `ExecState.commitTransaction`が同じtransactionに`CatalogStore.putStatsInTxn`で畳み込む。
  ROLLBACKした分は捨てる（統計の書き込みもロールバックされる）。
- 統計の書き込みは`Transaction.putAdvisory`を使い、
  write-write競合と`LastCommitted`の対象外にする
  （同じ表の別行を更新する2つのtransactionが偽の競合にならないようにする）。
  commitは書き込みロックで直列なので、統計は最新カタログへ畳み込めば正しい。
- `ANALYZE`は二相で実行する。
  1. 読み取りsnapshot上で統計を収集する（ホストの`WriteGate`を取らない。書き込みとDDLは並行できる）。
  2. 最新カタログへ統計を適用する（短い`WriteGate`）。
     収集の間にテーブルが消えた、または列が変わった統計は適用しない。
     `Changes`は収集開始後のcommit分だけを残し（収集を始めたカタログとの差分）、
     収集前の未反映行数は0に戻す。
- `EXPLAIN`は0より大きいテーブルを`Stats stale: t(+12)`として示す。
- 保存形はtag 8（末尾に`AnalyzedAt`・`Changes`・`RowBytes`・MCV・`SampleRows`・主キーprefix NDV・列ペアNDV・`TextSamples`を追加）。
  旧tag 7は`TextSamples`空、旧tag 6は列ペアNDV空、旧tag 5はMCVまで読み`SampleRows=0`/prefix NDV空として扱う。
  tag 1〜4は欠けるフィールドを0として読む。

`ALTER TABLE`の`ADD COLUMN` / `DROP COLUMN`は行の形が変わるため統計を削除する。
`RENAME COLUMN`と`ALTER COLUMN`は行を書き換えないため統計を保持する
（`Catalog.renameStatsColumn`が列統計と索引統計の列名を追随させる）。
`TableStats.AnalyzedAt`に収集時刻（UTC）を保持する。

カタログの統計は「旧prefix + 末尾のtag付きextras」で保存する。

- 旧prefixだけで終わる形式はNULL数0・範囲なし・ヒストグラムなしとして読む。
- tag 1は列extras（NULL数・min/max・ヒストグラム）と索引prefix NDV。
- tag 2はtag 1に`AnalyzedAt`（UTC ticks、0は不明）を加えたもの。
- tag 3はtag 2に`Changes`（ANALYZE以降の更新行数）、
  tag 4はtag 3に`RowBytes`（平均行幅）、
  tag 5はtag 4に列ごとの頻出値（MCV）を加えたもの。
- tag 6はtag 5に`SampleRows`と主キーprefix NDVを、tag 7は列ペアNDVを、tag 8（現行）はテキスト標本（`TextSamples`）を加えたもの。
- 未知のtagは`CorruptionError`。

### 6.3行数見積りとコストモデル

統計がある場合、`CostRows.estimateRowsWith`は次の値を使う。

- `SeqScan`は実測行数。
- `PkLookup`は1。`IndexLookup`は索引prefix NDVの逆数。
  範囲走査の基底行数は`PkPrefixRangeScan`だけが数値範囲・ヒストグラム（境界間は線形補間）または1/3で見積り、
  その他の範囲走査（`RangeScan`・`IndexRangeScan`と降順形）は表行数を基底とし、選択性は上の`Filter`で掛ける。
- `PkPrefixScan`は`ANALYZE`が保存した主キーprefix NDVがあればそれを使い、
  無ければ主キー先頭列のNDVの積で見積る（統計が欠けた列は0.1で穴埋め）。
- 等値結合は`(1 - NULL率_左) * (1 - NULL率_右) / max(NDV_左, NDV_右)`。
  同じテーブル対の複合等値で索引prefixがあれば、そのprefix NDVを使う。
  索引prefixが無い2列の等値結合は、列ペアNDVがあればそれを使う。
  統計が揃わない部分は既定の0.1で穴埋めする（片側だけ統計があれば既知側のNDVの逆数に0.1を掛ける）。
  全体が不明なら従来の`min(左, 右)`。
- 派生テーブルは内側の文脈（別名ごとの統計）で内側の木を見積る。
  外側の統計関数では内側の別名を引けないので、文脈を切り替えて引き直す。
  結合のONにある内側の別名（例: `d`）はどの文脈にも登録されないため、
  派生計画の走査元テーブルの統計で代用する（`CostRowsContext.statsOfWithDerived`）。
- 集合演算は種類ごとに見積る。`UNION ALL`は枝の合計。
  `UNION` / `INTERSECT` / `EXCEPT`は枝ごとの出力列NDV（異なり行数の上限）で重複除去を見積る
  （`UNION`は上限の合計、`INTERSECT`は最小、`EXCEPT`は左の異なり行数から右を引く）。
- `DISTINCT`と`GROUP BY`は、対象列のNDVが統計から揃うときだけ子の行数を上限化する。
  式は列参照のNDVを引き継ぎ、`x % k`はk以下、`x / k`は範囲から求めた区間数で上限化する。
- 等値選択性が無い`CROSS JOIN`は直積 `左 * 右`。
  `INNER JOIN` / `LEFT JOIN`は行ペアの一致確率（異なるテーブルの範囲比較はmin/maxの一様分布）で
  内部結合の行数を見積り、`LEFT JOIN`はNULL拡張のため `max(左, 内部結合の推定)`。
  セミ/アンチ結合は等値キーがあれば一致率、無ければ同じ行ペアの一致確率を使い、
  内側の行数で「少なくとも1回一致する」確率へ変換する。
  選択性が不明なときは既定の一致率0.1を使い、アンチは左が空でなければ下限1行にする。
- `Filter`は等値ならMCV（頻出値の実測割合。MCVに無い値は残り割合を残りNDVで割った選択性）、
  数値範囲ならmin/maxと等頻度ヒストグラム、`BETWEEN`/`IN`/`LIKE`/`IS NULL`を見る。
  同じテーブルの2列等値は列ペアNDVがあるときだけ `1/列ペアNDV` で見積る（列NDVの積にしない）。
  索引の全列と対象列の集合が一致する場合も（2列から）、そのprefix NDVを使う。
  同じ列への範囲比較が2つ以上ある場合は独立積にせず、下限/上限の交差1回で見積る
  （`v >= 100 AND v < 200`は`BETWEEN`と同じ）。
  同じ列の等値があるときは範囲を等値の値で判定し、矛盾（`x = 0 AND x > 0`）は0行、
  等値が含む範囲（`x = 5 AND x >= 0`）は等値だけを掛ける。
  ワイルドカードの無い`LIKE`は等値として見積る。
  `prefix%`は`ANALYZE`が保存するテキスト列の値標本（最大128件）の前方一致の割合で見積る。
  相関EXISTSの`COALESCE(IN集合, FALSE)`は内側のIN集合の`Count/列NDV`で見積る。
  `IN`は各値の選択性の和、`OR`は和集合、`NOT`は補集合、真偽値リテラルは1/0として扱う。
  ヒストグラムは`ANALYZE`が最大1024標本から選ぶ32バケット（33個の等頻度境界）で、保存形は並びのまま
  （境界の間は線形補間してCDFとする。標本の端より外側は列のMin/Maxを錨にして
  最初と最後のバケットへ線形に割り当てる）。
  MCVは2回以上現れた値を多い順に最大32個残し、
  MCVに無い値はNULLとMCVの割合を除いた残りを均等に割る。

統計がない場合は`PkLookup`を1、`IndexLookup`を2、範囲走査を100、全走査を1000とする。

結合順のDPは辺ごとの選択性（NDV）、`IndexColumns`、行幅、走査順も見る。

同じ列どうしの等値（`t.a = t.a`）は独立な2列として1/NDVにせず、`1 - NULL率`で見積もる
（NULLでない行すべてで真になるため）。

- 結合順のDPで辺にするのは、両側が同じ型の列参照である等値と、ハッシュ可能な型違いの等値である
  （`CostModel.isJoinKeyEquality` / `isHashableEquality`。実行時の`chooseJoinAlgorithmWith`と同じ判定）。
  型違いの等値（`INTEGER`/`DECIMAL`、`DATE`/`TIMESTAMP`、`REAL`との組み合わせ）はDPでもハッシュ結合として見積る（INL/マージのキーにはしない）。
  ハッシュ可能でない等値はresidualとしてだけ評価し、入れ子ループとして見積もる。
- 左が32行以下で右が走査（`Scan`か`Filter`の連なり）で、
  右の索引（主キーを含む）の先頭列が結合キーならINLのコストを使う。
  `JoinOrderItem.Lookupable`が偽ならINLにしない
  （実行時は右部分木を実行しないため）。
  `IndexStats.PrefixNDV`が小さい索引を選び、一意索引はprobe単価を下げる。
- 左右の走査順が結合キーで揃っていればマージ結合のコストを使う。
  右の走査順の先頭から結合辺がある限り一致する複合キーも対象にする。
  ただし左が走査のときだけ候補にする
  （実行時は左部分木の`scanOrder`を使うため、結合を重ねた左ではマージ結合を選ばない。`PlanState.ScanInput`）。
- 等値キーが1本も無い辺だけなら、ハッシュ結合ではなく入れ子ループとして見積もる。
- 行幅は`ANALYZE`の`TableStats.RowBytes`（行ごとの管理メモリ概算の平均）を使う。
  統計が無いときは列の型別サイズで見積もる。
- ハッシュ結合はbuild側の行数×行幅が作業メモリを超えると、
  `CostModel.spilledBuildRows`（はみ出した割合×build行数）を書き出し・読み直しの2回とし、
  `SpillPartition.Partitions`本のパーティション固定費を加えたスピルペナルティを加える。
  bushyの分割コストも同じ式を使う。
- 複数索引の選択はprefix NDVが小さい索引を優先する。
- `JoinBuildOrder`は左深木を基本に組み立てる（`Bushy`のときは1段の分割木）。
  `Logical.Join`の右は結合の部分木も許容し、
  `PlanExecJoinFrames`は`OutputSchema.outputOf`で部分木の出力スキーマを作業リストで求め、
  INLを無効化して実行する（bushyの土台）。

コストの単位は時間ではなく行訪問数で、ブロック読みは0.5行訪問に換算して加える。
ハッシュはbuild 1.0・probe 1.0・出力行数にbuild側の0.1倍を加え、
マージは両入力の走査と出力行数の和、
INLは左行数 × probe単価（一意0.5 / 非一意0.8）と出力行数で見積もる。
係数は実測で較正する前提のヒューリスティックで、
`EXPLAIN ANALYZE`の`actual=`が検証手段になる。
`EXPLAIN`には推定ブロック読み数`io=`も表示する。
`io=`の式（入れ子ループは`(左-1)×右io`、INLは左行数、ハッシュはスピルブロックのみ、マージは0）は結合順DPの遷移コストとは別に定義される。
回帰テスト`SqlReference: EXPLAINの推定行数はEXPLAIN ANALYZEの実測と近い`は3クエリの推定・実測の正確な値を固定する。
I/Oコスト導入の根拠: 推定行数は正確なので、行数見積りではなく、
走査の繰り返し回数×ブロック数（SSTableは128エントリ/ブロック）と、
ハッシュのbuild/probe・スピルをバイト/ページ単位で加える必要がある。
係数は`EXPLAIN ANALYZE`の`elapsed=`と`--class query` / `--class storage`の実測から較正した。
`EXPLAIN`の`io=`と同じブロック数を`JoinOrder`の遷移コストへ加え、1ブロックは0.5行訪問に換算する。
繰り返し読みは右が1ブロックならキャッシュされるとして差し引く。

### 6.4結合順

結合順序はSelinger DP（左深）で決める。

- LEFT JOINを境界として、INNER JOIN（CROSS JOINを含む）の連続区間だけ並べ替える。
- `CROSS JOIN`は`ON TRUE`のINNERとして計画する（結合順の並べ替え対象になる）。
- 先頭のINNER区間では、後ろにLEFT JOINがあっても先頭テーブルをDPで選ぶ
  （LEFTを積んだ後はその左側を固定する）。
  ON述語は参照先が揃った結合へ昇格する（述語を落とさない）。
- ONの参照先が判明しない場合は結合順を並べ替えずFROM順に固定する。
  区間ごとのINNERテーブル数が12超、または推定が非有限ならその区間は貪欲法へフォールバックする。
  `EXPLAIN`の`Join order: … greedy fallback`注記は木全体の葉数12超で出すため、非有限によるフォールバックは注記されないことがある。
- 状態は部分集合ごとの`(cost, rows, order, RowBytes, Ordered, ScanInput)`。
  中間行数は`rows * rows_t * 0.1^結合述語本数`（統計なし）で、直積は`rows * rows_t`。
- コストは等値結合を`build*1.0 + probe*1.0 + 出力 + buildの0.1倍 + スピル + I/O`、
  直積を`左 * 右 + 出力`の行訪問で見積もる。
- 出力順の違う計画は部分集合ごとに最大16件残す（interesting orders）。
  - `INL`は左の走査順を保ち、`マージ結合`は結合キー順に揃え、
    `ハッシュ結合`は順序を保証しない。
  - 後続のマージ結合のために一時的に高い計画を残せる。
  - 上限は`JoinOrderCost.MaxOrdersPerMask`（2^12集合×16件を上限に抑える）。
- 同点はFROMで先に現れたテーブルを優先する。

診断・A/B用に`ExecContext.JoinOrder`（`Dp` / `Greedy` / `Bushy`）で戦略を切り替えられる。
`Session.PrepareSelectWith(JoinOrderStrategy.Greedy, stmt)`は貪欲計画、
`Bushy`は条件を満たすときだけ1段の分割計画を返し、満たさなければ通常のDP左深計画へフォールバックする。結果はDPと同じになる（回帰テストで固定）。

`Bushy`の範囲は次のとおり。

- `FROM`先頭から始まるINNER区間で、テーブル数3〜6のときだけ使う。
- 全分割`S = L ⊎ R`を試し、両側が依存関係で閉じていて結合述語が跨るときだけ候補にする。
- 両側はそれぞれ左深の最良計画（先頭テーブル候補ごとにDPを回して求める）。
- 分割の方が安いときだけ`Branch`を作り、右（または左）が部分木になる。
- 使わなかった述語のうち区間内のテーブルだけを参照するものは区間木の上に`Filter`として残す。
  区間外（LEFTの右や後続のINNER区間）を参照する述語は区間木に載せず、
  未使用のまま外側の`Filter`（`leftoverPredicates`）で評価する。

#### LEFT JOINを跨ぐ繰り上げ

`JoinBuildStep`は、`LEFT JOIN`より後ろに書かれたINNERを先頭のINNER区間へ繰り上げてから結合順を決める。
繰り上げる条件は次のとおり。

- INNERのONが修飾名だけで書かれ、参照が先頭INNER区間（と繰り上げ済みのINNER）で閉じている。
- 先頭区間の表を少なくとも1つ参照する（直積になるINNERは繰り上げない）。

参照が閉じていないINNER（`LEFT`の右の表を見るもの）はその場に残り、
次のINNER区間として並べ直す。
繰り上げても各表の出現回数は変わらない（`A ⟕ B`の行ごとにINNERが掛かるだけ）ため、
意味を保ったまま結合順の探索範囲を広げる目的で常に行う。

## 7. 実行

### 7.1 Opとpull方式

`Op`は次の1行を要求されるまで計算しないpull型演算子である。

- `OpStep = OpDone | OpError | OpRow`
- `OpRow`は計算済みの1行と続きの`Op`を持つ。
- `Op.next`は上流の次の行を要求する。
- `Op.drive`は`Pull` / `Cancellable`の継続をヒープ上のフレームへ積んで反復する。
  フレームが空なら`Compute` / `State` / `StateOp`の本体を末尾呼び出しし、
  `Op.compute`の継続内で`Op.next`を自己再帰する演算子が1行ごとにスタックを積まないようにする。

push型ではLIMITやWHEREによる早期終了が効きにくい。
pull型なら上流が要求された分だけ計算する。
F#の`seq { }`は列挙子を内部状態として持つため使わず、
`Op`と`OpStep`で残りの計算を値として保持する。

ソート・集約・DISTINCTは作業メモリの上限まで保持し、
超過分は外部ソート・退避ファイル・符号化済みキーで処理する。

演算子の代表例は次のとおりである。

| 演算子                   | 動作                                  |
| ------------------------ | ------------------------------------- |
| `Op.ofArray`             | 材料化済み配列を行として返す          |
| `Op.map`、`Op.filter`    | 1対1または1対0の変換                  |
| `OpsProject.project`     | 列参照、`*`、`t.*`を展開              |
| `OpsSort.sortBy`         | 外部マージソート                      |
| `OpsAggregate.aggregate` | グループとアキュムレータを更新        |
| `OpsDistinct.distinct`   | SQLの等値に揃えた符号化キーで重複排除 |
| `OpsSetOp`               | UNION / INTERSECT / EXCEPTをまとめる  |

演算子はエラーを即時に伝播して列挙を終了する。
構築時に作った作業用コレクションだけを演算子の中に保持する。

### 7.2キャンセルとタイムアウト

クエリのキャンセルは協調的に行う。
トークンは`ResultLimits.Cancel`から`ExecContext.Cancel`へ渡り、
走査を組み立てる`PlanExecScan.execScan`と`DmlCandidateScan`が
`Op.cancellable`で包む。

- 確認は走査が行を返すたびに一定間隔（1024行）で行う。
  フィルタで行を捨てている間も進むので、全行を捨てる走査も止まる。
- トークンが`CanBeCanceled`でなければOpを包まない（通常経路の割当を増やさない）。
- キャンセルは`Cancelled`として返し、配列化する`Execute`では部分結果を返さない。
  `TryOpenReader`は確認間隔（1024行）までに読んだ行を先に返し、後続の`TryRead`で`Cancelled`を返す。
- `UPDATE` / `DELETE`は候補を集めてから書き込むため、候補収集の中断で部分更新は残らない。
- `ANALYZE`は `StatsCollector` が進捗間隔で確認し、統計を適用せずに`Cancelled`を返す。
- DDLもチャンク境界・行走査で確認する。`CREATE INDEX`のbackfillと`DROP`の後始末は
  `ExecState`のチャンク境界、`ALTER TABLE`の全行書き換え・NOT NULL検査、UNIQUE索引の検査は行走査で`Cancelled`を返す。
  `DROP`の後始末はbest effortで、キャンセルしても論理削除は成功し、
  残りは起動時のジャーナル回収で完了する。
- 解析と計画の途中（構文解析・結合順の選択）は中断できない。
  計画時に評価される非相関サブクエリの走査はキャンセルできる。
- 呼び出し単位のトークン（`Execute(sql, cancel)` / `TryOpenReader(sql, cancel)`）は
  キャンセル可能な場合にだけ`SessionOptions.Cancel`より優先され、その呼び出しだけに効く。
  `CancellationToken.None`などキャンセルできないトークンではセッションのトークンがそのまま効く。
  `CancellationTokenSource.CancelAfter`と組み合わせるとタイムアウトになる。

### 7.3メモリと外部処理

作業メモリの既定値は次のとおりである。

| 項目                                    |  既定値 |
| --------------------------------------- | ------: |
| 結果行数                                | 100万行 |
| 結果バイト数                            |  256MiB |
| JOIN / DISTINCT / GROUP BY / IN作業領域 |  256MiB |
| ソートバッファ                          |   64MiB |

上限を超える処理は一時ファイルへ退避する。

- JOINの入力はハッシュテーブルまたはrunへ退避する
  （`INNER` / `CROSS`のハッシュ結合は推定行数の小さい側をbuildする。`LEFT`は常に右をbuildし、左buildが退避した場合は右buildの経路へフォールバックする）。
- ハッシュ結合は結合キーのハッシュでパーティション分割し、必要なら再分割する。
  読み終えたパーティションのrunはその場で削除し、早期終了時は`ScanScope`が後始末する。
  パーティションは1本ずつ遅延処理し、先頭の1行を返す前に全パーティションのハッシュ表を作らない
  （LIMITで残りを構築しない）。
  収容判定は退避済みパーティションでは`SpillSpool.spoolBytes`の事前検査を、メモリ上のrunでは上限付き読み込み（`loadSpoolLimited` / `loadRunLimited`）を使い、収まらないときだけ再分割する。
  退避済みパーティションは書き出し時に記録した管理メモリ概算（`SpillSpool.spoolBytes`）から読み切る前に再分割を決める
  （スキュー時の読み2回を避ける）。
  ハッシュ表は`ResizeArray`のバケットを1段で構築し、probe時にコピーしない
  （`Op.ofResizeArray`）。
  左側はまずメモリ上の16バケットへ溜め、作業メモリに収まればrunを作らない（
  `hashPartitionLeft`）。
  溢れた時点で溜めた行を書き出して既存のディスク分割へ合流する。
  再分割では左右とも同じsaltで16本に分け、`Array.map2`の対応を保つ。
  パーティションのrunは書き込みのあるパーティションだけが作る（`PartitionWriter`は最初の書き込みで開く）。
  読み側（`SpillGroup.foldEntries`、`SpillPartition.foldRunKeep`）は存在しないrunを空として扱う。
  右パーティションが`SpillPartition.Partitions`（16）行以下のときは再分割せずマージ結合へフォールバックする
  （`OpsJoinHashSpill.worthSplitting`。16分割で子がほぼ1行になり、子runの生成・削除のほうが高くつく）。
- マージ結合は両側を行単位で流し、同じキーのグループだけ保持する。
  左がメモリ・右が退避の組み合わせでは右を1回だけ流し、左行ごとの一致フラグで未一致行をNULL拡張する。
  右がメモリなら左を1回流して右の配列を内側で走査する。
  両側が退避したときは右を作業メモリへ昇格できれば配列走査にし、収まらないときは左を64行のブロックに溜め、
  右をブロックごとに1回だけ流す（`mergeJoinBlockedStep`）。
  I/OはO((左行数 / 64) × 右行数)に減り、出力順は右行優先で`LEFT`の未一致行はブロック末尾でNULL拡張する。
- 右が退避した入れ子ループは左を64行のブロックに溜め、右をブロックごとに1回だけ流す（`spilledBlockLoad`）。
  I/OはO((左行数 / 64) × 右行数)に減る。
  1右行に対してブロック内の左を回すため出力順は右行優先で、
  `LEFT`の未一致行はブロック末尾でNULL拡張する。
  `ORDER BY`が無い限りSQLは行順を保証しない。
- DISTINCTは符号化キーを退避し、初出連番を保持して元の順序へ戻す。
  キーは`KeyBuilder`で作り、DECIMALの末尾0とREALの-0.0 / NaNを正規化する（常に`keyNormalize`）。
  ハッシュ結合で`REAL`キーが絡む場合は粗い`keyNormalizeNumeric`と残差再検査を使うため、等値の定義は経路で異なる。
- GROUP BYはアキュムレータを退避し、グループごとに再集約する。
  退避時のグループキーも`KeyBuilder`で符号化し、メモリ経路（構造的等価）と揃える。
  退避後の畳み込みでも既存グループの`Seen`などの状態増分を毎行計上する。
  パーティションごとの畳み込みは遅延だが、外部化の入口で初出連番順の外部ソートへ即座に流すため、全グループを配列へはmaterializeしないもののソート完了まで行は返らない。
- 集約内の`COUNT(DISTINCT)`や`SUM(DISTINCT)`は`Seen`に「正規化キー→元の値」を持ち、
  runには正規化キーを符号化した列と元の値を符号化した列の2列を書き、外部ソートでキー順に並べて隣接重複を除いてから元の値を再集計する（型・スケールを保つ）。
  `Seen`の使用量はバケット横断で作業メモリに計上し、1runあたり最低64値をまとめる。
  runは1本のストリームとして順に読み、全runを同時にopenしない。
- `IN (SELECT ...)`はソート済み配列、超過時は退避ファイルとブロック索引を使う。
  OnDiskの索引はDisposeで`ScanScope`から登録を外す。

インデックス入れ子ループは検索結果をmaterializeせず、
左行ごとに右テーブルを検索して必要な行だけを返す。

開いたrunと退避ファイルは`MemoryBudget.Scope`へ登録する。
LIMITでの途中終了・エラー・`RowReader.Dispose`で登録された資源をまとめて閉じる。

ソートは全入力を消費してから行を返す。
呼び出し時に比較不能な型などを検出する。
runのk-way mergeは開いたrunを配列で持ち、選んだrunの先頭行だけを差し替える
（行ごとにリストを分割・連結しない）。

### 7.4 DMLと制約検査

INSERT/UPDATE/DELETEは行を`Transaction`のバッファへ積み、commit時にまとめて反映する。
制約検査は文単位で準備し、行ごとにカタログを引き直さない。

- 外部キーの子側検査は`ForeignKeyCheckChild.prepareChildChecks`で子スキーマ・列位置・maskを1回だけ作る。
  検査は行を書いた後の状態で行うので、自分自身を参照する行を挿入できる
  （同一文の後続行はまだ見えない）。
- 親の削除検査は`ForeignKeyCheckParent.prepareParentDeleteChecks`で準備する。
- INSERTのUNIQUE検査は文の開始時に`DmlWriteGuards.UniqueGuard`を1つ作る。
  `BaseSlots`は文開始時の索引スロットを1回だけ`Transaction.slotsOf`で変換したもので、
  行ごとの`Map.toList`＋再ソート（`O(txn log txn)`）を避ける。
  `Added`は文内で確定した「UNIQUEキー→主キー」の不変`Map`で、後続行との重複を`O(log n)`で見つける。
  ストア側のprefix走査は`RowIndex.scanByIndexPrefixWithSlots`に`BaseSlots`を渡す。
- UPDATEのUNIQUE検査は「値が変わった行の新しい値」だけを索引prefixで引く。
  代入対象に索引列が無い索引は検査しない。
  同一文で同じ値になる行は、値が変わらない行も含めた集合で検出する。
  全索引を1回走査する方式は、統計が無く小さい更新で大きい索引を読む退行を避けられないため採らない。
  検査に使う文開始時のスロットは代入対象の列を含むUNIQUE索引についてだけ1回変換し、
  変更行ごとの`Transaction.slotsOf`（`Map.toList`＋再ソート）を呼ばない。
  索引列を代入しないUPDATEではスロットを作らない。
- UPDATEとDELETEは対象行を溜め込むメモリをtransactionの上限（`Transaction.LimitBytes`）へ計上する。
  DELETEはFKの親検査を1回にまとめるため候補を全件揃えてから消すので、収集の段階で上限を検査する。
  超過時は対象を書き込む前に`CapacityError`を返す。
- `CHECK`制約は`DmlWriteGuards.checkConstraints`が行の書き込み前に評価する。
  `FALSE`のときだけ`ConstraintViolation`にし、`TRUE`とUNKNOWNは通す。
  式と名前は`TableDefinition.Checks`から引く。
- 列の型引数（`DECIMAL(p, s)`）は`SqlValue.coerce`の後で`TableSchema.checkTypeArguments`が検査する。
  丸めはせず、精度超過・位取り超過は`ConstraintViolation`にする。
- `IDENTITY`列は省略時に`InsertValues.fillIdentityValues`が採番する。
  行ごとに、同じtransaction内の既存行の最大値に増分を足した値を入れる。
  明示値がある列はそのまま使う。
- `RETURNING`は文の実行前の行を`EngineDml.returningBeforeRows`で取り、
  実行後の主キー集合と比べて対象行を決める。
  INSERTは新しい主キーまたは内容が変わった行、UPDATEは更新後も残る変更対象の主キー（更新後行）、DELETEは実行前の行を評価する。
  式はINSERT / UPDATEでは変更後の行、DELETEでは実行前の行に対して`Eval.evalWith`で評価する。
  `RETURNING`が無い文では事前走査をしない。
- `ON CONFLICT`付きのINSERTは衝突有無をtxnの状態から調べる（`InsertConflictResolve.insertRowConflict`）。
  主キー・UNIQUE索引の順に衝突行を探し、`DO NOTHING`は行をスキップ（影響行数0）、
  `DO UPDATE`は衝突した既存行を代入式で更新する（影響行数1）。
  対象列を指定した場合はその主キー/UNIQUE制約の衝突だけを扱い、他の制約の衝突は通常の違反になる。
  `excluded.列`は挿入予定行の値へ書き換えてから既存行のスキーマで評価する。
  `DO UPDATE`は主キー変更を拒否し、UPDATEと同じくCHECK・UNIQUE・子の外部キーを再検査する。

## 8. 式評価

### 8.1評価機と準備値

式評価は`Eval`（公開入口）、`EvalCompile`（コンパイル済み評価器）、`EvalCps`（CPS評価機）に分ける。
値レベルの演算は`EvalValue`、評価準備は`EvalPrepare`が担い、`Eval`は評価入口（`evalWithV` / `evalFn` / `evalWith` / `eval` / `matchesWithV` / `matchFn` / `matchesJoinedV`）だけを公開する。
`EvalCompile.evaluatorOf`は式ごとに評価器を1回だけ組み、`Prepared.CompiledEvaluators`に覚える。
深さが64以内の式は子の評価器をクロージャとして組む評価器へコンパイルし、行ごとの継続スタック確保をなくす。
64を超える式は`EvalCps.evalV`へ回す。
式の種別を追加するときは`EvalCompile.compileEval`と`EvalCps.step`（`descend` / `arrive`）の両方を更新する。
集約呼び出しは`OpsAggregate.aggregate`が計算し、集約後の行ではスロット参照（`Expr.Column`）として読み替える。

列参照は演算子の構築時に`EvalPrepare.prepare`で解決する。
解決済み辞書とリテラルLIKEパターンは不変だが、`Prepared.LikeCache`は演算子ごとの可変辞書であり、`Prepared`全体は不変ではない。
解決できなかった参照は`Prepared`が保持し、演算子の構築時に`EvalPrepare.checkPrepared`で検査する。
入力が0行でも`NameError`になり、ヘッダだけを出して成功することはない。
集約後の射影・HAVING・ORDER BYはGROUP BY列と集約呼び出しを
スロット参照へ置き換えた後の式で検査・評価する。
置換は計画時に1回だけで、評価は行の列位置を引くだけである。

CPS評価機は継続を明示的なスタックとして保持する（`Kont`のリストとstruct DUの`Step`）。
状態にはstruct DU、ホットパスには`DbResult<'T>`を使い、
公開境界で`Result<'T, DbError>`へ変換する。

### 8.2等値・DISTINCT/GROUP BY

`DISTINCT`の同一性は符号化キーの一致で判定する。メモリ上の`GROUP BY`は正規化した`SqlValue`配列キーを構造的等価で比べ、符号化バイト列は退避時のパーティション分割と畳み込みにだけ使う。
キーは`SqlValueCompare.keyNormalize`でSQL等値の表現差（整数値のDECIMAL・往復可能なREAL・深夜0時UTCのTIMESTAMP）を
揃えてから符号化する。
REALの丸めが絡む値はREALのまま残す（等値が推移的でなくなるのを避ける）。
メモリ経路の`GROUP BY`出力値は先頭出現の元の値を使い型とスケールを保つが、退避後の畳み込みでは最後に畳んだ行の値で上書きされる。
DISTINCTの件数はアキュムレータ（`Acc.SeenCount`）が持ち、行ごとに`Map.count`で木を走査しない。
DISTINCT集約の退避runは「正規化キー」と「元の値」の2列を書き、
再集計はキーで重複排除してから元の値を集計する（退避後もメモリと同じ等値になる）。

### 8.3型検査・LIKE・COALESCE

比較述語の型も計画時に検査する。
列の宣言型・リテラル・`Expr.Value`・`CAST`から型が決まる比較だけを見て、
`compareValuesV`が型エラーにする組み合わせ（INTEGERとTEXTなど）を、
行の有無に関係なく`TypeError`にする。

`IN (SELECT ...)`は集合と行の値を直接比べる`InSet`として保持する。
式キーは計画時に作るサブクエリの構文キー（`SubqueryKey`）で決める。
集合インスタンス（`Membership`）は関数を持つため、表示や等値では同じ構文のサブクエリを一致させられない。
式キーは決定的な構文文字列であり、一意な印は付けない。入れ子のサブクエリを含む文でも同じ構文なら同じキーになる。

`LIKE`の定数パターンは計画時にコンパイルし、`ESCAPE`の誤りも0行でエラーにする。
`COALESCE`は`CASE`と同じ遅延評価で、最初の非`NULL`が見つかった後の引数を評価しない。
`ORDER BY`の型検査は比較可能性の型クラスごとに代表値を持ち、
非有限`REAL`と`INTEGER`のように推移的でない組合せも検出する。
演算・関数・集約の結果は型を決めないので実行時の判定に委ねる。
JOINのONは並べ替え用の解析で修飾に失敗しても述語を落とさない。
実行時の`buildJoin`がもう一度修飾して同じエラーを返す（無言の直積にしない）。

### 8.4列マスクと3値論理

列マスクにより、不要な列は復号しない。

- 全列が不要な`COUNT(*)`などは値本体を読まない。
- 不要列は`SqlValue.Unloaded`で埋める。
- 素早く失敗させるため、`Unloaded`を比較・型判定・順序保持キー符号化の入力に使うと内部エラーになる。
  ただし退避runの疎な値符号化（`ValueCodec`）はタグ10のプレースホルダとして往復させる設計であり、表示や集約キーの文字列化でも扱う。
- 行幅はスキーマ幅を維持し、空マスクを空配列へ縮約しない。
- 索引スキャンは索引列と主キーをキーから復号し、被覆外の列だけ主キーlookupで取得する。

比較オペランドに`NULL`がある場合は3値論理の`Unknown`になる。

- `AND`は左が`BOOLEAN`の`FALSE`なら右を評価しない。`OR`は左が`BOOLEAN`の`TRUE`なら右を評価しない。
  `INTEGER`の左辺では短絡せず、右辺のエラーも伝播する。最終的な3値結合は`truthOfValue`で行う。
- WHEREとHAVINGは`Unknown`を偽として扱う。
- 真偽の解釈は`EvalValue.truthOfValue`に一本化する。
  `BOOLEAN`はそのまま、`INTEGER`は`0`が`FALSE`・非`0`が`TRUE`、それ以外の型は`Unknown`。
  `NOT` / `AND` / `OR` / `CASE WHEN` / `IS [NOT] TRUE/FALSE/UNKNOWN`も同じ規則を使う。
- `BETWEEN`は`>=`と`<=`のANDとして評価する。
- `IN`は一致があれば真、一致なしで`NULL`があれば未知、それ以外は偽になる。
- `CASE`は`TRUE`になったWHENだけを選ぶ。

### 8.5算術とスカラー関数

算術は`NULL`を伝播する。
ゼロ除算は`ConstraintViolation`になる。
整数同士の演算は整数、片方がREALならREAL、小数同士はDECIMALになる。

`LIKE`は手書き照合で、`%`と`_`、`ESCAPE`に対応する。
最後の`%`だけを覚える貪欲法で、指数的なバックトラックをしない。
パターンを使い切ってテキストが残ったときは、末尾が`%`なら一致、
そうでなければ覚えた`%`の位置を1文字ずつ進めて再照合する。
列パターン（`a LIKE b`）は計画時に決まらないので、
演算子ごとの上限付きスクラッチ（`Prepared.LikeCache`、1024件）にコンパイル結果を覚える。
このキャッシュは演算子の寿命だけで、DBやプロセスへ持ち越さない。

スカラー関数には`UPPER`、`LOWER`、`LENGTH`、`ABS`、`COALESCE`、`TRIM`、`ROUND`がある。
集約エラーは呼び出し元へ伝播する。

## 9. 行ストア層

### 9.1 keyspaceの接頭辞分離

テーブル・索引・カタログは論理keyspaceを分けるが、物理LSMツリーはDBごとに1本である。

物理キーは`[keyspaceのUTF-8長さ][keyspace][論理キー]`で構成する。

| keyspace      | 内容               | 論理キー                                         | 値                           |
| ------------- | ------------------ | ------------------------------------------------ | ---------------------------- |
| `t:<table>`   | テーブル行         | 主キー列                                         | 行全体                       |
| `i:<index>`   | 索引エントリ       | 索引列と主キー                                   | 空                           |
| `__catalog__` | スキーマ定義・統計 | `table:<name>` / `index:<name>` / `stats:<name>` | テーブル・索引定義または統計 |

物理keyspace名は論理名から導出するが、カタログの`StorageName`で上書きできる。
`ALTER TABLE RENAME TO` / `ALTER INDEX RENAME TO`は論理名だけを変え、
物理名を`StorageName`に固定して行と索引エントリを移さない。
派生名が既に使われているとき（旧名の再作成）は`#2`以降を付けて一意にする。
カタログのテーブル保存形は末尾に拡張suffixを持つ（無ければ旧形式）。
tag 1 = `StorageName`、tag 2 = 列の型引数、tag 3 = `CHECK`制約、tag 4 = `IDENTITY`、tag 5 = 外部キーの参照アクションを保存する。
未知のタグは`CorruptionError`にする。

索引エントリの値は空で、行全体を複製しない。
索引スキャンはキーから索引列と主キーを復号し、必要な列だけを主キーlookupで取得する。

長さを接頭辞に含めることで`t:a`と`t:ab`のような前方一致する名前を混同しない。
走査は接頭辞境界で停止し、論理キーだけを返す。

索引キーの構築では列名から位置への解決を文単位で1回だけ行う
（`RowAccess.prepareIndexAccess`）。
`INSERT` / `UPDATE` / `DELETE`は準備済み`IndexAccess`を共有し、
行ごとの`TableSchema.requireIndexOf`を避ける。

### 9.2行の削除

削除は物理キーへtombstoneを付ける。
更新は旧行の削除と新行の追加として表せる。

テーブル本体の削除では主キーのtombstoneを作り、索引ごとに旧索引キーのtombstoneを作る。
compactionはtombstoneを既定で最下位レベルで回収する（`DropTombstonesBelowLevel`で変更可能）。

### 9.3 Catalog

`Catalog`はテーブルと索引のスキーマを保持する。
スキーマ変更後の値は新しい`Catalog`として返し、読み取りは不変スナップショットから行う。

カタログは`__catalog__`keyspaceへ永続化する。
起動時にロードし、テーブル定義・主キー・索引・外部キー・型引数・CHECK・IDENTITYを再構築する。

保存は変更のあった定義と消えた定義の差分だけを書く。
変わっていない定義はエンコード後のバイト列で比較して書き直さず、
消えた定義はtombstoneで落とす。

外部キーは子の検査を即時に行い、親のDELETEには`ON DELETE`の参照アクションを適用する。

- 子のINSERT・INSERT SELECT・UPDATEは外部キーの親行を確認する。
- 親のDELETEの既定（`NO ACTION` / `RESTRICT`）は参照中の子行があれば`ConstraintViolation`。
- `CASCADE`は参照中の子行を削除し、その子を参照する孫にも再帰的に適用する。
- `SET NULL`は参照中の子行の外部キー列を`NULL`へ更新し、列制約（NOT NULL / CHECK）と索引を更新する。
- 親の主キー更新は未対応である（`ON UPDATE`はセットとカタログ保存のみで、現在は動作しない）。

検査は行を書いた後のtransaction状態で行う。
自身の主キーを参照する行を挿入でき、同一文の先行行は参照できるが、
後続行はまだ書かれていないので参照できない。
子スキーマ・列位置・maskは文単位で1回だけ準備する（`ForeignKeyCheckChild.prepareChildChecks`）。

外部キー検査は読み取り依存としてcommit時に検証する。
子INSERT / UPDATEは親行の完全キー（`Transaction.ReadDependencies`）を、
親DELETEの検査は子テーブルの主キー・索引の範囲（`Transaction.ReadRanges`）を記録する。
commit時、自分のsnapshotより後にそれらのキー・範囲へ書き込みが
commitされていれば`ConflictError`にする（`TransactionConflict.findReadConflicts`を`TransactionManager`が呼ぶ）。
これにより、子INSERTと親DELETEが互いの未commit変更を見ずに両方commitして
参照整合性を壊す状態（Snapshot Isolationのwrite skew）を防ぐ。
親キーの依存は無関係な親行への書き込みと競合しない。
子テーブルの範囲依存も境界外への並行書き込みとは競合しない。
`canLookup`で子を引ける親DELETEは行ごとの索引prefix範囲（または主キー点）を、
全走査する場合は子テーブル・索引全体を表す範囲を記録する。
複数の範囲は`Transaction.ReadRanges`として保存する。
`ReadDependencies`と`ReadRanges`はsavepointのROLLBACK TOで戻る。戻らないのはSERIALIZABLEの読み取り足跡（`Reads`）だけである。

親の`DELETE`が複数行に渡るときは、子を索引（または主キー）で引ける場合に限り、
親が16行（`ForeignKeyCheckParent.MaxParentLookups`）以下なら1行ずつ索引prefix + `LIMIT 1`で検査する
（`ForeignKeyCheckParent.checkRestrictParentDeletes`）。
索引を持たない子や16行超は、削除対象の親キーを集合にして子を1回だけ走査する。
`CASCADE` / `SET NULL`は参照する子行を全走査で集め（`ForeignKeyCheckParent.collectReferencingChildren`）、
親行の削除後に`DmlDelete.applyParentDeleteLoop`がタスクをスタックで処理する。
`CASCADE`は子行を先に削除してから子の参照アクションをタスクへ積むため、
自己参照や循環していても削除済みの行を再び集めない。
UNIQUEの更新後検査も、一致行を全件配列化せず先頭の更新対象外行で打ち切る。

## 10. トランザクション

トランザクション層（`Transaction` / `TransactionManager` / `TransactionConflict`）は採番、可視性、競合検出を担当する。

### 10.1採番

コミット済みの論理時計がDBの時刻になる。
`TransactionManager.NextSeqNo`が採番を一元管理する。

COMMIT時にtransaction内の各エントリへ順番にSeqNoを割り当て、
最後の番号を`LastCommitSeqNo`として次のsnapshotの基準にする。

起動時はストレージから復元した最大SeqNoから採番を再開する。
巻き戻すと古い書き込みを新しい番号で隠す可能性があるため、採番を巻き戻さない。

カタログの保存はTransactionを介さずengineの`NextSeqNo`から直接採番する。
失敗したDDLの後始末もManagerを経由せずengineへ書くことがある。
このため書き込みの前に`TransactionManager`を高水位へ合わせる
（`TransactionManager.synchronize`）。
合わせないと次の採番が過去のSeqNoを再利用し、同じキーに同じSeqNoの版ができる。

高水位は`RowStoreWrite.lastSeqNo`が求める。
engineの`NextSeqNo - 1`、`RootRuntime.SeqNoHighWater`（書込みに成功した最大SeqNo）、
公開済みVersionのファイルが持つ`MaxSeqNo`の最大値を取る。
失敗したDDLのチャンクはflushでディスクに書かれるが、ホストのManagerはtransactionの状態を保存しない。
エラー時に`HostRuntime.runUnderWriteGate`が`max(Manager.LastCommitSeqNo, SeqNoHighWater)`だけを同期して公開する。
同期しないと読み取りsnapshotの再取得が「捕捉より後のcommit」を検出し続けて前進できなくなる。
書込み済みのSeqNoを高水位に含めないと、次のcommitがそれを再利用し、
索引エントリやtombstoneと衝突する。
同期ストアはVersionを公開しないため、`RootRuntime.SeqNoHighWater`がその役目を担う。

### 10.2可視性

snapshotは「SeqNoがS以下の版だけを可視とする」不変な状態である。
`visible = None`は制限なし、`Some s`は`s`以下のSeqNoだけを見る。
永続データ構造自体に書き換え履歴を持たせず、検索時のSeqNoフィルタで可視性を決める。

明示transactionのsnapshotはBEGIN時に固定する。
ストアが新しいcommitted stateへrebaseされた後も同じSeqNoで読み、
repeatable readを保つ。

### 10.3競合検出

同じ物理キーを複数transactionが更新した場合、後からコミットした方を`ConflictError`にする
（first-committer-wins）。

競合キーは`keyspace + ":" + base64(キー)`で表す。
UNIQUE索引は論理予約キー`@unique:<索引名>:<base64(索引値)>`を使う。

予約キーは物理エントリを書かず、commit時に`LastCommitted`へ登録する。
予約は参照カウントで管理し、txn内で値が消えたら解放する。
commitの競合検査には最終状態に残る予約だけを使うため、
INSERT後に別の値へ更新・削除した値は競合しない。
`NULL`を含むUNIQUE値は予約しない。
予約のみのcommitも物理エントリを持たないが、1つSeqNoを消費する（`allocateCommitSeq`）。
採番が進まないと同じsnapshotの同時予約を検出できない。

競合時の`ConflictError`は競合キーの件数と先頭3件の内訳を示す。
物理キーはkeyspace（`t:<表>`、`i:<索引>`）、UNIQUEの予約は`UNIQUE <索引名>`と表示する。

外部キー検査の読み取り依存もcommit時に検査する。書き込みキーも予約キーも無いtransactionではこの検証を丸ごと省略する。

- `Transaction.ReadDependencies`の各キー（子INSERTが読んだ親行）は
  `LastCommitted`の同じキーがsnapshotより後なら競合する。
- `Transaction.ReadRanges`の各範囲（親DELETEが子の検査で読んだ主キー・索引）は
  `RangeHistory`のキーが範囲内かつsnapshotより後なら競合する。
- 競合メッセージは外部キー整合性の競合であることを示す。

`SERIALIZABLE`のtransactionは別に読み取り足跡（`Transaction.Reads` / `ReadTracker`）を記録し、
commit時に上記と同じ履歴と突き合わせる。

- 主キーの点読みは完全キーを`ReadTracker`へ記録する（txnに自身の書き込みがあれば読まない）。
- 表の走査（全走査・範囲・prefix・降順）は、エンコード済み主キーの境界
  （全走査は`Unbounded`、prefixは`equalityPrefixUpper`を排他上限とする）を
  `ReadRange`として記録する。
- 索引の走査（prefix・範囲・降順）は索引keyspaceの境界付き`ReadRange`を記録する。
  被覆外の列をfetchする場合は主キーlookupが完全キーを記録する。
- commit時の検証は外部キー依存と`ReadTracker`を合わせた
  `Transaction.readKeys` / `readRanges` を使う。
- 範囲の競合は`RangeHistory`（`LastCommitted`をkeyspaceで分けた順序付き副索引・永続Treap）のうち、
  読み取り足跡が持つkeyspaceを境界付きで走査して求める
  （`TransactionConflict.findRangeConflicts` / `KeyHistory.rangeScan`）。
  範囲を持たないkeyspaceのキーは走査せず、範囲内のキーだけをO(log n + 範囲内キー数)で検査する。
  走査したキー数は`Session.Diagnostics().RangeConflictScannedKeys`で観測できる。
  履歴は最大65,536キーで、GC境界で両方の履歴を同じく剪定する。
- 競合メッセージは「直列化の競合」になる。
- 範囲外のキーへの無関係な並行書き込みとは競合しない。
- SERIALIZABLEの読み取り足跡（`Reads`）はsavepointのROLLBACK TOでは戻さない。外部キー依存（`ReadDependencies` / `ReadRanges`）は戻る。

競合履歴（`LastCommitted`と`RangeHistory`）は最古のactive snapshotより前の履歴を
commitごとに捨てるが、長いtransactionが居ると履歴が伸び続ける。
そこで保持するキー数に上限（`MaxLastCommittedKeys`、既定65,536）を置く。

- GC境界が前回の切り詰め境界（`HistoryGcThreshold`）と同じ間は、
  履歴に境界より古いキーが残っていないため全件filterを省略する。
  長いsnapshotが残っている間もcommitのコストは今回の書き込み数に比例する。
- 上限を超えたcommitは、そのcommitのキーだけを残して古い履歴を捨て、
  `ConflictFloor = commitSeq`を進める。
- `ConflictFloor`より古いsnapshotのtransactionが書き込みをcommitしようとすると
  `ConflictError`になる（履歴を失ったので競合を証明できないため）。
  読み取り専用transactionと、floor以降に始まったtransactionは影響を受けない。
- `activeSnapshot`は`ActiveSnapshotCounts`（SeqNo -> 件数の多重集合）の最小キーで求める。

### 10.4書き込みの状態

transactionは、行と索引の更新をバッファに保持する。

```text
BEGIN
  Transaction.Buffers
  Transaction.Reservations
  Transaction.Snapshot

COMMIT
  競合検査
  SeqNo採番
  WriteBatch生成（ホスト経路ではdeferred書き込み）
  1回のWALバッチ
  1回のMemtable.apply
```

実行中はtransactionのバッファを優先するため、未コミットの自分の更新を読み取れる。
COMMITが成功するまで更新はストレージへ見えない。

### 10.5コミットの原子性

物理LSMツリーは1本である。
テーブル・索引・カタログのエントリを接頭辞付きの単一配列へまとめ、
ホスト経路では`IStorageEngine.WriteBatchDeferred`へ1回渡す（`DeferDurability = false`のときだけ`WriteBatch`を使う）。

WALは`Begin / Batch / Commit`を1回の追記呼び出しで記録し、最後にfsyncする（フレームは個別に書く）。
このためテーブルだけがコミットされ索引だけが残る中間状態は作れない。
fsync自体は`IStorageEngine.SyncWal`に委譲する。
ディスクエンジンは`Wal.syncWithBackend dir position sync`を呼び、WALを持たないエンジンは`Ok()`を返す。

DDL（カタログ保存・backfill・DROP後の消去）もdeferred書き込みにし、
`HostRuntime.serialized`がWAL位置ごとに1回だけfsyncする。
カタログ保存が独自にfsyncすると同じ位置を再fsyncするため、
`CatalogStore.saveWith`の`deferDurability`はホスト経由ではtrueにする。

複数の書き込みtransactionのCOMMITは`DatabaseHost`のcommit queueで待機し、
leaderが最大`CommitGroupMax`（64）件をqueue順に検証・採番する。
検証は先行requestの変更を含むManagerで順に行い、成功したrequestの物理バッチを結合して
1回のWALバッチ（Begin / Batch / Commit）で原子に書き込む。
成功分と競合rollback分は1回の公開で反映し、成功分は同じWAL位置のfsyncを1回だけ待つ。
WAL書き込みが容量超過なら消費したrequestをすべてrollbackし、その他のWALエラーでは
成功予定だったrequestをactiveのまま呼び出し側へ返して再COMMITできる。

WAL追記が成功した時点でCOMMIT成立とする。
その後のmemtable flushが失敗してもWALから再生できるため`Error`にせず、
memtableを保持して次回再試行する。

WAL追記が失敗した場合、engineの状態は進めない。
次の追記は`WalState.Size`で書きかけの末尾を切り捨ててから書くため、
同じtransactionを再COMMITできる。

WAL追記が成功してもfsyncが失敗した場合、commitは適用済みだが永続化は保証されない。
`HostRuntime.serialized`（DDL・保守操作・非transaction文の経路）はrunの結果を捨てずに`(値, 永続化エラー)`として返し、
`Commit`はcommit queueの応答位置を待って`HostCommit.commitDurabilityError`で`CommitOutcome.CommittedUnsynced`へ変換する。
`Session`は接続をtransaction外へ進めてからエラーを返す
（適用済みを捨ててErrorだけ返すと、接続ローカルが「transaction中」のままhostと分断する）。
fsyncの失敗は`CommitDurability`が記憶し、以後のSQLの操作は同じエラーで失敗する
（SQLの`ROLLBACK`だけはtransactionを閉じるために受け付ける。
ライブラリAPIの`Begin()` / `Commit()` / `Rollback()` / `TableNames()` / `Close()`はこのゲートを受けない（§14.1）。）

`CommitDurability.Recover`（公開は`Session.RecoverDurability`）は失敗状態を解除できる。
SQL経路は失敗状態で新しいcommitを受け付けないためWALは変わっていないが、ライブラリAPIの`Commit()`はこのゲートを受けず、追記して`CommittedUnsynced`を返す。
`Full`モードで失敗位置が分かっている場合にだけ、最後に失敗した位置を同じ手順でfsyncし直して永続化を回復する。`Normal` / `Off`では成功のno-opになる。
失敗位置が不明な場合（WAL位置の登録前の失敗）はエラーを返す。
`SyncWal`が例外を投げた場合もfsync失敗として扱い、待機者を止めずに失敗状態へ遷移する。
BEGIN / ROLLBACK・失敗した文はWALを進めないためfsyncを待たない。

### 10.6 Sessionのtransactionモデル

`Session.Execute`は明示transactionがなければ各文を暗黙transactionとして自動コミットする。
`Begin()`以降は明示の`Commit()`または`Rollback()`まで同じtransactionを使う。

接続ごとの状態は`TxnState`、共通のcommitted stateは`DatabaseHost.Committed`に保持する。
文の実行時だけ両者を`ExecState`へ合成する。

- BEGINは共有のTransactionManagerでtransactionを作る。
  接続のカタログは確定状態のCatalogを使い、ストアのカタログ走査はしない。
- `BEGIN READ ONLY`（`Session.Begin(true)`）は読み取り専用にする。
  `TransactionManager.Active`には入れず（commit・採番・競合検査の対象外）、
  snapshot登録の種別を`ReadOnlyTransaction`にしてGC境界だけを固定する。
  同一接続のDML・ANALYZEは`SyntaxError`、DDLはtransaction中として拒否する。
  COMMIT / ROLLBACKはsnapshot登録を外すだけでmanagerに触れない。
- COMMITは競合検査と採番を行う。
- ROLLBACKはバッファと予約だけを破棄する。
- savepointは書き込み状態と外部キー依存（`ReadDependencies` / `ReadRanges`）のスナップショットを積み、ROLLBACK TOで戻す。SERIALIZABLEの読み取り足跡（`Reads`）だけは戻さない。
  構文と意味は[`sql-reference.md`](sql-reference.md)のSAVEPOINTの節、
  守る条件と担保は[`invariants.md`](invariants.md)のINV-82を参照する。
- `SessionOptions.MaxSnapshotAge`が0以上なら、明示transactionの
  `LastCommitSeqNo - Snapshot.SeqNo`が上限を超えたとき、
  閉じる文（COMMIT / ROLLBACK）以外は`CapacityError`になる。
  検査は`SessionExecExclusive.runExclusiveLoop`の文境界で行い、`ROLLBACK`は常に受け付ける。
- BEGIN以降のSELECT / DMLは接続ローカルの`TxnState`だけを更新し、
  ホストの`WriteGate`を取らない（他の接続の書き込みを待たない）。
- autocommit DMLは暗黙transactionで文全体を実行し、競合時は文全体を再試行する。
  文の実行はホストの`WriteGate`を取らず、BEGINとCOMMITだけがgateを通る。
  条件と担保は[`invariants.md`](invariants.md)のINV-83を参照する。
- COMMITがwrite-write競合または書き込みバッファの上限超過で失敗した場合は
  transactionをabortして接続をtransaction外へ戻す
  （再試行してもcommitできないため。`CommitOutcome.RolledBack`）。
- COMMITのfsyncが失敗した場合も接続をtransaction外へ戻す。
  commitは適用済みなので、
  `CommitOutcome.CommittedUnsynced`で適用済みを伝えてからエラーを返す。
- ROLLBACKはtransactionが無ければ何もしない
  （自動rollback済みでも後始末を失敗させない）。
- 複数文のバッチは文ごとに実行し、成功した文の状態だけを残す。

途中の文が失敗しても、それ以前に成功した文と明示transactionは失われない。

### 10.7同時実行制御

読み取りは不変snapshotを掴むだけなのでロックを取らない。
autocommit DMLは文の実行をホストのgateの外で行い、BEGIN/COMMITだけを短く直列化する。

| レイヤー      | 制御                                                                                                                                                                     |
| ------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| 不変レコード  | snapshot参照はロック不要                                                                                                                                                 |
| `Session`     | transaction状態と読み取り数を接続ごとに管理                                                                                                                              |
| `HostRuntime` | `ManagerGate`でBEGIN・ROLLBACK、`CommitGate`でcommitバッチ（最大64件のグループコミット）、`WriteGate`でDDL・Close・Backup・Flushを直列化。DDLは書き込みtransactionを待つ |
| `RootRuntime` | DDLの排他と、書き込み・BEGINの共有ロック（読み取りは取らない）。snapshot登録とGC境界を管理                                                                               |
| MVCC          | snapshot可視性と競合検査                                                                                                                                                 |
| keyspace      | 論理空間を接頭辞で分離                                                                                                                                                   |

SELECTだけのバッチは接続間で並行実行できる。
明示transaction内のSELECT / DMLも、autocommit DMLの文実行も、
ホストのいずれのgateも取らずに実行する。
更新は接続ローカルの`TxnState`（`Pending` / `StatsDeltas`）だけであり、
共有するManagerを進めないため、他の接続の書き込みを待つ必要がない。

ロックは用途ごとに分ける。
`HostRuntime`がホスト共有の`StateGate` / `WriteGate` / `CommitGate` / `ManagerGate` / `DdlGate`を持ち、
`SessionRuntime`が接続ごとの`StateGate` / `WriteGate`を持つ。

- `ManagerGate`: `TransactionManager`を変更するBEGIN・ROLLBACK・commit leaderの検証と採番を直列化する。
- `CommitGate`: commitバッチの実行を直列化する。DDL・Close・Backup・Flushは`WriteGate`の後でこのgateも取る。
- `WriteGate`: DDL・Close・Backup・Flushなどの保守操作を直列化する。`SessionRuntime.WriteGate`は接続内の書き込み・transaction操作・Closeを直列化する。
- `StateGate`: ライフサイクル・Readers・DdlPending・PublishGenerationを短く保護する。`SessionRuntime.StateGate`は接続ローカルの状態とreader数を保護する。

取得順序は経路ごとに決まる。DDLは`DdlGate`を最外に取り、その内側で`WriteGate` → `CommitGate` → `ManagerGate` → `RootRuntime` → `StateGate`の順に取る。
BEGINは`ManagerGate` → `RootRuntime`、commit leaderは`CommitGate` → `ManagerGate` → `RootRuntime` → `StateGate`の順に取る。
readerは`StateGate`だけを取り、その中でロック不要の`RootRuntime.Register`を呼ぶが、`RootRuntime`の読み書きロックや`CommitGate`は取らない。
`Close` / `Backup`の捕捉は`WriteGate` → `CommitGate` → `ManagerGate` → `StateGate`の順で行う。
WALのfsync待ちやL0 backpressureの待機はgateの外で行い、ほかの接続を止めない。

autocommit DMLのBEGINは`ManagerGate`、COMMITは`CommitQueue`で待機し、先頭のleaderが最大`CommitGroupMax`（64）件をまとめてグループコミットする。
明示transactionのBEGIN・ROLLBACKも`ManagerGate`、COMMITも同じcommit queueを通る。
DDL・Close・Backup・Flushは`WriteGate`と`CommitGate`で直列化する。
長い`UPDATE` / `DELETE`の走査はgateの外で進むため、他の接続の書き込みを止めない。

読み取り時はcommitted stateの捕捉とVersion pinを取得する。
捕捉は`StateGate`内で行い、同じcritical sectionで`SnapshotRegistry`へ捕捉SeqNoの`Statement`登録も行う（`HostSnapshot.enterRead`）。
登録が捕捉より先に確定するため、その後のcommitやcompactionはGC境界を捕捉SeqNo以下に保ち、間に必要な版が回収されない。
捕捉後に公開されたcommitを検出するため、pin後にホストの`Current.LastCommitSeqNo`（hostが無い同期engineでは`PublishedState.LastCommitSeqNo`）が捕捉SeqNoを超えていれば、
登録とleaseを解放してcommitted stateを取り直す。
`ActiveSnapshot`は新しい登録で下がる（非単調）ため主判定には単調増加の`LastCommitSeqNo`を使い、`ActiveSnapshot`は防御的な副条件として併用する。
高頻度のcommitで再取得が繰り返される場合は、上限（8回）で打ち切って
`StateGate`で公開世代（`PublishGeneration`）が進むのを待ち、hookなしで再捕捉する。
`WriteGate`も`CommitGate`も取らないので書き込みを止めない。
待機は`SnapshotRetryWaitMs`（50ミリ秒）で打ち切り、直前のcommitで世代が進んでいれば即座に再捕捉する
（無制限に`Thread.Yield`を回すと高頻度commit下でCPUを浪費する）。
明示transaction内の文はBEGIN時の登録を共有するため、文ごとの登録はせずVersion pinだけを取る（`acquireForTxn`）。

`DatabaseHost`は読み取りleaseの数を数え、`Close`は0になるまで待ってからストアを閉じる。
接続ごとの`SessionRuntime.Readers`は自分の読み取りしか見ないため、
他の接続が読み取り中に`SessionPool.Close` / `DatabaseHost.Close`を呼んでも
走査中のSSTableが消えないようにする。

### 10.8 DDLの排他

CREATE INDEXはテーブルを走査して索引エントリを作る。
backfill中に通常の書き込みが入ると索引の追加漏れや削除漏れが起きるため、
DDLはDBごとの`RootRuntime`で排他する。

1. `HostDdl.executeDdl`が`DdlPending`を立て、書き込みtransactionが居なくなるまで待つ
   （`DdlWaitTimeoutMs`。既定5000ミリ秒。0なら即`ConflictError`、正ならそのミリ秒数、負なら無制限）。
   待機中は新しい書き込みtransactionの開始を拒否し、読み取り専用transactionは許す。
   待機はホストの`WriteGate`を取る前に行う（書き込みtransactionのCOMMITを止めないため）。
2. `WriteGate`を取ってから排他ゲートを取得し、念のため残存transactionを確認する。
3. 索引keyspaceを後始末ジャーナル（`.drop-cleanup`）へ書く。
4. 古い索引エントリのtombstoneを作る。
5. 8192行・目安8MiBずつbackfillをコミットする。
   走査は索引列と主キーだけを復号する（`RowPrimary.scanByPrimaryKeyMasked`）。
6. カタログへ索引定義を保存し、ジャーナルから索引keyspaceを外す。
7. `DdlPending`を下ろして待機者を起こす。

`ALTER TABLE ... RENAME TO` / `ALTER INDEX ... RENAME TO`はカタログだけを更新する。
テーブル改名では暗黙UNIQUE索引も新しいテーブル名の連番へ改名し、
外部キーの`ParentTable`と統計の`Table`を追随させる。
旧名を再作成しても物理keyspaceは一意に割り当てられる。

ジャーナルはspace単位で解除する（`DropCleanup.remove`）。
DROPが別のDROPの後始末を巻き込まないようにする。
起動時はカタログに存在しないspaceだけを掃除し、
カタログに現れたspace（CREATE INDEXの保存に成功したもの）と完了したspaceをジャーナルから外す。
そのため、カタログ保存前にプロセスが落ちたCREATE INDEXの索引エントリも次回のopenで回収される。

snapshotの登録は種別（書き込み可能な明示transaction / 読み取り専用transaction / 文の実行中）を持つ。
DDLの可否は`TransactionExists`で書き込み可能な明示transactionの登録だけを見て決める。
読み取り専用transactionは書き込まないので拒否しない（GC境界には寄与する）。
読み取り（`RowReader`・SELECTのみのバッチ）は`RootRuntime`の共有ロックを取らない。暗黙transactionの書き込み文は`Engine`のtransaction無し経路で共有ロックを取る。
DDLは読み取りを待たずに実行する。
読み取りは捕捉済みのCatalogとsnapshot、Version pinで一貫性を保つ。
DDLが書き込む新しい版はsnapshotより後のSeqNoなので見えず、
DDLが不要にした版は`SnapshotRegistry`のGC境界が残す。
GC境界は種別を問わずすべての登録の最小snapshotを使う。

SELECTのみのバッチは`HostSnapshot`（`AcquireReadSnapshotWith`）がバッチのsnapshotも`Statement`種別で登録し、
`SessionExecRead.exitRead`まで維持する。
文ごとの登録はその文の実行中しかないため、
文と文の間にcommit + compactionが入るとバッチ開始時の版がGCされ得る。
バッチの登録は`Statement`種別なので、DDLは拒否せず、読み取りもDDLを待たない。

文の実行はバッチの登録を再利用する
（`ExecState.Registration`があれば`Engine`は登録を作らない）。
登録・解除が1文につき1回で済み、ストリーミングSELECT（`RowReader`）も同じ登録を引き継ぐ。
`SnapshotRegistry`はrootごとのbucketを削除しないため、
登録・解除・最小値の走査にロックを取らない。
rootの正規化は`RootKey.normalize`がプロセス内でキャッシュする。

DDL待機中・排他中は新しい書き込みBEGINを`ConflictError`で拒否する（ブロックはしない）。
読み取りはブロックしない。
DDL完了後に始まるtransactionは必ず新しいカタログを見る。

`ANALYZE`はDDLの1つだが、全表走査を排他の外で行う。
収集は読み取りsnapshot上で行い、統計の適用だけを短い`WriteGate`の内側で行う（§6.2）。
そのため`ANALYZE`の走査中も、他の接続の書き込みとDDLは進める。

列の`DEFAULT`はカタログへ`Expr.toPersistentString`の文字列で保存し、
再オープン時に`Parser.parseExpression`で復元する。
`toPersistentString`は`REAL`を小数点付きで書き、`1.0 / 2`が`(1 / 2)`に化けないようにする。
サブクエリ・実行時値・再パースで意味が変わる式、
非有限`REAL`のリテラルは`CREATE TABLE` / `ALTER TABLE ... ADD COLUMN`の時点で拒否する。
`CAST('NaN' AS REAL)`のような式は保存できる。
既定式は`CREATE TABLE` / `ALTER TABLE ... ADD COLUMN`の時点で一度評価し、
列型への変換と`NOT NULL`を満たすことを検査する（値は保存しない）。
実際の値は行を埋めるとき（INSERT / ALTER）に再評価する。

`CHECK`制約の式も`Expr.toPersistentString`で保存し、DDL時にサブクエリ不可・往復・列解決を検査する。
列レベルの`CHECK`はテーブルレベルの制約へ揃える。
`IDENTITY`は`INTEGER`列にだけ指定でき、`DEFAULT`との併用と増分0を拒否する。
`CHECK`と`IDENTITY`は`ALTER TABLE ... ADD COLUMN`では指定できない。

`ALTER TABLE`のADD / DROP COLUMNは全行を1つのtransactionで書き換える。
`ANALYZE`の統計（`RowCount * RowBytes`）が1 transactionの上限以上なら、
走査を始めずに`CapacityError`を返す。
RENAME COLUMNは行を書き換えないため対象外。

### 10.9プロセス間排他

マルチプロセスでの同時更新はサポートしない。
1つのDBディレクトリを開けるプロセスは同時に1つだけとする。

`ProcessLock.acquire`が`.rykdb.format`を`FileShare.None`で開いたまま保持し、`RowStoreOpen.openStore`はそれを利用する。
別プロセスから開く場合も同じプロセスから二重に開く場合も`IoError`になる。

WALとMANIFESTはプロセス間排他を持たない。
排他がなければ複数プロセスのmemtableとWALが競合し、データを壊し得る。

クラッシュ再現テストだけはinternalの再取得APIで二重オープンを再現する。

### 10.10放棄されたtransactionの回収

接続がCloseされずに捨てられたtransactionは二度とcommitできない。
放置すると`TransactionManager.Active`に残り、
`activeSnapshot`が下がって`LastCommitted`が以後のcommitのキーを保持し続ける
（メモリリーク）。

- `RegistrationLease`のfinalizerはsnapshot登録を外し、
  未解放なら`HostRuntime.Abandoned`へ`TxnId`を通知する。
- finalizerはキューに積むだけで、`WriteGate`などのロックを取らない。
- 次の書き込み（`HostRuntime.serialized`）が`WriteGate`の内側でキューを回収し、
  `TransactionManager.abortId`で`Active`から外してmanagerを公開する。
- 回収は書き込みのほか、読み取りのsnapshot取得（`HostSnapshot.enterRead`）でも行う。
  書き込みが続かないワークロードでも`Active`とGC境界に古いsnapshotが残らない。
- `abortId`は冪等で、既にcommit/abort済みのTxnIdは無視される。
- 明示的に解放済みのリースでも、最後のハンドルを解放した後のfinalizeで`TxnId`がキューへ積まれることがある。`abortId`は冪等なため無害である。

## 11. ストレージ層

`StorageEngine`がLSMツリー1本を公開する。
`RowStore`は`IStorageEngine`経由でmemtable・SSTable・WAL・Version・compactionへアクセスする。

既定値は次のとおりである。

| 項目                 |      既定値 |
| -------------------- | ----------: |
| memtable上限         |       64MiB |
| Bloom filter誤検出率 |          1% |
| レベル数             | 7（L0〜L6） |

`SessionOptions`のストレージ設定は、圧縮方式（既定`Deflate`）、ブロックキャッシュ上限（既定16MiB）、
クラッシュ保証（既定`ProcessCrash`）、background flush（既定有効）、
compaction workerの起床間隔（既定1000ms）とレート上限（既定無制限）、
L0のslowdown/stopしきい値（既定無効）である。

### 11.1 Memtable

memtableは永続Treapである。
全順序は「キー昇順、同一キーはSeqNo降順」である。

永続スキップリストは挿入パスをコピーする際にlevel 0の鎖とheadの更新を正しく処理しづらいため、Treapを使う。
Treapは挿入パスのノードを明示スタックに積み、引き返しながら再構築する。

優先度は乱数ではなく、キーとSeqNoをハッシュした決定的な値で決める。

走査は左→自身→右を作業リストへ積む遅延`Seq`で行い、余分なメモリは木の高さ分だけである。
ポイント検索は`rangeScan`ではなく`getVisible`でO(log n)とする。

background flushが有効な場合、上限を超えたactive memtableは`FrozenMemtable`として`PublishedState`へ移し、
新しいactive memtableへ切り替える。
読み取りはactiveと凍結memtableを同じキー順マージへ含め、ポイント検索でも両方から最新の可視版を選ぶ。
workerは凍結memtableをSSTableへ書いてMANIFESTへ反映し、`Frozen`からの除去とVersion更新を同じCASで公開する。
`Session.Flush()`と`Close`は凍結分を古い順に同期flushする。

### 11.2 SSTable

SSTableはブロック単位の形式である。

```text
[Block 0][Block 1]...[Block N-1]
[Meta block]
[Bloom filter]
[Index block]
[Footer v6 or v7]
```

ブロック内のエントリは直前エントリとの共通接頭辞を共有する。

```text
entry =
  shared varint
  nonShared varint
  valueLen varint
  keyの非共有部分
  value

[entry]*
[block checksum:4]
```

v7のデータブロックは外側に`[codec:u8][uncompressedLen:varint][payload]`を持ち、
内側の`[entries][crc32c]`は従来と同じである。
codecは0=無圧縮、1=Deflate、2=Brotliで、`SessionOptions.BlockCompression`が既定値を決める（既定はDeflate）。
伸縮しないブロックは無圧縮で保存する。
展開長・伸縮比率・実長の検証に失敗した場合は`CorruptionError`にする。
v7リーダーはv6も読める。

ブロックは128エントリを目安に分割する。
チェックサムはCRC32C（slicing-by-8）である。

書き出し（`SstWriter.writeToWithCompression`）は入力の`seq`を1回だけ列挙し、
ブロックとBloom filterを同時に構築する（キー列を溜めない）。
Bloom filterのビット数は`expectedEntries`の見積りから決める。
実件数がこれを超えてもfalse negativeは出ず、誤検出率が上がるだけである。

| 項目         | 内容                                                           |
| ------------ | -------------------------------------------------------------- |
| Footer       | magic、version、maxSeqNo、各セクション位置、件数、チェックサム |
| Bloom filter | 件数と誤検出率からmとkを決定、double hashing                   |
| Index        | ブロックごとの最終キー、オフセット、長さ                       |
| Meta         | 最小キー、最大キー                                             |
| ポイント検索 | Bloom filter、Indexの二分探索、該当ブロック                    |

`SstReader.openPartial`はFooter・Meta・Bloom filter・Indexだけを読み込み、
データブロックは必要になったときだけ開く。
読み取りは`SstReadInfo.Cache`に紐づく`BlockCache`（パスとブロックオフセットのキー）を経由し、
容量超過時はFIFO近似で古いブロックを追い出す。
キャッシュは正しさに依存せず、容量0で無効になる。

IndexはmetadataChecksumで守られるが、チェックサムごと作り直されたファイルに備え、
open時に「各ブロックの範囲がfooterStart以内・重なりなし・`LastKey`が昇順」と
「`MaxSeqNo`非負・`EntryCount`と索引の有無の一致」を検証し、
違反は`CorruptionError`にする。
ブロックを読むときは「ブロック内のキーが昇順・先頭キーが前ブロックの`LastKey`以上」も検査する
（同一キーの複数版は許す）。
ポイント検索の走査も同じ順序検査をする
（壊れた索引が二分探索・範囲読みの前提を壊し、静かな誤答やブロック長の巨大割当になるのを防ぐ）。

- ポイント検索は通常1ブロックだけ読む。
- 範囲検索は最大8ブロックをまとめて読む。
- compactionは値を復号せず、値本体のスライスだけを渡す。

ポイント検索の順序は次のとおりである。

1. Bloom filterで存在し得ないか判定する。
2. Index blockの`LastKey`を二分探索する。
3. 該当ブロックを読み、可視版を探す。
4. 可視版がブロック末尾にない場合のみ、同じキーを含む次のブロックを読む。

複数キーのポイント検索（`StorageEngineRead.getManyMasked` / `SstLookupMany.lookupManyMasked`）は、
キーを開始ブロックでグループ化し、同じブロックに入るキーをブロック1回の読みで解決する。
ミスしたキーは候補ファイルの順に次のファイルへ進める。

SSTable全体のチェックサムは持たない。
実際に読んだブロックとFooter・Meta・Bloom filter・Indexのチェックサムだけを検証する。

`StorageEngine.openDatabaseWithOptions`（実装は`Recovery.recoverWithSyncWithHook`）は起動時にSSTableのデータブロックを読まない。
次のSeqNoはFooterの`maxSeqNo`から復元する。

`limit > 0`の走査は可視かつ非tombstoneのエントリをlimit件返した時点で終了する。
後続ファイルの破損は到達しない限り検出しない。
limitの終端はマージの途中で打ち切るため、`EngineScan`がその場でソースの走査を閉じる
（`ScanScope`を持たない呼び出しでもFileStreamを残さない）。

走査はtombstoneを返さない。
ポイント検索は最新版が削除なら`Value = None`を返し、`RowStoreScan.getAtMasked`がNoneにする。

### 11.3 VersionSet

`Version`は各レベルのファイル集合を不変スナップショットとして保持し、
ファイル追加・削除は新しい`Version`を返す。

`FileMetaData.mightContain`は最小キーと最大キーで粗く枝刈りする。
ポイント検索では、L0はキー域が重なるため範囲内の全ファイルを番号降順で並べ、
L1以降は最小キーの二分探索で候補を絞る。

`VersionEdit`は変更履歴で、MANIFESTへ直列化する。
復旧時は`NextFileNumber`をディスク上の最大番号+1へ進める。
巻き戻すとファイル名とSSTableを再利用してデータを上書きする可能性がある。

レベル容量は次のとおりである。

| レベル |                      容量 |
| ------ | ------------------------: |
| L0     | 4ファイルでcompaction開始 |
| L1     |                     10MiB |
| L2     |                    100MiB |
| L3     |                      1GiB |
| L4     |                     10GiB |
| L5     |                    100GiB |
| L6     |                      1TiB |

### 11.4 MANIFEST

MANIFESTは`CURRENT`の2スロット（A/B）と世代ごとの`MANIFEST-xxxxx`からなる。

```text
CURRENT.A         有効なMANIFEST名 + CRC
CURRENT.B         有効なMANIFEST名 + CRC
MANIFEST-000001   VersionEditの履歴
```

`CURRENT.A`と`CURRENT.B`のうち、CRCが正しく有効なスロットのうち最も新しいMANIFESTを指す方を有効とする（スロットの世代順ではない）。
一方が壊れていても他方から復旧できる。

MANIFESTレコードはCRC32Cと`VersionEdit`本体をBase64化した1行で構成する。
途中の壊れたレコードは`CorruptionError`になる。
末尾の不完全な行だけはクラッシュ時の追記として読み飛ばす。

MANIFESTが4MiBを超える場合は現在のVersion全体を新しいMANIFESTへスナップショットする。
成功してから有効でない方の`CURRENT`スロットへ新しいMANIFEST名とCRCを書いてfsyncする。
renameを使わないため、CURRENTの耐久性はrenameに依存しない。
ディレクトリ同期は常に`IStorageSync.SyncDirectory`を呼ぶ。既定のBCLバックエンドではno-opであり、電源故障向けバックエンドでのみ実際にfsyncする。

古いMANIFESTはすぐには削除しない。
起動時に最新4世代を残し、それより古いMANIFESTとそのMANIFESTだけが参照するSSTableを回収する
（`ManifestGC.collectGarbageWithSync`）。
どのMANIFESTからも参照されないSSTableは削除せず`.orphans/`へ退避する。
退避時にmtimeを退避時刻へ更新し、7日を過ぎたものは起動時に回収する（`Recovery.recoverWithSyncWithHook`）。

通常追記では、末尾が改行で終わっていない場合は最後の完全な行まで切り詰めてから追記する。

MANIFESTローテーションは追記前に行う。
失敗時は元のMANIFESTが有効なまま残り、進行中の変更が反映されていないと判断できる。

ローテーション成功後にWALの切り替えが失敗しても、新しいMANIFEST番号をengineへ返す。
古い番号のまま次の追記へ進むと`CURRENT`の指さないMANIFESTへ書いてしまい、
再オープンでそのSSTableがVersionから消える（データ損失）。
`Manifest`の追記は対象ファイルが存在しない場合、
空ファイルを作り直さず失敗を返し、公開層が`NotApplied`へ変換する（番号の陳腐化を検出する）。

### 11.5 WAL

WALはページイメージではなく論理更新を記録する。

```text
Begin(txnId)
Batch(txnId, entries)
Commit(txnId)
Abort(txnId)
```

WAL v2のファイルは先頭に16バイトのヘッダー（magic・version・header CRC）を持つ。
各フレームは`payloadLength`・payload CRC・ヘッダーCRC・payloadで構成する。

- ファイルヘッダーが途中で切れている → 書きかけのWALとして扱い、フレームを読まない。
- ファイルヘッダーのCRC不一致 → `CorruptionError`。
- フレームヘッダーが途中で切れている → torn writeとして切り詰める。
- フレームヘッダーのCRC不一致 → `CorruptionError`（長さ破損をtorn writeと誤認しない）。
- payloadが途中で切れている → torn writeとして切り詰める。
- payloadのCRC不一致、未知タグ、破損payload → `CorruptionError`。

追記はフレームごとに行う。
全フレームをメモリ上で結合しないことで、大きなtransactionのピークメモリを抑える。

起動時はWALをストリーミングで読み、`Commit`まで到達したBatchだけをmemtableへ再生する。
`Abort`と未コミットのBatchは捨てる。

複数keyspaceにまたがる更新も1つのBatchへ入れる。
commitのfsyncはグループ化し、待機中のcommitは最大WAL位置まで登録して
先頭の待機者が1回だけ`IStorageEngine.SyncWal`（`Wal.syncWithBackend`）する。

flush後のWAL rotateは新しいWALを作成するだけで旧WALを削除しない。
旧WALは新しいWALやSSTableの名前が失われたときの復旧元として残す。

起動時は残っているWALをすべてファイル番号順に再生し、
復旧済みVersionのSSTableに含まれるSeqNo以下のエントリは適用しない。
最新3本を残し、SSTableに反映済みの古いWALを起動時に回収する。
新しいWALの作成に失敗しても旧WALとengineの位置が残るため、次のwriteで回復できる。
SSTable書き出し→MANIFEST追記→WAL rotateの順序と失敗時の扱いは`Flush.flushWithOptions`に集約する。
flushの失敗は`StorageRuntime.LastFlushError`に残す。

### 11.6 Compaction

compactionは次の手順で行う。

1. 超過レベル`L`を選ぶ。
   L0はファイル数、L1以降はバイト数の超過度（比）が最大のレベルを選ぶ（同点なら小さいレベル）。
   最小レベル固定だとL0が常に閾値超えのときL1以降が飢餓するためである。
2. `L`の先頭から最大32ファイルをseedにする。
3. `L`と`L+1`でキー域が重なるファイルを閉包で追加する。
4. 部分読みの`SstScan`でブロックをk-way mergeする。
5. 同一キーの版をSeqNo降順でまとめながらGCする。
6. snapshotが必要な版だけを残し、捨てる版は件数だけを数える
   （ホットキーの版数でメモリが増えない）。
7. 約4MiBを目標にキーの切れ目で出力ファイルを分割する。
8. MANIFESTへ出力を記録する。
   入力ファイルはすぐには削除せず、次の起動時の検証後に回収する。

入力の削除を遅らせるのは、
出力のファイル名が電源断で失われたときに前のVersionへロールバックして入力から復旧するためである。
古いMANIFESTが入力を参照している間は`.orphans/`へも退避しない。

L0はキー域が重なるが、L1以降は1ファイル=1キー域である。
出力は入力外のキー域と重ならないため、既定の最下位レベルでのtombstone回収が安全である。
`DropTombstonesBelowLevel`を上げると上位レベルでも回収するが、その場合は上位レベルの旧版を確認せずデータが復活し得る。

GCはエントリ単位で行う。
ファイル単位の最大SeqNoだけを基準に古い版を捨てない。

| 状態                              | 処理                                                                 |
| --------------------------------- | -------------------------------------------------------------------- |
| 同一キーの最新版                  | 常に残す（回収対象レベルのtombstoneを除く）                          |
| 古い版で`SeqNo > ActiveSnapshot`  | 残す                                                                 |
| 古い版で`SeqNo <= ActiveSnapshot` | 古いsnapshotが参照し得る1版だけ残す                                  |
| 最新版が`ActiveSnapshot`以下      | より古い版は全て捨てる                                               |
| tombstone                         | 出力レベルが回収しきい値（既定は最下位レベル）に達したときだけ捨てる |

MANIFESTへ反映する前にクラッシュして残った出力ファイルは孤児として扱い、削除せず`.orphans/`へ退避する。

### 11.7バックグラウンドcompaction

`Session.OpenWith`はフラッシュ後のcompactionをバックグラウンドworkerで行う。
テスト・ベンチ用の`Session.OpenWithSync`はbackground workerを持たず、write時に同期flushだけを行う
（compactionは自動では行わない。テストから`StorageEngineWrite.maybeFlush`を直接呼ぶ）。
workerは既定でcompaction worker 1本と凍結flush worker 1本であり、`CompactionWorkers`が2以上ならcompaction workerを追加する。
`CompactionIntervalMs`（既定1000ms、0で無効）ごとに周期起床する。
workerは`TaskCreationOptions.LongRunning`で専用スレッドへ起動し、スレッドプールの空きに依存しない。

バックグラウンド化の目的はユーザースレッドがcompactionの完了を待たないことにある。
ディスク処理の合計量は減らないが、p95とtail latencyを抑える。

`VersionCoordinator`はMANIFEST反映済みの`PublishedState`、ファイルごとのpin/retired状態、worker状態を保持する。
MANIFEST・SSTable・compactionは直接操作せず、`CoordinatorStorage`の`ApplyManifest` / `OpenManifest` / `CompactReserved` / `CompactForce` / `HasForceJob` / `DeleteOutputs` / `DeleteFile`を使う。
MANIFEST追記の結果（`Applied` / `NotApplied` / `Unknown`）の扱いは`CompactionInstall.apply`に集約し、
テスト用の`StorageEngineWrite.maybeFlush`経由の同期compactionも同じ関数を使う（Unknownの再オープン判定を両経路で共有する）。
ディスク実装は`CoordinatorStorage.disk`が`StorageEngine` / `Manifest` / `Compaction` / `CompactionJobs`へ委譲する。
テストで走査やMANIFEST適用を差し替えるときは、`RowStoreOptions.CoordinatorStorageFactory`で`CoordinatorStorage`を組み立てる。
この分離により、`VersionCoordinator`のテストはfake storageでディスクI/Oなしに実行できる。
MANIFESTの再オープンは`CoordinatorStorage`の`openManifest`（`ManifestOpen.openVerifiedWithSync`）を使い、参照SSTableの存在を検証する。

MANIFEST追記とVersion公開は`installGate`で直列化し、ファイル番号は単一セルのCASで予約する。

SELECTのみのバッチごとにVersionをpinする。
pinはVersion単位の参照数で管理し、最初のleaseはファイル数に比例するが、
同じVersionへの2回目以降のleaseはO(1)でファイル数に比例しない。

走査は`SstScan`自身がVersionのleaseを持ち、Sessionのread leaseより長く保持してもcompactionにファイルを消されない。
正常終了時は`ScanScope`から登録が外れる。
`SstScan.withResource`は返す継続すべてに同じ後始末を付け、
自然終端・破棄・エラーのどこで止まってもleaseを1回だけ解放する。
point lookupは`RowStoreScan.getAtMasked`が短いVersion leaseを取り、ファイル削除と競合しない。

leaseのpin / releaseはCASだけで完結し、MANIFEST追記の`installGate`を取らないため、
index lookupが行ごとに走ってもロック競合しない。
SELECTバッチの`AcquireCall`も`installGate`を取らない。
状態を読んでpinし、同じ状態のままか（参照等価）を確かめてから使う。
installは「publish → retire」の順なので、pin後に状態が変わらなければファイルは消えない。
変わっていれば解放してやり直す（flushは`installGate`を保持するが、SELECTは待たない）。

transaction内の文とcommit leaderは実行前に`RowStoreScan.acquireSnapshot`で最新Versionへ載せ替え、
文の実行中はleaseでpinする。BEGIN自体はsnapshotを取得・pinしない。
`install`はcoordinatorのVersionだけを進め、確定状態の`RowStore`は最後のcommit時点のVersionを指したまま残る。
載せ替えないと次のDMLの走査がcompactionの`retire`と`sweep`で削除済みのファイルを開いてしまう
（`HostRuntime.serialized`が防ぐ）。
workerはinstall後に入力ファイルをretireし、refcountが0になったファイルだけ削除する。

compactionの失敗は`LastCompactionError`に残し、
次のwrite（flushが起きなくても）、周期的起床、または明示的な`Signal`で再試行する。
失敗時の再試行は指数backoffで間隔を広げる。Signalで起床してもエラーが残る間はbackoffを続け、起動間隔へ戻るのはエラーが解消したときである。
compaction出力は`CompactionBytesPerSecond`で平均レートを制限できる。
L0ファイル数は`L0SlowdownThreshold`で書き込みを待たせ、`L0StopThreshold`で`CapacityError`にする。
slowdownの待機はcommit/DDLが`WriteGate`を取る前に行い、stopの拒否は書き込みの内側で返す。
失敗してもMANIFESTの状態とファイル番号は巻き戻さない。

`CompactionWorkers`（既定1）が2以上ならcompaction workerを複数起動し、独立した入力を並列にcompactionする。
各workerは候補の入力ファイル番号を`ConcurrentDictionary`で予約し、予約済みを除いたVersionからジョブを選ぶ。
予約は単一workerでも行う（SQLの`VACUUM`と入力を共有しないため）。
`VACUUM`（[sql-reference.md](sql-reference.md) §10.8）は`HostMaintenance.vacuum`がflushした後、`VersionCoordinator.Vacuum`で
`CompactionPolicy.chooseForceJob`（閾値に関係なく上のレベルから選び、L6だけ残ればL6の自己compaction）を繰り返し適用し、
`installGate`と予約をworkerと共有する。
同じVACUUM実行で作った最下位の出力は選び直さない（他のファイルを順に処理する）。
予約競合と並行installによるスキップは1ミリ秒おきに最大5秒待って再試行する。
installに失敗した場合（MANIFEST失敗）は`VACUUM`がエラーを返す。
VACUUMは`WriteGate`を保持して他の接続の書き込みをブロックする。
installは`installGate`下で、削除対象を除く同レベルの既存ファイルと出力のキー範囲が重ならないことも検査し、
重なる場合はinstallをスキップして出力を削除する（L1以降の非重複不変条件を守る）。

凍結memtableのflushはcompaction workerから分離した専用workerが担う。
SSTable書き出しは`installGate`の外で行い、SSTable名と位置を確定してから
`installGate`内でMANIFESTへ反映する。
`MaxFrozenCount` / `MaxFrozenBytes`で凍結memtableの量に上限を置き、
上限時は`WaitForWritePressure`でflush完了を待ち、`CheckWritePressureNonBlocking`は`CapacityError`を返す。
commit側の`Frozen` / `ActiveSnapshot` / `LastCommitSeqNo`の公開は`installGate`を取らずCASで行う
（compactionのMANIFEST適用中もcommitを待たせない）。
installをスキップしたときのGC境界は`min current.ActiveSnapshot oldestNow`で下げ、commitの公開と競合しても戻さない。
`Frozen`の除去とVersion更新は同じ公開更新で行い、古い読み取りがVersionだけ新しく
なって凍結分を失う状態を作らない。

Closeは次の順で行う。

1. 読み取りleaseの排出を待つ。
2. `DurabilityMode`に応じたWAL同期（`SyncOnClose`）を行う。
3. activeなtransactionを中断する。
4. compaction workerと凍結flush workerを停止してjoinし、最新の`PublishedState`をengineへ反映する。
5. 凍結memtableとactive memtableを古い順にflushし、engineのcloseでWALを再度同期する（削除は次の起動時の復旧検証後に回す）。
6. ProcessLockを解放する。

停止確認は出力ファイル境界に加えて、同一キーグループを畳む途中の`gather`でも行う。
巨大な1ブロックの読み取り中だけは待つ。

キャンセルは`pump`・`nextGroup`・`gatherGroup`の各所で確認する。
巨大な出力ファイルや長いブロック読み取り中のcloseは待つ可能性がある。

### 11.8 ストレージ保全API

`Session`は運用・検証用に`Flush()` / `StorageDiagnostics()` / `Verify()`と`BackupTo()`を公開する。
`Backup.restoreFrom`は`Session`のメンバではなくモジュール関数である。
いずれも確定状態だけを扱い、未commit transactionを変更しない。
`BackupTo`はflushしてVersionをpinし、確定済みVersionのSSTableに加えて新しいMANIFEST / CURRENTスナップショットと`.rykdb.format`を書き出す。
`Backup.restoreFrom`は一時ディレクトリでDBを開いて全ブロックを検証してからrenameし、
バックアップ先・リストア先が既に存在する場合は拒否し、失敗時は一時ディレクトリを消す。
APIの詳細は[`sql-reference.md`](sql-reference.md)の11.3ライブラリAPI、
守る条件と担保は[`invariants.md`](invariants.md)のINV-85 / INV-88を参照する。

## 12. データフロー

### 12.1読み取り

```text
SQL文字列
-> Lexer
-> Parser
-> Engine.runSelect（Plan.runSelectがBinder / PlanBuilder / PlanExecでOpを組み立てる）
-> Op
-> 結果行
```

ポイント検索の候補ファイル順はmemtable、L0の新しい順、L1以降はレベル順である。
範囲走査はmemtableと全レベルのファイルをキー順にk-way mergeする。
memtableがすべて空で候補ファイルが1本のときは、`EngineScan`がmergeを使わず単一ソース経路で読む。
Bloom filterと最小キー・最大キーの比較で候補ファイルを枝刈りする。

### 12.2書き込み

```text
1. EngineがDMLをTransactionへ変換する
2. Transaction.Buffersへ行と索引を積む
3. COMMIT時に競合検査とSeqNo採番を行う
4. 全keyspaceのエントリを単一WriteBatchへまとめる
5. WALへBegin/Batch/Commitを追記する（deferred）
6. Memtableへ適用する
7. グループコミットのleaderがWAL位置までfsyncする
8. memtableが上限を超えたらflushしてL0へ出力する（background flush有効時は凍結してworkerへ任せる）
9. レベルが閾値を超えたらcompactionする（background modeではworkerへのシグナル。同期modeでは自動compactionしない）
```

memtableが上限未満ならflushしない。

flushやcompactionの失敗はCOMMIT自体を失敗させない。
memtableを保持して次回再試行するか、flush後のengineとcompactionエラーを別々に返す。

### 12.3 DBを開くとき

```text
Session.OpenWith
-> DatabaseHost.openWithBackgroundWithOptions
-> RowStoreOpen.openStoreWithBackgroundOptions（ProcessLock取得・レイアウト検証・VersionCoordinator作成）
-> MANIFESTを復元（欠落があれば有効な旧Versionへロールバック）
-> MANIFESTのGC・孤児の退避と掃除・Versionのhydrate
-> WALを再生（末尾切り詰め・古いWALの回収・ディレクトリ同期）
-> Catalogをロードし、TransactionManagerへ採番をseedする
-> 未完了DROPを復旧（失敗してもopenは止めない）
-> TransactionManagerへ採番を再seedし、バックグラウンドworkerを開始
-> DatabaseHostを作成
```

保持中のどのMANIFESTからも参照されないSSTableだけを孤児として`.orphans/`へ退避する。
現行VersionのSSTableが欠落していれば有効な旧Versionへロールバックし、どの候補も有効でなければ`CorruptionError`になる。

### 12.4 DBを閉じるとき

`Session.Close`は実行中の読み取りが終わるまで待ち、接続のtransactionをrollbackする。
`SessionPool.Close` / `DatabaseHost.Close`も、全接続の読み取りleaseが0になるまで待ってから閉じる。
所有者のSessionは続けて`DatabaseHost.Close`を呼び、
読み取り排出・WAL同期・transaction中断・worker停止とjoin・memtableのflush・engine closeでのWAL再同期・ProcessLockの解放を行う
（WALの削除は次回起動時。詳細は§11.7）。

Close後のExecute・BEGIN・COMMIT・ROLLBACKはエラーになる。
閉じたDBでの読み取り専用transactionのROLLBACKとCOMMITは、いずれもローカルを閉じてからエラーを返す
（書き込みtransactionのCOMMITはローカルを閉じずにエラーを返す）。
`CommitOutcome.RolledBack`としてローカルを閉じるのは、開いているホストでのcommit失敗時と
閉じたホストでの読み取り専用COMMITである。
二重Closeはno-opである。

## 13. ファイルレイアウト

```text
<root>/
├── .rykdb.format
├── .drop-cleanup（書き込み中は.drop-cleanup.tmp）
├── MANIFEST-000001（最大4世代を保持）
├── CURRENT.A
├── CURRENT.B
├── 000002.wal（最新3本を保持）
├── 000003.sst
├── 000004.sst
└── .orphans/
```

| ファイル                  | 役割                                      |
| ------------------------- | ----------------------------------------- |
| `.rykdb.format`           | レイアウト版とプロセス間ロック            |
| `.drop-cleanup`           | 未完了DROPの後始末対象（完了時だけ消す）  |
| `MANIFEST-xxxxx`          | VersionSetの変更履歴                      |
| `CURRENT.A` / `CURRENT.B` | 有効なMANIFEST名とCRC（2スロット）        |
| `xxxxx.wal`               | 論理ログ                                  |
| `xxxxx.sst`               | データファイル                            |
| `.orphans/`               | MANIFEST非参照ファイルの退避先（7日保持） |

旧形式のDBは開けない。
`.rykdb.format`の内容が現在の形式（`rykdb-prefixed-v2`）以外なら`CorruptionError`になる。
空なら新規DBとして現在の形式を書き込む。

`.drop-cleanup`は後始末が完了したときだけ消す。
カタログ保存が失敗しても消さない（WALのcommitだけが成立した場合、再起動後のカタログは削除済み）。
復旧時の後始末に失敗してもopenは止めず、ジャーナルを残して次のopenで再試行する
（壊れたジャーナルを読めない場合も同じ）。

## 14. インターフェース層

CLI、TCPサーバ、ライブラリは原則として`Session`または`SessionPool`を経由する。
例外は`Backup.restoreFrom`であり、`Session`を経由せず直接ストアを開閉する。
`DatabaseHost`、`TxnState`、`ExecState`は公開境界の外側にある。

### 14.1ライブラリAPI

公開APIは`Session`、`SessionPool`、`SessionOptions`、`RowReader`、
`StorageDiagnostics`、`StorageVerifyReport`、`TransactionDiagnostics`、`DiagnosticsSnapshot`、`BackupReport`、
`Observability`、`LogEntry`、`SessionConfig`に加え、境界型の`DbError`・`StatementResult`・`SqlValue`・`IsolationLevel`・`DurabilityMode`・`BlockCompression`・`DurabilityProfile`・`Backup`・`OperationKind`を含む。
使用例は[README](../README.md)の「ライブラリAPI」を参照する。

- `SessionOptions`で結果上限・作業メモリ・ソートバッファ・退避先を指定できる（既定値は§7.3）。
  `Decorrelate = false`で相関サブクエリのdecorrelationを無効化できる
  （診断・A/B用。結果は変わらない）。
  `ANALYZE`の進捗通知（`OnAnalyzeProgress`）と、全実行の既定キャンセル（`Cancel`）も指定する。
  `DurabilityMode`（`Full`既定・commitごとにfsync / `Normal`・Closeで同期 /
  `Off`・fsyncしない）と`CommitBatchDelayMicros`（既定0、グループコミットの待ち時間）も指定する（§10.5）。
  memtable上限とcompaction形状は`MemLimitBytes`（既定64MiB）・`L0CompactionTrigger`（既定4）・
  `MaxLevelBytes`（L0..L6の7要素）・`OutputFileTargetBytes`・`MaxCompactionInputFiles`で指定する。
- `SessionConfig`は設定ファイル（フラットなJSON）と`RYKDB_*`環境変数から`SessionOptions`を作る。
  キーは設定可能な28キーのcamelCase名（例: `memLimitBytes`）、環境変数は`RYKDB_` + UPPER*SNAKE
  （例: `RYKDB_MEM_LIMIT_BYTES`）。`cancel`・`onAnalyzeProgress`・`observability`・`durabilityProfile`は設定ファイルから指定できない。
  未知のJSONキーと型不正はエラー。未知の`RYKDB*\*`環境変数は無視する。
  優先順位は環境変数 > 設定ファイル > 既定値。
- `Execute(sql, cancel)` / `TryOpenReader(sql, cancel)`は呼び出し単位のキャンセルトークンを受け取る
  （キャンセル可能な場合にだけ`SessionOptions.Cancel`より優先。§7.2「キャンセルとタイムアウト」）。
  パラメータ付きの`Execute(sql, parameters[, cancel])` / `TryOpenReader(sql, parameters[, cancel])`もある
  （`parameters`は`SqlValue array`と名前付きの`Map<string, SqlValue>`の両方、どちらも`cancel`付き版がある）。
- `TryOpenReader`は単一SELECTを1行ずつ読み、結果上限を適用しない。
  複数文・非SELECT・空SQL・明示transaction中ではリーダーを作らず`Ok None`を返す（呼び出し側は`Execute`へフォールバックする）。
- `Execute`は複数文を順に実行する。結果を返す文が1つだけならその結果、それ以外は`RowsAffected`の合計を返す。
- `RecoverDurability()`はfsync失敗を回復する（§10.5）。`Full`モードで失敗位置が分かっている場合にだけfsyncし直し、`Normal` / `Off`では成功のno-opになる。
- `Flush()`は確定済みmemtableをSSTableへ明示的にflushする（SQLの`CHECKPOINT`と同じ）。
- `VACUUM`（SQL）はflushする。background modeでは閾値に関係なく全レベルを強制compactionして古い版とtombstoneを回収し、期限切れの孤児も回収する。同期modeではflushだけを行う
  （[sql-reference.md](sql-reference.md) §10.8）。
- `StorageDiagnostics()`はレベル構成・memtable・凍結memtable・WAL・compaction状態の診断値を返す。
- `Diagnostics()`は書き込みtransaction数・snapshotの古さ・競合履歴・範囲競合検査の走査キー数・再取得/commit/競合/DDL待機の回数を返す。
- `DiagnosticsSnapshot()`は両診断を1つの取得時刻でまとめたもの（進行中読み取り数・ディスク使用量・直近のflush/compaction成功時刻を含む）。
- `SessionOptions.Observability`で運用観測を設定する（`Meter`名`RykDb`への記録と構造化ログコールバック。既定はログなし）。
  commit / commit_conflict / flush / compaction / backup / verify / ddl / analyze を記録し、
  backgroundのflush・compactionもworkerから記録する。
  構造化ログのコールバックは`CommitGate`・`ManagerGate`の外で呼ぶ。
- `Verify()`は現行Versionの全SSTableの全データブロックを検証する（読み取り専用・修復なし。§11.8）。
- `BackupTo()`はflushしてVersionをpinし、確定済みVersionのSSTableと新しいMANIFEST / CURRENTスナップショット・形式マーカーをコピーしてオンラインバックアップを作る。バックアップ先が既に存在する場合は拒否する（§11.8）。
- `Backup.restoreFrom()`はバックアップを一時ディレクトリで検証してからリストアする。リストア先が既に存在する場合は拒否する（§11.8）。

### 14.2 CLI REPL

```bash
dotnet run --project src/RykDb.Cli -- ./mydata
dotnet run --project src/RykDb.Cli -- -f script.sql ./mydata
dotnet run --project src/RykDb.Cli -- --config rykdb.json ./mydata
```

`--config`で設定ファイル（JSON）を読み、`RYKDB_*`環境変数で上書きできる（§14.1）。
ファイル実行は`-f` / `--file`の両形式を受け付ける。未知の`-`始まりの引数は無視される。

対話モードには`.tables`・`.schema`・`.indexes [テーブル]`・`.stats`・`.flush`・`.verify`・
`.backup <dir>`・`.restore <src> <dst>`・`.begin`・`.commit`・`.rollback`・`.help`・`.exit`・`.quit`がある。
`.schema`は`SHOW CREATE TABLE`、`.indexes`は`SHOW INDEXES FROM`を実行する。
`.stats`は`DiagnosticsSnapshot()`、`.flush`は`Flush()`、`.verify`は`Verify()`を実行する。
`.backup`は`BackupTo()`、`.restore`は`Backup.restoreFrom()`を実行する（§11.8）。
通常のSELECTは`TryOpenReader`で1行ずつ表示する。
ファイル実行は最初のエラーで終了する。

### 14.3 TCPサーバ

```bash
dotnet run --project src/RykDb.Server -- -p 7090 -a 0.0.0.0 ./mydata
dotnet run --project src/RykDb.Server -- --config rykdb.json --max-connections 128 ./mydata
```

`-a` / `--address`は待ち受けアドレスで、省略時は`127.0.0.1`になる。`-p` / `--port`はポートで、省略時は7090である。
`--config`は設定ファイル（JSON）、`--max-connections`は同時接続数の上限（0で無制限）を指定する。
サーバは1接続1Taskで処理する。
全接続で1つの`SessionPool`を共有し、接続ごとに専用の`Session`を作る。

停止時は受付を止めて接続を閉じる前に、接続が共有するキャンセルトークンをキャンセルする。
実行中の走査は`Cancelled`で終わる。ハンドラの終了は最大10秒待ち、タイムアウトしても`SessionPool.Close`する
（キャンセルしないと、長い走査が終わるまでCloseが待ち続ける）。

応答形式は次のとおりである。

| 応答                        | 意味                                                                                                           |
| --------------------------- | -------------------------------------------------------------------------------------------------------------- |
| `OK <行数>`                 | 成功（列なし: DML/DDL等）                                                                                      |
| `OK <行数>\t<列名>,...`     | 成功（列名はカンマ区切り・パーセントエンコード）                                                               |
| `STREAM\t<列名>,...`        | ストリーミングSELECT開始（列名はカンマ区切り・パーセントエンコード）                                           |
| `ERR <コード> <メッセージ>` | エラー（`DbError`はコード`RYKDB_*`付き。内部コマンドの失敗はコード無しの`ERR <メッセージ>`。旧形式も受理する） |
| `END`                       | ストリーム終了                                                                                                 |
| `HALT`                      | 接続終了（`.exit`。`.quit`はCLI専用）                                                                          |

`.stream <SQL>`は単一SELECTを`TryOpenReader`で開き、行を蓄積せずに返す。
複数文・非SELECT・明示transaction中は通常の`OK`または`ERR`へフォールバックする。

列名はカンマや改行を含んでも壊れないようパーセントエンコードする。
データの改行・CR・バックスラッシュはエスケープして1行応答を維持する。

サーバコマンドとして`.ping`・`.tables`・`.stats`・`.verify`・`.connections`・`.disconnect <ID>`・`.stream <SQL>`・`.exit`を受け付ける。
接続上限は`--max-connections N`（0で無制限）で指定し、上限に達した接続は閉じる。
`SIGTERM`でも優雅に停止する（`Ctrl+C`と同じ経路）。

## 15. 設計判断と既知の制約

### 15.1採用しなかったもの

| 方式                   | 理由                                                                                                             |
| ---------------------- | ---------------------------------------------------------------------------------------------------------------- |
| B-Tree                 | LSM-Treeとleveled compactionを採用                                                                               |
| 永続スキップリスト     | 挿入パスとlevel 0の鎖をコピーする実装が複雑                                                                      |
| ページイメージWAL      | 更新内容を記録する論理WALを採用                                                                                  |
| 暗号化                 | 現在の実装スコープ外（ブロック圧縮はv7で実装済み）                                                               |
| lock-freeデータ構造    | 不変値と短いgateを基本にする。ただしVersion公開・ファイル番号採番・診断カウンタなど一部はCAS / Interlockedを使う |
| マルチプロセス同時更新 | ファイル排他、stale lock、部分書き込み検出が複雑                                                                 |

### 15.2現在の制約

#### 15.2.1性能と資源

計画・最適化・実行・式評価・メモリの動作は§5〜§8、compactionの動作は§11.7を参照。

- compaction workerは既定1本（別に凍結flush worker 1本）で、`CompactionWorkers`で複数本にできる（§11.7）。
  並列時も出力範囲の重複検査でL1以降の非重複を守る。
- 同じVersionへの2回目以降のleaseはO(1)だが、最初のleaseはファイル数に比例する（§11.7）。
- 相関サブクエリのうち書き換えられない形は外側行ごとに内側を実行するため、外側行数と内側走査コストの積がかかる（§5.6）。
- 統計が無いテーブルは走査方法から得る粗い見積りになる（§6.3）。
- 見積りは行訪問数を単位とし、I/Oは`EXPLAIN`の`io=`で表示し、0.5行訪問/ブロックで結合順コストにも反映する（§6.3）。
  列間の相関は2列組NDVがある場合だけ反映する（§6.3）。

#### 15.2.2読み取りと破損検出

- 部分読みのため、通常の走査では`LIMIT`で到達しない後続ファイルやブロックの破損は検出しない（§11.2）。
  全検証は`Session.Verify()`で行い、修復はしない（§11.8）。
- SSTable全体のチェックサムは持たない（§11.2）。
- 結果上限を超えると部分結果を返さず`CapacityError`になる（§7.3）。
- ストリーミング読み取りは単一SELECTの`TryOpenReader`だけが対象で、最終結果上限を適用しない（§14.1）。

#### 15.2.3並行性とトランザクション

分離レベル・savepoint・DDL待ちの仕様は§10.3と§10.6〜§10.8を参照。

- Snapshot Isolationは直列化可能ではない。
  同じ行を読んでから別の行を更新する2つのtransactionはwrite skewを起こし得る（§10.3）。
- SERIALIZABLEの範囲競合判定はkeyspace別の順序付き履歴を境界付きで走査する（§10.3）。
- `SET TRANSACTION`と`READ WRITE`の指定は未対応（§10.6）。
- マルチプロセスでの同時更新はサポートしない（§10.9）。
- 1つのtransactionを複数スレッドで共有しない
  （SELECTだけのExecuteは複数スレッドから並行に呼べる）。
- 同期flushモード（`DatabaseHost.openWithOptions` / `Session.OpenWithSync`）はテスト・ベンチ専用。
  write時はflushだけでcompactionは自動では行わない
  （同期compactionはテストが`StorageEngineWrite.maybeFlush`を直接呼ぶ）。
  VersionCoordinatorを持たず読み取りのVersion pinもないため、compactionと並行読み取りの安全は保証しない
  （`DeferDeletes = true`が入力を起動時まで残す）。
  公開APIはbackground compaction（`Session.OpenWith` / `SessionPool.OpenWith`）だけを使う（§11.7）。
- commitの検証・採番はDB全体で1本だが、待機中のcommitはグループコミットで1回のWALバッチとfsyncにまとめられる（§10.7）。

#### 15.2.4耐久性

commitのfsync設定は§14.1、クラッシュ時の保証は[クラッシュ整合性](crash-consistency.md)を参照。

- 既定の`ProcessCrash`プロファイルではディレクトリ同期を行わないため、新規ファイル作成やrotateの削除は電源故障で欠ける可能性がある。
- `DurabilityProfile.PowerLoss`に`NativeStorageSync()`のようなディレクトリ同期対応の`IStorageSync`を渡すと、プラットフォーム固有の操作（Linux/macOSの`fsync(dir)`、Windowsの`FlushFileBuffers`）でディレクトリを同期する。
