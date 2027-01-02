# 開発ガイド

RykDbのビルド、テスト、品質監査、性能ベンチマークの手順を示す。
設計は[`architecture.md`](architecture.md)を参照する。

## 1. ビルドと品質ゲート

### 復元

SDKと依存パッケージのバージョンはリポジトリで固定する。

- `global.json`: SDKバージョン
- 各プロジェクトの`packages.lock.json`: NuGetパッケージバージョン
- `dotnet-tools.json`: Fantomasなどのローカルツールバージョン

開発環境を初期化する。

```bash
dotnet tool restore
dotnet restore
```

ロックされた依存だけを復元する場合は次を使う。

```bash
dotnet restore --locked-mode
```

パッケージを追加または更新した場合は、`dotnet restore`でlockファイルを更新してコミットする。

`FSharp.Core`はSDK同梱のlibrary-packsではなくNuGetから復元する。
`Directory.Build.props`の`DisableImplicitLibraryPacksFolder=true`がこの設定を有効にする。
SDK更新後に復元内容とlockファイルが一致しない場合は、
利用中の環境のNuGetキャッシュから古い`FSharp.Core`を削除し、
lockファイルを再評価する。

```bash
dotnet restore --force-evaluate
```

具体的なキャッシュパスと復元時の注意は [`gotchas.md`](gotchas.md) のSDK・復元に関する節を参照する。

### ビルドと検査

ローカルでは次のコマンドを逐次実行する。

```bash
dotnet build -t:Rebuild
dotnet fantomas --check src/ tests/ tools/
dotnet test
dotnet run --project tools/TailAudit
dotnet run --project tools/UnusedAudit
```

特に`dotnet build`と`dotnet test`は並行して実行しない。
incremental buildの状態とファイルロックが競合し、ソースが正しい場合でも検査が失敗する。

Fantomasを適用した後は、必ず再ビルドする。
整形で改行や括弧が変わり、F# コンパイラのFS0020が表面化する場合がある。

### ビルド設定

主要な設定を次に示す。

| 設定                     | 内容            |
| ------------------------ | --------------- |
| `TargetFramework`        | `net10.0`       |
| `LangVersion`            | `10.0`          |
| `WarningLevel`           | `3`             |
| `TreatWarningsAsErrors`  | 有効            |
| `OtherFlags`             | `--warnon:1182` |
| `Tailcalls`              | `true`          |
| `InvariantGlobalization` | `true`          |

未使用のローカル束縛はFS1182でエラーになる。
`<Tailcalls>true</Tailcalls>`は末尾呼び出しのコード生成を有効にする。

ロジック層では原則として`mutable`、`while`、`ref`を使わない。
可変状態はライフサイクル、同期、readerキャッシュ、構築中のカウンタなど、使用箇所ごとに閉じ込む。
具体的な許容例は [`coding-conventions.md`](coding-conventions.md) を参照する。

### 未使用private宣言の監査

F# コンパイラは未使用のローカル束縛だけを検出する。
`let private`、private型、privateメンバーは検出しないため、`tools/UnusedAudit`が監査する。

```bash
dotnet run --project tools/UnusedAudit
dotnet run --project tools/UnusedAudit -- --all
dotnet run --project tools/UnusedAudit -- --update
```

監査対象は次の宣言である。

- module直下の`let private`
- `module private`
- `type private`
- `member private`
- `member val private`
- `val private`

class内の`let`はFS1182、
`.fsi`、演算子、アクティブパターン、private union case、privateレコードフィールド、`tests/`は対象外である。

監査は同じファイル内の識別子トークンとの名前一致で判定する。
同名の別宣言があれば誤検出を避けるため使用済みとみなす。

リフレクションやシリアライズで意図的に残す宣言は、
内容を確認した上で`tools/UnusedAudit/UnusedAudit.baseline`に追認する。
ベースライン更新前に新規項目を確認する。

## 2. tail call監査

要素数に比例する再帰で末尾位置に処理が残ると、入力が大きい場合にスタックオーバーフローになる。
末尾性は次の3層で確認する。

### 1. ビルド

自己再帰がすべて末尾位置にある関数には`[<TailCall>]`を付ける。
末尾でない再帰が1箇所でもあるとFS3569が発生し、
`TreatWarningsAsErrors=true`によりビルドエラーになる。

属性は検査だけを担い、コード生成は`<Tailcalls>true</Tailcalls>`が担う。
両方を維持する。

### 2. TailAudit

```bash
dotnet run --project tools/TailAudit
dotnet run --project tools/TailAudit -- --all
dotnet run --project tools/TailAudit -- --update
```

TailAuditはF# コンパイラサービスの構文木を調べ、属性の有無にかかわらず再帰呼び出しを検査する。
ローカルの`let rec`も対象である。

検出結果は`tools/TailAudit/TailAudit.baseline`と比較する。
新規項目があれば終了コード1になる。
ベースライン更新前に項目を確認する。

ラムダや継続内の再帰は保守的に非末尾として数える。
実行時には末尾位置になる項目はベースラインへ追認する。
分類だけが変わって差分にならないよう、ベースラインのキーには分類を含めない。

SDKを更新した場合は、ソリューション外のTailAuditを個別にリビルドする。

```bash
dotnet build tools/TailAudit/TailAudit.fsproj -t:Rebuild
```

### 3. テスト

テスト名に`末尾再帰:`を含むテストで、深い括弧、深いサブクエリ、長い式、多数の行やファイルを処理する。
テストでもスタック安全性を確認する。

pipeは関数側を末尾位置として継承する。
値側は末尾位置として扱わない。
実装パターンは [`coding-conventions.md`](coding-conventions.md) の末尾再帰の節を参照する。

## 3. テスト

テストフレームワークはxUnitを使う。

原則として、ソースファイルごとに対応するテストファイルを1つ用意する。
モジュール名は対象名に合わせる。
たとえば`RowDml.fs`のテストモジュールは`RykDb.RowDmlTests`、テストファイルは`RowDmlTests.fs`とする。

次のテストはソースファイルとの1対1対応ではない。

- `DatabaseTests`: `Session`経由のDB全体の通し経路
- `CrashConsistencyTests`: CURRENTスロット、WAL、SSTable、compaction復旧
- `OpsJoinTests`: `OpsJoinNested` / `OpsJoinHash` / `OpsJoinMerge` のアルゴリズム間の同一性
- `KeyEncodingTests`: 保存キー符号化のgolden vector
- `ScanOptimizationTests`: 走査最適化のE2Eテスト
- `CancellationTests`: クエリのキャンセル（`CancellationToken`）と`Op.cancellable`
- `CliTests`: CLI全体
- `ServerTests`: サーバの接続とプロトコル全体
- `SyncOrderTests`: `IStorageSync`の呼び出し順序と失敗伝播
- `DurabilityImageTests`: 電源断モデルの耐久画像（イベント適用とprefix再生）
- `PowerLossTests`: 全同期イベント境界の耐久画像から復旧できること
- `DurabilityTests`: 子プロセスworkerをkillしたときの耐久性
- `RecoveryCrashTests`: 復旧中に再クラッシュしたときの復旧（CC-10）
- `DurabilitySupport`: 上記の耐久性実証で共有するヘルパー（テストモジュールではない）

SQLの構文と意味論は`SqlReferenceTests.fs`にまとめ、テスト名には`SqlReference:`を付ける。

全テストまたは個別テストを実行する。

```bash
dotnet test
dotnet test --filter "FullyQualifiedName~RykDb.ServerTests"
```

CIではLinux上だけ行カバレッジ90%以上を要求する。

```bash
dotnet test --no-build --blame-hang --blame-hang-timeout 120s \
  -p:CollectCoverage=true \
  -p:Threshold=90 \
  -p:ThresholdType=line \
  -p:ThresholdStat=total
```

カバレッジ形式は`tests/RykDb.Tests/RykDb.Tests.fsproj`の`CoverletOutputFormat=cobertura`とする。

### 通し経路

- `SqlReferenceTests`
  - 文、句、式、リテラル、識別子の受理・拒否と評価結果を検証する。
- `DatabaseTests`
  - MVCC、WAL、プロセスロック、索引のbackfill・後始末、永続性、
    末尾再帰、ParserからCatalogまでの連携を検証する。
- `CrashConsistencyTests`
  - CURRENTのA/Bスロット、WAL / SSTable名、compaction出力、
    WAL v2フレームヘッダーの破損から復旧できることを検証する。
  - 復旧を繰り返しても同じmanifestを指す冪等性を検証する。
- 耐久性実証（`SyncOrderTests` / `DurabilityImageTests` / `PowerLossTests` /
  `DurabilityTests` / `RecoveryCrashTests`）
  - `SyncOrderTests`: 記録した`IStorageSync`で同期順序を契約として固定し、
    各同期位置の`IoError`注入で失敗伝播を検証する。
  - `PowerLossTests`: `PowerLoss`＋`NativeStorageSync`に記録とスナップショットを挟み、
    同期イベントprefixごとの耐久画像を生成して復旧を検証する。
  - `DurabilityTests` / `RecoveryCrashTests`: `tools/RykDb.DurabilityWorker`を子プロセスとして起動する。
    テスト実行と同じ構成（Debug/Release）でビルドされたdllを
    リポジトリルートの`tools/RykDb.DurabilityWorker/bin/<構成>/net10.0/`から探す。
    ソリューション（またはProjectReference）でworkerがビルド済みであること。
  - 子プロセスはstdoutの行プロトコル（`READY` / `ACK <txn>` / `PHASE <name>` /
    `IN_TXN <txn>` / `CHECKPOINT <name>` / `ERR <message>`）で同期を取り、
    `Process.Kill(true)`（UnixはSIGKILL、WindowsはTerminateProcess）または
    `Environment.Exit`で止める。
  - 連続kill試験は環境変数`RYKDB_DURABILITY_SOAK=1`でラウンド数を増やせる
    （既定3、soakは10）。
    全テストの実行時間に余裕を取るときはこれを使う。
  - `RecoveryCrashTests`は内部の`StorageEngineOpenOptions.RecoveryHook`で
    復旧のチェックポイントを跨いで再クラッシュさせる。

### テストの書き方

テストは1関数を1テストとして次の形式で定義する。

```fsharp
let ``説明を示すテスト名`` () =
    // Arrange / Act / Assert
```

値として定義したテストはxUnitに認識されない。
F# のFS0842に注意する。

共通ヘルパーは`TestHelpers.fs`に置き、テストプロジェクトのCompile項目では先頭に登録する。
ファイル固有のヘルパーやfixtureは各テストファイル内でprivateにする。

失敗の検証は次のヘルパーを使う。

- variantの不一致や想定外のunitケース: `failActual "ラベル" 実値`
- エラーになる処理: `expectError`または`expectErrorKind`
- 値を返すヘルパー: `ok`または`failwithf`
- 値を返すヘルパーで`Assert.Fail`と`Unchecked.defaultof<'T>`を組み合わせない。

メモリ上のストレージを使うテストは`withStore` / `withSession`を使う。
WAL、MANIFEST、永続化などディスク固有の挙動は`withDir`と
`RowStoreOpen.openStore`または`Session.OpenWithSync`を使って直接検証する。
全体テストが残留ファイル検査で落ちたら、テストホストの途中クラッシュを疑う。
対象ディレクトリを特定して残留ファイルを掃除したら、対象テストと全体テストを再実行する。

テストファイルは`.fsproj`のCompile順に登録する。
原則としてソースファイルと同じ順序にする。
一時ディレクトリは衝突しない名前を付け、`try/finally`で必ず削除する。

`TestHealthTests.fs`はリフレクションでテストモジュールにFactがあるか、
モジュール数が下限を満たすか検査する。
テストファイルを追加した場合は、モジュール数の下限アサートを更新する。

### テストの並び順

ソースファイルにある関数の定義順にテストを並べる。
同じ関数のテストは次の順にする。

1. 正常系
2. 境界値、空入力、NULL、並行実行などの特殊条件
3. エラー系

ヘルパー定義はテストブロックの間に置かず、ファイル先頭にまとめる。
利用者に見える操作の流れを優先する例外は次のとおり。

- `SqlReferenceTests`: [`sql-reference.md`](sql-reference.md) の節順
- `DatabaseTests` / `ServerTests` / `CliTests`: 操作とプロトコルの流れ
- `SessionTests`: `Session`
- `SessionOptionsTests`: `SessionOptions`
- `RowReaderTests`: `RowReader`
- `CancellationTests`: クエリのキャンセル（`CancellationToken`）と`Op.cancellable`

乱数を使うテストはシードを固定し、失敗を再現できるようにする。

## 4. 性能ベンチマーク

性能に影響する変更はReleaseビルドで`tools/RykDb.Bench`を測定する。
数値はマシン依存なので、同じマシンでの変更前後だけを比較する。
CIはベンチマークを実行せず、ビルドとテストだけを実行する。

```bash
# 全シナリオ
dotnet run -c Release --project tools/RykDb.Bench

# 分類別
dotnet run -c Release --project tools/RykDb.Bench -- --class query
dotnet run -c Release --project tools/RykDb.Bench -- --class spill
dotnet run -c Release --project tools/RykDb.Bench -- --class compaction
dotnet run -c Release --project tools/RykDb.Bench -- --class index
dotnet run -c Release --project tools/RykDb.Bench -- --class eval
dotnet run -c Release --project tools/RykDb.Bench -- --class op
dotnet run -c Release --project tools/RykDb.Bench -- --class storage
dotnet run -c Release --project tools/RykDb.Bench -- --class concurrency

# storage / concurrency を含む全クラス
dotnet run -c Release --project tools/RykDb.Bench -- --class all

# 前後比較用の短いシナリオ集（既定ジョブのまま）
dotnet run -c Release --project tools/RykDb.Bench -- --profile smoke

# 短いジョブ
dotnet run -c Release --project tools/RykDb.Bench -- --quick

# 設定だけ検証する1回実行
dotnet run -c Release --project tools/RykDb.Bench -- --dry

# シナリオを絞る
dotnet run -c Release --project tools/RykDb.Bench -- --class query --quick \
  --filter "*QueryBenchmarks.PointLookup" --filter "*PointLookupParsed*"

# 変更前後の比較（ベンチマークは実行しない）
dotnet run -c Release --project tools/RykDb.Bench -- \
  --compare /path/to/before/results BenchmarkDotNet.Artifacts/results
```

出力は実行時のカレントディレクトリにある`BenchmarkDotNet.Artifacts/`に保存される。
ベンチマークの結果と基準はマシン依存なので、リポジトリには保存しない。
前後比較は、変更前に`BenchmarkDotNet.Artifacts/results/`を任意の場所へ退避し、
変更後に`--compare`で基準と現行のパスを指定する。
パスには`*-report-full.json`を含むディレクトリか、レポート1ファイルを渡す。
`--compare`はベンチマークを実行せず、`--class` / `--profile` / `--filter`とは併用できない。
MeanまたはAllocの比が±10%を超えた行に`*`が付く。

主なシナリオは次のとおり。

- クエリ:
  `PointLookup`、`PointLookup500`、`CountStar`、`RangeScan`、
  `FilterSeqScan`、`SelectConstant`、`CountConstantWhere`、
  `SelectLiteral`、`GroupByA`、`DistinctA`、`OrderByLimit10`
- 構文解析・計画・実行:
  `ParsePoint`、`PointLookupParsed`、`PointLookupPlanned`、
  `PointLookupStorage`、`PlanPoint`、`PlanJoin4SparseDp`、
  `PlanJoin4SparseGreedy`
  （`PlanPoint` 以降は計画だけを組み立て、実行を含まない）
- DML・結合:
  `Insert100Rows`、`Insert10kRows`、`Join3Tables`、
  `MergeJoin2Tables`、`IndexNestedLoop2Tables`、
  `JoinWithResidual`、`NestedLoopNoMatch`
- 相関サブクエリ:
  `CorrelatedExistsValueSet`、`CorrelatedExistsApply`
  （`SessionOptions.Decorrelate`の有効/無効のA/B）
- 相関サブクエリ（`CorrelatedBenchmarks`）:
  `ExistsSemiJoin`、`NotExistsAntiJoin`、`ScalarMaxJoin`、`InSemiJoin`、
  `NotInAntiJoin`、`NotInNestedAntiJoin`、`ExistsApply`、`ScalarMaxApply`、
  `NotInApply`、`NotInNestedApply`
  （セミ/アンチ結合・集約のdecorrelationとApplyのA/B）
- 相関サブクエリのスケール（`ScalingBenchmarks`）:
  `ExistsSemiJoin`、`InSemiJoin`、`NotInAntiJoin`、`ScalarMaxJoin`、
  `InMarkJoin`、`InMarkJoinNested`
  （`InnerRows` = 1000 / 10000の直積。外側1000行の固定で、内側の行数の伸び方を見る。
  `InMarkJoinNested` は相関が非等値のマーク結合で、`IN`のキーで内側を引く経路。
  外側1000行ではセミ/アンチ結合はハッシュ結合になり、マーク結合にも索引引きが無いため、内側の相関キーへの索引は張らない）
- 結合順と統計:
  `Join4TablesSparse` / `Dense`、
  `Join4TablesSparseDp` / `DenseDp`、
  `Join4TablesSparseGreedy` / `DenseGreedy`、
  `Join4TablesSparseNoStats` / `DenseNoStats`
- スピル:
  `DistinctSpill`、`GroupBySpill`、`Join3TablesSpill`、
  `JoinByValueSpill`、`SortSpill`、
  `DistinctNoSpill`、`GroupByNoSpill`、`Join3TablesNoSpill`、
  `JoinByValueNoSpill`、`SortNoSpill`
  （後半5本は同じSQLを通常経路で実行する比較基準）
- 並行性（`ConcurrencyBenchmarks`）:
  `ParallelConstantSelect`、`ParallelSelect`、`ReadOnlyTxnSelect`、
  `CommitWithoutLongTxn`、`CommitWithLongReadOnlyTxn`、`CommitWithManyActive`、
  `ParallelCommitsSameTable`、`ParallelCommitsDisjointTables`、
  `SerializableRangeConflict`、`ReadersDuringCommits`、`DdlDuringWrites`、
  `SingleSelect`、`SingleConstantSelect`
  （4接続の並行SELECT、長い読み取り専用transaction下のcommit、active 64件下のcommit、
  同一表・別表への並行commit、SERIALIZABLEの範囲競合、commit中の読み取り、DDL待機中の書き込み。
  `SingleSelect` / `SingleConstantSelect` は1接続で同じ総クエリ数を実行する伸び率の基準）
- 式評価・演算子:
  `MatchesLiteralV`、`MatchesColumnV`、`MatchesBinaryV`、
  `MatchesComplexV`、`MatchesComplexJoinedV`、
  `CompareValuesV`、`OpMaterialize`、`OpFilterMapTake`、`NextStep`
- 索引・ストレージ:
  `IndexCoveredLookup`、`IndexFetchLookup`、
  `IndexCoveredCount`、`IndexCoveredRange`、`IndexFetchRange`、
  `InsertWithIndex100Rows`、`InsertNoIndex100Rows`、
  `RowStorePointLookup`、`EnginePointLookup`
- compaction:
  `CompactL0`
  （`RowsPerFile` = 25000 / 100000で、L0ファイル4本を1回compactする）

クエリ系ベンチマークは`Session.OpenWithSync`で初期化する。
データ投入後にCloseして再度開き、stored SSTableを含む状態で計測する。
これによりバックグラウンドcompactionのタイミングを測定結果から除く。

並行性ベンチマークは、`GlobalSetup`でシード済みのテンプレートDBを作って閉じ、
反復ごとにディレクトリを複製した新しいDBを`SessionPool.OpenWith`で開き直す。
複製と開閉は計測外で、行・WAL・SSTable・compaction・履歴が反復をまたいで蓄積しない。

計画と実行を分けるシナリオでは、`Session.PrepareSelect`（internal）で計画だけを作り、
`PlanExec.exec`と`Op.toArrayLimited`を繰り返す。
実行ごとに`Scope.DisposeAll()`を呼ぶ。
`PlanPoint`、`PlanJoin4SparseDp`、`PlanJoin4SparseGreedy`は計画だけを組み立て、
`Session.PrepareSelect` / `PrepareSelectWith`の時間を測る。

`PointLookup`は`Session.Execute`（計画キャッシュあり）、
`PointLookupParsed`は`Session.ExecuteStatement`（キャッシュなし）を使う。
両者の差はparseコストではなく計画キャッシュの効果を含む。
parse単体の比較には`ParsePoint`を使い、4段階の差はコストの単純な内訳分解として読まない。

結合順の較正では、`Session.PrepareSelectWith(JoinOrderStrategy.Greedy, stmt)`（internal）で貪欲計画を作り、
`PlanExec.execWithCounts`と`PlanExplain.explainWithCounts`で`rows=` / `actual=` / `elapsed=`を並べる。
CLIの`EXPLAIN ANALYZE`はDP固定なので、貪欲とのA/Bはテストまたはベンチから内部APIで行う。
同じ計画でも初回と2回目で差が出るため、戦略を交互に複数回測る。
ベンチでは`PlanJoin4SparseDp` / `PlanJoin4SparseGreedy`（計画のみ）と
`Join4TablesSparseDp` / `Join4TablesSparseGreedy`、`Join4TablesDenseDp` / `Join4TablesDenseGreedy`で
同じA/Bを測る。4表の較正シナリオでは両戦略が同じ結合順を選び、計画時間はDPが貪欲法の約1.5倍だった（理由は`architecture.md`の6.4）。

割当値はReleaseビルドの最適化と割当除去の影響を受ける。
たとえば`EvalBenchmarks`の`Allocated`は構造体化された`Result`の`Ok`を反映しない場合がある。
`DbResult`の割当は`OpBenchmarks`とクエリ系ベンチマークで確認する。

性能スモークは次の手順で確認する。

1. 10,000行をINSERTする。
2. 主キー検索を500回実行する。
3. `COUNT(*)`を実行する。

スモークテストに実時間の上限を持ち込まない。
マシンごとの差を避けるため、ベンチマークで変更前後を比較する。
`--quick`の結果が大きく変わった場合は、まず`--dry`で正しさを確認し、通常ジョブを再実行する。

## 5. 変更後のチェックリスト

- [ ] `dotnet build -t:Rebuild`が0error / 0warning
- [ ] `dotnet test`が逐次実行で全件成功
- [ ] `dotnet fantomas --check src/ tests/ tools/`が成功
- [ ] Fantomas適用後にリビルドしてFS0020を確認した
- [ ] `dotnet run --project tools/TailAudit`がexit0
- [ ] 新規の非末尾再帰はベースライン更新前に内容を確認した
- [ ] SDK更新時はTailAuditを個別にリビルドした
- [ ] `dotnet run --project tools/UnusedAudit`がexit0
- [ ] 新規private宣言はベースライン更新前に内容を確認した
- [ ] 不変条件を変更した場合は [`invariants.md`](invariants.md) の記述ルールと対応テストに従って更新した
- [ ] 不変条件を型で表せない箇所は`.fsi`で公開表現を制限した
- [ ] 性能に影響する変更はベンチマークの変更前後を測定した
- [ ] 再発防止の知見を [`gotchas.md`](gotchas.md) の記述ルールに従って追記した

## 6. 実装時チェックリスト

変更の種類ごとに確認する。対象外の項目を無理に適用しない。
この一覧は[`invariants.md`](invariants.md)の条件と[`gotchas.md`](gotchas.md)の対策を実装時に確認するための補助である。

### 6.1 Pull演算子・再帰

- [ ] `Op.Step`の第2引数を遅延せず構築していないか
- [ ] 継続を別ループへ付け替えていないか
- [ ] 再帰へ`>>=`や`Result.map`を載せていないか
- [ ] 可変状態をモジュールスコープで共有していないか
- [ ] 式評価エラーを`Op.Empty`へ変換していないか
- [ ] `Op.next cur`の次へ`nxt`を渡しているか
- [ ] `Op.compute`の継続内で`Op.next (loop ...)`と自己再帰していないか
- [ ] `List.fold Op.append`が左結合で`next`を深くしていないか（`List.foldBack`にする）
- [ ] キャンセル確認を走査の行境界に置いているか（結果行だけを見ると、全行を捨てる走査が止まらない）
- [ ] トークンが無効なときに`Op`を包んでいないか（通常経路の割当を増やさない）
- [ ] 退避runをone-shotとして扱っているか
- [ ] 要素数に比例する走査を末尾再帰またはCPSで実装しているか

### 6.2計画・実行

- [ ] 下へ渡すスキーマが現在の入力スキーマか
- [ ] 入れ子JOINへ左部分木の実出力スキーマを渡しているか
- [ ] JOINの右部分木とpushdown Filterを実行しているか
- [ ] INLで吸収済み述語と右の列マスクを残しているか
- [ ] JOINを並べ替えても`SELECT *`がFROM順か
- [ ] 集約ノードをラップを降りて探しているか
- [ ] HAVINGだけに現れる集約を集めているか
- [ ] GROUP BY式を木全体でスロットへ置換しているか
- [ ] ORDER BYの修飾名・別名・序数を計画時に解決しているか
- [ ] DISTINCTが射影の後、LIMIT/OFFSETが射影とDISTINCTの後か
- [ ] 相関サブクエリの再計画・メモ化・EXISTSのValueSet/セミ結合書き換えの条件を確認しているか
- [ ] 未対応SQL語を別名へ吸収していないか
- [ ] 0行でも列数、名前解決、集約式、LIKEパターンを検査しているか
- [ ] テーブル名と別名の重複を大小文字を区別せず検出しているか
- [ ] 比較不能な型の組合せを行数に関係なく拒否しているか
- [ ] 結合の見積りと実行時アルゴリズムの条件が揃っているか
- [ ] LEFT JOINを跨ぐINNERの繰り上げ条件を満たしているか
- [ ] マージ結合のキーが連言位置で対応しているか
- [ ] ハッシュ結合のbuild側と退避経路を検証しているか
- [ ] UNIQUE検査で文開始時のスロットを再利用しているか
- [ ] 親DELETEの外部キー検査を行数に応じて切り替えているか

### 6.3 Storage・MVCC

- [ ] ポイント検索へ`rangeScan`を使っていないか
- [ ] SSTable走査のstartKeyとファイル枝刈りを両方適用しているか
- [ ] ファイル番号を巻き戻していないか
- [ ] MANIFEST反映が終わるまで入力、旧WAL、旧MANIFESTを削除していないか
- [ ] `CURRENT.A`/`CURRENT.B`の片方が壊れても他方で開けるか
- [ ] MANIFESTローテーション後の失敗でも新しい番号を返しているか
- [ ] 走査資源を継続の破棄でも解放しているか
- [ ] SSTableのキー順、Footer、ブロック境界を検証しているか
- [ ] WALがフレーム単位であり、commit済みprefixだけ再生するか
- [ ] WALヘッダーとフレームヘッダーのCRCを検証しているか
- [ ] 複数keyspaceを1回のWAL/batchへまとめているか
- [ ] 古いsnapshotとtombstoneをGCで消していないか
- [ ] 再オープン時に最大SeqNoを復元しているか
- [ ] UNIQUE予約を競合検査へ含め、解放漏れがないか
- [ ] fsync失敗時も適用済みCOMMITを失わずtransactionを閉じるか
- [ ] SeqNo上限に達したcommitを拒否しているか

### 6.4索引・JOIN・SQL意味論

- [ ] 索引の先頭から連続する等値列だけを選んでいるか
- [ ] CatalogへIndexSchemaを載せているか
- [ ] CREATE INDEXがbackfillと再試行を含むか
- [ ] CREATE INDEXがbackfill前に索引keyspaceをジャーナルへ書き、保存後に取り消すか
- [ ] DELETEが主キーと全索引へtombstoneを書くか
- [ ] DROPのカタログと後始末ジャーナルを正しい順序で更新するか
- [ ] 後始末ジャーナルをspace単位で解除しているか（別のDROPを巻き込まないか）
- [ ] `IF NOT EXISTS` / `IF EXISTS`のno-opが排他を取らずに返るか
- [ ] RENAMEが行を移さず、物理名を`StorageName`に固定しているか
- [ ] 旧名の再作成で物理名と暗黙索引名が衝突しないか
- [ ] 大文字小文字だけの改名でカタログの新キーを書き、旧キーを消しているか
- [ ] 行を書き換えないALTER（RENAME / ALTER COLUMN）で統計を捨てていないか
- [ ] `SHOW` / `DESCRIBE`が読み取りとして扱われ、WALを書かないか
- [ ] `IN`と`LIKE`が3値論理と進捗を守るか
- [ ] 相関サブクエリへ外側行をFROM順で詰め替えているか
- [ ] 集約呼び出しをWHERE、ON、GROUP BYへ置かず検査しているか
- [ ] `COUNT(*)`以外の集約へ`*`を許していないか
- [ ] REAL演算とSUM/AVGで非有限を作っていないか
- [ ] TEXT、REAL、NULLの比較規則を揃えているか
- [ ] 比較可能性の型クラスをORDER BY、値集合、マージ結合で共有しているか
- [ ] DISTINCTとGROUP BYの退避キーがSQL等値と一致するか
- [ ] 集約スロットのキーに表示文字列を使っていないか
- [ ] 集約後のSELECT、HAVING、ORDER BYがスロット置換を通るか
- [ ] 0行でも計画時の列数、名前解決、パターン検査を通るか
- [ ] INLで右の吸収済み述語と列マスクを復元しているか
- [ ] CASTと暗黙変換を分けているか
- [ ] 真偽の解釈を同じ関数へ統一しているか
- [ ] 外部キーを参照先の主キーへ解決し、型と列順を検証しているか
- [ ] 統計とJOIN順の見積りが実行時アルゴリズムと一致するか
- [ ] `SET NOT NULL`が既存行のNULLを実際の列位置で検査しているか

### 6.5メモリ・並行・通信

- [ ] 管理メモリ上限とファイルサイズ見積りを混同していないか
- [ ] 上限超過時に退避runへ移行できるか
- [ ] 走査をcloseせずに捨てていないか
- [ ] 内部へ格納する配列と結果へ返す配列を複製しているか
- [ ] `Unloaded`をNULLとして扱っていないか
- [ ] 必要な列だけを復号しているか
- [ ] read snapshotの捕捉とVersion pinのGC境界を再検証しているか
- [ ] 明示transaction内の文がHostRuntime.WriteGateを取っていないか
- [ ] 読み取りがDDLの共有ロックを取っていないか
- [ ] hostのCloseが全接続の読み取りを待っているか
- [ ] ANALYZEの適用が収集後のカタログ変更を検証しているか
- [ ] 読み取り専用transactionがDDL判定と`Active`から外れているか
- [ ] 競合履歴の上限で`ConflictFloor`を進め、古いsnapshotの書き込みを拒否しているか
- [ ] snapshot登録を文ごとに作り直していないか
- [ ] 切断時に接続ごとのtransactionだけrollbackしているか
- [ ] STREAMを`END`または`ERR`まで読み切っているか
- [ ] fsync失敗を全Sessionへ伝播しているか
- [ ] fsync失敗後もSQLのROLLBACKを受け付けるか
- [ ] DDL書き込みをdeferredにしてfsyncを1回へまとめているか
- [ ] 退避値集合のBloomキーがSQL等値の表現を網羅するか
- [ ] DISTINCT集約のfinalizeが最後の`Seen`もrunへ含めるか
- [ ] 集約の`Seen`使用量を全体予算へ計上しているか
- [ ] Session境界で例外を`InternalError`へ変換しleaseと`Readers`を解放しているか
- [ ] runの行長を確保前に検査しているか
- [ ] 上限判定で開いたrunを必ず閉じているか

### 6.6 F#・テスト

- [ ] 同名レコード、ケース、フィールドで型推論を誤らせていないか
- [ ] `.fsi`で公開表現を制限しているか
- [ ] `[<TailCall>]`と`<Tailcalls>true</Tailcalls>`を正しく使っているか
- [ ] buildとtestを並行実行していないか
- [ ] `[<Fact>]`を関数形で定義しているか
- [ ] ガードを意図的な違反で一度失敗させているか
- [ ] Fantomas後に再ビルドしているか
- [ ] TailAuditと回帰テストを単独実行しているか
