# 開発ガイド

RykDbのビルド、テスト、品質監査、性能ベンチマークの手順を示す。
設計は [`architecture.md`](architecture.md)、
コーディング規約は [`coding-conventions.md`](coding-conventions.md)、
落とし穴は [`gotchas.md`](gotchas.md) を参照する。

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
たとえば`Dml.fs`のテストモジュールは`RykDb.DmlTests`、テストファイルは`DmlTests.fs`とする。

| 対象                    | テストファイル                                                                                                                                                                                                                            |
| ----------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `src/RykDb.Core/Dml.fs` | `tests/RykDb.Tests/DmlTests.fs`                                                                                                                                                                                                           |
| `Session`公開API        | `SessionTests.fs`                                                                                                                                                                                                                         |
| `DatabaseHost`          | `DatabaseHostTests.fs`                                                                                                                                                                                                                    |
| 分割したモジュール      | `ManifestTests.fs`、`CommitDurabilityTests.fs`、`SessionPoolTests.fs`、`RowKeyTests.fs`、`LoadedRowTests.fs`、`SubqueryKeyTests.fs`、`OpsJoinNestedTests.fs`、`AnalyzerStatsTests.fs`、`PlanBuilderJoinTests.fs`、`OptimizerExecTests.fs` |

次のテストはソースファイルとの1対1対応ではない。

- `DatabaseTests`: `Session` / `SessionPool`経由のDB全体の通し経路
- `CrashConsistencyTests`: CURRENTスロット、WAL、SSTable、compaction復旧
- `RowStoreTests` / `DatabaseTests`: `ProcessLock`
- `DatabaseTests` / `SqlReferenceTests`: `EngineAnalyze` / `EngineDdl` / `EngineMeta`
- `SerializationTests`: 横断的なシリアライズ順序
- `CliTests`: CLI全体
- `ServerTests`: サーバの接続とプロトコル全体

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
`RowStore.openStore`または`Session.OpenWithSync`を使って直接検証する。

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
- `SessionTests`: `Session`、`SessionOptions`、`RowReader`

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

# 短いジョブ
dotnet run -c Release --project tools/RykDb.Bench -- --quick

# 設定だけ検証する1回実行
dotnet run -c Release --project tools/RykDb.Bench -- --dry

# シナリオを絞る
dotnet run -c Release --project tools/RykDb.Bench -- --class query --quick \
  --filter "*QueryBenchmarks.PointLookup" --filter "*PointLookupParsed*"
```

出力は実行時のカレントディレクトリにある`BenchmarkDotNet.Artifacts/`に保存される。

主なシナリオは次のとおり。

- クエリ:
  `PointLookup`、`PointLookup500`、`CountStar`、`RangeScan`、
  `FilterSeqScan`、`SelectConstant`、`CountConstantWhere`
- 構文解析・計画・実行:
  `ParsePoint`、`PointLookupParsed`、`PointLookupPlanned`、
  `PointLookupStorage`
- DML・結合:
  `Insert100Rows`、`Insert10kRows`、`Join3Tables`、
  `MergeJoin2Tables`、`IndexNestedLoop2Tables`、
  `JoinWithResidual`、`NestedLoopNoMatch`
- 相関サブクエリ:
  `CorrelatedExistsValueSet`、`CorrelatedExistsApply`
  （`SessionOptions.Decorrelate`の有効/無効の A/B）
- 相関サブクエリ（`CorrelatedBenchmarks`）:
  `ExistsSemiJoin`、`NotExistsAntiJoin`、`ScalarMaxJoin`、`InSemiJoin`、
  `NotInAntiJoin`、`NotInNestedAntiJoin`、`ExistsApply`、`ScalarMaxApply`、
  `NotInApply`、`NotInNestedApply`
  （セミ/アンチ結合・集約の decorrelation と Apply の A/B）
- 相関サブクエリのスケール（`ScalingBenchmarks`）:
  `ExistsSemiJoin`、`InSemiJoin`、`NotInAntiJoin`、`ScalarMaxJoin`、
  `InMarkJoin`、`InMarkJoinNested`
  （`InnerRows` = 1000 / 10000 と `Indexed` = false / true の直積。
  外側1000行の固定で、内側の行数と索引の有無による伸び方を見る。
  `InMarkJoinNested` は相関が非等値のマーク結合で、`IN`のキーで内側を引く経路）
- 結合順と統計:
  `Join4TablesSparse` / `Dense`、
  `Join4TablesSparseDp` / `DenseDp`、
  `Join4TablesSparseGreedy` / `DenseGreedy`、
  `Join4TablesSparseNoStats` / `DenseNoStats`
- スピル:
  `DistinctSpill`、`GroupBySpill`、`Join3TablesSpill`、
  `JoinByValueSpill`、`SortSpill`
- 並行性（`ConcurrencyBenchmarks`）:
  `ParallelConstantSelect`、`ParallelSelect`、`ReadOnlyTxnSelect`、
  `CommitWithoutLongTxn`、`CommitWithLongReadOnlyTxn`、`CommitWithManyActive`
  （4接続の並行SELECT、長い読み取り専用transaction下のcommit、active 64件下のcommit）
- 式評価・演算子:
  `MatchesLiteralV`、`MatchesColumnV`、`MatchesBinaryV`、
  `MatchesComplexV`、`MatchesComplexJoinedV`、
  `CompareValuesV`、`OpMaterialize`、`OpFilterMapTake`、`NextStep`
- 索引・ストレージ:
  `IndexCoveredLookup`、`IndexFetchLookup`、
  `IndexCoveredCount`、`IndexFetchRange`、
  `InsertWithIndex100Rows`、`InsertNoIndex100Rows`、
  `RowStorePointLookup`、`EnginePointLookup`
- compaction:
  `CompactL0`

クエリ系ベンチマークは`Session.OpenWithSync`で初期化する。
データ投入後にCloseして再度開き、stored SSTableを含む状態で計測する。
これによりバックグラウンドcompactionのタイミングを測定結果から除く。

計画と実行を分けるシナリオでは、`Session.PrepareSelect`（internal）で計画だけを作り、
`Optimizer.exec`と`Op.toArrayLimited`を繰り返す。
実行ごとに`Scope.DisposeAll()`を呼ぶ。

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
- [ ] 不変条件を変更した場合は [`invariants.md`](invariants.md) と対応テストを更新した
- [ ] 不変条件を型で表せない箇所は`.fsi`で公開表現を制限した
- [ ] 性能に影響する変更はベンチマークの変更前後を測定した
- [ ] 再発防止の知見を [`gotchas.md`](gotchas.md) に追記した
