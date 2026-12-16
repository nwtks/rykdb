# 不変条件レジストリ

RykDbの型だけでは表現できない不変条件を管理する。
スマートコンストラクタ、検証関数、型による構築制限、プロパティテスト、実行時検証を組み合わせ、
壊れた状態を作れないようにするか、検出できるようにする。

設計は [`architecture.md`](architecture.md)、落とし穴は [`gotchas.md`](gotchas.md) を参照する。
ここには守るべき条件と検証可能な担保だけを書く。
条件は内部処理の手順に依存させず、実装を変えても守られる性質として記述する。

## 運用

不変条件を追加・変更するときは次を行う。

1. 守るべき状態を、実装の処理手順に依存しない条件として記述する。
   処理の説明は[`architecture.md`](architecture.md)へ置く。
2. 関数名・テスト名・ファイル名など検証可能な担保を、条件本文と分けて明記する。
3. 対応する回帰テストを更新する。

本番経路で検出できる違反は`Result`と`DbError`で返す。
テスト専用の検査には`internal`な`validate`を使う。

## 担保の種類

| 種類           | 意味                                                             | 例                                                 |
| -------------- | ---------------------------------------------------------------- | -------------------------------------------------- |
| 型             | discriminated union、record、newtype、units of measureで表現する | `SqlValue`、`DataType`、`TruthValue`               |
| コンストラクタ | ケースやレコードを隠し、許可された関数だけで構築する             | `Op.fsi`、`Writer.fsi`                             |
| `validate`     | テストから呼ぶ検証関数                                           | `TestHelpers.validateVersion`、`TransactionsTests` |
| プロパティ     | ランダム入力で性質を検査する                                     | 順序、ランダム操作列                               |
| 構築制限       | `.fsi`でレコードやunion caseを隠す                               | `Op`、`SstScan`、`Cursor`、`Memtable`              |
| 実行時検証     | 本番経路で不正な状態を検出する                                   | チェックサム、キー順、範囲                         |

## データ構造と所有権

### INV-01: スキャンと演算子はone-shot

`Op`と`SstScan`の値は高々1回しか消費できない。
走査が保持する資源は、成功・失敗・早期終了のどの経路でも1回だけ解放される。
終端（limit到達やエラー）で下流の走査を残さない。

担保: `Op.fsi` / `SstScan.fsi`のcase隠蔽と、`Op.emit` / `Op.compute` / `Op.ofArray`、
`SstScan.ofStep` / `ofStepWithClose` / `ofArray` / `ofState` / `ofFilter` / `ofScoped`に限った構築、
`SstScan.withScan` / `withResource`、`ScanScope`。

回帰テストは成功・失敗・フィルタ・配列化・compaction中断の各経路で1回だけ消費され、ハンドルが残らないことを検査する。

### INV-02: 出力行は内部データと独立

公開APIが返す行・配列・Blobは内部データと独立し、
呼び出し側の変更がmemtable・SSTable・transactionの内容と順序に影響しない。
materializeとストリーミングのどちらの経路でも同じ性質を保つ。
内部APIは所有権を受け取る契約を持ち、呼び出し後にキーや行を変更しない。

担保: `SqlValue.copyRow`、`Engine.runSelect`、`RowReader.TryRead`。

回帰テストは返した行を書き換えてもDBの内容が変わらないことを検査する。

### INV-03: エントリ順序は単一の定義を使う

エントリの論理順序は「キー昇順、同一キーではSeqNo降順」とする。
順序に依存する比較・走査・マージ・GCはすべて同じ順序を使う。
transactionのスロットはキーのバイト列昇順（`Bytes.compare`）で扱う。

担保: `KeyOrder.compare`が唯一の比較処理で、`Entry.compareKeys` / `SstEntry.compare` / `Transaction.slotsOf`が従う。

プロパティテストは反対称性・推移性・memtableとSSTableの並び一致を検査する。
回帰: `Transaction.slotsOf: キーはBytes.compareの昇順で返る` /
`SqlReference: txn内の索引スキャンはキー順にマージされLIMITでも正しい行を返す`。

### INV-04: 異なる意味の番号は型で区別する

値域が同じでも意味が違う番号を混ぜない。
特に`ManifestNumber`と`FileNumber`、`TxnId`と`SeqNo`を区別する。

- units of measureは`Types.fs`に集約する。
- 混同しやすい組だけ片側に単位を付ける。
  `int64<manifestNo>`と`int64`、`uint64<txnId>`と`uint64`は代入できない。
- 単位は直列化の境界で外す。

| 素の型   | 意味なし                       | 単位付き         |
| -------- | ------------------------------ | ---------------- |
| `int64`  | `FileNumber`、`NextFileNumber` | `ManifestNumber` |
| `uint64` | `SeqNo`、`ActiveSnapshot`      | `TxnId`          |

`Manifest.logAndApply`は`int64<manifestNo>`を要求する。
リテラルには`1L<manifestNo>`を使う。

### INV-05: TransactionManagerの状態関係

transaction managerは、どの操作の前後でも次の関係を満たす。

- `NextSeqNo > LastCommitSeqNo`
- `Active`の`TxnId`はmapのキーと一致し、`NextTxnId`より小さい
- `Active`のsnapshotは`LastCommitSeqNo`以下
- `LastCommitted.SeqNo`は`0 < seq <= LastCommitSeqNo`かつ`seq < NextSeqNo`
- `ConflictFloor <= LastCommitSeqNo`で、`ConflictFloor > 0`なら`LastCommitted`はfloor以降だけを持つ
- `ActiveSnapshotCounts`は`Active`のsnapshotの多重集合と一致する
- 新しい書き込みのSeqNoはengineの高水位（`RowStore.lastSeqNo`）より大きい

担保: `TransactionsTests.fs`のprivate `validate`（本番では公開しない）。

回帰テストは初期状態・SeqNoの逆転・未来のsnapshot・範囲外の`LastCommitted`・
begin/put/commit/abortの繰り返しを検査する。

### INV-06: Versionのレベルとキー範囲

`Version`は次の関係を満たす。

- `Files.Length = Levels.Count`
- ファイル番号は一意で、`NextFileNumber`より小さい
- `Level`は`0..6`で格納位置と一致する
- 各レベルのファイルは`Smallest`昇順
- L1以上はキー範囲が重ならない。L0は重複を許す
- `Smallest <= Largest`

担保: `TestHelpers.validateVersion`。本番では不正な範囲を`CorruptionError`にする
（`Compaction.boundsOf`）。

回帰テストは空のVersion・ファイル番号の重複・採番の巻き戻し・レベル間の範囲重複・
レベルと格納位置の不一致・L0の追加と削除を検査する。

### INV-07: compaction GCは可視行を保存

compaction後に残す行の判定は`Compaction.gcGroup`の結果と一致する。
どのsnapshotを取っても、compactionの前後で可視行の集合が変わらない。
残す行のSeqNoは一意である。

プロパティテストはランダムな版・snapshot・tombstoneから、
件数・SeqNoの一意性・`activeSnapshot`以降の全snapshotで可視行が変わらないことを検査する。

### INV-08: MANIFESTは追記専用で番号が単調

MANIFESTの編集は追記専用とし、MANIFEST番号とファイル番号を巻き戻さない。
末尾の不完全なレコードはopen時に修復され、再オープン後も同じファイル集合を復元する。
ローテーションに失敗した場合は追記前のMANIFESTが有効なまま残る。

- `VersionEdit`の符号化はround-tripできる。
- 追記の結果は`Applied` / `NotApplied` / `Unknown`として区別でき、
  `NotApplied`は追記前の内容を保ち、`Unknown`でもファイル集合を失わない。

担保: `VersionEdit.encode` / `decode`、`Manifest.logAndApplyWithOutcome`、`CompactionInstall.apply`、`VersionCoordinator.install`。

回帰テストはランダムな編集のencode/decode・追記と再オープン・末尾修復・
ローテーション失敗時の保持・`Applied` / `NotApplied`の区別を検査する。

### INV-09: WALはcommit済みprefixを再生

任意のバイト位置でWALを切っても、commit済みtransactionのprefixだけを再生する。
書きかけの末尾を残したまま次のcommitを追記しない。
WALの位置は2GiBを超えても溢れない。
flush後の旧WALは起動時GCまで残り、flushの失敗は観測できる。

担保: `Wal.foldCommitted`、`Recovery.recover`、`Flush.flush`、`StorageEngine.openDatabaseWith`、`WalState.Size`（`int64`）、`StorageRuntime.LastFlushError`。

回帰テストは任意の切断位置・torn tail後の追記・切り詰め後のcommit継続
（`Wal.append: 書きかけの末尾を切り捨ててから追記する`）を検査する。

### INV-10: keyspace接頭辞は分離される

物理キーへ付加したkeyspace接頭辞は元のキーへ確実に戻り、似た接頭辞の別keyspaceと混在しない。

- 接頭辞の付加と剥離は往復できる。
- 走査が返すキーは論理キーだけになる。
- 異なるkeyspaceの物理キーは互いの接頭辞が一致しない。

担保: `Keyspace.prefixedKey` / `Keyspace.prefix`、`RowStore.scanWithinPrefix`。

回帰テストは空キー・NUL・0xFF・2バイトになる長い接頭辞・6種のkeyspaceの全ペアを含む。

### INV-11: ヘッダ、式、行幅は一致

`SELECT *`と`t.*`を展開した列数・式の列数・表示ヘッダ・参照ヘッダが常に一致する。
展開と評価に別々の定義を使わない。

担保: `SelectProjection.create`が展開結果とヘッダを1回だけ作り、`Plan.runSelect`の射影も同じ`SelectProjection`を使う。

回帰テストはヘッダと式の列数、項目が空の場合に入力スキーマを使うことを検査する。

### INV-12: Cursorの位置範囲は常に有効

`Cursor`は次の範囲を常に満たす。

```text
0 <= Pos <= End <= Data.Length
```

範囲外のスライスは構築できず、`CorruptionError`として拒否される。
範囲計算は巨大な長さでもオーバーフローしない。

担保: `Cursor.fsi`のレコード隠蔽、`Cursor.create` / `Cursor.createSlice` / `Cursor.advance`。

回帰テストは負のoffset/length・境界超過・オーバーフロー相当の入力を検査する。

### INV-13: BloomFilterのビット数は8の倍数

Bloom filterは次の関係を満たす。

```text
BitCount % 8 = 0
Bits.Length = BitCount / 8
```

この関係を満たさない直列化データは`CorruptionError`として拒否される。

担保: 作成時の8単位への丸め（`bitsFor`）と、読み込み時の検査（`deserialize`）。

回帰テストは件数の負値・複数の誤検出率・往復変換・false negative・不正な直列化データを検査する。

### INV-14: memtableのApproxBytesは正確

`Memtable.ApproxBytes`は保持中の全エントリの`Entry.managedBytes`の合計と一致し、挿入順や重複キーに依存しない。

担保: `Memtable.fsi`のレコード隠蔽と`Empty` / `insert` / `apply`に限った構築、
`Entry.takeOwnership`が配列を複製してもサイズを変えないこと。

プロパティテストは重複キー・tombstone・BLOB・可変長TEXT・挿入順の反転・挿入後の配列変更を検査する。

### INV-15: RowReaderの状態は一意

`RowReader`の状態は`Reading` / `Exhausted` / `Closed`のいずれか1つである。
解放は1回だけ行われ、`Exhausted`と`Closed`はどちらも解放済みで`TryRead`の結果だけが異なる。

担保: private discriminated union `RowReaderState`（`Reading`が`Op`を保持する）と`releaseTo`。

回帰テストは終端・Dispose・Dispose後の`TryRead`を検査する。

## 並行実行とライフサイクル

### INV-16: Sessionのロック規約

- 接続ローカルの状態（transactionと読み取り数）は、その接続の操作からだけ見える。
- 接続内の操作は直列化される。
- transaction外の書き込みとBEGIN・COMMIT・ROLLBACK・DDL・CloseはDB全体で直列化される。
- SELECTのみのバッチと、明示transaction内のSELECT / DMLは、他の接続の書き込みを待たない。
- 読み取りはDDLを待たず、DDLも読み取りを待たない。DDLの排他が待つのは書き込みとBEGINだけである。
- 文を跨ぐ書き込み可能な明示transactionがある間はDDLを拒否する。
- 読み取り・読み取り専用transaction・暗黙transactionはDDLの可否に影響せず、GC境界にだけ寄与する。
- `BEGIN READ ONLY`は同じ接続の書き込み（DML・ANALYZE・DDL）を拒否し、他の接続のDDLを拒否も待ちもしない。
- 自動`ANALYZE`は`Session.writeGate`の外で走るが、接続ローカルの状態（`TxnState`）を書き換えない
  （走査中のBEGIN / COMMIT / Closeを上書きしない。ANALYZE開始時に捕捉した状態を書き戻さない）。
- `Close`は読み取りleaseが0になるまで待つ。接続の読み取り数は他接続の分を含まない。
- 読み取りのsnapshot取得は、捕捉後に公開されたcommitを`LastCommitSeqNo`で検出して取り直す（INV-68）。
- 放棄されたtransactionの回収は、書き込みだけでなく読み取りのsnapshot取得でも行う（INV-17/22）。

担保: `Session.stateGate` / `Session.writeGate` / `DatabaseHost.stateGate` / `DatabaseHost.writeGate`、
snapshot登録の種別（`Transaction` / `ReadOnlyTransaction` / `Statement`）、`TransactionExists`、`AcquireReadSnapshot`。

回帰テストは読み取り中の書き込み・書き込み中の読み取り・
明示transaction中のSELECT / DMLが他の接続の書き込みを待たないこと・
DDL排他中のSELECTとストリーミングSELECT・Close待ち（接続/host）・並行snapshot・同一Sessionの並行使用・
BEGINが書き込みを待ちSELECTを待たないこと・読み取り専用transactionがDDLを拒否しないこと・
自動ANALYZEが走査中のBEGINを上書きしないことを検査する。
ロック規約は決定的テストで検査し、ランダムなストレステストは行わない。

### INV-17: leaseの所有権

process lockとtransactionのleaseは所有者が一意に決まる。
二重解放は無害で、接続がCloseされずに捨てられても最後のleaseのGCで登録が外れる。
DBの所有者は1つで、接続ごとの所有権トークンを持たない。

担保: `ProcessLockLease` / `ProcessLock.release` / `ForceRelease`、`TxnState.Lease`の`RegistrationLease`、`DatabaseHost`。

回帰テストは未commitのtransactionのGC・存続中のtransaction・Dispose・別プロセスからのopen・
Close後の再openを検査する。

### INV-22: mutable状態は許可されたスロットだけに残す

`Session.fs`・`SessionPool.fs`・`DatabaseHost.fs`・`CommitDurability.fs`・`Transactions.fs`（`RootRuntime`）に残すmutableは、
状態discriminated unionを保持するスロット、`readers`カウンタ、SeqNoの高水位だけに制限する。

- `CommitDurability.SyncState`: `Idle` / `Leading` / `Failed`
- `DatabaseHost.HostLifecycle`: `Running of Committed` / `Closed of Committed`
- `Session.LocalSession`: `Open of TxnState` / `Closed`
- `SessionPool.PoolLifecycle`: `Open` / `Closed`
- `RowReader.RowReaderState`: `Reading` / `Exhausted` / `Closed`
- `RootRuntime.SeqNoHighWater`: 書込みに成功したSeqNoの単調増加の最大値（INV-71）

クエリ局所の例外は`ValueSet.IndexedValues`と`BloomFilter.BloomBuilder`だけにする。
bool・option・カウンタを別々に保持して成立してはいけない組み合わせを作らない。
詳細は [`coding-conventions.md`](coding-conventions.md) を参照する。

回帰テストはcommit durability・並行Session・Close・SessionPoolを検査する。

### INV-24: 公開Versionとファイルrefcount

compactionの公開状態は、Versionの世代・採番・参照中ファイルの一貫性を保つ。

- 公開されるVersionの`Generation`と`NextFileNumber`は単調である。
- installされたVersionが参照するファイルは存在し、pin中は削除されない。
- retiredファイルはpinが0になってから削除される。
- 走査はSessionのread leaseより長くVersionをpinしても、ファイルを見失わない。
- leaseの後始末は自然終端・途中破棄・エラーのどこで止まっても1回だけ行われる。

担保: `VersionCoordinator`のpin / release、`SstScan.withResource`、`RowStore.getAtMasked`の短いlease。

プロパティテストは並行読み取り・書き込み・snapshot pin・固定シードの操作列・Generation・採番・
Versionの妥当性・pin中のファイル存在を検査する。
プロセス断をランダム操作列へ挿入するテストは未実施である。

### INV-25: commitのWAL位置はfsync前に登録

commitのWAL位置は、fsyncの待機を始める前に、同じfsyncで永続化される対象へ含まれる。
待機中のすべてのcommitが最後のfsyncで覆われる。

担保: `CommitDurability.Register` / `Await`、`DatabaseHost.serialized`の統合経路
（`Register`単体では登録漏れを検出できない）。

回帰テストは、同時の3commitが2回のfsyncにまとまり、最後のfsyncが3番目のWAL位置まで届くことを検査する。

### INV-26: 確定状態とtransactionを分離

全接続で共有する確定状態はtransactionを保持せず、接続ローカルのtransactionはその接続だけが保持する。
文の実行時だけ両者を合成する。
transaction中はBEGIN時点のCatalogを、外は最新の確定Catalogを使う。

担保: `Committed`（`Root` / `Store` / `Catalog` / `Manager` / `DeferDurability`）、
`HostLifecycle`、`ExecState`、`Txn.CatalogAtBegin`。

回帰テストはSessionPool・DatabaseHost・Sessionのtransaction・再オープン・DDL排他で経路を検査する。

## 式、射影、検索

### INV-18: 式ノードのchildrenとarity

`Expr.plugChildren (Expr.children e) e`は元の式を復元し、子の個数が合わなければ`InternalError`を返す。
子の列挙はすべての`Expr` caseを網羅する。

担保: `Expr.children`と`Expr.plugChildren`を`Expr.mapChildrenState`の1つの網羅matchから導出する。
`AstTests.allNodeKinds`は葉・1～3個の子・可変長の子・CASEのELSE有無・LIKEのESCAPE有無・サブクエリを含む型を網羅する。

回帰テストは復元順・渡した順序どおりの組み立て・arity不一致の`InternalError`を検査する。
新しい`Expr` caseを追加したら`allNodeKinds`にも追加する。

### INV-27: DB・プロセス寿命の可変キャッシュを持たない

DBとプロセスの寿命にわたる可変キャッシュを持たない。
式評価とSSTable読み取りの前計算は、計画時または`Version`構築時に作った不変値であり、行ごとに再解決しない。
クエリ局所の可変状態は演算子の寿命に閉じる。
接続（`Session`）寿命の解析・計画キャッシュは例外とし、サイズ上限を持ち、
カタログ参照が変わったら計画キャッシュを無効化する。
キャッシュした計画に実行時状態（snapshot・Txn・Scope）を持ち越さない。

担保: `Eval.Prepared`、`FileMetaData.ReadInfo`、コーディング規約の許可リスト。

回帰テストはリテラル述語・LIKEパターン・DISTINCT・GROUP BY・ハッシュ結合・再オープン時の破損検出を検査する。

### INV-28: 索引エントリの値は空

索引keyspace `i:<index>`の値は常に空で、論理キーは索引列と主キー列をこの順で連結したものとする。

- 索引エントリを書く経路は、索引値として空を書く。
- 同じtransaction内の索引書き込みは、そのtransactionの索引スキャンから見える（overlay）。
- 索引スキャンは索引列と主キーをキーから復号し、被覆外の列は主キーlookupで補う。
  `Unloaded`を公開しない。
- 被覆列（索引列 + 主キー）だけを参照するconjunctはfetch前に評価してよいが、WHERE全体は呼び出し側で再評価する。
- UNIQUE backfillはキーだけを走査して重複を検査する。
- `ALTER TABLE`はテーブル本体の行だけを書き換える。

担保: `RowDml.applyIndexChange` / `DdlIndex.backfillIndex` / `RowKey.indexKey` /
`opOfIndexScan` / `ExecContext.fetchMissing` / `RowStore.scanKeys`。

回帰テストは索引値が空であること・キー復号・maskされた列の`Unloaded`・transaction書き込みのoverlay・
非被覆索引のfetch・複数のNULL・ALTER TABLEを検査する。

### INV-31: INLは右部分木の制約を落とさない

インデックス入れ子ループは右部分木を実行しないため、右の走査が吸収した制約をresidualとして再評価できなければならない。
再構成できないときはINLを選ばない。
再構成した述語の列は右側の列マスクに含まれる。

担保: `ScanPlanner.impliedByScan` / `JoinStrategy.absorbedPredicates` / `JoinStrategy.chooseJoinAlgorithmWith`、`OptimizerJoinExec.execIndexJoin`。

回帰テストは右のpk lookup / index lookupがresidualを再構成すること・索引が見つからない場合はINLを選ばないこと・
吸収済み述語を落とさないことを検査する。

### INV-32: 射影の`*`は論理スキーマ順

`SELECT *`と`t.*`の列順はFROM順とし、JOINの物理レイアウトや結合順の並べ替えに依存しない。

担保: `SelectProjection.create`、`OpsProject.project`、`ProjectFrame`。

回帰テストはJOINの並べ替え・派生テーブル・`INSERT ... SELECT *`でFROM順の列を返すことを検査する。

### INV-33: ハッシュ結合の実行戦略は結果と資源の寿命を変えない

ハッシュ結合のbuild側は結果に影響しない。LEFTは左行を失わない。
一時パーティションは読み終えた時点で削除され、早期終了でも残らない。

担保: `OpsJoinHash`、`ScanScope`。

回帰テストは左buildと右buildの結果一致・左退避時のフォールバック・早期終了後の一時ファイル残存・`HashJoin(left)`のEXPLAIN表示を検査する。

### INV-34: 走査とポイント検索のtombstone

範囲走査は可視・最新・非tombstoneのエントリだけを返す。
ポイント検索は最新版をそのまま返し、削除を`Value = None`で示す。

`RowDml`のoverlayは「走査にtombstoneは現れない」ことを前提にする。
この契約を回帰テストで固定する。

担保: `StorageEngine.scanAtValues` / `scanAtMasked` / `getAtMasked`、`RowStore.getAtMasked`。

回帰テストは`StorageEngine: 走査はtombstoneを返さず、ポイント検索は削除をValue = Noneで返す`（memtableとSSTableの両方）を検査する。

### INV-35: 統計キーはテーブル定義の寿命に従う

`ANALYZE`が保存する`stats:<table>`は、そのテーブル定義が存在する間だけ有効である。

- `DROP TABLE`はテーブル・索引・統計を同じカタログ差分で消す。
- `ALTER TABLE ... ADD COLUMN` / `DROP COLUMN`は統計をtombstoneにする。
- `RENAME COLUMN`と`ALTER COLUMN`は行を書き換えないため統計を保持し、列名を追随させる。
- 統計が無い・古い場合は見積りが粗くなるだけで、クエリ結果は変わらない。
- 列統計は`ANALYZE`が作り、COMMITする行でmin/maxとヒストグラム外側を広げるだけの増分更新を行う
  （純粋なINSERTでは`Nulls`と既存MCV件数も加算、NDVは更新しない）。
  2列の相関用の`ColumnPairs`は`ANALYZE`の標本から作り、統計と同じ寿命で消える。
  確定したINSERT/DELETEは`RowCount`を増減し、`Changes`を積む。
  UPDATEは行数を変えない。

回帰テストは`SqlReference: ANALYZEの統計は再オープン後も残り、ALTER TABLEで消える`と
`Catalog.save / load: 統計を往復し、removeTableで消える`を検査する。

### INV-36: 真偽の解釈は1か所で行う

`WHERE` / `HAVING` / `ON`、`NOT`、`AND` / `OR`、`CASE WHEN`、`IS [NOT] TRUE/FALSE/UNKNOWN`は同じ規則を使う。

- `BOOLEAN`はそのまま、`INTEGER`は`0 = FALSE`・非`0 = TRUE`、それ以外の型は`UNKNOWN`。
- `NOT`は`UNKNOWN`を`NULL`へ戻し、`WHERE`は`UNKNOWN`を偽として扱う。

担保: `Eval.truthOfValue`が唯一の変換で、実行演算子の構築時も同じ解釈を使う（`Eval.matchesWithV`）。

回帰テストは`Eval.eval: 真偽の解釈はWHERE / NOT / CASE / IS UNKNOWNで一致する`と
`SqlReference: WHEREの真偽とNOT / CASE WHEN / IS UNKNOWNが一致する`を検査する。

### INV-37: マージ結合のキーは連言の位置の対応を保つ

等値キーのペアはONの連言の位置で決まる。
左右を列名で独立に並べ替えると、名前が一致してもペアが反転し、誤った列同士を比較して静かに0行になる。
対応が崩れる場合や、片側の走査順が結合キーと一致しない場合はマージ結合を選ばない。

担保: `JoinStrategy.mergeKeyOrderFor` / `JoinStrategy.chooseJoinAlgorithmWith`。

回帰テストは`JoinStrategy.chooseJoinAlgorithm: クロス名の等値でも列の対応を保つ`と
`SqlReference: クロス名の等値結合は行を取りこぼさない`を検査する。

### INV-38: 退避した値集合のBloomはSQL等値の全表現を網羅する

`ValueSet`のOnDisk Bloomは偽陰性を出してはならない。
SQLの等値は型・DECIMALのスケール・DATE/TIMESTAMPを跨ぐため、等値になり得る表現をすべてキーにする。
偽陽性はブロック読みを増やすだけで正しさに影響しない。

担保: `ValueKey`（数値のInt/Decimal/Real、DECIMALの末尾0除去、
DATEと同日00:00UTCのTIMESTAMP）、格納側と探査側で同じ候補集合を使う`addBloom` / `Contains`。

回帰テストは`ValueSet: 退避しても型・スケール違いの等値を取りこぼさない`と
`ValueSet:  退避してもDATEと同日00:00 UTCのTIMESTAMPを等値に扱う`を検査する。

### INV-39: 等値キーの符号化はSQLの等値と一致する

`DISTINCT`・`GROUP BY`・ハッシュ結合は同じ等値で行をまとめる。
退避後も同じ等値で重複排除する。

- `DECIMAL`の`1.0`と`1.00`、`REAL`の`-0.0`と`0.0`、`INTEGER`と同値の`DECIMAL`は同じキーになる。
- ストレージの値符号化（DECIMALのスケールを保存する）を等値キーに使わない。

担保: `KeyBuilder.ofValues`、`ValueCodec`、`OpsDistinct.distinct` / `OpsAggregate.aggregate`の退避グループキー /
`OpsJoinShared.encodeNormalizedKey`、退避runの「正規化キー + 元の値」。

回帰テストは`SqlReference: DISTINCTはDECIMALのスケール違いを同じ値とみなす`と
`集約: 退避してもDECIMALのスケール違いを同じグループにする`と
`SqlReference: DISTINCT集約は退避しても型の違う同じ値を1つに数える`を検査する。

### INV-40: 有限のREALから非有限値を作らない

有限の入力から`NaN` / `±Infinity`を作らない。
作られる場合は演算の時点で`ConstraintViolation`にする。
入力自体が非有限の場合は汚染として伝播する（ストレージには保存できる）。

担保: `Eval.realArith`、`SUM` / `AVG`の`SumReal`。

回帰テストは`SqlReference: REALの 演算が無限大になる場合はエラー`を検査する。

### INV-41: 集約の作業メモリは`Seen`を含めて全体で計上する

`COUNT(DISTINCT) ... GROUP BY`の`Seen`はグループごとに持つが、上限は全体で計上する。
グループ局所に判定するとグループ数に比例して上限を超える。

- 上限を超えたら、その行以降を退避する。
- 退避後の畳み込みでも既存グループの状態増分を計上する。
- 極小の`WorkMem`でも1runあたり最低64値（最大2KiBの超過）までまとめる。
- 上限判定のコストはグループ数に依存しない。

担保: `seenBytes` / `bucketBytes` / `used`、`Spill.foldEntries`、`Acc.SeenCount`。

回帰テストは`集約: DISTINCTの値が上限を超えても全集約関数が同じ結果`と
`集約: 最後のスピル以降に溜まったDISTINCT値も結果に含める`を検査する。

### INV-42: 比較の型は計画時に判定し、行の有無に依存させない

比較が型エラーになる組み合わせ（INTEGERとTEXTなど）は、対象が0行でも計画時に`TypeError`にする。

- 列の宣言型・リテラル・`Expr.Value`・`CAST`から型が決まる比較
  （Eq/Ne/Lt/Le/Gt/Ge、BETWEEN、INリスト）を対象にする。
- 演算・関数・集約の結果は型を決めないので実行時の判定に委ねる。

担保: `SqlValueCompare.typesComparable`、`EvalPrepare.checkComparableTypes`、`compareValuesV`、
`Binder.qualify`、`DmlOps.updateWith` / `deleteWith`。

回帰テストは`SqlReference: 比較できない型は行が0件でも計画時にTypeError`を検査する。

### INV-43: 解析用の修飾失敗でON述語を落とさない

結合順の解析でONの修飾に失敗しても、述語を捨てて`on=TRUE`（直積）にしてはならない。
修飾に失敗したONは実行時と同じエラーを返し、どの結合にも昇格できなかったONは結合の上に残る。
参照先が判明しないONがあるINNER区間はFROM順に固定する。

担保: `Binder.qualify`、`buildJoin`、`Logical.Filter`、`JoinBuildOrder.canReorderOns`。

回帰テストは`SqlReference: 型の違う列の 等値結合はTypeError`・
`PlanBuilder.buildLogicalWith: WHEREの結合述語はINNERのONへ昇格する`を検査する。

## 永続化とリソース管理

### INV-19: 保持側は所有権を複製

memtableやtransactionなど保持する側は、渡されたキーと行の複製を所有する。
呼び出し側が配列を書き換えても格納内容と順序は変わらない。
`SstEntry`は読み取り専用ビューで複製せず、走査で得たエントリは保持しない。

複製コスト（1行あたり約0.4µs）より正しさを優先し、commit経路で複製を省く最適化は行わない。

担保: `Entry.takeOwnership`、`Memtable.insert`、`Transaction.setSlot`、`Session.Execute` / `TryOpenReader`、`SqlValue.copyRow`。

回帰テストはキー配列・行配列・BLOBを挿入後に変更してもTree・transaction・RowReaderの結果が変わらないことを検査する。

### INV-20: Writerのチャンク順

`Writer.Chunks`は先頭が最後に書いたチャンクになる逆順を保つ。
出力は配列の末尾から埋め、`List.rev`を使わない。

担保: `Writer.fsi`の型隠蔽と`Writer.Empty`・各write関数に限った構築。
レコード式から`Chunks`を直接組み立てるとコンパイルエラーになる。
型のdocコメントに逆順であることを明記する。

回帰テストは64チャンクを混在させ、期待バイト列と完全一致することを検査する。

### INV-29: spillファイルのライフサイクル

`Spill`が作るrunファイルは書き込み後に閉じられ、読み終わったら削除される。
同じ行を繰り返し読む用途では閉じるだけにし、使い終わった時点で削除する。
上限判定のために開いたrunも、超過時に閉じる。
早期終了やエラーでも開いたままのrunを残さない。
途中で残ったrunはDBを開くときに一定時間を超えたものだけ回収する。

担保: `SpillRun.openSink` / `closeSink`、読み取りの`SpillRun.foldRunKeep`、
`Spill.reopen` / `reopenKeep`、`SpillRun.repartitionRun`、`ScanScope`、`SpillRun.sweepStale`（24時間超）。

回帰テストは上限超過・再open・破損run・不在ディレクトリ・早期終了・DISTINCT・集約・結合アルゴリズムでの残留を検査する。

## トランザクションと整合性

### INV-21: UNIQUEの論理予約

UNIQUE索引の物理キーは「索引値 + 主キー」なので、主キーが違えば同じUNIQUE値でも衝突しない。
同じUNIQUE値を論理予約キーとしてtransaction中に保持し、commit時に競合を検出する。

- 予約は参照カウントで管理し、同じ値の予約はキー1件にまとまる。
- transaction内で値が消えたら予約を解放する。
- commitは物理書き込みキーと残る予約の和集合で競合を判定し、commitした予約をcommit SeqNoで履歴へ登録する。
- 予約だけのcommitでもSeqNoを進める。
- NULLを含むUNIQUE値は予約しない。
- 文内で確定した値の重複も検出する。
- 予約は物理エントリを持たないため、CREATE UNIQUE INDEXのbackfillは不要である。

担保: `Transaction.reserveUnique` / `releaseUnique` / `writeKeys`、`TransactionManager.commit`、`DmlOpsShared.UniqueGuard`。

回帰テストは予約の重複排除と参照カウント・解放した予約の非競合・論理予約の競合・
activeなしでの予約破棄・Session間のINSERT/UPDATE・NULL・rollbackを検査する。

### INV-23: 結果行はLoadedRow

公開APIへ返す行は`LoadedRow`だけで、`SqlValue.Unloaded`を外へ出さない。
`Unloaded`は列マスク復号の内部プレースホルダーで、SQLのNULLではない。

担保: caseを隠したstruct discriminated union `LoadedRow`、`LoadedRow.create`、
`StatementResult.Create` / `StatementResult.OfRows`、`RowReader.TryRead`の`LoadedRow option`。

回帰テストはUnloaded行の拒否・StatementResultへの混入防止・`SqlValue.dataType`での拒否を検査する。

### INV-30: 外部キーの参照整合性

外部キーは親テーブルの主キーだけを参照する。
CREATE TABLEの時点で列名を解決し、`TableDefinition.ForeignKeys`へ保存する。
DMLは即時RESTRICTを適用し、検査結果は行数を問わず同じにする。

- 子のINSERT/UPDATEで親行がなければ`ConstraintViolation`を返す。
- 外部キー列にNULLが含まれる場合は参照を要求しない（MATCH SIMPLEに相当）。
- 親のDELETEで参照中の子行があれば`ConstraintViolation`を返す。
- 親の主キーは更新できないため、親側の主キー更新検査は不要である。
- 検査は行を書いた後のtransaction状態で行い、同一文の先行行は参照でき、後続行は参照できない。
- DROP TABLEは参照先を持つテーブルを拒否する。
- DROP COLUMNは外部キーに使われる子・親の列を拒否する。
- RENAME COLUMNは外部キー定義の列名を追随させる。

担保: `ForeignKey.resolveCreatedTable` / `checkChildRow` / `checkParentDelete`、
文単位の準備（`prepareChildChecks` / `prepareParentDeleteChecks`）。
カタログは末尾に外部キー定義を追加する形式とし、導入前の定義は外部キーなしとして読む。

回帰テストは参照先省略・NameError・主キー以外・型不一致・複合主キー・カタログ再オープン・
INSERT/UPDATE/DELETE・自己参照（INSERT / UPDATE / 同一文の先行行）・DROP・RENAME・ADD COLUMNを検査する。

### INV-44: 放棄されたtransactionの回収

接続がCloseされずにGCされても、二度とcommitできないtransactionを`TransactionManager.Active`に残さない。
回収は冪等で、既にcommit / abort済みの`TxnId`は無視する。
明示的なcommit / rollback / Closeは通知しない。

担保: `RegistrationLease`のfinalizerと`DatabaseHost`への通知、次の書き込みでの`TransactionManager.abortId`。

回帰テストは`DatabaseHost: 放棄されたtransactionは次の書き込みでmanagerから回収される`、
`DatabaseHost: commitせずに捨てたtransactionもGCされれば登録が外れる`を検査する。

### INV-45: commitできないCOMMITは接続をtransaction外へ戻す

write-write競合や書き込みバッファの上限超過でCOMMITが失敗したtransactionは再試行してもcommitできない。
失敗したtransactionを開いたまま残さず、接続をtransaction外へ戻す。
競合以外のCOMMIT失敗（WALのI/Oなど）はtransactionを残し、再COMMITできる。
transactionが無い状態の`ROLLBACK`は成功し、`COMMIT`だけがエラーになる。

担保: `DatabaseHost.Commit`、`CommitOutcome.RolledBack`、`Session`の接続ローカル更新、`Engine.executeRollback`。

回帰テストは`SessionPool: 競合したCOMMITはtransactionを自動的にrollbackする`、
`SessionPool: SQLのCOMMIT競合でもtransactionが閉じる`、
`DatabaseHost: 上限を超えたtransactionのCOMMITも自動でrollbackする`、
`Wal.append: 書きかけの末尾を切り捨ててから追記する`を検査する。

### INV-46: fsync失敗で適用済みのCOMMITの結果を捨てない

commitが適用済みなら、fsyncが失敗してもその結果を捨てない（WAL再生で復元できる）。
適用済みの結果と永続化エラーは区別して呼び出し元へ伝える。
BEGIN / ROLLBACKと失敗した文はWALを進めないのでfsyncを待たない。

fsyncの失敗状態は`CommitDurability.Recover`（公開は`Session.RecoverDurability`）で解除できる。
失敗状態では新しいcommitを受け付けないためWALは変わっておらず、
最後に失敗した位置をfsyncし直せば永続化は回復する。失敗位置が不明なら回復できない。

担保: `DatabaseHost.serialized`の`(runの値, 永続化エラー)`、`CommitOutcome.CommittedUnsynced`、`Session`の接続ローカル更新、`CommitDurability.Recover`。

回帰テストは`DatabaseHost: fsync失敗のCOMMITは適用済みをCommittedUnsyncedで返す`、
`DatabaseHost: fsync失敗後もBEGINとROLLBACKは成功する`、
`Session: fsync失敗のCOMMITはtransactionを閉じてからエラーを返す`、
`DatabaseHost: fsync失敗後でもRecoverDurabilityで書き込みを再開できる`、
`CommitDurability: Recoverは最後に失敗した位置を同期し直す`を検査する。

### INV-47: 集約後の式はGROUP BY値と集約値だけを参照できる

集約後の行は「GROUP BY値 + 集約値」の位置だけに意味がある。
集約後の式の評価は行ごとに式を書き換えず、コストが行数に比例しない。
評価できるのはGROUP BY値と集約値への参照だけで、残った列参照は行を1つも評価する前に`NameError`になる。
表示が同じでも型が違う式（`1`と`1e0`）を同じ集約・GROUP BYとして扱わない。
`ORDER BY COUNT(*)`・集約の別名・序数・`GROUP BY`式も同じ規則に従う。

担保: `AggExpr`のスロット参照と正規化キー（`exprKey`）。

回帰: `sortBy: 集約後の行を集約呼び出し・GROUP BY式で並べ替えられる` /
`SqlReference: ORDER BYは集約式・集約の別名・序数・GROUP BY式で並べ替えられる`。

### INV-48: DMLの候補走査はWHEREの十分条件だけを使う

`UPDATE` / `DELETE`の候補走査は`SELECT`と同じ規則で選んでよいが、候補の十分条件にだけ使う。
行の可否は常に`WHERE`の再評価で決める。

- 走査が広めに返しても結果は変わらない。
- `WHERE`の連言が相関`EXISTS` / `IN`のセミ/アンチ結合へ置き換えられる形なら、候補走査をその結合で絞ってよい。
  結果は元の連言と厳密に一致する。
- `UPDATE` / `DELETE`は候補を文の開始時点の状態で評価してから書き込むため、文内の先行行の更新は見えない。
- 型検査と列マスクは元の`WHERE`から作る。
- 修飾・型検査に失敗する`WHERE`は全走査で進め、エラーは元の`WHERE`の検査が返す。

担保: `Engine.narrowDmlCandidates`、`checkPrepared` / `checkComparableTypes`。

回帰: `SqlReference: DMLの相関サブクエリはdecorrelationの有無で結果が変わらない` /
`SqlReference: DMLは候補を集めてから適用するので文内の更新は見えない` /
`SqlReference: UPDATE / DELETEは索引・主キーの走査で候補を絞ってもWHEREで再評価する`。

### INV-49: LEFTを跨ぐINNERはONの参照が閉じるときだけ繰り上げる

`LEFT JOIN`より後ろのINNER（`CROSS JOIN`を含む）を前へ動かしてよいのは、
ONの参照がその`LEFT JOIN`より前の表だけで閉じているときだけである。
先頭区間の表を1つも参照しないINNER（直積）は繰り上げない。
繰り上げても中間結果の行数は変わらない。
参照が閉じないINNERは元の位置に残す。

担保: `JoinBuildStep.hoistAcrossLeft`。

回帰: `PlanBuilder.buildLogicalWith: LEFT JOINを跨ぐINNERは前へ繰り上げる` /
`SqlReference: LEFT JOINを跨ぐINNERはLEFTより前に繰り上げる`。

### INV-50: 結合順の見積りと実行時のアルゴリズム選択は同じ条件を使う

結合順の見積りと実行時のアルゴリズム選択は同じ条件を使う。
ずれるとDPが実行しないアルゴリズムのコストで順序を決めてしまう。

- 結合キーは両側が同じ型の等値だけとする。
  型が違う等値はresidualとして評価し、入れ子ループとして見積もる。
- INLの候補は右部分木が走査のときだけとする。
- マージ結合の候補は左が走査のときだけとする。
- 等値キーが1本も無い辺だけなら入れ子ループとして見積もる。
- INLの索引選択とマージのキー対応は、計画側・実行側が同じ判定を使い、二重実装しない。
- スピル量の見積りは結合順のコストと`EXPLAIN`で共有する。

担保: `CostModel.isJoinKeyEquality`、`JoinStrategy.chooseJoinAlgorithmWith` / `joinLookupFor` / `mergeKeyOrderFor` / `InlMaxOuterRows`、
`JoinOrderItem.Lookupable`、`PlanState.ScanInput`、`CostModel.spilledBuildRows`。

回帰: `JoinOrder.selinger: 等値キーの無い辺は入れ子ループのコストで見積もる` /
`JoinOrder.selinger: 右が走査でなければINLのコストにしない` /
`JoinOrder.selinger: 初期テーブルがキー順ならb→cの順を選ぶ` /
`JoinOrder.selinger: 主キーと索引の両方があるとき主キーのINLコストを使う` /
`JoinStrategy.joinLookupFor: 主キーが被覆すればprefix NDVの小さい索引より優先する` /
`JoinStrategy.mergeKeyOrderFor: 走査順の先頭が結合キーでなければマージしない` /
`SqlReference: 型が違う等値は結合キーにせず入れ子ループになる`。

### INV-51: 実測行数の計測は`EXPLAIN ANALYZE`だけが有効にする

行数の計測は`EXPLAIN ANALYZE`だけが有効にし、通常経路に計測のラッパを挟まない。
台帳はクエリごとに結果と一緒に捨てる。

担保: `ExecContext.RowCounts`（既定`None`）、`OptimizerExec.execWithCounts` / `countOutput`。
計測の対象は`Scan`と`Join`だけ。

回帰: `SqlReference: EXPLAIN ANALYZEは走査と結合の実測行数を返す`。

### INV-52: 統計の鮮度はCOMMITしたDMLだけで進み、ROLLBACKで戻る

`TableStats.Changes`は「この統計を取った後に変わった行数」で、`EXPLAIN`の`Stats stale:`の根拠になる。
統計の鮮度はCOMMITしたDMLだけで進み、ROLLBACKでは戻らない。

- 実行中の行数は接続ローカルに置き、確定状態には載せない。
- COMMITと統計の更新は同じtransactionで原子的に決まる。
  同じCOMMITで、コミットする行を使って数値列のmin/maxとヒストグラム外側を広げる
  （NDVは`ANALYZE`まで更新しない）。
- 統計の書き込みは助言情報として扱い、write-write競合と競合履歴から外す。
- 統計の無いテーブルは数えない。
- `ANALYZE`は収集開始時のカタログとの差分だけを`Changes`に残す（INV-70）。
- 変更行数が`SessionOptions.AutoAnalyzeMinChanges`以上で行数の20%以上なら、
  DML/COMMITの後に1テーブルだけ自動`ANALYZE`する（失敗しても文は成功）。
- 旧形式の統計も読み込める（未保存のフィールドは既定値として扱う）。

担保: `TxnState.StatsDeltas`、`Catalog.putStatsInTxn`、`Transaction.putAdvisory`。

回帰: `SqlReference: EXPLAINはANALYZE以降の更新行数を示す`。

### INV-53: クラッシュ復旧はCOMMIT済みprefixを保持し、壊れたCURRENT / 出力をロールバックする

保証レベルは [`crash-consistency.md`](crash-consistency.md) に定義する。
C1（プロセスの異常終了）は保証し、C2（ファイル名の消失）は保持している
WAL / MANIFEST / compaction入力から最善努力で復旧する。

- COMMIT済みのprefixは失わない。
- CURRENTの片方のスロットが壊れても、もう一方からMANIFESTを復旧できる。
- 参照するSSTableが欠けたVersionは選ばない（存在する最後のVersionを使う）。
- MANIFESTとcompactionの入力は、起動時の検証が終わるまで削除しない。
- WALのフレームヘッダー破損（長さ破損を含む）をtorn writeと誤認せず、`CorruptionError`にする。
- 起動時は残っているWALをすべて再生し、復旧済みVersionのSSTableに含まれるSeqNo以下は適用しない。

担保: `CURRENT.A` / `CURRENT.B`、`Manifest.openOrCreateWith`、`Manifest.collectGarbage`、WAL v2のヘッダーCRC。

回帰: `CrashConsistency: CURRENTの片方を壊しても再オープンできる` /
`CrashConsistency: CURRENTの両スロットが失われてもMANIFESTから復旧する` /
`CrashConsistency: 最新WALの名前が失われてもflush済みデータは残る` /
`CrashConsistency: 新しいSSTableの名前が失われてもWALから復旧する` /
`CrashConsistency: compactionの出力名が失われても前のVersionと入力から復旧する` /
`CrashConsistency: WAL v2のフレームヘッダー破損はCorruptionError`。

### INV-54: 索引の等値検索は接頭辞の上限で切る

`TEXT` / `BLOB`の符号化では、短い値の`prefix`が「その値 + NUL + 続き」のバイト接頭辞になる。
索引の等値検索は`[prefix, prefix ++ 0xFF)`の範囲に限り、NUL継続値を等値に含めない。
生の接頭辞一致を索引の等値判定に使わない。

担保: `KeyBuilder.equalityPrefixUpper` / `inEqualityPrefix`、`RowDml.scanByIndexPrefixWithSlots`。

回帰: `KeyBuilder.inEqualityPrefix: NUL継続値を等値から除外する` /
`SqlReference: BLOB索引の等値検索はNUL継続値を返さない` /
`SqlReference: BLOBのUNIQUEはNUL継続値を重複と見なさない` /
`SqlReference: 外部キーの子行検索はNUL継続値を一致と見なさない`。

### INV-55: 相関サブクエリへ渡す外側行はクエリ入力（FROM順）へ詰め替える

相関サブクエリの外側参照は計画時にクエリ入力（FROM順）の列位置へ解決される。
実行時の行が結合順を並べ替えた物理順でも、外側参照が別の列を読んではならない。
評価行に存在しない列は外側参照として解決せず、後続JOINのテーブルを参照した場合は`NameError`にする。
相関サブクエリを含まない式に行の複製を追加しない。

担保: `OptimizerJoinExec.rowRemap` / `adaptCorrelated`、`PlanScope.substituteOuterGo`。

回帰: `SqlReference: 相関サブクエリは結合順を並べ替えても外側行を取り違えない` /
`SqlReference: 相関サブクエリ`（既存のWHERE・ON・SELECT・ORDER BY経路） /
`SqlReference: 相関サブクエリの未対応形`（後続JOINの参照はNameError）。

### INV-56: INサブクエリ式のキーは構文で決まる

`InSet`の同じ構文のサブクエリは、出現が別でも同じキーで一致し、内容の違うサブクエリは別のキーになる。
入れ子のサブクエリを含む文は一致させない（静かな誤答にせず`NameError`にする）。
相関`IN`の集合は外側行ごとに作り、識別子を使わない。

担保: `SubqueryKey.ofStatement`と`Membership.Id`、`AggExpr.exprKey`。

回帰: `SqlReference: GROUP BYのINサブクエリは集合ごとに別のキーになる` /
`SqlReference: 相関サブクエリの未対応形`（SyntaxError）。

### INV-57: 集約呼び出しは集約を置ける位置でのみ評価する

集約を評価できるのは集約ノードの上（SELECT項目・HAVING・ORDER BY）だけとする。
`WHERE` / `JOIN ... ON` / `GROUP BY` / `UPDATE`の`SET`に書かれた`AggCall`は、行が1行も無くても計画時に拒否する。
メッセージと種別は実行時と同じにする（`COUNTは集約なのでここでは評価できません` / `NameError`）。

担保: `EvalPrepare.prepare`の`FirstError`と`checkPrepared`。

回帰: `SqlReference: WHEREの集約は0行でも計画時にエラー`。

### INV-58: 既定式は保存後に再パースできる形にする

`ColumnDefinition.Default`はカタログへ文字列で保存でき、再オープン時にパースして復元できる形にする。
式として読み戻せない値は`DEFAULT`に指定できない。

- サブクエリ（`Subquery` / `Exists` / `InSubquery` / `CorrelatedSubquery` / `InSet`）と
  `SqlValue.Unloaded`を含む式は保存できないため拒否する。
- 非有限`REAL`のリテラルは式として復元できないため拒否する。
  `CAST('NaN' AS REAL)`のような式は保存できる。
- `REAL`は小数点付きで書き、`1.0 / 2`が`(1 / 2)`に化けないようにする。
- 保存形は読み戻して書き戻しが一致することをDDL時に検査する。
- 既定式はDDL時に一度評価し、評価エラー・型エラー・`NOT NULL`違反を返す（値は保存しない）。
  実際の値は行を埋めるときに再評価する。

担保: `Expr.toPersistentString` / `Parser.parseExpression`、`DdlDefault.validateDefaultPersistable`。

回帰: `SqlReference: DEFAULTに非有限のREALは指定できない` /
`SqlReference: 非有限REALでも式で書いたDEFAULTは再オープン後も使える` /
`SqlReference: DEFAULTのREAL式は再オープン後も同じ値になる` /
`SqlReference: DEFAULTに サブクエリは指定できない` /
`SqlReference: DEFAULTの評価エラーはDDL時に拒否する` /
`SqlReference: DEFAULTは列型 へ暗黙変換される` /
`Catalog.save / load: DEFAULT式は保存・再読込しても復元される`。

### INV-69: 既定値がNULLのNOT NULL列は作れない

`NOT NULL`列の`DEFAULT`が`NULL`になる場合、行を埋めると`NOT NULL`違反になる。
`CREATE TABLE`と`ALTER TABLE ... ADD COLUMN`の時点で拒否する。
`ALTER TABLE`のADD / DROP COLUMNは、`ANALYZE`の統計（`RowCount * RowBytes`）が
transaction上限以上なら走査前に`CapacityError`を返す。
RENAME COLUMNは対象外。

担保: `DdlDefault.validateColumnDefault` / `alterEstimateExceedsLimit`。
ALTERの行の書き換えはDMLの`TableSchema.validateRow`を通らないため、この検査が唯一の防壁になる。

回帰: `SqlReference: ALTER TABLE ADD COLUMNのNOT NULL既定値はNULLを拒否する` /
`SqlReference: NOT NULL列のDEFAULT NULLはCREATE TABLEでも拒否する` /
`SqlReference: ALTERは統計からtransaction上限の超過を見積もって拒否する`。

### INV-59: 派生テーブルは参照名で引き当てる

派生テーブルの別名は参照名であり、実表名とは独立する。
実表名で派生の計画を引いてはならない。
別名なしの実表と派生の別名が同じ場合は、参照名の重複として先に`NameError`になる。

担保: `Plan.registerSources` / `JoinBuild.bindSource`の`defaultArg r.Alias r.Name`。

回帰: `SqlReference: 派生テーブルの別名は実表名と衝突しない`。

### INV-60: SELECTのみのバッチは開始時のsnapshotで読む

読み取り専用バッチは開始時のcommitted状態を固定して実行する。
バッチの開始snapshotは、文と文の間のcommit + compactionでGCされないよう、バッチの間ずっと登録される。
バッチのsnapshot登録はDDLを拒否せず、DDLも読み取りを待たない。
例外で抜ける経路でもleaseを返す。

担保: `DatabaseHost.AcquireReadSnapshot`の`Statement`種別、`Session.exitRead`、Sessionの`finally`、INV-68の再検証。

回帰: `DatabaseHost: AcquireReadSnapshotWithはバッチのsnapshotをGC境界に固定する` /
`Session: 実行中のDDL中でも他接続のSELECTは完了する`。

### INV-61: 同じ列どうしの等値の選択性はNULL率だけを掛ける

`WHERE t.a = t.a`はNULLでない行すべてで真になる。
独立な2列として`1/max(NDV)`を掛けてはならない。

- 同じ列（修飾子と名前が大小無視で一致）の等値は`1 - NULL率`で見積もる。
- 別の列どうし（`t.a = t.b`）は独立な列として`1/max(NDV)`。
- 統計が無いときは1.0（行を減らさない）。

担保: `CostSelectivity.filterSelectivity`。

回帰: `SqlReference: 同じ列どうしの等値は行を減らさない見積りになる`。

### INV-62: Bushyの区間木には区間内の述語だけを載せる

bushyの区間木には、参照表がすべて区間内にある述語だけを載せる。
区間外を参照する述語を載せると区間木のスキーマで解決できず`NameError`になる。
区間外の述語は結合木全体の上で評価する。

担保: `JoinBuildBushy.bushyResultOf`、`PlanBuilderPredicates.leftoverPredicates`。

回帰: `SqlReference: bushy計画でも区間外を参照するWHEREが使える`
（bushyが選ばれたことを木の形で確認してから、LEFTの後ろの表を参照するWHEREを実行）。

### INV-63: 列パターンLIKEのキャッシュは演算子スクラッチで上限付き

列パターン（`a LIKE b`）のコンパイル結果を演算子の寿命を超えて保持しない。
キャッシュは上限を持ち、DB / プロセス寿命のキャッシュにしない。

担保: `Eval.Prepared.LikeCache`（演算子1つ分、上限1024件）。

回帰: `EvalPrepare.prepare: 列パターンのLIKEは同じパターンをコンパイルし直さない`。

### INV-64: 細工されたSSTableは構造検査でCorruptionErrorにする

層状CRCが正しい（作成側の規約違反）ファイルでも、構造の不整合を`CorruptionError`として拒否する。

- ブロック内のキーは直前キー以上である（同一キーの複数版は許す）。
- ブロックの先頭キーは前ブロックの`LastKey`以上である。
- Footerは`MaxSeqNo`が非負で、`EntryCount = 0`と索引が空が同値である。
- Metaは空（空テーブル）以外の解析失敗を`CorruptionError`にする。

担保: `decodeBlockEntry` / `scanLookupBlock` / `parseRawBlock` / `SstableReader.openPartial`。

回帰: `SstableReader.rangeScanPartial: ブロック内のキーが昇順でなければCorruptionError` /
`SstableReader.openPartial: FooterのMaxSeqNoが負ならCorruptionError` /
`SstableReader.openPartial: エントリ数と索引の有無が食い違えばCorruptionError`。

### INV-65: 相関サブクエリの外側参照は集合演算の枝ごとの入力スキーマで判定する

相関サブクエリが集合演算の枝を持つとき、外側参照は枝ごとの入力スキーマで判定する。
全枝を連結したスキーマで判定すると、別の枝に同名の表があるだけで外側参照を内側と誤判定し、実行時に`NameError`になる。
枝の数が文と合わないときは全体の入力（保守的）で埋める。

担保: `PlanCorrelated.branchSchemasOf` / `PlanCorrelated.branchLeaves` / `PlanScope.substituteStatement`。

回帰: `SqlReference: UNION ALLの枝を持つ相関サブクエリは枝ごとに外側参照を判定する`。

### INV-66: DROPの後始末は失わず、失敗でopenを止めない

DROPの後始末対象はカタログ削除前にジャーナルへ書き、後始末が完了したときだけ消す。
後始末の失敗やジャーナルの破損でopenを止めない。

- カタログ保存が失敗してもジャーナルを消さない。
- 復旧時の後始末に失敗してもopenは止めず、SeqNoを巻き戻さず、ジャーナルを残して次のopenで再試行する。
- ジャーナルはspace単位で解除し、完了したDROPが別の未完了DROPの対象を消さない。
- `CREATE INDEX`もbackfillの前に索引keyspaceをジャーナルへ書き、カタログ保存後に取り消す。
- 起動時はカタログにあるspaceと完了したspaceをジャーナルから外し、失敗したspaceだけを残す。
- ジャーナルを読めない場合もopenは続ける。
- `.orphans/`の孤児は7日を過ぎたものを起動時に回収する。

担保: `DropCleanup.remove`、DROP後の後始末ジャーナル、`Manifest.collectGarbage` /
`Recovery.recover`。

回帰: `Session: カタログ保存に失敗したDROPは後始末ジャーナルを残す` /
`Session: 壊れたDROPジャーナルでもopenは続く` /
`Session: カタログ保存前に落ちたCREATE INDEXの孤児をopen時に回収する` /
`DropCleanup: removeは完了したspaceだけを外す` /
`DropCleanupRecovery: カタログに現れたspaceは掃除せずジャーナルから外す` /
`DropCleanupRecovery: 後始末に失敗してもジャーナルを残して続行する` /
`StorageEngine.openDatabaseWith: 検疫済みの孤児は保持期間を過ぎたら削除する`。

### INV-67: EXISTSの等値相関はValueSetでNULLを保つ

`EXISTS`の等値相関は、意味が保存できる形のときだけ集合照合へ最適化してよい。
対象は単一の`内側式 = 外側式`等値で、内側の投影に集約を含まず、`GROUP BY`・`HAVING`・`LIMIT`/`OFFSET`・集合演算を持たず、
外側式が`FROM`の先頭テーブルだけで閉じる場合に限る。
`EXISTS`と`NOT EXISTS`の結果は、`IN`の`UNKNOWN`（外側NULL、または内側NULLを含む集合で不一致）を`FALSE`へ畳んでも変わらない。
深さ1の相関は外側行をキーに結果を最大1024件メモ化してよく、深さ2以上はメモ化しない。
`SessionOptions.Decorrelate = false`でも結果は同じ。

担保: `PlanCorrelated.tryExtractExistsCorrelation`、`PlanCorrelated.CorrelatedResultCache`、`ValueSet`。

回帰: `SqlReference: EXISTSの等値相関はNULLとNOT EXISTSを保つ` /
`SessionOptions: Decorrelate = falseでもEXISTSの結果は同じ`。

### INV-68: 読み取りのVersion pinは捕捉したsnapshotと整合させる

読み取りのVersion pinは、捕捉したsnapshotと整合しなければならない。
捕捉後にcommitが入ったVersionをpinした場合は、leaseを返してcommitted stateを取り直す。
判定は`PublishedState.LastCommitSeqNo`（公開済みcommitの単調増加値）で行う。
`ActiveSnapshot`は新しい登録で下がる（非単調）ため、境界の比較だけでは
「高い境界でcompactionした後に登録で境界が下がった」場合を見落とす。
`ActiveSnapshot = 0`の全版保持でも、commit SeqNoが進んでいれば取り直す。
再取得が上限（8回）を超えたら`writeGate`の内側で捕捉し、必ず前進する。

担保: `DatabaseHost.snapshotNeedsRetry`、`AcquireReadSnapshotWith`、`PublishedState.LastCommitSeqNo`、
`SnapshotRetryLimit` / `acquireQuiescent`。

回帰: `DatabaseHost: 読み取りsnapshotはcapture後のcommitを検出して取り直す` /
`DatabaseHost: 読み取りsnapshotはGC境界が下がっても捕捉後のcommitを取り直す` /
`DatabaseHost: 捕捉が連続して古ければwriteGate下で捕捉する`。

### INV-70: ANALYZEは書き込みとDDLを止めず、適用時にカタログを再検証する

ANALYZEの全表走査中も、他の接続の書き込みとDDLを止めない。
統計は走査開始時のsnapshotで収集し、適用時に最新カタログで再検証する。

- 収集中に消えたテーブル・列が変わったテーブルの統計は適用しない。
- 索引prefix NDVは現在も存在する索引の分だけ残す。
- `Changes`は収集開始時のカタログとの差分だけを残す（収集前の未反映行数は0に戻る）。
- 明示transaction中のANALYZEは`SyntaxError`。

担保: `DatabaseHost.Analyze`、`StatsCollector.collect` / `apply`。

回帰: `Session: ANALYZEの走査中でも他接続は書き込める` /
`Session: ANALYZEの収集中に列が変わったら統計を適用しない`。

### INV-71: 採番の高水位は書込み済みのSeqNoを巻き戻さない

採番の高水位は書込み済みのSeqNoを巻き戻してはならない。
失敗したDDLのチャンクはflushでディスクへ書かれるため、engineの`NextSeqNo`だけを高水位にすると次のcommitが書込み済みのSeqNoを再利用する。
高水位はDB単位で保持し、プロセス全体には共有しない。

担保: `RootRuntime.SeqNoHighWater`、`RowStore.lastSeqNo`、`TransactionManager.synchronize` / `commitToStoreWith`。

回帰: `RowStore.lastSeqNo: 書込み済みのSeqNoを巻き戻さない`（同期・Backgroundの両方） /
`Session: 失敗したUNIQUE backfillの後でも索引は古いエントリを復活させない`。

### INV-72: 相関EXISTSの書き換えは意味が保存できる形だけを対象にする

decorrelationは、意味が厳密に保存できる形だけを書き換えの対象にする。
満たさない形は従来の評価に残し、結果を変えない。

対象にする条件は次のすべてを満たす場合だけ。

- 相関`EXISTS` / `NOT EXISTS`は深さ1で、内側の投影・ソート・重複排除・フィルタを剥がすと先頭がフィルタになり、
  その述語（結合述語）にサブクエリを含まない。
- 残りの内側の木と剥がした射影・ソートの式が内側スキーマで解決でき、結合述語が左右の結合スキーマで解決できる。
- スカラー相関集約は、単一の集約呼び出しを投影し、`GROUP BY`・`HAVING`・`LIMIT`/`OFFSET`・ `DISTINCT`・集合演算を持たず、
  相関が1つの等値だけである。
- 正の相関`IN`は投影1列と左辺の等値・内側WHEREを`ON`にしたセミ結合に置き換えられる。
  相関`NOT IN`はNULL-awareアンチ結合に置き換えられる。
- `WHERE`をセミ/アンチ結合へ潰せない位置（`SELECT`項目・`OR`配下・`CASE`の条件）でも、3値の意味を保存できる。

意味の保存条件:

- セミは一致する左行を1回ずつ、アンチは一致しない左行を返す。
- キーの等値はSQLの等値（型を跨いだ同値）で判定し、`INTEGER 1`と`DECIMAL 1.0`を同じ値とする。
- `NOT IN`はNULL-awareアンチ結合とし、集合が空なら左辺NULLでも`TRUE`、左辺NULLで集合が空でなければ`UNKNOWN`、
  集合にNULLがあり不一致なら`UNKNOWN`、NULLを含まず不一致なら`TRUE`になる。
- マーカーは「一致 = `TRUE`」「一致なし & `nullKey`成立 = `NULL`」「それ以外 = `FALSE`」とし、
  `EXISTS`は2値なので`keyOn` / `nullKey`を持たない。
- スカラー相関集約の結果は、合致するグループが高々1つであることと一致する。
  一致しない場合、`COUNT`は0、`SUM`/`AVG`/`MIN`/`MAX`は`NULL`になる。
- 生成される内部列名は、ユーザー列や他の相関サブクエリと衝突しない。
- 右が退避しても結果は変わらない。
- `SessionOptions.Decorrelate = false`でも結果は同じ。

担保: `Decorrelate.rewrite` / `DecorrelateScalar.scalarSourceOf` /
`DecorrelateSemi.semiInSourceOf` / `DecorrelateSemi.antiInSourceOf` /
`DecorrelateMark.markSourceOf`、`Logical.SemiJoin` / `AntiJoin` / `MarkJoin`、`SqlValueCompare.keyNormalize`。

回帰: `SqlReference: 相関EXISTS / NOT EXISTSはセミ・アンチ結合へ書き換えられる` /
`SqlReference: 退避した右を持つセミ・アンチ結合も同じ結果を返す` /
`SqlReference: スカラー相関集約はLeftJoin + Aggregateへ書き換えられる` /
`SqlReference: 正の相関INはセミ結合へ、NOT INはNULL-awareアンチ結合へ書き換えられる` /
`SqlReference: 相関NOT INはNULL-awareアンチ結合へ書き換えられる` /
`SqlReference: 型が違う相関INはセミ結合でハッシュになる` /
`SqlReference: 統計がある相関セミ結合は索引で引く` /
`SqlReference: SELECT句とOR配下の相関サブクエリはマーク結合になる` /
`SqlReference: 非等値相関のINマーカーはキーで引く` /
`SqlReference: 型が違うINマーカーもキーで引く` /
`SqlReference: 退避した右を持つマーク結合も同じ結果を返す` /
`結合: INのキーで引くマーク結合は3値のマーカーを返す` /
`SqlReference: decorrelationの有無で相関サブクエリの結果が一致する` /
`SqlReference: 相関サブクエリ`（既存の意味論） /
`SessionOptions: Decorrelate = falseでもEXISTSの結果は同じ`。

### INV-73: 読み取り専用transactionは書き込みせず、DDLを拒否しない

`BEGIN READ ONLY`は開始時のsnapshotを固定して読み取るだけのtransactionである。

- 同じ接続では`SELECT` / `EXPLAIN` / `EXPLAIN ANALYZE`以外を`SyntaxError`にする
  （メッセージは「読み取り専用のtransactionでは書き込みできません…」）。
- 読み取り専用transactionはcommitの競合検査・採番・`LastCommitted`の対象外とする。
- snapshot登録はGC境界に寄与するが、DDLの可否判定では数えない。
- COMMIT / ROLLBACKはsnapshot登録を外すだけで、共有managerと書き込み排他に触れない。
  他の接続の書き込み中でも完了する。

担保: `TxnState.ReadOnly`と`Engine.executeStatementWithLimits`、
`TransactionManager.beginReadOnly`、`ActiveRegistrationKind.ReadOnlyTransaction`、`TransactionExists`。

回帰: `SqlReference: BEGIN READ ONLYはDMLとDDLを拒否し、COMMITで終われる` /
`SessionPool: 読み取り専用transactionはrepeatable readを保ち、DDLを止めない` /
`Session: 読み取り専用transactionのCOMMITは他の接続の書き込みを待たない` /
`DatabaseHost: 読み取り専用transactionはActiveにもDDL判定にも入らない`。

### INV-74: メタデータ参照は読み取り専用でカタログだけを見る

`SHOW TABLES` / `SHOW INDEXES` / `DESCRIBE` / `SHOW CREATE TABLE`はカタログの不変値だけを読み、
ストア・WAL・transactionを変更しない。

- これらは読み取りとして扱い、`BEGIN READ ONLY`の中でも実行できる（書き込みtransactionを開かない）。
- 存在しないテーブルは`DESCRIBE` / `SHOW INDEXES` / `SHOW CREATE TABLE`で`NotFound`。
- `SHOW CREATE TABLE`は列制約とテーブル制約を再実行できるDDLに戻す（型引数とユーザ索引は含まない）。
- 出力行に`Unloaded`を混入させない。

担保: `EngineMeta`、`Engine.isReadOnlyStatement` / `Session.isReadOnlyBatch`、`StatementResult.OfRows`。

回帰: `SqlReference: SHOW / DESCRIBEがスキーマを返す` /
`SqlReference: SHOW CREATE TABLEのDDLで同じテーブルを作り直せる` /
`Parser: SHOW / DESCRIBEを受理する`。

### INV-75: 競合履歴は有界にし、古いsnapshotの書き込みを拒否する

`LastCommitted`は最古のactive snapshotより前の履歴を捨てるが、長いtransactionが居ると履歴が伸びる。
保持するキー数に上限（`MaxLastCommittedKeys`、既定65,536）を置く。

- 上限を超えたcommitは、そのcommitのキーだけを残し、`ConflictFloor`を`commitSeq`へ進める。
- `ConflictFloor`より古いsnapshotのtransactionは、書き込みをcommitしようとすると`ConflictError`になる。
  読み取り専用transactionとfloor以降に始まったtransactionは影響を受けない。
- `ActiveSnapshotCounts`（SeqNo -> 件数）は`Active`と同時に更新され、`activeSnapshot`はその最小キーと一致する。
- `TransactionsTests.validate`が「floor <= LastCommitSeqNo」「floor以降だけの履歴」
  「ActiveSnapshotCountsとActiveの一致」を検査する。

回帰: `TransactionManager.commit: 履歴の上限を超えると古いsnapshotの書き込みを拒否する` /
`TransactionManager.abortId: snapshotの多重集合からも外れる` /
`TransactionManager.abort: 最後のactiveをabortすると境界が進む`。

### INV-76: 論理名と物理keyspaceを分け、RENAMEは行を移さない

`ALTER TABLE ... RENAME TO` / `ALTER INDEX ... RENAME TO`はカタログの論理名だけを変え、行と索引エントリを移さない。
大量行でも上限に当たらない。
物理名はカタログに保存され、論理名を変えても一意である。
テーブル改名は暗黙UNIQUE索引、子テーブルの外部キー、統計の参照を追随させる。
大文字小文字だけの改名もカタログの書き込み対象になる。

担保: `TableDefinition.StorageName` / `IndexDefinition.StorageName`、
`TableSchema.Storage` / `IndexSchema.Storage`、`DdlStorageName.uniqueStorage`、
`Catalog.changedTable` / `changedIndex` / `changedStats`。

回帰: `SqlReference: ALTER TABLE RENAME TOは行と索引を保持し旧名を作り直せる` /
`SqlReference: ALTER INDEX RENAME TOは索引エントリを保持する` /
`SqlReference: RENAME TABLEは統計と外部キーの参照を追随する` /
`SqlReference: 自己参照外部キーを持つテーブルをRENAMEできる` /
`Catalog.save / load: StorageNameを往復する` /
`Parser: ALTER TABLE / ALTER INDEXのRENAME TOを受理する`。

### INV-77: キー順ストリーミングは入力がキー順であると証明できるときだけ使う

隣接行だけを比べる集約・重複除去（`aggregateOrdered` / `distinctOrdered`）は、
入力がキー順であることを証明できる場合にだけ使う。
証明できない場合は順序に依存しない実装（ハッシュ表と退避）を使う。
どちらを選んでも同じ入力に対して同じ結果を返し、順序を推測で仮定しない。

- 覆うべきキーは`GROUP BY`の全式（`DISTINCT`は全出力列）とする。
- 順序の根拠にしてよいのは、主キー/索引の走査順と、順序を変えない`Filter` / `Limit`だけとする。
- `ORDER BY`を省略してよいのは、出力順が`ORDER BY`の先頭を満たすと証明できる場合だけとする。
- キー順を満たさない入力を渡した場合の結果は保証しない（内部APIの契約）。
- 走査方法ごとに順序を再実装せず、`ScanPlanner.scanOrder`を唯一の根拠にする。

担保: `ScanPlanner.scanOrder` / `scanOrderOfScan`、
`OptimizerExec.groupOrderCovers` / `distinctOrderCovers`、
`OpsAggregate.aggregateOrdered` / `OpsDistinct.distinctOrdered`。

回帰: `ScanOptimization: GROUP BY + ORDER BY + LIMITは索引順でSortを省く` /
`ScanOptimization: 索引順の走査でのGROUP BYは同値グループを1行にまとめる` /
`ScanOptimization: ORDER BYがGROUP BYと違えばSortは残る` /
`集約: キー順入力のストリーミング集約は同値グループを1行にまとめる` /
`集約: キー順入力のストリーミング集約は空入力をGROUP BY無しの1行にする` /
`distinct: キー順入力のストリーミング重複除去は隣接する重複を落とす`。

### INV-78: キャンセルは部分結果を返さず、成功時の結果を変えない

実行中の文は呼び出し側の`CancellationToken`で中断できる。
中断は協調的で、結果を返す直前ではなく行を生成する境界で判定する。

- 中断した実行は`Cancelled`を返し、部分結果を返さない。
- キャンセルされていないときの結果と資源の寿命は、トークンを渡さない場合と同じである。
- トークンが`CanBeCanceled`でなければ、キャンセル確認を挿入しない（通常経路の割当を増やさない）。
- `UPDATE` / `DELETE`は候補の収集より後では中断せず、部分更新を残さない。
- 中断した`ANALYZE`は統計を更新しない。
- DDLも中断できる。
  `CREATE INDEX`のbackfillと`DROP`の後始末はチャンク境界、
  `ALTER TABLE`の行走査とNOT NULL検査、UNIQUE索引の検査は行の境界で確認する。
  `DROP`の後始末はbest effortで、中断しても論理削除は成立し、残りは起動時のジャーナル回収で完了する。
- 実行中の読み取りを中断しても、snapshot登録と走査の資源は1回だけ解放される（INV-01）。
- 呼び出し単位のトークンは`SessionOptions.Cancel`より優先され、その呼び出しだけに効く。

担保: `ResultLimits.Cancel` / `ExecContext.Cancel` / `ExecContext.cancellable`、
`Op.cancellable`、`OptimizerJoinExec.execScan`、`DmlCandidateScan.prepare`、
`StatsCollector.consumeScan` / `sampleScan`。

回帰: `キャンセル: キャンセル済みトークンのSELECTはCancelledを返し部分結果を返さない` /
`キャンセル: 有効なトークンは結果を変えない` /
`キャンセル: ストリーミング読み取りは残りの読み取りがCancelledになる` /
`キャンセル: EXPLAIN ANALYZEもキャンセルできる` /
`キャンセル: UPDATEの候補走査を中断しても行は書き換わらない` /
`キャンセル: SessionOptionsのトークンはSELECTにも効く` /
`キャンセル: キャンセル済みトークンでも構文エラーは構文エラーになる` /
`キャンセル: キャンセル済みトークンのDDLはCancelledを返す` /
`Op.cancellable: 間隔ごとに確認し、キャンセル済みならCancelledを返す`。

### INV-79: TxnIdの飽和を検出してtransactionを開始しない

`TxnId`は`Active`のキーなので、`UInt64.MaxValue`から回り込むと進行中のtransactionと衝突し得る。
本番経路は`beginTxnChecked` / `beginReadOnlyChecked` / `beginTxnCheckedWithLimit`を使い、
`NextTxnId = UInt64.MaxValue`なら`CapacityError`にする。

担保: `TransactionManager.beginTxnChecked` / `beginReadOnlyChecked`。

回帰: `TransactionManager.beginTxnChecked: TxnIdが上限ならCapacityError`。

### INV-80: 外部キー検査の読み取りはcommit時に検証する

外部キー検査が読んだ親キーと子テーブルのkeyspaceは、transactionの`ReadDependencies` / `ReadScopes`へ記録する。
commitは、自分のsnapshotより後にそれらのキーまたはkeyspaceへ書き込みがcommitされていれば`ConflictError`にする。
これにより、子INSERTと親DELETEが互いの未commit変更を見ずに両方commitして
参照整合性を壊す状態を作れない。

- 子INSERT / UPDATEは、親行の完全キーを記録する。
- 親DELETEは、子テーブルのkeyspaceを記録する（lookup / 範囲 / 全走査のいずれも）。
- 親キー単位の依存は、無関係な親行への書き込みと競合しない。
- 子テーブルkeyspaceの依存は、同じ子テーブルへの並行書き込みと競合する（保守的）。

担保: `Transaction.addReadDependency` / `addReadScope`、
`ForeignKey.checkChildRow` / `checkParentDeletes`、
`TransactionManager.findReadConflicts`、`LastWriteByKeyspace`。

回帰: `TransactionManager.commit: 外部キーで読んだ親キーの並行更新は競合する` /
`TransactionManager.commit: 親DELETEが走査した子keyspaceへの並行書き込みは競合する` /
`TransactionManager.commit: 無関係な親キーへの書き込みは外部キー競合にならない` /
`SessionPool: 親DELETEが先にcommitしたら子INSERTのcommitは外部キー競合になる` /
`SessionPool: 子INSERTが先にcommitしたら親DELETEのcommitは外部キー競合になる` /
`SessionPool: 外部キーの読み取り依存は親キー単位で判定する`。

### INV-81: SERIALIZABLEは読み取り足跡をcommit時に検証する

`SERIALIZABLE`のtransactionは、読み取り足跡を`ReadTracker`へ記録する。
commit時は、自分のsnapshotより後にその足跡へ書き込みがcommitされていれば
`ConflictError`（「直列化の競合」）にする。

- 主キーの点読みは完全キー、表・索引の範囲走査はkeyspaceを記録する。
- 読み取り足跡は外部キーの読み取り依存と同じ検証器（`TransactionManager.findReadConflicts`）を通る。
- Snapshot Isolationのtransactionは`ReadTracker`を持たず、外部キー依存だけを検証する。
- 読み取り足跡はsavepointのROLLBACK TOでも戻さない（観測した以上、検証に含める）。
- `txn`に自身の書き込みがあるキーの点読みはstoreを読まないので記録しない
  （write-write競合が同じキーを守る）。

担保: `Transaction.ReadTracker` / `recordReadKey` / `recordReadScope` /
`readKeys` / `readScopes`、`RowDml`の読み取り入口（点読み・表走査・索引走査）、
`TransactionManager.findReadConflicts`。

回帰: `TransactionManager.commit: SERIALIZABLEは点読みへの並行書き込みを競合にする` /
`TransactionManager.commit: Snapshotは点読みへの並行書き込みを競合にしない` /
`TransactionManager.commit: SERIALIZABLEはkeyspaceスコープへの並行書き込みを競合にする` /
`SessionPool: SERIALIZABLEはwrite skewを拒否する` /
`SessionPool: SERIALIZABLEは範囲読みへの並行挿入を競合にする` /
`SessionPool: SERIALIZABLEの点読みは無関係なキーへの書き込みと競合しない`。

### INV-82: SAVEPOINTは書き込み状態だけを戻し、読み取り足跡は残す

`SAVEPOINT name`はバッファ・UNIQUE予約・助言キー・`ApproxBytes`・外部キー依存のスナップショットを積む。
`ROLLBACK TO name`はその状態へ戻し、より新しいsavepointを捨てる（対象のsavepointは残る）。
`RELEASE name`は対象とより新しいsavepointを捨てる。
読み取り足跡（SERIALIZABLE）は`ROLLBACK TO`でも戻さない。
savepointは書き込み可能な明示transactionだけで使え、外や読み取り専用では`SyntaxError`。

担保: `Transaction.savepoint` / `rollbackTo` / `releaseSavepoint`、
`Session.runSavepoint`。

回帰: `Transaction: SAVEPOINTはROLLBACK TOでバッファと予約を戻す` /
`Parser: SAVEPOINTとROLLBACK TOとRELEASE` /
`SessionPool: SAVEPOINTはROLLBACK TOで行を戻す` /
`SessionPool: SAVEPOINTはtransactionの外ではエラーになる`。

### INV-83: autocommit DMLは文全体を再試行し、部分変更を残さない

autocommitのDMLは暗黙transactionを開始し、snapshot上で文を実行してからcommitする。
文の実行はホストの`writeGate`を取らず、BEGINとCOMMITだけが直列化される。

- commitが競合したら文全体を新しいsnapshotで最大`MaxAutoRetries`回まで再試行する。
- 文の実行がエラーになったら暗黙transactionをrollbackし、部分変更を残さない。
- 再試行で成功しなければ`ConflictError`を返し、接続はtransaction外のまま。
- `CommittedUnsynced`（fsync失敗）はcommit済みなので再試行しない。
- `BeginImplicit`は確定状態のカタログをそのまま使い、DBからの`Catalog.load`をしない
  （走査を増やさず、走査ゲート中でも開始できる）。

担保: `Session.executeAutoCommitDml`、`DatabaseHost.BeginImplicit` / `beginRunWithCatalog`、
`CommitOutcome`。

回帰: `SessionPool: autocommit DMLの実行は他の接続の書き込みを止めない` /
`Session: WithTransactionは競合したtransactionを再試行する`。

### INV-84: DDLはwriteGateを取る前に書き込みtransactionを待つ

DDLは実行中の書き込みtransactionが終わるのを`DdlWaitTimeoutMs`まで待つ。
待機はホストの`writeGate`を取る前に行い、書き込みtransactionのCOMMITを止めない。

- 待機・実行中は`ddlPending`がtrueで、新しい書き込みtransactionの開始を拒否する
  （読み取り専用transactionは許す）。
- 書き込みtransactionが居ないことを確認してから`writeGate`と`RootRuntime`排他を取る。
- timeout 0は待たずに`ConflictError`、正はタイムアウトで`ConflictError`、負は無制限に待つ。
- Closeされた場合は待機を解除して`InternalError`を返す。

担保: `DatabaseHost.ExecuteDdl` / `Begin` / `BeginImplicit` / `publish`（`PulseAll`）、
`Session.isDdlStatement`。

回帰: `SessionPool: DDLはDdlWaitTimeoutMsまで書き込みtransactionを待つ` /
`SessionPool: DDLの待機がタイムアウトするとConflictErrorになる` /
`SessionPool: transaction中のDDLは他接続でConflictError`。

### INV-85: ストレージ保全APIは確定状態と読み取り一貫性を壊さない

`Session.Flush()`は確定済みmemtableだけをflushし、接続ローカルの未commit transactionを変更しない。
空のmemtableでは何もしない。失敗しても採番済みファイル番号を巻き戻さず、`LastFlushError`に残す。

`Session.StorageDiagnostics()`は状態を変更せず、取得順のbest effortの値を返す。

`Session.Verify()`は現行Versionをpinした読み取り専用操作で、
全SSTableの全データブロックとMANIFESTメタデータを検証する。
破損を修復・削除しない。

担保: `RowStore.flushNow`、`StorageEngine.flushNowWith` / `verifyAll` / `diagnosticsOf`、
`DatabaseHost.Flush`、`Session.Flush` / `StorageDiagnostics` / `Verify`、`SstableReader.verifyBlocks`。

回帰: `Session: Flushは確定memtableをSSTへ書き出し診断に反映する` /
`Session: Flushは未commitのtransaction状態を変えない` /
`Session: Verifyは現行Versionの全ブロックを検証し破損を検出する` /
`SstableReader.verifyBlocks: 未読の壊れたブロックを検出する`。

### INV-86: ブロックキャッシュは正しさに依存しない

`BlockCache`はSSTableの展開済みデータブロックをパスとブロックオフセットの組で保持する。
別パスの同じオフセットを混同してはならず、容量0で無効になり、上限を超えたら古いブロックを追い出す。
キャッシュのヒット・ミス・追い出し・使用バイトは診断用で、値の正しさは常にSSTableの内容と
チェックサム検証から決まる。

担保: `BlockCache`、`SstReadInfo.Cache`、`SstableReader`のブロック読取、`StorageRuntime.Cache`。

回帰: `BlockCache: 別パスの同じオフセットを混同しない` /
`BlockCache: 上限を超えたら古いブロックを追い出す` /
`SstableReader: キャッシュからファイル削除後もブロックを読める`。

### INV-87: 凍結memtableはVersionと同時に公開・回収する

background flushが有効なとき、上限を超えたactive memtableは`FrozenMemtable`として
`PublishedState.Frozen`へ移し、読み取りはactiveと凍結memtableを同じマージで扱う。
workerは`Frozen`の除去とVersion更新を同じCASで行い、Versionだけが新しくなって凍結分を失う状態を作らない。
`FlushNow`と`Close`は凍結分を古い順にflushし、失敗時は未flush分を残す。
背景flushはWALを即時にはrotateしないが、crash時はWAL再生で復元できる。

担保: `StorageEngine.freezeIfNeeded` / `flushAllStep`、`EngineScan.scanAtWithMemsWithCache`、
`EngineScan.scanDescAtWithMemsWithCache`、`VersionCoordinator.flushFrozenOnce`、`RowStore.flushAndPublish`。

回帰: `Session: BackgroundFlushはcommitをSST同期で待たせず凍結memtableを読める` /
`VersionCoordinator: compaction失敗は周期的にbackoffして再試行する`。

### INV-88: Backup/Restoreは確定状態を検証してから公開する

`Session.BackupTo`は確定済みVersionのSSTableをコピーし、単一スナップショットのMANIFESTと
CURRENT、レイアウトマーカーを持つ独立DBを一時ディレクトリに作ってからrenameする。
接続の未commit transactionは含めない。
コピーした各SSTableはサイズと全ブロックを検証する。
`Backup.RestoreFrom`はターゲットが存在しないことを確認し、一時ディレクトリでDBを開いて
全ブロックを検証してからrenameする。
失敗時は一時ディレクトリを削除し、既存ターゲットを変更しない。

担保: `Backup.copySstable` / `copyBackup`、`Manifest.writeSnapshotDatabase`、`Backup.RestoreFrom`、`Session.BackupTo`。

回帰: `Session: BackupToは未commitを含めずRestoreFromで復元できる`。

### INV-89: SSTable圧縮はv7で互換性と破損検出を保つ

SSTable v7のデータブロックは`[codec][uncompressedLen][payload]`を持ち、内側の
`[entries][crc32c]`はv6と同じである。
v7リーダーはv6も読める。
展開後の長さ・伸縮比率・実長の検証に失敗した場合は`CorruptionError`とし、
圧縮データによる過大な割当を行わない。伸縮しないブロックは無圧縮codecで保存できる。

担保: `SstableFormat`、`SstableWriter.writeToWithCompression`、`SstableReader.decodeStoredBlock`、
`SstableReader.verifyBlocks`。

回帰: `Sstable: DeflateとBrotliで往復でき圧縮される` /
`Session: BlockCompressionの設定でSSTableサイズが変わる`。

## 既知の未対応

### 番号の統一

`FileMetaData.FileNumber`と`Version.NextFileNumber`は同じ意味なので、どちらも素の`int64`のままにする。
units of measureは意味が違う番号にだけ付ける。

### recordリテラル

`Entry`はrecordリテラルから直接構築できる。`SstEntry`は`SstScan.fsi`で型の表現を隠し、
`SstEntry.make` / `makeRaw` / `withKey`と`key` / `seqNo` / `value`だけを公開する。
ソース検査は追加しない。
所有権はINV-19、keyspaceの付加と剥離は`Keyspace`の管理範囲に残す。

### 複製の重複

commit経路では`Transaction.put`から`Memtable.insert`へ行を渡すまでに最大2回複製する。
線形型を導入して複製済みの所有権を移せるまでは、正しさを優先してコストを許容する。
