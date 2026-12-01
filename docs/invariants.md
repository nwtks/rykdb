# 不変条件レジストリ

RykDbの型だけでは表現できない不変条件を管理する。
スマートコンストラクタ、検証関数、型による構築制限、プロパティテスト、実行時検証を組み合わせ、
壊れた状態を作れないようにするか、検出できるようにする。

設計は [`architecture.md`](architecture.md)、落とし穴は [`gotchas.md`](gotchas.md) を参照する。

## 運用

不変条件を追加・変更するときは次を行う。

1. 守るべき状態と実装上の担保を記述する。
2. 関数名・テスト名・ファイル名など検証可能な担保を明記する。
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

`Op`と`SstScan`は同じ値を2回消費してはならない。
ステップ走査・フィルタ・配列走査・ファイル走査をこの制約で統一する。

- 構築は`Op.emit` / `Op.compute` / `Op.ofArray`と
  `SstScan.ofStep` / `ofStepWithClose` / `ofArray` / `ofState` / `ofFilter` / `ofScoped`に限る。
- `Op.fsi` / `SstScan.fsi`がunion caseを隠す。
- `SstScan.withScan`は終了時と失敗時に必ず`Dispose`する。
- `ofStepWithClose`はファイルハンドルを保持するwalkに使う。
- `StorageEngine`のlimit終端と`Dml`の索引キー復号エラーは、
  `ScanScope`が無くてもその場で下流の走査を閉じる。

回帰テストは成功・失敗・フィルタ・配列化・compaction中断の各経路で
1回だけ消費され、ハンドルが残らないことを検査する。

### INV-02: 出力行は内部データと独立

`StatementResult.Rows`と`RowReader.TryRead`が返す配列とBlobは、
呼び出し側が変更してもmemtable・SSTable・transactionに影響しない。
内部配列をそのまま返すと外部変更がデータ破壊に直結する。

- `SqlValue.copyRow`が行配列とBlobの`byte[]`を複製する。
- `Engine.runSelect`がmaterialize前に、`RowReader.TryRead`がストリーミング行に適用する。
- 内部APIは所有権を受け取る契約を持ち、呼び出し後にキーや行を変更しない。

回帰テストは返した行を書き換えてもDBの内容が変わらないことを検査する。

### INV-03: エントリ順序は単一の定義を使う

エントリの論理順序は「キー昇順、同一キーではSeqNo降順」とする。
SSTableのマージ・範囲走査・GC・memtableのTreapが同じ順序を前提にする。

- `KeyOrder.compare`が唯一の比較処理である。
- `Entry.compareKeys`と`SstEntry.compare`はこれを呼ぶ。
- `Transaction.slotsOf`は`Bytes.compare`の昇順で返す。
  Mapの構造比較（byte[] の長さ優先）を露出すると索引スキャンのマージがstore側と食い違い、
  `LIMIT`の結果が誤る。

プロパティテストは反対称性・推移性・memtableとSSTableの並び一致を検査する。
回帰: `Transaction.slotsOf: キーはBytes.compareの昇順で返る` /
`SqlReference: txn内の索引スキャンはキー順にマージされLIMITでも正しい行を返す`。

### INV-04: 異なる意味の番号は型で区別する

値域が同じでも意味が違う番号を混ぜない。
特に`ManifestNumber`と`FileNumber`、`TxnId`と`SeqNo`を区別する。

`Types.fs`にunits of measureを集約する。

```fsharp
[<Measure>] type manifestNo
[<Measure>] type txnId
type internal TxnId = uint64<txnId>
```

混同しやすい組だけ片側に単位を付ける。
`int64<manifestNo>`と`int64`、`uint64<txnId>`と`uint64`は代入できない。
単位は直列化の境界で外す。

| 素の型   | 意味なし                       | 単位付き         |
| -------- | ------------------------------ | ---------------- |
| `int64`  | `FileNumber`、`NextFileNumber` | `ManifestNumber` |
| `uint64` | `SeqNo`、`ActiveSnapshot`      | `TxnId`          |

`Manifest.logAndApply`は`int64<manifestNo>`を要求する。
リテラルには`1L<manifestNo>`を使う。
単位は実行時に消えるためコストは発生しない。

### INV-05: TransactionManagerの状態関係

transaction managerは次の関係を常に満たす。

- `NextSeqNo > LastCommitSeqNo`
- `Active`の`TxnId`はmapのキーと一致し、`NextTxnId`より小さい
- `Active`のsnapshotは`LastCommitSeqNo`以下
- `LastCommitted.SeqNo`は`0 < seq <= LastCommitSeqNo`かつ`seq < NextSeqNo`
- `ConflictFloor <= LastCommitSeqNo`で、`ConflictFloor > 0`なら`LastCommitted`はfloor以降だけを持つ
- `ActiveSnapshotCounts`は`Active`のsnapshotの多重集合と一致する
- 書き込みの採番はengineの高水位（`RowStore.lastSeqNo`）より後ろから行う
  （カタログ保存や失敗したDDLの後始末はManagerを経由せずengineへ書くため）

検証は`TransactionsTests.fs`のprivate `validate`が担当し、本番では公開しない。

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

検証は`TestHelpers.validateVersion`が担当する。
本番では`Compaction.boundsOf`が不正な範囲を`CorruptionError`に変換する。

回帰テストは空のVersion・ファイル番号の重複・採番の巻き戻し・レベル間の範囲重複・
レベルと格納位置の不一致・L0の追加と削除を検査する。

### INV-07: compaction GCは可視行を保存

`Compaction.gcGroup`をcompaction後に残す行を判定する唯一の実装とする。

プロパティテストはランダムな版・snapshot・tombstoneから、
件数・SeqNoの一意性・`activeSnapshot`以降の全snapshotで可視行が変わらないことを検査する。

### INV-08: MANIFESTは追記専用で番号が単調

MANIFESTの編集は追記専用とする。
末尾の不完全なレコードはopen時に修復し、再オープン後も同じファイル集合を復元する。

- `VersionEdit.encode` / `decode`はround-tripできる。
- `Manifest.logAndApplyWithOutcome`は`Applied` / `NotApplied` / `Unknown`を返す。
  `NotApplied`は追記前の内容が保たれ、`Unknown`は追記の有無を保証できない。
- `VersionCoordinator.install`は`Unknown`のときMANIFESTを読み直し、
  期待するファイル集合と一致すれば反映済みとし、そうでなければ出力を削除する。
  読み直しに失敗した場合だけ孤児として残す（次回openの`quarantineOrphans`）。
- ローテーションは追記前に判定し、追記失敗時は追記前の長さへ戻す。
- 末尾が書きかけなら、復元したVersionを新しいMANIFESTに移して`CURRENT`を切り替える。
- `VersionEdit.apply`は`NextFileNumber`を進めない。
  採番は再オープン時に`StorageEngine`がディスク上の最大ファイル番号から再構築する。

回帰テストはランダムな編集のencode/decode・追記と再オープン・末尾修復・
ローテーション失敗時の保持・`Applied` / `NotApplied`の区別を検査する。

### INV-09: WALはcommit済みprefixを再生

任意のバイト位置でWALを切っても、commit済みtransactionのprefixだけを再生する。

- `Wal.foldCommitted`は最後の完全なフレームの終端位置を返す。
- `StorageEngine.openDatabaseWith`はその位置までWALを切り詰める。
- 追記は`WalState.Size`から行い、不完全な末尾を残したまま次のcommitを書かない。
- flush後のrotateは新WALを作成し、旧WALは起動時GCまで残す。
- `WalState.Size`は`int64`（2GiBを超えるWALでも位置が溢れない）。
- flushの失敗は`StorageRuntime.LastFlushError`に残す。

回帰テストは任意の切断位置・torn tail後の追記・切り詰め後のcommit継続
（`Wal.append: 書きかけの末尾を切り捨ててから追記する`）を検査する。

### INV-10: keyspace接頭辞は分離される

物理キーへ付加したkeyspace接頭辞は元のキーへ確実に戻り、似た接頭辞の別keyspaceと混在しない。
エスケープは使わず、接頭辞にvarintの長さを含める。

- `Keyspace.prefixedKey ks key`と`Keyspace.prefix ks`は往復できる。
- `RowStore.scanWithinPrefix`は`Array.sub`で接頭辞を外す。
- 異なるkeyspaceの物理キーは互いの接頭辞が一致しない。

回帰テストは空キー・NUL・0xFF・2バイトになる長い接頭辞・6種のkeyspaceの全ペアを含む。

### INV-11: ヘッダ、式、行幅は一致

`SELECT *`と`t.*`を展開した列数・式の列数・表示ヘッダ・参照ヘッダを同じ場所で構築する。

`SelectProjection.create`が展開結果とヘッダを1回だけ作る。
`Plan.runSelect`の射影は`Ops.project`を通り、同じ`SelectProjection`を使う。

回帰テストはヘッダと式の列数、項目が空の場合に入力スキーマを使うことを検査する。

### INV-12: Cursorの位置範囲は常に有効

`Cursor`は次の範囲を常に満たす。

```text
0 <= Pos <= End <= Data.Length
```

範囲外の状態では`Reader.readByte`が例外を投げ、
壊れたSSTableが`CorruptionError`ではなく未処理例外として拒否される。

- `Cursor.fsi`がレコードを隠す。
- `Cursor.create`は`Pos = 0`、`End = data.Length`で生成する。
- `Cursor.createSlice`は構築時に範囲を検証し、不正なら`CorruptionError`を返す。
- `Cursor.advance`が位置更新を1箇所に集約する。
- 読み取りは`Pos < End`を確認してから進む。
- 範囲計算は`data.Length - length`を使い、巨大な`length`でもオーバーフローしない。

回帰テストは負のoffset/length・境界超過・オーバーフロー相当の入力を検査する。

### INV-13: BloomFilterのビット数は8の倍数

Bloom filterは次の関係を満たす。

```text
BitCount % 8 = 0
Bits.Length = BitCount / 8
```

`BitCount`が8の倍数でないと`positionAt`の添字が`Bits`の範囲外を指す。

- 作成側の`bitsFor`は8単位へ丸める。
- 読み込み側の`deserialize`は`% 8 <> 0`を`CorruptionError`にする。

回帰テストは件数の負値・複数の誤検出率・往復変換・false negative・不正な直列化データを検査する。

### INV-14: memtableのApproxBytesは正確

`Memtable.ApproxBytes`は保持中の全エントリの`Entry.managedBytes`の合計と一致し、
挿入順や重複キーに依存しない。

- `Memtable.fsi`がレコードを隠し、`Empty` / `insert` / `apply`だけを構築経路にする。
- `Memtable.insert`が挿入時にサイズを加算する。
- `Entry.takeOwnership`が配列を複製してもサイズは変わらない。

プロパティテストは重複キー・tombstone・BLOB・可変長TEXT・挿入順の反転・挿入後の配列変更を検査する。

### INV-15: RowReaderの状態は一意

`RowReader`の状態は`Reading` / `Exhausted` / `Closed`のいずれか1つにする。
`closed`と`exhausted`を別々のboolにすると終端後とDispose後の組み合わせや二重解放を表現できる。

- `RowReaderState`はprivate discriminated unionで、`Reading`が`Op`を保持する。
- `releaseTo next`は`Reading`のときだけ解放し、状態を遷移させる。
- 解放は1回だけ行われる。
- `Exhausted`と`Closed`はどちらも解放済みで、`TryRead`の結果だけが異なる。

回帰テストは終端・Dispose・Dispose後の`TryRead`を検査する。

## 並行実行とライフサイクル

### INV-16: Sessionのロック規約

状態ロックとDB全体の書き込みロックを役割ごとに分離する。

- `Session.stateGate`は`local`と`readers`、`DatabaseHost.stateGate`は`lifecycle`を保護する。
- `Session.writeGate`は接続内の操作を、`DatabaseHost.writeGate`はtransaction外の書き込み・
  BEGIN・COMMIT・ROLLBACK・DDL・Closeを直列化する。
- SELECTのみのバッチは`writeGate`を取らず、`AcquireReadSnapshot`で並行する。
- 明示transaction内のSELECT / DMLは`DatabaseHost.writeGate`を取らず、
  接続ローカルの`TxnState`（`Pending` / `StatsDeltas`）だけを更新する。
- 読み取り専用transaction（`BEGIN READ ONLY`）は`ActiveRegistrationKind.ReadOnlyTransaction`で登録し、
  `TransactionManager.Active`に入れない。DMLとDDLは`SyntaxError`になる。
  DDLの可否は`TransactionExists`（書き込み可能な明示transactionだけ）で判定する。
- 読み取りは`RootRuntime`の共有ロックを取らない。
  DDLの排他は書き込みとBEGINだけを待ち、
  文を跨ぐ書き込み可能な明示transactionがあれば`TransactionExists`で拒否する。
- snapshot登録は`Transaction` / `ReadOnlyTransaction` / `Statement`の種別を持つ。
  DDLの可否は`TransactionExists`（書き込み可能な明示transactionだけ）で判定し、
  読み取り・読み取り専用transaction・暗黙transactionはGC境界にだけ寄与する。
- `DatabaseHost`は読み取りleaseの数を数え、`Close`は0になるまで待ってからストアを閉じる。
  `Session.readers`は接続分だけで、他接続は見えない。

回帰テストは読み取り中の書き込み・書き込み中の読み取り・
明示transaction中のSELECT / DMLが他の接続の書き込みを待たないこと・
DDL排他中のSELECTとストリーミングSELECT・Close待ち（接続/host）・並行snapshot・同一Sessionの並行使用・
BEGINが書き込みを待ちSELECTを待たないこと・読み取り専用transactionがDDLを拒否しないことを検査する。
ロック規約は決定的テストで検査し、ランダムなストレステストは行わない。

### INV-17: leaseの所有権

process lockとtransactionのleaseは所有者を明示する。

- `ProcessLockLease`はrootとトークンだけを保持し、解放は`ForceRelease`が担当する。
- 二重解放は`ProcessLock.release`の台帳で無害になる。
- DBを開く所有者は`DatabaseHost`1つで、接続ごとの所有権トークンは持たない。
- transactionの登録は`TxnState.Lease`が`RegistrationLease`として保持する。
- 接続がCloseされずに捨てられた場合、最後のleaseがGCされた時点で登録を外す。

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
- `RootRuntime.SeqNoHighWater`: 書込みに成功したSeqNoの単調増加の最大値（INV-71）。
  `Interlocked.CompareExchange`のCASで後退させない。

クエリ局所の例外は`ValueSet.IndexedValues`と`BloomFilter.BloomBuilder`だけにする。
bool・option・カウンタを別々に保持すると成立してはいけない組み合わせが作れる。
詳細は [`coding-conventions.md`](coding-conventions.md) を参照する。

回帰テストはcommit durability・並行Session・Close・SessionPoolを検査する。

### INV-24: 公開Versionとファイルrefcount

compactionの公開状態はVersionの世代・採番・参照中ファイルの一貫性を保つ。

- `publish`による`Generation`と`Version.NextFileNumber`は単調である。
- `install`したVersionが参照するファイルは存在し、pin中は削除できない。
- retiredファイルはpinが0になってから削除する。

実装は`ConcurrentDictionary`の1セルとCASを使う。
ファイル番号は同じセルで予約し、`publish`は現在値との`max`を取るため番号は戻らない。
MANIFEST追記とinstallは`installGate`で直列化する。
`AcquireCall` / `AcquireVersion`はVersion単位の参照数を増やし、最初のleaseだけ全ファイルをpinする。
最後のleaseがreleaseとsweepを行う。
`RowStore`の走査は`SstScan.withResource`でVersion pinのleaseを結び付け、
Sessionのread leaseより長く走査を保持してもファイルが消えない。
`withResource`は続きすべてに後始末を付け、自然終端・途中破棄・エラーのどこで止まっても
leaseを1回だけ解放する（`ScanScope.Release`の冪等性を使う）。
`ScanScope`は最終的な走査だけを登録し、正常終了時の`Dispose`で登録を外す。
`RowStore.getAtMasked`も短いVersion leaseを取る。
leaseの取得と解放はCASだけで、`installGate`を取らない。
`AcquireCall`も`installGate`を取らず、状態を読んでpinした後に参照等価で未変更を確認し、
変わっていれば解放してやり直す（installはpublish → retireの順なのでpin後は削除されない）。

プロパティテストは並行読み取り・書き込み・snapshot pin・固定シードの操作列・Generation・採番・
Versionの妥当性・pin中のファイル存在を検査する。
プロセス断をランダム操作列へ挿入するテストは未実施である。

### INV-25: commitのWAL位置はfsync前に登録

`DatabaseHost.serialized`は実行後の`WalState`を`writeGate`の内側で
`CommitDurability.Register`に登録し、`writeGate`の外側で`Await`する。

`Register`を忘れるとleaderのfsync targetに待機中のcommitが入らず、グループコミットが機能しない。
単体テストでは統合経路の登録漏れを検出できないため、`DatabaseHost.serialized`の経路を統合テストする。

回帰テストは、同時の3commitが2回のfsyncにまとまり、最後のfsyncが3番目のWAL位置まで届くことを検査する。

### INV-26: 確定状態とtransactionを分離

全接続で共有する確定状態`Committed`はtransactionを保持しない。
`Committed`は`Root` / `Store` / `Catalog` / `Manager` / `DeferDurability`だけを持ち、
接続ローカルのtransactionは`TxnState`が保持する。

- `Committed`にtransactionフィールドは存在しない。
- `HostLifecycle`は`Running of Committed` / `Closed of Committed`だけを持つ。
- 文の実行時だけ`ExecState = { Committed; Txn; Registration }`を組み立てる。
- `ExecState.Catalog`はtransaction中は`Txn.CatalogAtBegin`、外は`Committed.Catalog`を使う。

回帰テストはSessionPool・DatabaseHost・Sessionのtransaction・再オープン・DDL排他で経路を検査する。

## 式、射影、検索

### INV-18: 式ノードのchildrenとarity

`Expr.plugChildren (Expr.children e) e`は元の式を復元し、子の個数が合わなければ`InternalError`を返す。
列挙と組み立てを別々のmatchで実装すると片方だけ更新漏れが起きる。

`Expr.children`と`Expr.plugChildren`は`Expr.mapChildrenState`の1つの網羅matchから導出する。

- `step`はchildren列挙時に子を状態へ積む。
- 同じmatchで`plugChildren`用の組み立ても処理する。
- 新しいunion caseを追加すると網羅性検査が更新漏れを検出する。

`AstTests.allNodeKinds`は葉・1～3個の子・可変長の子・CASEのELSE有無・LIKEのESCAPE有無・
サブクエリを含む型を検査する。

回帰テストは復元順・渡した順序どおりの組み立て・arity不一致の`InternalError`を検査する。
新しい`Expr` caseを追加したら`allNodeKinds`にも追加する。

### INV-27: DB・プロセス寿命の可変キャッシュを持たない

可変状態は並列制御だけに置く。
式評価とSSTable読み取りの前計算は計画時または`Version`構築時に不変値として作る。

- `Eval.Prepared`は計画時の不変`ImmutableDictionary`を保持する。
- 参照列とリテラルLIKEを1度だけ解決し、行ごとの再解決をしない。
- `FileMetaData.ReadInfo`（`SstReadInfo`）は書き出し時またはopen時に1度だけ作り、不変の`Version`へ載せる。
- mutableコレクションはコーディング規約の許可リストに限定する。

回帰テストはリテラル述語・LIKEパターン・DISTINCT・GROUP BY・ハッシュ結合・再オープン時の破損検出を検査する。

### INV-28: 索引エントリの値は空

索引keyspace `i:<index>`の値は常に`Array.empty`とする。
論理キーは索引列と主キー列をこの順で連結したものとする。

- 書き込みは`Dml.applyIndexChange`と`Engine.backfillIndex`だけが行い、どちらも空値を書く。
- 読み取りは`RowKey.indexKey`と`opOfIndexScan`が行う。
- transactionの索引書き込みも生キーでmergeする。
- `Dml.indexAccessMasks`がscan maskとfetch maskを返す。
- 被覆外の列は`ExecContext.fetchMissing`が主キーlookupで補う。
- 被覆列（索引列 + 主キー）だけを参照するconjunctはfetch前に評価してよい
  （`Optimizer.execIndexScan` / `Engine.indexCandidateScan`の`preFilter`）。
  WHERE全体は呼び出し側で再評価し、移したconjunctも元の式に残す。
- UNIQUE backfillは`RowStore.scanKeys`でキーだけを走査し、重複を検査する。
- `ALTER TABLE`はテーブル本体の行だけを書き換える。

回帰テストは索引値が空であること・キー復号・maskされた列の`Unloaded`・transaction書き込みのoverlay・
非被覆索引のfetch・複数のNULL・ALTER TABLEを検査する。

### INV-31: INLは右部分木の制約を落とさない

インデックス入れ子ループでは右部分木を実行しないため、右の`Scan`の制約をresidualとして再評価する必要がある。

`Analyzer.impliedByScan`は`PkLookup` / `IndexLookup`が保証する等値述語を`Filter`から除く。
吸収済み述語は`ScanMethod`に存在しても`keys.Residual`には残らず、このままINLにすると右テーブルだけの述語が消える。

`Analyzer.absorbedPredicates`が`ScanMethod`とテーブル・索引定義から等値を`Expr`へ再構成し、
`chooseJoinAlgorithm`がresidualへ加える。再構成できないときはINLを選ばない。
再構成した列は右側の列マスクへ追加する（`Optimizer.execIndexJoin`）。

回帰テストは右のpk lookup / index lookupがresidualを再構成すること・索引が見つからない場合はINLを選ばないこと・
吸収済み述語を落とさないことを検査する。

### INV-32: 射影の`*`は論理スキーマ順

`SELECT *`と`t.*`の列順はFROM順とし、JOINの物理レイアウトや結合順の並べ替えに依存しない。

結合順を並べ替えると`outputOf`は変わるが、ヘッダは`plan.Input`（FROM順）で作る。
展開と評価に別々のスキーマを使うとヘッダと値がずれる。

`ProjectFrame`は展開用`inSchema`と評価用`outputOf`を分け、
`Ops.project`は`SelectProjection.create expandSchema`と`Eval.prepare evalSchema`を使う。

回帰テストはJOINの並べ替え・派生テーブル・`INSERT ... SELECT *`でFROM順の列を返すことを検査する。

### INV-33: ハッシュ結合のbuild側とパーティションの寿命

INNERハッシュ結合は推定行数の小さい側をbuildし、大きい側を1回だけ流す。
左をbuildした場合に左が退避したら右をbuildする通常経路へフォールバックする。
LEFTは左行を保存する必要があるため常に右をbuildする。

ハッシュ結合のパーティションは読み終えた時点で削除する。
早期終了で読み切れなかったrunは`ScanScope`が閉じて削除する。

回帰テストは左buildと右buildの結果一致・左退避時のフォールバック・早期終了後の一時ファイル残存・
`HashJoin(left)`のEXPLAIN表示を検査する。

### INV-34: 走査とポイント検索のtombstone

範囲走査（`StorageEngine.scanAtValues` / `scanAtMasked`）は可視・最新・非tombstoneのエントリだけを返す。
ポイント検索（`StorageEngine.getAtMasked`）は最新版をそのまま返し、削除を示す`Value = None`を返す。
`RowStore.getAtMasked`がNoneにする。

`Dml`のoverlayは「走査にtombstoneは現れない」ことを前提にする。
読み飛ばす防御分岐はあるが通常経路では通らない。
engineがtombstoneを返すようになるとMVCCの可視性判定とoverlayの両方が壊れるため、
この契約を回帰テストで固定する。

回帰テストは`StorageEngine: 走査はtombstoneを返さず、ポイント検索は削除をValue = Noneで返す`
（memtableとSSTableの両方）を検査する。

### INV-35: 統計キーはテーブル定義の寿命に従う

`ANALYZE`が保存する`stats:<table>`は、そのテーブル定義が存在する間だけ有効である。

- `DROP TABLE`はテーブル・索引・統計を同じカタログ差分で消す。
- `ALTER TABLE ... ADD COLUMN` / `DROP COLUMN`は行の形が変わるため、統計をtransaction内でtombstoneにする。
- `RENAME COLUMN`と`ALTER COLUMN ... SET / DROP DEFAULT / NOT NULL`は行を書き換えないため統計を保持する。
  `RENAME`は`Catalog.renameStatsColumn`が列統計と索引統計の列名を追随させる。
- 統計が無い・古い場合は見積りが粗くなるだけで、クエリ結果は変わらない。
- DMLでは統計を自動更新しない（手動`ANALYZE`のみ）。

回帰テストは`SqlReference: ANALYZEの統計は再オープン後も残り、ALTER TABLEで消える`と
`Catalog.save / load: 統計を往復し、removeTableで消える`を検査する。

### INV-36: 真偽の解釈は1か所で行う

`WHERE` / `HAVING` / `ON`、`NOT`、`AND` / `OR`、`CASE WHEN`、`IS [NOT] TRUE/FALSE/UNKNOWN`は同じ規則を使う。
規則を分けると`WHERE 5`と`WHERE NOT 5`が同時に真になる。

- `Eval.truthOfValue`が唯一の変換である。
- `BOOLEAN`はそのまま、`INTEGER`は`0 = FALSE`・非`0 = TRUE`、それ以外の型は`UNKNOWN`。
- `NOT`は`UNKNOWN`を`NULL`へ戻し、`WHERE`は`UNKNOWN`を偽として扱う。
- 実行演算子の構築時にも同じ解釈を使う（`Eval.matchesWithV`）。

回帰テストは`Eval.eval: 真偽の解釈はWHERE / NOT / CASE / IS UNKNOWNで一致する`と
`SqlReference: WHEREの真偽とNOT / CASE WHEN / IS UNKNOWNが一致する`を検査する。

### INV-37: マージ結合のキーは連言の位置の対応を保つ

等値キーのペアはONの連言の位置で決まる。
左右を列名で独立に並べ替えると`ON a.id = b.k AND a.k = b.id`のように名前が一致してもペアが反転し、
誤った列同士を比較して静かに0行になる。

- `Analyzer.mergeJoinKeys`は並べ直した左の順に右の列が連言の位置どおり対応するか検証する。
- 対応が崩れるとき・片側の走査順が結合キーと一致しないときは選ばない（`HashJoin`へ）。
- 片側が単一行の走査なら、もう片側の走査順へ連言の位置から合わせる。

回帰テストは`Analyzer.chooseJoinAlgorithm: クロス名の等値はマージ結合にしない`と
`SqlReference: クロス名の等値結合は行を取りこぼさない`を検査する。

### INV-38: 退避した値集合のBloomはSQL等値の全表現を網羅する

`ValueSet`のOnDisk Bloomは偽陰性を出してはならない。
SQLの等値は型・DECIMALのスケール・DATE/TIMESTAMPを跨ぐため、値の符号化1つだけをキーにすると
等しい値で偽陰性になる。

- `ValueKey`が等値になり得る表現をすべてキーにする
  （数値のInt/Decimal/Real、DECIMALの末尾0除去、DATEと同日00:00UTCのTIMESTAMP）。
- 格納側（`addBloom`）と探査側（`Contains`）で同じ候補集合を使う。
- 偽陽性はブロック読みを増やすだけで正しさに影響しない。

回帰テストは`ValueSet: 退避しても型・スケール違いの等値を取りこぼさない`と
`ValueSet: 退避してもDATEと同日00:00UTCのTIMESTAMPを等値に扱う`を検査する。

### INV-39: 等値キーの符号化はSQLの等値と一致する

`DISTINCT`・`GROUP BY`・ハッシュ結合は同じ等値で行をまとめる。
符号化を別々にすると`DECIMAL`の`1.0`と`1.00`や`REAL`の`-0.0`と`0.0`で演算子ごとに答えが変わる。

- キーは`KeyBuilder.ofValues`（順序保持符号化）を使う。
- `Ops.distinct`の重複キー・`Ops.aggregate`の退避グループキー・`OpsJoin.encodeKey`が対象。
- `ValueCodec`はストレージの値符号化で、DECIMALのスケールを保存するためキーに使わない。
- DISTINCT集約の退避runは「正規化キー」と「元の値」の2列を書き、再集計はキーで重複排除する
  （元の値だけだと退避後にInt1とDECIMAL1.0を別の値として数える）。

回帰テストは`SqlReference: DISTINCTはDECIMALのスケール違いを同じ値とみなす`と
`集約: 退避してもDECIMALのスケール違いを同じグループにする`と
`SqlReference: DISTINCT集約は退避しても型の違う同じ値を1つに数える`を検査する。

### INV-40: 有限のREALから非有限値を作らない

有限の入力から`NaN` / `±Infinity`を作ると、値は出力できても比較段階で初めて型エラーになる。
暗黙の非有限を作らず、演算の時点で`ConstraintViolation`にする。

- `Eval.realArith`は結果が非有限で両入力が有限なら`overflowError`を返す。
- `SUM` / `AVG`の`SumReal`が有限の入力から非有限になった時点でエラーにする。
- 入力自体が非有限の場合は汚染として伝播する（ストレージには保存できる）。

回帰テストは`SqlReference: REALの演算が無限大になる場合はエラー`を検査する。

### INV-41: 集約の作業メモリは`Seen`を含めて全体で計上する

`COUNT(DISTINCT) ... GROUP BY`の`Seen`はグループごとに持つが、上限は全体で見る。
グループ局所に判定するとグループ数分だけメモリが伸びる。

- `seenBytes`がバケットの`Seen`のバイト概算を返し、`bucketBytes`と行ごとの増分で`used`に合算する。
- 退避後の畳み込み（`Spill.foldEntries`）でも既存グループの`stateBytes`増分を毎行計上する。
  新規グループだけを見るとグループ数分だけ上限を超え得る。
- 上限を超えたらその行以降をパーティションへ退避する。
- 極小の`WorkMem`では1runあたり最低64値（最大2KiBの超過）までまとめる。
- `Seen`の件数は`Acc.SeenCount`が持ち、行ごとの判定と見積りで`Map.count`を呼ばない
  （20kユニーク値でO(n²) になっていた）。

回帰テストは`集約: DISTINCTの値が上限を超えても全集約関数が同じ結果`と
`集約: 最後のスピル以降に溜まったDISTINCT値も結果に含める`を検査する。

### INV-42: 比較の型は計画時に判定し、行の有無に依存させない

`compareValuesV`が型エラーにする組み合わせ（INTEGERとTEXTなど）を実行時の行評価に任せると、
対象が0行のときだけ黙って成功する（行数で成否が変わる「静かな誤答」）。

- `SqlValue.typesComparable`が`compareValuesV`の型判定を写し、`Eval.checkComparableTypes`が
  列の宣言型・リテラル・`Expr.Value`・`CAST`から型が決まる比較
  （Eq/Ne/Lt/Le/Gt/Ge、BETWEEN、INリスト）を検査する。
- `Binder.qualify`と`DmlOps.update` / `delete`から呼ぶため、SELECT・JOIN ON・HAVING・ORDER BY・
  UPDATE・DELETEのすべてが対象になる。
- 演算・関数・集約の結果は型を決めないので実行時の判定に委ねる（遅い検出は残るが誤検出は作らない）。

回帰テストは`SqlReference: 比較できない型は行が0件でも計画時にTypeError`を検査する。

### INV-43: 解析用の修飾失敗でON述語を落とさない

結合順の解析はONの`Binder.qualify`をベストエフォートで呼ぶ。
失敗を`None`として捨てると`on=TRUE`（直積）になり述語が黙って消える。

- 修飾が失敗したら元のON式を解析結果として使う
  （実行時に`buildJoin`がもう一度修飾して同じエラーを返す）。
- どの結合にも昇格できなかったON述語は結合の上に`Logical.Filter`として残す（INNERではON = WHERE）。
  `usedOns`は結合句の番号で管理し、位置と取り違えない。
- 参照先が判明しないONが1本でもあれば`PlanBuilder.canReorderOns`が偽を返し、
  そのINNER区間はFROM順に固定する（ONを昇格できないため並べ替えても意味が変わる）。
  ONは昇格時に参照先が閉じるので依存待ちの集合は常に空になる。
  `JoinOrder`は依存引数を持たず、貪欲法・DP・bushyとも全候補を探索する。

回帰テストは`SqlReference: 型の違う列の等値結合はTypeError`・
`PlanBuilder.buildLogicalWith: WHEREの結合述語はINNERのONへ昇格する`を検査する。

## 永続化とリソース管理

### INV-19: 保持側は所有権を複製

memtableやtransactionなど保持する側は、渡されたキーと行を複製してから保持する。
呼び出し側が配列を書き換えても格納内容と順序は変わらない。

- `Entry.takeOwnership`がキー・行・Blobを複製する。
- `Memtable.insert`が複製済みのエントリを保持する。
- `Transaction.setSlot`が`put`と`remove`の入口で複製する。
- `Session.Execute(sql, parameters)`と`TryOpenReader(sql, parameters)`は
  `SqlValue.copyRow`でパラメータ配列とBLOBを複製してからASTへ埋め込む。
- `SqlValue.copyRow`はINV-02の出力とINV-19の入力で共有する。

複製コストは1行あたり約0.4µsである。
正しさを優先し、commit経路で行を複製しない最適化は行わない。
`SstEntry`は読み取り専用ビューで複製せず、走査で得たエントリは保持せず、出力は`SqlValue.copyRow`を通す。

回帰テストはキー配列・行配列・BLOBを挿入後に変更してもTree・transaction・RowReaderの結果が変わらないことを検査する。

### INV-20: Writerのチャンク順

`Writer.Chunks`は逆順、つまり先頭が最後に書いたチャンクを保持する。
`add`は先頭へ積み、`toArray`は配列の末尾から埋めるため出力時に`List.rev`を使わない。

- `Writer.fsi`が型を不透明にし、構築を`Writer.Empty`と各write関数に限定する。
- レコード式から`Chunks`を直接組み立てるとコンパイルエラーになる。
- 型のdocコメントに逆順であることを明記する。

回帰テストは64チャンクを混在させ、期待バイト列と完全一致することを検査する。

### INV-29: spillファイルのライフサイクル

`Spill`が作るrunファイルは書き込み後に必ず閉じ、読み終わったら閉じて削除する。
同じ行を繰り返し読む用途では閉じるだけにし、使い終わった時点で`deleteSpool`から削除する。

- 書き込みは`Spill.openSink`から`writeRow` / `writeChunk`を経て`closeSink`を呼ぶ。
- 読み取りは次の4経路だけに限定する。
  - `foldRun`: 閉じて削除
  - `foldRunKeep`: 閉じるだけ
  - `reopen`: 閉じて削除
  - `reopenKeep`: 閉じるだけ
- `repartitionRun`は元のrunを削除する。
- 上限判定のために開いたrunも超過時に`closeSource`し、開いたまま捨てない
  （Windowsでは開いたファイルを`unlink`できない）。
- 開いたrunとspoolは`MemoryBudget.Scope`（`ExecContext.Scope`）へ登録する。
- `ValueSet`のOnDisk索引（`IndexedValues`）もDisposeで`ScanScope.Forget`する
  （相関INで外側行ごとに作ってもメモリが残らない）。
- `LIMIT`や`RowReader.Dispose`の早期終了では`DisposeAll()`が閉じて削除する。
- 通常終了では`ScanScope.Forget`で登録を外してから明示的に削除する。
- 途中で残ったrunはDBを開くときに`Spill.sweepStale`が24時間超だけ回収する
  （クエリごとにディレクトリを列挙しない）。

回帰テストは上限超過・再open・破損run・不在ディレクトリ・早期終了・DISTINCT・集約・結合アルゴリズムでの残留を検査する。

## トランザクションと整合性

### INV-21: UNIQUEの論理予約

UNIQUE索引の物理キーは「索引値 + 主キー」なので、主キーが違えば同じUNIQUE値でも衝突しない。
同じUNIQUE値を論理予約キーとしてtransaction中に保持し、commit時に競合を検出する。

- `Transaction.reserveUnique`が`@unique:<索引名>:<base64(索引値)>`を
  `Reservations : Map<string,int>`の参照カウントへ追加する。
- `Transaction.releaseUnique`が参照カウントを減らし、0になったキーを削除する。
- `Dml.applyIndexChange`が旧値を解放してから新値を予約する（文の順序に依存しない）。
- 同じ値の予約はキー1件にまとめ、カウントだけが増減する。
- `Transaction.writeKeys`が物理書き込みキーとカウントが残る予約の和集合を返す。
- `TransactionManager.commit`が`writeKeys`で競合を判定する。
- commitした予約をcommit SeqNoで`LastCommitted`へ登録する。
- 物理エントリがなくても予約だけのcommitでSeqNoを進める。
- NULLを含むUNIQUE値は予約しない。
- INSERT文の検査は`DmlOps.UniqueGuard`へ文開始時のスロットを1回だけ畳み、
  文内で確定したキーは不変`Map`の`Added`へ積む。行ごとに`Transaction.slotsOf`を呼ばない。
  `Added`はcommit用の`Reservations`とは別で、文内の可視性だけを担う。
- UPDATE文のUNIQUE検査も、代入対象の列を含む索引の文開始スロットを1回だけ変換して使い回す。
- UNIQUE reservationは物理キーではないため、CREATE UNIQUE INDEXのbackfillは不要である。
- DDLは排他的な`RootRuntime`で実行し、文を跨ぐ明示transactionの登録があれば拒否する
  （読み取り・暗黙transactionは種別が違い、排他ロックで完了を待つ）。

回帰テストは予約の重複排除と参照カウント・解放した予約の非競合・論理予約の競合・
activeなしでの予約破棄・Session間のINSERT/UPDATE・NULL・rollbackを検査する。

### INV-23: 結果行はLoadedRow

公開APIへ返す行は`LoadedRow`だけにする。
`SqlValue.Unloaded`は列マスク復号の内部プレースホルダーで、SQLのNULLではない。
構成規則だけに頼ると新しい出力経路で漏れるため、出力境界の型で閉じる。

- `LoadedRow`はcaseを隠したstruct discriminated unionとする。
- 構築は`LoadedRow.create`だけで、内部で`SqlValue.ensureLoaded`を呼ぶ。
- `StatementResult`のコンストラクタは非公開とする。
- 行付き構築は`LoadedRow array`を受け取る`StatementResult.Create`だけにする。
- `StatementResult.OfRows`も内部で`LoadedRow.create`を通す。
- `RowReader.TryRead`の戻り値は`LoadedRow option`とする。

回帰テストはUnloaded行の拒否・StatementResultへの混入防止・`SqlValue.dataType`での拒否を検査する。

### INV-30: 外部キーの参照整合性

外部キーは親テーブルの主キーだけを参照する。
CREATE TABLEの時点で列名を解決し、`TableDefinition.ForeignKeys`へ保存する。
DMLは即時RESTRICTを適用する。

- 子のINSERT/UPDATEで親行がなければ`ConstraintViolation`を返す。
- 外部キー列にNULLが含まれる場合は参照を要求しない（MATCH SIMPLEに相当）。
- 親のDELETEで参照中の子行があれば`ConstraintViolation`を返す。
- 親の主キーは更新できないため、親側の主キー更新検査は不要である。

実装は次の関数に分ける。

- `ForeignKey.resolveCreatedTable`が型・主キーとの列数と順序・列の存在を検証する。
- `ForeignKey.checkChildRow`をINSERT・INSERT ... SELECT・UPDATEが呼ぶ。
  子スキーマ・列位置・maskの準備は`ForeignKey.prepareChildChecks`が文単位で1回だけ行う。
  検査は行を書いた後のtransaction状態で行うので自分自身を参照する行は通る。
  同一文の後続行はまだ書かれていないので参照できない（行単位の即時検査）。
- `ForeignKey.checkParentDelete`をDELETEが呼ぶ。
  子スキーマ・列位置・maskの準備は`ForeignKey.prepareParentDeleteChecks`が文単位で1回だけ行う。
- 子テーブルの探索は外部キー列から始まる索引・子主キー・全走査の順で行う。
- 複数行の親DELETEは、索引（または主キー）で引ける子なら16行以下は行ごとのlookup、
  それ以外は親キーの集合 + 子の全走査1回で検査する（結果は同じ）。
- DROP TABLEは参照先を持つテーブルを拒否する。
- DROP COLUMNは外部キーに使われる子・親の列を拒否する。
- RENAME COLUMNは外部キー定義の列名を追随させる。

カタログは末尾に外部キー定義を追加する形式とし、導入前の定義は外部キーなしとして読む。

回帰テストは参照先省略・NameError・主キー以外・型不一致・複合主キー・カタログ再オープン・
INSERT/UPDATE/DELETE・自己参照（INSERT / UPDATE / 同一文の先行行）・DROP・RENAME・ADD COLUMNを検査する。

### INV-44: 放棄されたtransactionの回収

接続がCloseされずにGCされても、二度とcommitできないtransactionを
`TransactionManager.Active`に残さない。
残すと`activeSnapshot`が下がり、`LastCommitted`が以後のcommitのキーを保持し続ける。

- `RegistrationLease`のfinalizerは、明示解放されていなければ`onAbandon`で`TxnId`を`DatabaseHost`へ通知する。
- finalizerは`ConcurrentQueue`に積むだけで`writeGate` / `stateGate`を取らない
  （finalizerスレッドをgate待ちで止めない）。
- `DatabaseHost.serialized`が`writeGate`の内側でキューを回収し、
  `TransactionManager.abortId`で`Active`から外して公開する。
- 回収は冪等で、既にcommit / abort済みの`TxnId`は無視する。
- 明示的なcommit / rollback / Closeは先にリースを解放するので通知しない。

回帰テストは`DatabaseHost: 放棄されたtransactionは次の書き込みでmanagerから回収される`、
`DatabaseHost: commitせずに捨てたtransactionもGCされれば登録が外れる`を検査する。

### INV-45: commitできないCOMMITは接続をtransaction外へ戻す

write-write競合や書き込みバッファの上限超過でCOMMITが失敗したtransactionは再試行してもcommitできない。
開いたまま残すと`Begin`が「既にtransaction中」を返し、以後の文は存在しないtransactionで走る。

- `DatabaseHost.Commit`は`ConflictError` / `CapacityError`のとき`Engine.executeRollback`でabortし、
  managerを公開して`CommitOutcome.RolledBack`を返す。
- `Session`（`Commit()`とSQL `COMMIT`の両方）は成功・自動rollbackのどちらでも
  接続ローカル状態を返された`TxnState`へ進めてからエラーを返す。
- 競合以外のCOMMIT失敗（WALのI/Oなど）はtransactionを残す。
  WALは書きかけの末尾を切り捨てて再追記するため、同じtransactionを再COMMITできる。
- transactionが無い状態の`ROLLBACK`は何もしない（成功）。`COMMIT`のみエラー。

回帰テストは`SessionPool: 競合したCOMMITはtransactionを自動的にrollbackする`、
`SessionPool: SQLのCOMMIT競合でもtransactionが閉じる`、
`DatabaseHost: 上限を超えたtransactionのCOMMITも自動でrollbackする`、
`Wal.append: 書きかけの末尾を切り捨ててから追記する`を検査する。

### INV-46: fsync失敗で適用済みのCOMMITの結果を捨てない

`DatabaseHost.serialized`は`run`（commitの実行・publish・lease解放）を完了させた後、
gateの外でfsyncを待つ。
fsyncが失敗してもcommitは適用済みである
（WALに記録済みで、再オープン時のWAL再生で復元される）。

- `serialized`は`(runの値, 永続化エラー)`を返し、成功した結果を捨てない。
- `DatabaseHost.Commit`は永続化エラーを`CommitOutcome.CommittedUnsynced`
  （適用済み + 永続化失敗）へ変換する。
  `Session`は接続ローカルをtransaction外へ進めてからエラーを返す（接続とhostの分断を防ぐ）。
- BEGIN / ROLLBACKと失敗した文はWALを進めないのでfsyncを待たない。
  待つとfsync失敗後の`Begin`がmanagerにghost transactionを残す。
- 暗黙commit（autocommitのDML / DDL）も「適用済みだがError」になり得る。
  接続ローカルはtransactionを持たないので分断は無い。

回帰テストは`DatabaseHost: fsync失敗のCOMMITは適用済みをCommittedUnsyncedで返す`、
`DatabaseHost: fsync失敗後もBEGINとROLLBACKは成功する`、
`Session: fsync失敗のCOMMITはtransactionを閉じてからエラーを返す`を検査する。

### INV-47: 集約後の式は計画時にスロット参照へ置き換える

集約後の行は「GROUP BY値 + 集約値」の位置だけに意味がある。
`SELECT`・`HAVING`・`ORDER BY`の式をGROUP BY式と集約呼び出しのスロット参照へ計画時に1回だけ置き換える。

- 行ごとに式を書き換えない（`Expr.rewrite`のコストを行数に比例させない）。
- 置換後に残った列参照はスロット専用スキーマで解決できず、行を1つも評価する前に`NameError`になる
  （0行の入力で静かに通らない）。
- 対応付けは表示文字列ではなく、識別子を大小無視に畳み、リテラルに型タグを付けた正規化キーで行う
  （`1`と`1e0`の表示衝突を避ける）。
- `ORDER BY COUNT(*)`・集約の別名・序数・`GROUP BY`式（`ORDER BY age + 1`）も同じ置換を通る。
- 回帰: `sortBy: 集約後の行を集約呼び出し・GROUP BY式で並べ替えられる` /
  `SqlReference: ORDER BYは集約式・集約の別名・序数・GROUP BY式で並べ替えられる`。

### INV-48: DMLの候補走査はWHEREの十分条件だけを使う

`UPDATE` / `DELETE`の候補走査は`SELECT`と同じ規則で選ぶが、候補の十分条件にだけ使う。
`WHERE`の連言に相関`EXISTS` / `IN`があり、セミ/アンチ結合へ置き換えられる形なら、
候補走査をその結合で絞り（`Engine.narrowDmlCandidates`）、その連言は再評価しない。
セミ/アンチ結合の結果は元の連言と厳密に一致する（アンチはNULL-aware）。
自己参照も絞る。
`UPDATE` / `DELETE`は候補を文の開始時点の状態で評価してから書き込むため、
文内の先行行の更新は見えない（この評価順が前提）。
型検査と列マスクは元の`WHERE`から作る。
回帰: `SqlReference: DML の相関サブクエリは decorrelation の有無で結果が変わらない` /
`SqlReference: DML は候補を集めてから適用するので文内の更新は見えない`。
行の可否は常に`WHERE`の再評価で決める。

- 範囲の閉区間・`LIKE`前置の上限など、走査が広めに返しても結果は変わらない。
- 修飾・型検査に失敗する`WHERE`（未知列など）は全走査で進め、エラーは既存の
  `checkPrepared` / `checkComparableTypes`が返す。
- 候補走査の列マスクは`UPDATE`が全列、`DELETE`が主キー + 索引列 + `WHERE`参照列。
- 回帰: `SqlReference: UPDATE / DELETEは索引・主キーの走査で候補を絞ってもWHEREで再評価する`。

### INV-49: LEFTを跨ぐINNERはONの参照が閉じるときだけ繰り上げる

`LEFT JOIN`より後ろのINNER（`CROSS JOIN`を含む）を前へ動かしてよいのは、
ONの参照がその`LEFT JOIN`より前の表だけで閉じているときだけである。
`LEFT`の右（NULL拡張される表）を見るONを動かすと一致判定が変わる。

- `PlanBuilder.hoistAcrossLeft`が先頭INNER区間を種にして参照の閉じたINNERだけを繰り上げる。
- 先頭区間の表を1つも参照しないINNER（直積）は繰り上げない。
- 繰り上げても中間結果の行数は変わらない（左行ごとの一致行数が同じ）。
- 参照が閉じないINNERは元の位置に残り、その場所から次のINNER区間として並べ直す。
- 回帰: `PlanBuilder.buildLogicalWith: LEFT JOINを跨ぐINNERは前へ繰り上げる` /
  `SqlReference: LEFT JOINを跨ぐINNERはLEFTより前に繰り上げる`。

### INV-50: 結合順の見積りと実行時のアルゴリズム選択は同じ条件を使う

結合順（`JoinOrder.transitionVariants`）と実行時の`Analyzer.chooseJoinAlgorithmWith`がずれると、
DPが実行されないアルゴリズムのコストで順序を決めてしまう。

- 結合キーは両側が同じ型の等値だけ（`Analyzer.isJoinKeyEquality`）。
  型が違う等値はresidualとして評価し、入れ子ループとして見積もる。
- INLの候補は右部分木が走査のときだけ（`JoinOrderItem.Lookupable`）。
- マージ結合の候補は左が走査のときだけ（`PlanState.ScanInput`）。
  実行時は左部分木の`scanOrder`を使うため、結合を重ねた左では選ばれない。
- 等値キーが1本も無い辺だけなら入れ子ループとして見積もる。
- INLの索引選択は`Analyzer.joinLookupFor`、マージのキー対応は`Analyzer.mergeKeyOrderFor`を
  計画側・実行側の両方が呼ぶ（判定の二重実装を置かない）。
- スピル量は`Analyzer.spilledBuildRows`を結合順のコストと`EXPLAIN`の`HashJoin(spill=…KB)`で共有する。
- 回帰: `JoinOrder.selinger: 等値キーの無い辺は入れ子ループのコストで見積もる` /
  `JoinOrder.selinger: 右が走査でなければINLのコストにしない` /
  `JoinOrder.selinger: マージ結合は左が走査のときだけ候補にする` /
  `JoinOrder.selinger: 主キーと索引の両方があるとき主キーのINLコストを使う` /
  `Analyzer.joinLookupFor: 主キーが被覆すればprefix NDVの小さい索引より優先する` /
  `Analyzer.mergeKeyOrderFor: 走査順の先頭が結合キーでなければマージしない` /
  `SqlReference: 型が違う等値は結合キーにせず入れ子ループになる`。

### INV-51: 実測行数の計測は`EXPLAIN ANALYZE`だけが有効にする

行数を数えるラッパを常に挟むと通常経路に`Op.map`が1段増えるため、計測は診断用のときだけ有効にする。

- `ExecContext.RowCounts`は既定で`None`。`Optimizer.execWithCounts`だけが`Some`にする。
- `Optimizer.countOutput`は`None`なら`Op`をそのまま返す（包まない）。
- 数えるのは`Scan`と`Join`だけ（結合順の見積りを確かめる対象）。
- 台帳はクエリごとに作り、結果と一緒に捨てる。
- 回帰: `SqlReference: EXPLAIN ANALYZEは走査と結合の実測行数を返す`。

### INV-52: 統計の鮮度はCOMMITしたDMLだけで進み、ROLLBACKで戻る

`TableStats.Changes`は「この統計を取った後に変わった行数」で、`EXPLAIN`の`Stats stale:`の根拠になる。

- 実行中の行数は`TxnState.StatsDeltas`（接続ローカル）に置き、確定状態には載せない。
  明示transactionではCOMMITまで文を跨いで残り、ROLLBACKで捨てる。
- `ExecState.commitTransaction`が同じtransactionに`Catalog.putStatsInTxn`で畳み込むため、
  COMMITと統計の更新は原子的に決まる。ROLLBACKすれば統計は変わらない。
- 統計の書き込みは`Transaction.putAdvisory`で積み、write-write競合と`LastCommitted`から外す
  （助言情報のため。commitは直列なので最新カタログから畳み込めば正しい）。
- 統計の無いテーブルは数えない（鮮度を示す相手が無い）。
- `ANALYZE`は収集開始時のカタログとの差分だけを`Changes`に残す。
  収集前の未反映行数は0に戻り、収集開始後にcommitされた分は残る（INV-70）。
- 保存形はtag5（tag2に解析時刻、tag3に変更行数、tag4に行幅、tag5に頻出値）。
  古いtagでは未保存のフィールドを既定値（0 / 空）として読む。
- 回帰: `Catalog: 統計の旧形式はChanges0として読む` /
  `SqlReference: EXPLAINはANALYZE以降の更新行数を示す`。

### INV-53: クラッシュ復旧はCOMMIT済みprefixを保持し、壊れたCURRENT / 出力をロールバックする

保証レベルは [`crash-consistency.md`](crash-consistency.md) に定義する。
C1（プロセスの異常終了）は保証し、C2（ファイル名の消失）は保持している
WAL / MANIFEST / compaction入力から最善努力で復旧する。

- `CURRENT.A` / `CURRENT.B`はMANIFEST名とそのCRCを持ち、有効な方のうちmanifest番号が新しい方を選ぶ。
  片方が壊れても、もう一方から復旧する。
- `Manifest.openOrCreateWith`は編集履歴を先頭から適用し、
  参照するSSTableがすべて存在する最後のVersionを選ぶ。
  壊れたVersionは新しいMANIFESTにスナップショットして復旧する。
- 古いMANIFESTとcompactionの入力はすぐに削除しない。
  起動時の検証が終わるまで残し、`Manifest.collectGarbage`が保持世代を超えた分だけ回収する。
- WAL v2のフレームヘッダーはCRCで保護し、長さ破損をtorn writeと誤認しない。
  ファイルヘッダーが不完全なWALはフレームを読まない。
- 起動時は残っているWALをすべて再生し、復旧済みVersionのSSTableに含まれるSeqNo以下は適用しない。
- 回帰: `CrashConsistency: CURRENTスロットの片方が壊れても他方で開ける` /
  `CrashConsistency: CURRENTの両スロットが失われてもMANIFESTから復旧する` /
  `CrashConsistency: 最新WALの名前が失われてもflush済みデータは残る` /
  `CrashConsistency: 新しいSSTableの名前が失われてもWALから復旧する` /
  `CrashConsistency: compactionの出力名が失われても前のVersionと入力から復旧する` /
  `CrashConsistency: WAL v2のフレームヘッダー破損はCorruptionError`。

### INV-54: 索引の等値検索は接頭辞の上限で切る

`TEXT` / `BLOB`は埋め込みの`0x00`を`0x00 0xFF`へエスケープするため、
短い値の符号化`prefix`は「その値 + NUL + 続き」の符号化のバイト接頭辞になる。
索引キーは`prefix`の後ろに主キーの型タグ（すべて`0xFF`未満）が続くので、
`[prefix, prefix ++ 0xFF)`の範囲が等値のキー集合になる。

- `KeyBuilder.equalityPrefixUpper`が上限を作り、`KeyBuilder.inEqualityPrefix`が範囲を判定する。
- `Dml.scanByIndexPrefixWithSlots`がtxスロットとストア走査の両方にこの範囲を適用する。
- 生の`startsWithPrefix`は範囲走査の下限・keyspace境界用で、索引の等値には使わない。
- 回帰: `KeyBuilder.inEqualityPrefix: NUL継続値を等値から除外する` /
  `SqlReference: BLOB索引の等値検索はNUL継続値を返さない` /
  `SqlReference: BLOBのUNIQUEはNUL継続値を重複と見なさない` /
  `SqlReference: 外部キーの子行検索はNUL継続値を一致と見なさない`。

### INV-55: 相関サブクエリへ渡す外側行はクエリ入力（FROM順）へ詰め替える

相関サブクエリの外側参照は計画時に入力スキーマ（FROM順）の列位置へ解決されるが、
実行時の行は結合順を並べ替えた物理順になる。
そのまま渡すと外側参照が別の列を読む。

- `Optimizer.rowRemap`が評価スキーマの列をFROM順の位置へ写す表を作り、
  `adaptCorrelated`が相関サブクエリを含む式の`Run`へ詰め替えを挟む。
- 対象はFilter・Sort・Project・JOIN ON（とresidual）。
  含まない式には何もしない（行ごとの割当を増やさない）。
- 評価行に存在しない列は`SqlValue.Unloaded`で埋め、`Plan.substituteOuterGo`が
  外側参照として解決しない（後続JOINのテーブルを参照した場合は`NameError`）。
- 回帰: `SqlReference: 相関サブクエリは結合順を並べ替えても外側行を取り違えない` /
  `SqlReference: 相関サブクエリ`（既存のWHERE・ON・SELECT・ORDER BY経路） /
  `SqlReference: 相関サブクエリの未対応形`（後続JOINの参照はNameError）。

### INV-56: INサブクエリ式のキーは構文で決まる

`InSet`の`Membership`は`Contains` / `Release`関数を持ち、出現ごとに別インスタンスなので、
表示や等値では同じ構文のサブクエリを一致させられない。

- `SubqueryKey.ofStatement`がパース結果から構文キーを作り、`Membership.Id`に入れる。
- `OpsShared.exprKey`は`InSet`を「左辺 + 否定 + 構文キー」で表す。
  これで`SELECT`と`GROUP BY`に同じ構文で書いたサブクエリが同じ集約スロットに一致し、
  内容の違うサブクエリは別のキーになる。
- 入れ子のサブクエリを含む文は式の表示で区別できないため、構文キーを作らず一意な印を付ける
  （一致せず`NameError`になり、静かな誤答にしない）。
- 相関`IN`の集合は外側行ごとに作るので識別子は使わない。
- 回帰: `SqlReference: GROUP BYのINサブクエリは集合ごとに別のキーになる` /
  `SqlReference: GROUP BYの相関サブクエリ`（SyntaxError）。

### INV-57: 集約呼び出しは集約を置ける位置でのみ評価する

集約を評価できるのは集約ノードの上（SELECT項目・HAVING・ORDER BY）だけ。
`WHERE` / `JOIN ... ON` / `GROUP BY` / `UPDATE`の`SET`に書かれた`AggCall`は計画時に拒否する。
行が1行も無くてもエラーにする（評価時まで遅らせると空テーブルで黙って0行を返す）。

- `Eval.prepare`が`FirstError`に`AggCall`のエラーを載せ、
  `checkPrepared`が行を1つも評価する前に返す。
- 集約後の式は計画時にスロット参照へ置き換わるので、残った`AggCall`だけが対象。
- メッセージと種別は実行時と同じ（`COUNTは集約なのでここでは評価できません` / `NameError`）。
- 回帰: `SqlReference: WHEREの集約は0行でも計画時にエラー`。

### INV-58: 既定式は保存後に再パースできる形にする

`ColumnDefinition.Default`はカタログへ`Expr.toPersistentString`の文字列で保存し、
再オープン時に`Parser.parseExpression`で復元する。式として読み戻せない値は永続化した時点で壊れる。

- `Expr.toPersistentString`は`REAL`を小数点付きで書き、`1.0 / 2`が`(1 / 2)`に化けないようにする。
- サブクエリ（`Subquery` / `Exists` / `InSubquery` / `CorrelatedSubquery` / `InSet`）と
  `SqlValue.Unloaded`を含む式は保存できないため、`DEFAULT`では拒否する。
- `CREATE TABLE` / `ALTER TABLE ... ADD COLUMN`は、保存形を`Parser.parseExpression`で読み戻し、
  `Expr.toPersistentString`が一致することを`EngineDdl.validateDefaultPersistable`で検査する。
- 非有限`REAL`のリテラルは`Infinity` / `NaN`と表示され、式として復元できないため拒否する。
- `CAST('NaN' AS REAL)`のような式は表示も式なので保存できる。
- 既定式は`CREATE TABLE` / `ALTER TABLE ... ADD COLUMN`の時点で`Eval`と`SqlValue.coerce`で一度評価し、
  評価エラー・型エラー・`NOT NULL`違反をDDL時に返す（値は保存しない）。
  実際の値はINSERT / ALTERの行埋めで再評価する。
- 回帰: `SqlReference: DEFAULTに非有限のREALは指定できない` /
  `SqlReference: 非有限REALでも式で書いたDEFAULTは再オープン後も使える` /
  `SqlReference: DEFAULTのREAL式は再オープン後も同じ値になる` /
  `SqlReference: DEFAULTにサブクエリは指定できない` /
  `SqlReference: DEFAULTの評価エラーはDDL時に拒否する` /
  `SqlReference: DEFAULTは列型へ暗黙変換される` /
  `Catalog.save / load: DEFAULT式は保存・再読込しても復元される`。

### INV-69: 既定値がNULLのNOT NULL列は作れない

`NOT NULL`列の`DEFAULT`が`NULL`になる場合、行を埋めると`NOT NULL`違反を作ってしまう。

- `EngineDdl.validateColumnDefault`が`CREATE TABLE`と`ALTER TABLE ... ADD COLUMN`の共通検査として
  `DEFAULT`を評価・型強制し、`NotNull`なら`SqlValue.Null`を拒否する。
- `ALTER`の行の書き換えは`Transaction.put`を直接使うため、DMLの`TableSchema.validateRow`は通らない。
  この検査が唯一の防壁になる。
- `ALTER TABLE`のADD / DROP COLUMNは全行を1 transactionで書き換えるため、
  `ANALYZE`の統計（`RowCount * RowBytes`）が上限以上なら走査前に`CapacityError`を返す
  （`EngineDdl.alterEstimateExceedsLimit`）。RENAME COLUMNは対象外。
- 回帰: `SqlReference: ALTER TABLE ADD COLUMNのNOT NULL既定値はNULLを拒否する` /
  `SqlReference: NOT NULL列のDEFAULT NULLはCREATE TABLEでも拒否する` /
  `SqlReference: ALTERは統計からtransaction上限の超過を見積もって拒否する`。

### INV-59: 派生テーブルは参照名で引き当てる

派生テーブルの別名は参照名であり、実表名とは独立する。
実表名で派生の計画を引くと`FROM (…) AS foo JOIN foo AS f`の`foo AS f`まで派生に置き換わり、
存在しない列を読んだり同じ走査ノードが2回現れたりする。

- `Plan.registerSources`と`PlanBuilder.bindSource`は`defaultArg r.Alias r.Name`で引く。
- 別名なしの実表と派生の別名が同じ場合は、参照名の重複として先に`NameError`になる。
- 回帰: `SqlReference: 派生テーブルの別名は実表名と衝突しない`。

### INV-60: SELECTのみのバッチは開始時のsnapshotを登録する

読み取り専用バッチは開始時のcommitted状態を固定して実行するが、
文ごとのsnapshot登録はその文の実行中しか無い。
文と文の間にcommit + compactionが入るとGC境界が前進し、後の文が開始snapshotの版を見落とす。

- `DatabaseHost.AcquireReadSnapshot`が`ActiveRegistrationKind.Statement`で登録し、
  Version pinと同じleaseで`Session.exitRead`まで維持する。
- 捕捉とpinのずれはINV-68で再検証する。
- 種別は`Statement`なのでDDLは拒否せず、DDLも読み取りを待たない。
- 逆に読み取りもDDLの排他を待たない。`Engine.executeStatementWithLimits`は
  `Select` / `Explain` / `ExplainAnalyze`を`RootRuntime.WithShared`の外で実行する。
  一貫性は捕捉済みのCatalog・snapshot・Version pinで保つ。
- 例外で抜ける経路はSessionの`finally`がleaseを返す。
- 回帰: `DatabaseHost: AcquireReadSnapshotはバッチのsnapshotをGC境界に固定する` /
  `Session: 実行中のDDL中でも他接続のSELECTは完了する`。

### INV-61: 同じ列どうしの等値の選択性はNULL率だけを掛ける

`WHERE t.a = t.a`はNULLでない行すべてで真になる。
独立な2列として`1/max(NDV)`を掛けると行数をNDV分の1に過小評価する。

- `Analyzer.equalityPredicateSelectivity`が同じ列（修飾子と名前が大小無視で一致）を検出し、
  `1 - NULL率`を返す。
- 別の列どうし（`t.a = t.b`）は独立な列として`1/max(NDV)`。
- 統計が無いときは1.0（行を減らさない）。
- 回帰: `SqlReference: 同じ列どうしの等値は行を減らさない見積りになる`。

### INV-62: Bushyの区間木には区間内の述語だけを載せる

bushyは先頭INNER区間（3～6表）の木を組み、使わなかった述語を区間木の上に`Filter`として残す。
区間外のテーブルを参照する述語を載せると区間木のスキーマで列を解決できず`NameError`になる。

- `PlanBuilder.bushyResultOf`はleftoverのON / WHERE述語のうち
  「参照表がすべて区間内」のものだけを区間木へ載せる。
- 区間外の述語は未使用のまま返し、`leftoverPredicates`が結合木全体の上で評価する。
- 回帰: `SqlReference: bushy計画でも区間外を参照するWHEREが使える`
  （bushyが選ばれたことを木の形で確認してから、LEFTの後ろの表を参照するWHEREを実行）。

### INV-63: 列パターンLIKEのキャッシュは演算子スクラッチで上限付き

列パターン（`a LIKE b`）は計画時にコンパイルできない。
評価中に見たパターンを覚えないと同じパターンを毎行コンパイルする。

- `Eval.Prepared.LikeCache`が演算子1つ分の`Dictionary`でコンパイル結果を保持する。
- 上限1024件を超えたら追加しない（高カーディナリティのパターンでメモリを食わない）。
- `Prepared`は演算子の寿命だけであり、DB / プロセス寿命のキャッシュにはしない。
- 回帰: `Eval.prepare: 列パターンのLIKEは同じパターンをコンパイルし直さない`。

### INV-64: 細工されたSSTableは構造検査でCorruptionErrorにする

層状CRCが正しい（作成側の規約違反）ファイルでも構造の不整合を検出する。

- `decodeBlockEntry` / `scanLookupBlock`はブロック内のキーが直前キー以上であることを検査する
  （同一キーの複数版は許す）。
- `parseRawBlock`はブロックの先頭キーが前ブロックの`LastKey`以上であることを検査する。
- Footerは`MaxSeqNo`が非負、`EntryCount = 0`と索引が空が同値であることを検査する。
- Metaは空（空テーブル）以外の解析失敗を`CorruptionError`にする。
- 回帰: `SstableReader.rangeScanPartial: ブロック内のキーが昇順でなければCorruptionError` /
  `SstableReader.openPartial: FooterのMaxSeqNoが負ならCorruptionError` /
  `SstableReader.openPartial: エントリ数と索引の有無が食い違えばCorruptionError`。

### INV-65: 相関サブクエリの外側参照は集合演算の枝ごとの入力スキーマで判定する

相関サブクエリが集合演算の枝を持つとき、枝ごとに入力スキーマが違う。
全枝を連結したスキーマで「内側で解決できるか」を判定すると、枝2に外側と同じ別名があるだけで
枝1の外側参照を内側と誤判定し、実行時に`NameError`になる。

- `Plan.branchSchemasOf`が複合計画の葉（コア → 枝の順）の`Input`を取り出す。
  `Plan.branchLeaves`が`Sort` / `Limit`のラッパを剥がし、`Logical.SetOp`の枝を左から平坦化する。
  優先順位で入れ子になった項（`INTERSECT`）も、葉の出現順は文の枝の順と一致する。
- `Plan.substituteStatement`は枝ごとのスキーマで置換し、
  枝の数が文と合わないときは全体の入力（保守的）で埋める。
- 回帰: `SqlReference: UNION ALL の枝を持つ相関サブクエリは枝ごとに外側参照を判定する`。

### INV-66: DROPの後始末は失わず、失敗でopenを止めない

DROPの後始末対象はカタログ削除前にジャーナルへ書き、後始末が完了したときだけ消す。

- カタログ保存が失敗してもジャーナルを消さない
  （WALのcommitだけ成立した場合、再起動後のカタログは削除済みで後始末が必要）。
- 復旧時の後始末に失敗してもopenは止めない。途中までのtombstoneを含む状態を返し
  （SeqNoを巻き戻さない）、ジャーナルを残して次のopenで再試行する。
- ジャーナルはspace単位で解除する（`DropCleanup.remove`）。
  完了したDROPが別の未完了DROPの対象を消さない。
- `CREATE INDEX`もbackfillの前に索引keyspaceをジャーナルへ書く。
  カタログ保存後に取り消すので、保存前に落ちた索引エントリはopen時に孤児として回収される。
- 起動時はカタログにあるspace（保存済みのCREATE INDEX）と完了したspaceをジャーナルから外し、
  失敗したspaceだけを残す。
- ジャーナルを読めない場合もopenは続ける（対象を特定できないだけ）。
- `.orphans/`の孤児は退避時にmtimeを更新し、7日を過ぎたものを起動時に回収する。
- 回帰: `Session: カタログ保存に失敗したDROPは後始末ジャーナルを残す` /
  `Session: 壊れたDROPジャーナルでもopenは続く` /
  `Session: カタログ保存前に落ちたCREATE INDEXの孤児をopen時に回収する` /
  `DropCleanup: removeは完了したspaceだけを外す` /
  `DropCleanupRecovery: カタログに現れたspaceは掃除せずジャーナルから外す` /
  `DropCleanupRecovery: 後始末に失敗してもジャーナルを残して続行する` /
  `StorageEngine.openDatabaseWith: 検疫済みの孤児は保持期間を過ぎたら削除する`。

### INV-67: EXISTSの等値相関はValueSetでNULLを保つ

`EXISTS`の相関が単一の`内側式 = 外側式`等値で、内側の投影に集約を含まず、
`GROUP BY`・`HAVING`・`LIMIT`/`OFFSET`・集合演算を持たないとき、
`Plan.tryExtractExistsCorrelation`は内側キーの`ValueSet`を計画時に1回構築する。

- 外側式が`FROM`の先頭テーブルだけで閉じる場合に限る。
  後続JOINを参照する`ON`の`EXISTS`を先へ持ち上げると、評価位置が変わって`NameError`が消える。
- `EXISTS`は`COALESCE(外側式 IN (集合), FALSE)`、`NOT EXISTS`はその否定にする。
  `IN`の`UNKNOWN`（外側NULL、または内側NULLを含む集合で不一致）を`FALSE`へ畳む。
- 回帰: `SqlReference: EXISTS の等値相関は NULL と NOT EXISTS を保つ`。
- 深さ1の相関は外側行をキーに結果を最大1024件メモ化する
  （`Plan.CorrelatedResultCache`）。
  深さ2以上は外側行だけでは結果が決まらないのでメモ化しない。
- `SessionOptions.Decorrelate = false`で書き換えとメモ化を無効にしても結果は同じ
  （回帰: `SessionOptions: Decorrelate = false でも EXISTS の結果は同じ`）。

### INV-68: 読み取りのVersion pinは捕捉したsnapshotと整合させる

`AcquireReadSnapshot`はcommitted stateを捕捉してから現在のVersionをpinする。
間にcommitが入ると、pinしたVersionは捕捉時のsnapshotより後のGC境界を持ち、
そのsnapshotで見える版が既に落ちている可能性がある。

- `DatabaseHostHelpers.snapshotNeedsRetry`は、pinした`PublishedState.ActiveSnapshot`が
  `captured + 1`を超えるときだけ再取得する。
  commitは`commitSeq + 1`以上の境界を公開する。
  `ActiveSnapshot = 0`は全版を残すため対象外。
- `AcquireReadSnapshotWith`はleaseを返してcommitted stateを取り直し、
  整合するVersionをpinしてから`Statement`登録を作る。
- 回帰: `DatabaseHost: 読み取り snapshot は capture 後の commit を検出して取り直す` /
  `DatabaseHostHelpers.snapshotNeedsRetry: capture より後の commit だけを取り直す`。

### INV-70: ANALYZEは走査と適用を分け、適用時にカタログを再検証する

ANALYZEの全表走査をホストの`writeGate`の内側で行うと、書き込みとDDLが走査中ずっと止まる。
走査を外へ出し、適用だけを短い排他の内側にする。

- `DatabaseHost.Analyze`は`AcquireReadSnapshot`のsnapshotで`EngineAnalyze.collect`を回し、
  その後`serialized`の内側で`EngineAnalyze.apply`を実行する。
- `EngineAnalyze.apply`は最新カタログのテーブル定義と列名を比べ、
  消えたテーブル・列が変わったテーブルの統計を破棄する。
- 索引prefix NDVは現在も存在する索引の分だけ残す。
- `Changes`は収集開始時のカタログとの差分（収集開始後のcommit分）だけを残す。
  収集前の未反映行数は0に戻る。
- 明示transaction中のANALYZEは従来どおり`SyntaxError`。
- 回帰: `Session: ANALYZE の走査中でも他接続は書き込める` /
  `Session: ANALYZE の収集中に列が変わったら統計を適用しない`。

### INV-71: 採番の高水位は書込み済みのSeqNoを巻き戻さない

失敗したDDLのチャンクはflushでディスクへ書かれるが、ホストのManagerは保存されない。
engineの`NextSeqNo`だけを高水位にすると、次のcommitが書込み済みのSeqNoを再利用し、
索引エントリやtombstoneが同じキーで新しい書き込みに勝る。

- `RowStore.writeBatchesWithSnapshotWith`は書込みに成功するたびに
  `RootRuntime.AdvanceSeqNoHighWater`で最大SeqNoを記録する。
  同期ストアはVersionを公開しないため、この記録が唯一の防壁になる。
- `RowStore.lastSeqNo`はengineの`NextSeqNo - 1`、
  `RootRuntime.SeqNoHighWater`、公開済みVersionの全ファイルの`MaxSeqNo`の最大値を返す。
- `TransactionManager.synchronize`と`commitToStoreWith`はこの値を使う。
- 高水位は`RootRuntime`（DB1つ分）だけに残し、プロセス全体には共有しない。
- 回帰: `RowStore.lastSeqNo: 書込み済みのSeqNoを巻き戻さない`（同期・Backgroundの両方） /
  `Session: 失敗したUNIQUE backfillの後でも索引は古いエントリを復活させない`。

### INV-72: 相関EXISTSは計画後のSemi/Anti Joinへ書き換え、意味が保存できる形だけを対象にする

`Decorrelate.rewrite`は`Logical.Filter`の述語にある相関`EXISTS` / `NOT EXISTS`を
`Logical.SemiJoin` / `Logical.AntiJoin`（右は`Logical.Derived`）へ置き換える。
セミは出力が左のみで一致左行を1回ずつ返し、アンチは一致しない左行を返す。

対象は次の全てを満たす場合だけ。満たさない形は`CorrelatedSubquery`のApplyに残す。

- `CorrelatedPlans`のメタデータが`Exists`で、深さが1のみ。
- 内側の木を`Project` / `Sort` / `Distinct` / `Filter`の順に剥がすと先頭が`Filter`になり、
  その述語（結合述語）にサブクエリを含まない（入れ子の相関は内側の計画時に解決済み）。
- 残りの内側の木が内側スキーマで完全に解決でき、剥がした射影・ソートの式も解決できる。
- 結合述語が左右の結合スキーマ（`concat 左 内側`）で解決できる。
- `SessionOptions.Decorrelate = false`なら何もしない。

実行は、等値キーがあれば右をbuildするハッシュ結合、なければ入れ子ループ。
ハッシュ表は`byte array`キーなので`HashIdentity.Structural`で作る（参照等価では一致しない）。
キーの等値は`SqlValue.keyNormalize`で符号化する（`DISTINCT` / `ValueSet`と同じ。
`INTEGER`と`DECIMAL`が混ざっても同じ値なら一致する）。
右が作業メモリを超えて退避したときは、左ブロック（64行）×右ストリームの入れ子ループへ落とす。
マージ結合はセミ/アンチ用の実行器を持たないのでハッシュ結合で代替する。
外側の推定行数が32行以下で、右（派生テーブル）の内側を相関キーの索引で引けるときは
インデックス入れ子ループにする（一致が1行見つかった時点で残りを読まない）。
外側が32行を超えるときはハッシュ結合のまま（実測で索引引きの方が遅い）。

スカラー相関集約（単一の集約呼び出しを投影し、`GROUP BY`・`HAVING`・`LIMIT`/`OFFSET`・
`DISTINCT`・集合演算を持たず、相関が1つの等値だけの形）は、
`Aggregate(groupBy = 相関キー)` + `LeftJoin` へ置き換える。

- 相関キーが GROUP BY キーなので合致するグループは高々1つ（2行以上のエラーは起きない）。
- `COUNT`は`COALESCE(結果, 0)`、`SUM`/`AVG`/`MIN`/`MAX`は`NULL`のまま。
- 生成列名は出現順（`__corr<n>_key` / `__corr<n>_val`）で一意にする。
- 正の相関`IN`は投影1列と左辺の等値・内側WHEREを`ON`にしたセミ結合へ置き換える。
- 相関`NOT IN`はNULL-awareアンチ結合へ置き換える。
  `ON`は`内側WHERE AND (左辺 IS NULL OR 内側列 IS NULL OR 左辺 = 内側列)`。
  アンチ結合が「ONがTRUEになる内側行が無い」行を残すので、
  集合が空なら左辺NULLでも`TRUE`、左辺NULLで集合が空でなければ`UNKNOWN`、
  集合にNULLがあり不一致なら`UNKNOWN`、NULLを含まず不一致なら`TRUE`になる。
- `WHERE`の述語をセミ/アンチ結合へ潰せない位置（`SELECT`項目・`OR`配下・`CASE`の条件）の
  相関`EXISTS` / `IN`は`Logical.MarkJoin(marker, whereOn, keyOn, nullKey, left, right)`へ置き換える。
  - 左の行にマーカー列を1列足し、サブクエリの位置はマーカー列の参照にする。
  - マーカーは「一致 = `TRUE`」「一致なし & `nullKey`成立 = `NULL`」「それ以外 = `FALSE`」。
    `EXISTS`は2値なので`keyOn` / `nullKey`を持たない。
  - ハッシュキーは`whereOn`（内側WHERE）からだけ取る。
    `keyOn` / `nullKey`は候補行ごとの残差として評価する（`IN`の3値性を保つため）。
  - `whereOn`に等値キーが無いときは、`IN`のキー（`keyOn`）が比較できる型の列どうしの等値なら
    そのキーで内側を引く（`EXPLAIN`は`HashJoin(in)`）。
    - 一致は「同じキーで`whereOn`を通る行がある」こと。
    - `NULL`は「一致せず、キーがNULLの行が`whereOn`を通る」こと
      （左辺がNULLなら全行が対象。集合が空なら`FALSE`）。
    - キーの等値は`SqlValue.keyNormalize`で判定する（`DISTINCT` / `ValueSet`と同じ）。
      `INTEGER 1`と`DECIMAL 1.0`は同じキーになる。
  - 右が作業メモリを超えたときは、セミ/アンチ結合と同じく
    左64行ブロック×右ストリームの入れ子ループへ落とす（ハッシュ表は作らない）。
  - 出力は「左の行 + マーカー列1個」で、行数は左と同じ。
- 回帰: `SqlReference: 相関 EXISTS / NOT EXISTS はセミ・アンチ結合へ書き換えられる` /
  `SqlReference: 退避した右を持つセミ・アンチ結合も同じ結果を返す` /
  `SqlReference: スカラー相関集約は LeftJoin + Aggregate へ書き換えられる` /
  `SqlReference: 正の相関 IN はセミ結合へ、NOT IN は NULL-aware アンチ結合へ書き換えられる` /
  `SqlReference: 相関 NOT IN は NULL-aware アンチ結合へ書き換えられる` /
  `SqlReference: 型が違う相関 IN はセミ結合でハッシュになる` /
  `SqlReference: 統計がある相関セミ結合は索引で引く` /
  `SqlReference: SELECT 句と OR 配下の相関サブクエリはマーク結合になる` /
  `SqlReference: 非等値相関の IN マーカーはキーで引く` /
  `SqlReference: 型が違う IN マーカーもキーで引く` /
  `SqlReference: 退避した右を持つマーク結合も同じ結果を返す` /
  `OpsJoin: IN のキーで引くマーク結合は 3 値のマーカーを返す` /
  `SqlReference: decorrelation の有無で相関サブクエリの結果が一致する` /
  `SqlReference: 相関サブクエリ`（既存の意味論） /
  `SessionOptions: Decorrelate = false でも EXISTS の結果は同じ`。

### INV-73: 読み取り専用transactionは書き込みせず、DDLを拒否しない

`BEGIN READ ONLY`（`Session.Begin(true)`）は開始時のsnapshotを固定して読み取るだけのtransactionである。

- `TxnState.ReadOnly`が真の間、`Engine.executeStatementWithLimits`は
  `SELECT` / `EXPLAIN` / `EXPLAIN ANALYZE`以外を`SyntaxError`にする
  （メッセージは「読み取り専用の transaction では書き込みできません…」）。
- `TransactionManager.beginReadOnly`は`NextTxnId`だけを進め、`Active`に入れない
  （commitの競合検査・採番・`LastCommitted`の対象外）。
- snapshot登録の種別は`ReadOnlyTransaction`。
  GC境界には寄与するが、`TransactionExists`（DDLの可否）では数えない。
- COMMIT / ROLLBACKはsnapshot登録を外すだけで、共有managerと`writeGate`に触れない。
  他の接続の書き込み中でも完了する。
- 回帰: `SqlReference: BEGIN READ ONLY は DML と DDL を拒否し、COMMIT で終われる` /
  `SessionPool: 読み取り専用 transaction は repeatable read を保ち、DDL を止めない` /
  `SessionPool: 読み取り専用 transaction の COMMIT は他の接続の書き込みを待たない` /
  `DatabaseHost: 読み取り専用 transaction は Active にも DDL 判定にも入らない`。

### INV-74: メタデータ参照は読み取り専用でカタログだけを見る

`SHOW TABLES` / `SHOW INDEXES` / `DESCRIBE` / `SHOW CREATE TABLE`はカタログの不変値だけを読み、
ストア・WAL・transactionを変更しない。

- `EngineMeta`が`Catalog`を受け取って`StatementResult`を組み立てる。
  `StatementResult.OfRows`が`Unloaded`の混入を検査する。
- `Engine.isReadOnlyStatement`と`Session.isReadOnlyBatch`がこれらを読み取りとして扱う。
  `BEGIN READ ONLY`の中でも実行でき、書き込みtransactionを開かない。
- 存在しないテーブルは`DESCRIBE` / `SHOW INDEXES` / `SHOW CREATE TABLE`で`NotFound`。
- `SHOW CREATE TABLE`は列制約とテーブル制約を再実行できるDDLに戻す。
  型引数とユーザ索引は含まない。
- 回帰: `SqlReference: SHOW / DESCRIBE がスキーマを返す` /
  `SqlReference: SHOW CREATE TABLE の DDL で同じテーブルを作り直せる` /
  `Parser: SHOW / DESCRIBE を受理する`。

### INV-75: 競合履歴は有界にし、古いsnapshotの書き込みを拒否する

`LastCommitted`は最古のactive snapshotより前の履歴をcommitごとに捨てるが、
長い書き込みtransactionが居ると履歴はその間のcommit数に比例して伸びる。

- `MaxLastCommittedKeys`（既定65,536）を超えたcommitは、そのcommitのキーだけを残し、
  `ConflictFloor`を`commitSeq`へ進める。
- `ConflictFloor`より古いsnapshotのtransactionが書き込みをcommitしようとすると`ConflictError`になる
  （破棄した履歴と競合し得るため。偽陽性は安全側）。
  読み取り専用transactionとfloor以降に始まったtransactionは影響を受けない。
- `ActiveSnapshotCounts`（SeqNo -> 件数）は`Active`と同時に更新し、
  `activeSnapshot`は最小キーを`O(log n)`で求める。
- `TransactionsTests.validate`が「floor <= LastCommitSeqNo」「floor以降だけの履歴」
  「ActiveSnapshotCountsとActiveの一致」を検査する。
- 回帰: `TransactionManager.commit: 履歴の上限を超えると古い snapshot の書き込みを拒否する` /
  `TransactionManager.abortId: snapshot の多重集合からも外れる` /
  `TransactionManager.commit: 最後の active を commit すると境界が進む`。

### INV-76: 論理名と物理keyspaceを分け、RENAMEは行を移さない

`ALTER TABLE ... RENAME TO` / `ALTER INDEX ... RENAME TO`はカタログの論理名だけを変える。
行と索引エントリは物理keyspaceに残すため、O(1)で終わり、大量行でも上限に当たらない。

- `TableDefinition.StorageName` / `IndexDefinition.StorageName`が物理名の上書きを持つ。
  Noneは`t:<Name>` / `i:<IndexName>`の派生。カタログの末尾tag 1で保存する。
- `TableSchema.Storage` / `IndexSchema.Storage`が物理名を運び、
  `Dml.tableSpace` / `Dml.indexSpace`はこれだけを使う。
- `CREATE TABLE` / `CREATE INDEX`は使われていない物理名を割り当てる
  （`EngineDdl.uniqueStorage`。派生名が使われていれば`#2`以降）。
  RENAMEで旧名を空けたあと、同じ論理名を作り直しても行が混ざらない。
- テーブル改名は暗黙UNIQUE索引を新しいテーブル名の連番へ改名し、
  子テーブルの外部キー`ParentTable`と統計の`Table`を追随させる。
  自己参照外部キーも同様。
- カタログのキーは名前の完全一致なので、大文字小文字だけの改名も書き込み対象にする
  （`Catalog.changedTable` / `changedIndex` / `changedStats`）。
- 回帰: `SqlReference: ALTER TABLE RENAME TOは行と索引を保持し旧名を作り直せる` /
  `SqlReference: ALTER INDEX RENAME TOは索引エントリを保持する` /
  `SqlReference: RENAME TABLEは統計と外部キーの参照を追随する` /
  `SqlReference: 自己参照外部キーを持つテーブルをRENAMEできる` /
  `Catalog.save / load: StorageNameを往復する` /
  `Parser: ALTER TABLE / ALTER INDEXのRENAME TOを受理する`。

## 既知の未対応

### 番号の統一

`FileMetaData.FileNumber`と`Version.NextFileNumber`は同じ意味なので、どちらも素の`int64`のままにする。
units of measureは意味が違う番号にだけ付ける。

### recordリテラル

`Entry`と`SstEntry`はrecordリテラルから直接構築できる。ソース検査は追加しない。

- `Entry.put` / `delete`、`SstEntry.make`は構築時の不変条件を持たない。
- 所有権はINV-19で担保する。
- keyspaceの付加と剥離は`Keyspace`の管理範囲に残す。

検査を強制しても守れる不変条件が増えず、凝集性を損なう。

### 複製の重複

commit経路では`Transaction.put`から`Memtable.insert`へ行を渡すまでに最大2回複製する。
線形型を導入して複製済みの所有権を移せるまでは、コストを許容して正しさを優先する。
