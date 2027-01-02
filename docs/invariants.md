# 不変条件レジストリ

RykDbの型だけでは表現できない不変条件と、その検証可能な担保を管理する。
設計と実装の説明は[`architecture.md`](architecture.md)を参照する。
ここには守るべき条件と検証可能な担保だけを書く。

## 記述ルール

1. 条件は内部処理の手順に依存させず、実装を変えても守られる性質として書く。
   関数名・ロック名・アルゴリズム・データ形式・実装上の注意点は条件本文に書かず、
   [`architecture.md`](architecture.md)へ置く。
2. 各項は「1つの不変条件」と「その検証可能な担保」の2段落だけで構成する。
   独立に破れうる条件を複数含めない。複数ある場合は分けるか、不要な方を削除する。
3. 担保は型・コンストラクタ・構築制限・`validate`・プロパティテスト・回帰テスト・
   実行時検証のいずれかとして、関数名・テスト名・ファイル名で検証可能にする。
   テスト名は実在するものを書く。
4. 条件本文に回帰テストや担保の説明を混ぜず、`担保:`行にまとめる。
5. 不要になった条件・重複・設計メモは残さない。残すために条件を薄めない。
   設計は[`architecture.md`](architecture.md)、SQL仕様は[`sql-reference.md`](sql-reference.md)、
   踏んだ障害は[`gotchas.md`](gotchas.md)、開発手順は[`development.md`](development.md)へ置く。
6. 削除した項番は再利用・変更せず、新規の項には未使用の番号を使う。
7. 不変条件を追加・変更したら、対応する回帰テストを更新する。

本番経路で検出できる違反は`Result`と`DbError`で返す。
テスト専用の検査には`internal`な`validate`を使う。

## 担保の種類

| 種類           | 意味                                                             | 例                                                       |
| -------------- | ---------------------------------------------------------------- | -------------------------------------------------------- |
| 型             | discriminated union、record、newtype、units of measureで表現する | `SqlValue`、`DataType`、`TruthValue`                     |
| コンストラクタ | ケースやレコードを隠し、許可された関数だけで構築する             | `Op.fsi`、`Writer.fsi`                                   |
| `validate`     | テストから呼ぶ検証関数                                           | `TestHelpers.validateVersion`、`TransactionManagerTests` |
| プロパティ     | ランダム入力で性質を検査する                                     | 順序、ランダム操作列                                     |
| 構築制限       | `.fsi`でレコードやunion caseを隠す                               | `Op`、`SstScan`、`Cursor`、`Memtable`                    |
| 実行時検証     | 本番経路で不正な状態を検出する                                   | チェックサム、キー順、範囲                               |

## データ構造と所有権

### INV-01: スキャンと演算子はone-shot

`Op`と`SstScan`は高々1回しか消費できず、成功・失敗・早期終了のどの経路でも保持する資源を1回だけ解放する。

担保: `Op.fsi` / `SstScan.fsi`のcase隠蔽、`Op.emit` / `Op.compute` / `Op.ofArray`、`SstScan.ofObjState` / `SstScan.ofFilter`、`SstScan.withScan`。各経路で1回だけ消費されハンドルが残らないことを検査する回帰テスト。

### INV-02: 出力行は内部データと独立

公開APIが返す行・配列・Blobは内部データと独立し、呼び出し側の変更がDBの内容と順序に影響しない。

担保: `Row.copyRow`、`Engine.runSelect`、`RowReader.TryRead`。返した行を書き換えてもDBの内容が変わらないことを検査する回帰テスト。

### INV-03: エントリ順序は単一の定義を使う

エントリの論理順序は「キー昇順、同一キーではSeqNo降順」と定め、順序に依存する比較・走査・マージ・GCはすべて同じ順序に従う。

担保: `KeyOrder.compare`、`Entry.compareKeys`、`SstEntry.compare`。反対称性・推移性・memtableとSSTableの並び一致のプロパティテストと、`SqlReference: txn内の索引スキャンはキー順にマージされLIMITでも正しい行を返す`。

### INV-04: 異なる意味の番号は型で区別する

値域が同じでも意味の違う番号（`ManifestNumber`と`FileNumber`、`TxnId`と`SeqNo`）は混用できず、直列化の境界でだけ素の値へ変換できる。

担保: `Types.fs`のunits of measure（`manifestNo` / `txnId`）と`TxnId`、`Manifest.logAndApplyWithSync`の`int64<manifestNo>`要求、直列化境界の変換。

### INV-05: 書き込みのSeqNoは単調に進む

新しい書き込みに割り当てるSeqNoは、既に確定または採番されたどのSeqNoよりも大きい。

担保: `TransactionManagerTests.fs`のprivate `validate`、`RowStoreWrite.lastSeqNo`。初期状態・SeqNoの逆転・begin/put/commit/abortの反復を検査する回帰テスト。

### INV-06: Versionのレベルとキー範囲は整合する

L1以上のファイルのキー範囲は互いに重ならず、各レベルのファイルは`Smallest`昇順に並ぶ（L0は重複を許す）。

担保: `TestHelpers.validateVersion`、`Compaction.boundsOf`。レベル間の範囲重複・レベルと格納位置の不一致・L0の追加と削除を検査する回帰テスト。

### INV-07: compaction GCは可視行を保存する

任意のsnapshotについて、compactionの前後で可視行の集合は変わらない。

担保: `CompactionGC.gcGroup`。ランダムな版・snapshot・tombstoneで、`activeSnapshot`以降の全snapshotの可視行が変わらないことを検査するプロパティテスト。

### INV-08: MANIFESTは追記専用である

MANIFESTは既存の内容を変更せず、新しい状態を追記だけする。

担保: `VersionEdit.encode` / `decode`、`Manifest.logAndApplyWithSync`、`CompactionInstall.apply`、`VersionCoordinator.install`。追記と再オープン・ローテーション失敗時に追記前のMANIFESTが有効なまま残ることを検査する回帰テスト。

### INV-09: WALはcommit済みprefixを再生する

任意のバイト位置でWALを切っても、再生されるのはcommit済みtransactionのprefixだけである。

担保: `Wal.foldCommitted`、`Recovery.recover`、`Wal.append: 書きかけの末尾を切り捨ててから追記する`。任意の切断位置の回帰テスト。

### INV-10: keyspace接頭辞は分離される

keyspace接頭辞の付加と剥離は往復し、異なるkeyspaceの物理キーは互いに混在しない。

担保: `Keyspace.prefixedKey` / `Keyspace.prefix`、`RowStore.scanWithinPrefix`。空キー・NUL・0xFF・2バイトになる長い接頭辞・6種のkeyspaceの全ペアを検査する回帰テスト。

### INV-11: ヘッダ、式、行幅は一致する

`SELECT *`と`t.*`を展開した列数・式の列数・表示ヘッダ・参照ヘッダは常に一致する。

担保: `SelectProjection.create`、`Plan.runSelect`。ヘッダと式の列数、項目が空の場合に入力スキーマを使うことを検査する回帰テスト。

### INV-12: Cursorの位置範囲は常に有効である

`Cursor`は常に`0 <= Pos <= End <= Data.Length`を満たし、範囲外のスライスは構築できない。

担保: `Cursor.fsi`のレコード隠蔽、`Cursor.create` / `Cursor.createSlice` / `Cursor.advance`。負のoffset/length・境界超過・オーバーフロー相当の入力を検査する回帰テスト。

### INV-13: BloomFilterのビット数は8の倍数である

Bloom filterは`BitCount % 8 = 0`かつ`Bits.Length = BitCount / 8`を満たし、これを満たさない直列化データは`CorruptionError`として拒否される。

担保: `bitsFor`、`deserialize`。件数の負値・複数の誤検出率・往復変換・false negative・不正な直列化データを検査する回帰テスト。

### INV-14: memtableのApproxBytesは正確である

`Memtable.ApproxBytes`は保持中の全エントリの`Entry.managedBytes`の合計と一致する。

担保: `Memtable.fsi`のレコード隠蔽、`Memtable.Empty` / `insert` / `apply`、`Entry.takeOwnership`。重複キー・tombstone・BLOB・可変長TEXT・挿入順の反転・挿入後の配列変更を検査するプロパティテスト。

### INV-15: RowReaderの状態は一意である

`RowReader`の状態は`Reading` / `Exhausted` / `Closed`のいずれか1つで、解放は1回だけ行われる。

担保: `RowReaderState`、`releaseTo`。終端・Dispose・Dispose後の`TryRead`を検査する回帰テスト。

## 並行実行とライフサイクル

### INV-16: 接続ローカルの状態は他接続から見えない

接続ローカルのtransactionと読み取り数は、その接続の操作からだけ観測・変更できる。

担保: `SessionRuntime.StateGate` / `SessionRuntime.WriteGate`、`HostRuntime.StateGate` / `HostRuntime.WriteGate`。同一Sessionの並行使用・並行snapshot・読み取り中の書き込みを検査する回帰テスト。

### INV-17: leaseの所有権

process lockとtransactionのleaseは所有者が一意に決まり、最後のleaseが解放されると登録が外れる。

担保: `ProcessLockLease` / `ProcessLock.release` / `ForceRelease`、`TxnState.Lease`の`RegistrationLease`、`DatabaseHost`。未commit transactionのGC・Dispose・別プロセスからのopen・Close後の再openを検査する回帰テスト。

### INV-24: 公開Versionのファイルは参照中に削除されない

installされたVersionが参照するファイルは存在し、そのVersionを参照している間は削除されない。参照がなくなったファイルは削除される。

担保: `VersionCoordinator`のpin / release、`SstScan.withResource`、`RowStoreScan.getAtMasked`。並行読み取り・書き込み・snapshot pin・pin中のファイル存在を検査するプロパティテスト。

### INV-25: 待機中のcommitは最後のfsyncで覆われる

fsyncを待っているすべてのcommitのWAL位置は、最後のfsyncで永続化される対象に含まれる。

担保: `CommitDurability.Register` / `Await`、`HostRuntime.serialized`。同時の3commitが2回のfsyncにまとまり、最後のfsyncが3番目のWAL位置まで届くことを検査する回帰テスト。

### INV-26: 接続ローカルのtransactionは確定状態と分離される

未commitのtransaction状態は接続ローカルに閉じ、共有の確定状態を変更せず他接続から見えない。

担保: `Committed`、`HostLifecycle`、`ExecState`、`Txn.CatalogAtBegin`。SessionPool・DatabaseHost・Sessionのtransaction・再オープン・DDL排他を検査する回帰テスト。

## 式、射影、検索

### INV-18: 式ノードのchildrenとarity

式の子を列挙して組み直すと元の式が復元され、子の個数が合わなければ`InternalError`を返す。

担保: `Expr.children` / `Expr.plugChildren`、`Expr.mapChildrenState`、`AstTests.allNodeKinds`。復元順・渡した順序どおりの組み立て・arity不一致の`InternalError`を検査する回帰テスト。

### INV-28: 索引エントリの値は空である

索引エントリの値は空で、論理キーから索引列と主キー列がこの順に復元できる。

担保: `RowDml.applyIndexChange` / `DdlIndex.backfillIndex`、`RowKey.indexKey`、`RowStoreScan.scanKeys`。索引値が空であること・キー復号を検査する回帰テスト。

### INV-31: INLは右部分木の制約を落とさない

索引引きで右部分木を実行しない経路でも、右走査が吸収した制約と同じ意味が結果に残る。

担保: `ScanMethodImplication.impliedByScan`、`JoinStrategyInl.absorbedPredicates` / `JoinStrategy.chooseJoinAlgorithmWith`、`PlanExecJoinIndexed.execIndexJoin`。右のpk lookup / index lookupが残存述語を保存することを検査する回帰テスト。

### INV-32: 射影の`*`は論理スキーマ順である

`SELECT *`と`t.*`の列順はFROM順で、JOINの物理レイアウトや結合順の並べ替えに依存しない。

担保: `SelectProjection.create`、`OpsProject.project`、`ProjectFrame`。JOINの並べ替え・派生テーブル・`INSERT ... SELECT *`でFROM順の列を返すことを検査する回帰テスト。

### INV-33: ハッシュ結合の実行戦略は結果を変えない

ハッシュ結合のbuild側の選択は結果を変えず、LEFTは左行を失わない。

担保: `OpsJoinHash`、`ScanScope`。左buildと右buildの結果一致・左退避時のフォールバックを検査する回帰テスト。

### INV-34: 走査とポイント検索のtombstone

範囲走査は可視・最新・非tombstoneのエントリだけを返し、ポイント検索は削除を`Value = None`で示す。

担保: `StorageEngineRead.scanAtValues` / `scanAtMasked` / `getAtMasked`、`RowStoreScan.getAtMasked`、`StorageEngine: 走査はtombstoneを返さず、ポイント検索は削除をValue = Noneで返す`。

### INV-35: 統計キーはテーブル定義の寿命に従う

統計は対応するテーブル定義が存在する間だけ有効で、消えたテーブル・列を参照しない。

担保: `Catalog`の統計キー（`stats:<table>`）とカタログ差分、`StatsCollector.collect` / `apply`、`SqlReference: ANALYZEの統計は再オープン後も残り、ALTER TABLEで消える`、`Catalog.save / load: 統計を往復し、removeTableで消える`。

### INV-36: 真偽の解釈は文脈で一致する

`WHERE` / `HAVING` / `ON`、`NOT`、`AND` / `OR`、`CASE WHEN`、`IS [NOT] TRUE/FALSE/UNKNOWN`は同じ真偽規則を使う。`BOOLEAN`はそのまま、`INTEGER`は0をFALSE・非0をTRUE、それ以外の型はUNKNOWNとし、`NOT`はUNKNOWNをNULLへ戻し、`WHERE`はUNKNOWNを偽として扱う。

担保: `EvalValue.truthOfValue`、`Eval.matchesWithV`、`Eval.eval: 真偽の解釈はWHERE / NOT / CASE / IS UNKNOWNで一致する`、`SqlReference: WHEREの真偽とNOT / CASE WHEN / IS UNKNOWNが一致する`。

### INV-37: マージ結合のキーはONの位置に対応する

マージ結合の等値キーのペアはONの連言の位置で決まり、列名の一致から推測しない。対応が崩れる場合はマージ結合を選ばない。

担保: `JoinStrategyMerge.mergeKeyOrderFor` / `JoinStrategy.chooseJoinAlgorithmWith`、`JoinStrategy.chooseJoinAlgorithm: クロス名の等値でも列の対応を保つ`、`SqlReference: クロス名の等値結合は行を取りこぼさない`。

### INV-38: 退避した値集合のBloomは偽陰性を出さない

`ValueSet`のOnDisk Bloomは、SQLの等値で一致する行を取りこぼさない。

担保: `ValueKey`、`addBloom` / `Contains`、`ValueSet: 退避しても型・スケール違いの等値を取りこぼさない`、`ValueSet: 退避してもDATEと同日00:00 UTCのTIMESTAMPを等値に扱う`。

### INV-39: 等値キーの符号化はSQLの等値と一致する

`DISTINCT`・`GROUP BY`・ハッシュ結合はSQLの等値で行をまとめ、退避後も同じ等値で重複排除する。

担保: `KeyBuilder.ofValues`、`OpsDistinct.distinct` / `OpsAggregate.aggregate`、`JoinKeyCodec.encodeNormalizedKey`、`SqlReference: DISTINCTはDECIMALのスケール違いを同じ値とみなす`、`集約: 退避してもDECIMALのスケール違いを同じグループにする`、`SqlReference: DISTINCT集約は退避しても型の違う同じ値を1つに数える`。

### INV-40: 有限のREALから非有限値を作らない

有限の入力から`NaN` / `±Infinity`を作らず、そうなる演算は`ConstraintViolation`にする。

担保: `EvalValue.binaryValueOf`、`SUM` / `AVG`の`SumReal`、`SqlReference: REALの演算が無限大になる場合はエラー`。

### INV-41: 集約の作業メモリは全体で計上する

`COUNT(DISTINCT) ... GROUP BY`の作業メモリ上限はグループごとではなく全体で計上される。

担保: `seenBytes` / `bucketBytes` / `used`、`SpillGroup.foldEntries`、`Acc.SeenCount`、`集約: DISTINCTの値が上限を超えても全集約関数が同じ結果`、`集約: 最後のスピル以降に溜まったDISTINCT値も結果に含める`。

### INV-42: 比較の型は計画時に判定する

比較が型エラーになる組み合わせは、対象が0行でも計画時に`TypeError`になる。

担保: `SqlValueCompare.typesComparable`、`EvalPrepare.checkComparableTypes`、`compareValuesV`、`Binder.qualify`、`DmlUpdate.updateWith` / `DmlDelete.deleteWith`、`SqlReference: 比較できない型は行が0件でも計画時にTypeError`。

### INV-43: 修飾失敗でON述語を落とさない

修飾に失敗したON述語は捨てられず直積へ化けず、実行時と同じエラーを返す。

担保: `Binder.qualify`、`buildJoin`、`Logical.Filter`、`JoinBuildOrder.canReorderOns`、`SqlReference: 型の違う列の等値結合はTypeError`、`PlanBuilder.buildLogicalWith: WHEREの結合述語はINNERのONへ昇格する`。

## 永続化とリソース管理

### INV-19: 保持側は所有権を複製する

memtableやtransactionなど保持する側は、渡されたキーと行の複製を所有し、呼び出し側の変更で内容と順序が変わらない。

担保: `Entry.takeOwnership`、`Memtable.insert`、`Transaction.setSlot`、`Session.Execute` / `TryOpenReader`（位置・名前付きパラメータ）、`Row.copyRow`。キー配列・行配列・BLOBを挿入後に変更しても結果が変わらないことを検査する回帰テスト。

### INV-20: Writerのチャンク順

`Writer.Chunks`は先頭が最後に書いたチャンクになる逆順を保つ。

担保: `Writer.fsi`の型隠蔽、`Writer.Empty`、各write関数。64チャンクを混在させ期待バイト列と完全一致することを検査する回帰テスト。

### INV-29: spillファイルのライフサイクル

`SpillSpool`が作るrunファイルは、読み終わり・早期終了・エラーのどの経路でも開いたまま残らず、使い終わったら削除される。

担保: `SpillRun.openSink` / `closeSink`、`SpillPartition.foldRunKeep`、`SpillSpool.reopen` / `reopenKeep`、`ScanScope`、`SpillRun.sweepStale`。上限超過・早期終了・残留を検査する回帰テスト。

## トランザクションと整合性

### INV-21: UNIQUE衝突はcommit時に検出される

主キーが違うだけでは同じUNIQUE値が衝突せず、同じUNIQUE値の競合はcommit時に検出される。

担保: `Transaction.reserveUnique` / `releaseUnique` / `writeKeys`、`TransactionManager.commit`、`DmlWriteGuards.UniqueGuard`。Session間のINSERT/UPDATE・rollbackを検査する回帰テスト。

### INV-23: 結果行はLoadedRow

公開APIへ返す行は`LoadedRow`だけで、`SqlValue.Unloaded`を外へ出さない。

担保: `LoadedRow`、`LoadedRow.create`、`StatementResult.Create` / `StatementResult.OfRows`、`RowReader.TryRead`。Unloaded行の拒否・StatementResultへの混入防止を検査する回帰テスト。

### INV-30: 外部キーの子行は親行を参照する

子のINSERT/UPDATEは参照する親行が存在しなければ`ConstraintViolation`になり、外部キー列のNULLは参照を要求しない。

担保: `ForeignKeyDef.resolveCreatedTable` / `checkChildRow`、`prepareChildChecks`。参照先省略・NameError・主キー以外・型不一致・複合主キー・カタログ再オープンを検査する回帰テスト。

### INV-44: 放棄されたtransactionの回収

接続がCloseされずにGCされても、二度とcommitできないtransactionを`TransactionManager.Active`に残さない。

担保: `RegistrationLease`のfinalizer、`DatabaseHost`への通知、`TransactionManager.abortId`、`DatabaseHost: 放棄されたtransactionは次の書き込みでmanagerから回収される`、`DatabaseHost: commitせずに捨てたtransactionもGCされれば登録が外れる`。

### INV-45: commitできないCOMMITは接続をtransaction外へ戻す

write-write競合または書き込みバッファの上限超過でCOMMITに失敗したtransactionは、接続をtransaction外へ戻す。

担保: `HostCommit.commit`、`CommitOutcome.RolledBack`、`SessionPool: 競合したCOMMITはtransactionを自動的にrollbackする`、`SessionPool: SQLのCOMMIT競合でもtransactionが閉じる`、`DatabaseHost: 上限を超えたtransactionのCOMMITも自動でrollbackする`。

### INV-46: fsync失敗で適用済みのCOMMITの結果を捨てない

COMMITが適用済みならfsyncが失敗しても結果を捨てず、適用済みであることを永続化エラーと区別して伝える。

担保: `HostRuntime.serialized`、`CommitOutcome.CommittedUnsynced`、`DatabaseHost: fsync失敗のCOMMITは適用済みをCommittedUnsyncedで返す`、`DatabaseHost: fsync失敗のCOMMITはtransactionを閉じてからエラーを返す`。

### INV-47: 集約後の式はGROUP BY値と集約値だけを参照できる

集約後の式はGROUP BY値と集約値だけを参照でき、残った列参照は行を評価する前に`NameError`になる。

担保: `AggExpr`のスロット参照、`exprKey`、`sortBy: 集約後の行を集約呼び出し・GROUP BY式で並べ替えられる`、`SqlReference: ORDER BYは集約式・集約の別名・序数・GROUP BY式で並べ替えられる`。

### INV-48: DMLの候補走査はWHEREの結果を変えない

`UPDATE` / `DELETE`の候補走査は結果を広げる方向にだけ使い、候補走査の選択はWHEREの再評価による結果とエラーを変えない。

担保: `Engine.narrowDmlCandidates`、`checkPrepared` / `checkComparableTypes`、`SqlReference: DMLの相関サブクエリはdecorrelationの有無で結果が変わらない`、`SqlReference: DMLは候補を集めてから適用するので文内の更新は見えない`、`SqlReference: UPDATE / DELETEは索引・主キーの走査で候補を絞ってもWHEREで再評価する`。

### INV-50: 結合順の見積りと実行選択は同じ条件を使う

結合順の見積りと実行時のアルゴリズム選択は、同じ結合キー・走査順・索引の条件を使う。

担保: `CostModel.isJoinKeyEquality`、`JoinStrategy.chooseJoinAlgorithmWith` / `joinLookupFor` / `mergeKeyOrderFor`、`JoinOrderItem.Lookupable`、`PlanState.ScanInput`、`CostModel.spilledBuildRows`、`JoinOrder.selinger: 等値キーの無い辺は入れ子ループのコストで見積もる`、`SqlReference: 型の違う列の等値結合はTypeError`。

### INV-51: 実測行数はEXPLAIN ANALYZEだけが示す

実測行数は`EXPLAIN ANALYZE`の結果にだけ現れ、通常の結果を変えない。

担保: `ExecContext.RowCounts`、`PlanExec.execWithCounts` / `PlanExecMetrics.countOutput`、`SqlReference: EXPLAIN ANALYZEは走査と結合の実測行数を返す`。

### INV-52: 統計の鮮度はCOMMITしたDMLだけで進む

統計の鮮度はCOMMITしたDMLだけで進み、ROLLBACKでは戻らない。

担保: `TxnState.StatsDeltas`、`CatalogStore.putStatsInTxn`、`Transaction.putAdvisory`、`StatsCollector.collect` / `apply`、`SessionOptions.AutoAnalyzeMinChanges`、`SqlReference: EXPLAINはANALYZE以降の更新行数を示す`。

### INV-53: クラッシュ復旧はCOMMIT済みprefixを保持する

クラッシュ復旧はCOMMIT済みのprefixを失わない。保証レベルは[`crash-consistency.md`](crash-consistency.md)に従う。

担保: `CURRENT.A` / `CURRENT.B`、`ManifestOpen.openVerifiedWithSync`、`ManifestGC.collectGarbageWithSync`、WAL v2のヘッダーCRC、`CrashConsistency: CURRENTの片方を壊しても再オープンできる`、`CrashConsistency: CURRENTの両スロットが失われてもMANIFESTから復旧する`、`CrashConsistency: compactionの出力名が失われても前のVersionと入力から復旧する`、`CrashConsistency: WAL v2のフレームヘッダー破損はCorruptionError`。

### INV-54: 索引の等値検索はNUL継続値を一致とみなさない

索引の等値検索は、等値でないNUL継続値のキーを一致として返さない。

担保: `KeyBuilder.equalityPrefixUpper` / `inEqualityPrefix`、`RowIndex.scanByIndexPrefixWithSlots`、`KeyBuilder.inEqualityPrefix: NUL継続値を等値から除外する`、`SqlReference: BLOB索引の等値検索はNUL継続値を返さない`、`SqlReference: BLOBのUNIQUEはNUL継続値を重複と見なさない`、`SqlReference: 外部キーの子行検索はNUL継続値を一致と見なさない`。

### INV-55: 相関サブクエリの外側参照はFROM順の列を指す

相関サブクエリの外側参照はクエリ入力（FROM順）の列を指し、結合順を並べ替えても別の列を取り違えない。

担保: `PlanExecJoinCorrelated.rowRemap` / `adaptCorrelated`、`PlanScope.substituteOuterGo`、`SqlReference: 相関サブクエリは結合順を並べ替えても外側行を取り違えない`、`SqlReference: 相関サブクエリの未対応形`。

### INV-57: 集約呼び出しは集約を置ける位置でのみ評価する

`WHERE` / `JOIN ... ON` / `GROUP BY` / `UPDATE ... SET`の集約呼び出しは、0行でも計画時に拒否する。

担保: `EvalPrepare.prepare`の`FirstError` / `checkPrepared`、`SqlReference: WHEREの集約は0行でも計画時にエラー`。

### INV-58: 既定式は保存後に再パースできる

列の`DEFAULT`式はカタログへ保存して再オープン時に同じ式へ復元でき、再パースできない値は`DEFAULT`に指定できない。

担保: `Expr.toPersistentString` / `Parser.parseExpression`、`DdlDefault.validateDefaultPersistable`、`Catalog.save / load: DEFAULT式は保存・再読込しても復元される`、`SqlReference: DEFAULTに非有限のREALは指定できない`、`SqlReference: DEFAULTにサブクエリは指定できない`。

### INV-69: 既定値がNULLのNOT NULL列は作れない

`NOT NULL`列の`DEFAULT`が`NULL`になるテーブルは作れず、`CREATE TABLE`と`ALTER TABLE ... ADD COLUMN`で拒否される。

担保: `DdlDefault.validateColumnDefault`、`SqlReference: ALTER TABLE ADD COLUMNのNOT NULL既定値はNULLを拒否する`、`SqlReference: NOT NULL列のDEFAULT NULLはCREATE TABLEでも拒否する`。

### INV-59: 派生テーブルは参照名で引き当てる

派生テーブルの別名は参照名であり、実表名とは独立に解決される。

担保: `Plan.registerSources` / `JoinBuild.bindSource`、`SqlReference: 派生テーブルの別名は実表名と衝突しない`。

### INV-60: SELECTのみのバッチは開始時のsnapshotで読む

読み取り専用バッチは開始時のcommitted状態を固定して実行し、文と文の間のcommitやcompactionでそのsnapshotを失わない。

担保: `DatabaseHost.AcquireReadSnapshotWith`の`Statement`種別、`SessionExecRead.exitRead`、`DatabaseHost: AcquireReadSnapshotWithはバッチのsnapshotをGC境界に固定する`。

### INV-64: 細工されたSSTableは構造不整合をCorruptionErrorにする

構造が不整合なSSTableは、チェックサムが正しくても`CorruptionError`として拒否される。

担保: `decodeBlockEntry` / `scanLookupBlock` / `parseRawBlock` / `SstReader.openPartial`、`SstRange.rangeScanPartial: ブロック内のキーが昇順でなければCorruptionError`、`SstReader.openPartial: FooterのMaxSeqNoが負ならCorruptionError`、`SstReader.openPartial: エントリ数と索引の有無が食い違えばCorruptionError`。

### INV-65: 相関サブクエリの外側参照は集合演算の枝ごとに判定する

集合演算の枝を持つ相関サブクエリの外側参照は、枝ごとの入力スキーマで判定され、別の枝に同名の表があっても内側と誤判定しない。

担保: `PlanCorrelated.branchSchemasOf` / `PlanCorrelated.branchLeaves`、`PlanScope.substituteStatement`、`SqlReference: UNION ALLの枝を持つ相関サブクエリは枝ごとに外側参照を判定する`。

### INV-66: DROPの後始末対象は完了するまで失われない

DROPの後始末対象は、後始末が完了するまで失われない。

担保: `DropCleanup.remove`、`ManifestGC.collectGarbageWithSync` / `Recovery.recover`、`Session: カタログ保存に失敗したDROPは後始末ジャーナルを残す`、`DropCleanup: removeは完了したspaceだけを外す`、`DropCleanupRecovery: 後始末に失敗してもジャーナルを残して続行する`。

### INV-67: EXISTSの等値相関はNULLを保つ

`EXISTS`の等値相関を集合照合へ最適化しても、`EXISTS` / `NOT EXISTS`のNULLを含む3値の結果が変わらない。

担保: `PlanCorrelated.tryExtractExistsCorrelation`、`PlanCorrelated.CorrelatedResultCache`、`ValueSet`、`SqlReference: EXISTSの等値相関はNULLとNOT EXISTSを保つ`、`SessionOptions: Decorrelate = falseでもEXISTS・スカラー集約・INが正しい結果を返す`。

### INV-68: 読み取りが見るVersionは捕捉したsnapshotと整合する

読み取りが見るVersionは捕捉したsnapshotと整合し、捕捉後に公開されたcommitやcompactionで必要な版を失わない。

担保: `HostSnapshot.enterRead` / `snapshotNeedsRetry` / `acquireForTxn`、`AcquireReadSnapshotWith`、`DatabaseHost: 読み取りsnapshotはVersion pinより前にGC境界へ登録される`、`DatabaseHost: 読み取りsnapshotはcapture後のcommitを検出して取り直す`、`DatabaseHost: 読み取りsnapshotはGC境界が下がっても捕捉後のcommitを取り直す`。

### INV-70: ANALYZEは書き込みとDDLを止めない

ANALYZEの全表走査中も、他の接続の書き込みとDDLを止めない。

担保: `HostDdl.analyze`、`StatsCollector.collect` / `apply`、`Session: ANALYZEの走査中でも他接続は書き込める`。

### INV-71: 採番の高水位は書き込み済みSeqNoを巻き戻さない

採番の高水位は書き込み済みのSeqNoを巻き戻さない。

担保: `RootRuntime.SeqNoHighWater`、`RowStoreWrite.lastSeqNo`、`TransactionManager.synchronize` / `commitToStoreWith`、`RowStoreWrite.lastSeqNo: 書込み済みのSeqNoを巻き戻さない`、`Session: 失敗したUNIQUE backfillの後でも索引は古いエントリを復活させない`。

### INV-72: 相関サブクエリの書き換えは結果を変えない

相関サブクエリのdecorrelationは、有効にしても無効にしてもクエリの結果とエラーを変えず、意味を保存できない形は書き換えない。

担保: `Decorrelate.rewrite` / `DecorrelateScalar.scalarSourceOf` / `DecorrelateSemi.semiInSourceOf` / `DecorrelateSemi.antiInSourceOf` / `DecorrelateMark.markSourceOf`、`Logical.SemiJoin` / `AntiJoin` / `MarkJoin`、`SqlValueCompare.keyNormalize`、`SqlReference: decorrelationの有無で相関サブクエリの結果が一致する`、`SessionOptions: Decorrelate = falseでもEXISTS・スカラー集約・INが正しい結果を返す`、`SqlReference: 退避した右を持つセミ・アンチ結合も同じ結果を返す`。

### INV-73: 読み取り専用transactionは書き込みを拒否する

`BEGIN READ ONLY`のtransactionでは、同じ接続の`SELECT` / `EXPLAIN` / `EXPLAIN ANALYZE`以外を`SyntaxError`で拒否する。

担保: `TxnState.ReadOnly`、`Engine.executeStatementWithLimits`、`TransactionManager.beginReadOnly`、`SqlReference: BEGIN READ ONLYはDMLとDDLを拒否し、COMMITで終われる`。

### INV-74: メタデータ参照は読み取り専用でカタログだけを見る

`SHOW TABLES` / `SHOW INDEXES` / `DESCRIBE` / `SHOW CREATE TABLE`はカタログの不変値だけを読み、ストア・WAL・transactionを変更しない。

担保: `EngineMeta`、`Engine.isReadOnlyStatement` / `SessionHelpers.isReadOnlyBatch`、`StatementResult.OfRows`、`SqlReference: SHOW / DESCRIBEがスキーマを返す`、`SqlReference: SHOW CREATE TABLEのDDLで同じテーブルを作り直せる`、`Parser: SHOW / DESCRIBEを受理する`。

### INV-75: 競合履歴は有界で古いsnapshotの書き込みを拒否する

競合履歴が上限を超えると、その時点で古くなったsnapshotの書き込みは`ConflictError`になる。

担保: `TransactionManagerTests.validate`、`TransactionManager.commit`、`TransactionManager.commit: 履歴の上限を超えると古いsnapshotの書き込みを拒否する`、`TransactionManager.abort: 最後のactiveをabortすると境界が進む`。

### INV-76: 論理名と物理keyspaceを分け、RENAMEは行を移さない

`ALTER TABLE ... RENAME TO` / `ALTER INDEX ... RENAME TO`はカタログの論理名だけを変え、行と索引エントリを移さない。

担保: `TableDefinition.StorageName` / `IndexDefinition.StorageName`、`TableSchema.Storage` / `IndexSchema.Storage`、`DdlStorageName.uniqueStorage`、`Catalog.changedTable` / `changedIndex` / `changedStats`、`SqlReference: ALTER TABLE RENAME TOは行と索引を保持し旧名を作り直せる`、`SqlReference: ALTER INDEX RENAME TOは索引エントリを保持する`。

### INV-77: 集約と重複除去の結果は入力順の推測に依存しない

集約と重複除去の結果は、入力の順序についての推測に依存しない。

担保: `ScanPlanner.scanOrder` / `scanOrderOfScan`、`PlanExecOrder.groupOrderCovers` / `distinctOrderCovers`、`OpsAggregate.aggregateOrdered` / `OpsDistinct.distinctOrdered`、`ScanOptimization: GROUP BY + ORDER BY + LIMITは索引順でSortを省く`、`ScanOptimization: ORDER BYがGROUP BYと違えばSortは残る`、`集約: キー順入力のストリーミング集約は同値グループを1行にまとめる`、`distinct: キー順入力のストリーミング重複除去は隣接する重複を落とす`。

### INV-78: キャンセルは部分結果を返さない

実行中の文をキャンセルすると`Cancelled`を返し、部分結果や部分更新を残さない。

担保: `ResultLimits.Cancel` / `ExecContext.Cancel` / `ExecContext.cancellable`、`Op.cancellable`、`PlanExecScan.execScan`、`DmlCandidateScan.prepare`、`キャンセル: キャンセル済みトークンのSELECTはCancelledを返し部分結果を返さない`、`キャンセル: UPDATEの候補走査を中断しても行は書き換わらない`。

### INV-79: TxnIdの飽和を検出してtransactionを開始しない

`TxnId`が上限に達したらtransactionを開始せず`CapacityError`を返す。

担保: `TransactionManager.beginTxnChecked` / `beginReadOnlyChecked` / `beginTxnCheckedWithLimit`、`TransactionManager.beginTxnChecked: TxnIdが上限ならCapacityError`。

### INV-80: 外部キー検査の読み取りはcommit時に検証する

外部キー検査が読んだ親キーと子の範囲への並行書き込みは、commit時に`ConflictError`になる。

担保: `Transaction.addReadDependency` / `addReadRange`、`ForeignKeyCheckParent.addRestrictReadRanges` / `checkChildRow` / `checkRestrictParentDeletes` / `collectReferencingChildren`、`DmlDelete.applyParentDeleteLoop`、`TransactionManager.findReadConflicts` / `findRangeConflicts`、`TransactionManager.commit: 外部キーで読んだ親キーの並行更新は競合する`、`SessionPool: 外部キーの読み取り依存は親キー単位で判定する`、`SessionPool: 外部キーの子索引参照は対象の外部キー値だけを競合にする`。

### INV-81: SERIALIZABLEは読み取り足跡をcommit時に検証する

`SERIALIZABLE`のtransactionは、自分のsnapshotより後に読み取り足跡のキー・範囲へ書き込みがcommitされていれば`ConflictError`（「直列化の競合」）になる。

担保: `Transaction.ReadTracker` / `recordReadKey` / `recordReadRange` / `readKeys` / `readRanges`、`Transaction.KeyBound` / `ReadRange`、`TransactionManager.findReadConflicts` / `findRangeConflicts`、`TransactionManager.commit: SERIALIZABLEは点読みへの並行書き込みを競合にする`、`SessionPool: SERIALIZABLEはwrite skewを拒否する`、`SessionPool: SERIALIZABLEは範囲読みへの並行挿入を競合にする`、`SessionPool: SERIALIZABLEは範囲読みの範囲外への並行挿入と競合しない`。

### INV-82: SAVEPOINTは書き込み状態だけを戻し、読み取り足跡は残す

`ROLLBACK TO name`はsavepoint時点の書き込み状態だけを戻し、読み取り足跡を戻さない。

担保: `Transaction.savepoint` / `rollbackTo`、`SessionHelpers.runSavepoint`、`Transaction: SAVEPOINTはROLLBACK TOでバッファと予約を戻す`、`SessionPool: SAVEPOINTはROLLBACK TOで行を戻す`。

### INV-83: autocommit DMLは文全体が確定するか適用されないか

autocommitのDMLは、文全体が確定するかまったく適用されないかのどちらかで、部分変更を残さない。

担保: `SessionExecExclusive.attemptAutoCommitDml`、`HostCommit.beginTxn` / `beginImplicit` / `beginRun`、`CommitOutcome`、`SessionOptions.MaxAutoRetries`、`Session: WithTransactionは競合したtransactionを再試行する`。

### INV-84: DDLは実行中の書き込みtransactionと排他する

DDLは実行中の書き込みtransactionが終わるまで待つか、待てなければ`ConflictError`になり、待機は`DdlWaitTimeoutMs`で打ち切られる。

担保: `HostDdl.executeDdl` / `HostCommit.beginTxn` / `beginImplicit`、`SessionHelpers.isDdlStatement`、`SessionOptions.DdlWaitTimeoutMs`、`SessionPool: DDLはDdlWaitTimeoutMsまで書き込みtransactionを待つ`、`SessionPool: DDLの待機がタイムアウトするとConflictErrorになる`、`SessionPool: transaction中のDDLは他接続でConflictError`。

### INV-85: ストレージ保全APIは確定状態だけを扱う

`Session.Flush()` / `StorageDiagnostics()` / `Verify()`は確定状態だけを扱い、接続ローカルの未commit transactionを変更しない。

担保: `RowStoreWrite.flushNow`、`StorageEngineWrite.flushNowWith` / `verifyAll` / `diagnosticsOf`、`DatabaseHost.Flush`、`Session.Flush` / `StorageDiagnostics` / `Verify`、`Session: Flushは未commitのtransaction状態を変えない`、`Session: Verifyは現行Versionの全ブロックを検証し破損を検出する`。

### INV-86: ブロックキャッシュは正しさに依存しない

ブロックキャッシュのヒット・ミス・追い出しはクエリ結果を変えず、値の正しさは常にSSTableの内容とチェックサムで決まる。

担保: `BlockCache`、`SstReadInfo.Cache`、`SstReader`のブロック読取、`StorageRuntime.Cache`、`BlockCache: 別パスの同じオフセットを混同しない`、`SstReader: キャッシュからファイル削除後もブロックを読める`。

### INV-87: 凍結memtableはVersionと同時に公開・回収する

上限を超えて凍結したmemtableは読み取りから見え続け、Version更新と同時に公開・回収され、Versionだけが新しくなって凍結分を失わない。

担保: `StorageEngineWrite.freezeIfNeeded` / `flushAllStep`、`EngineScan.scanAtWithMemsWithCache` / `scanDescAtWithMemsWithCache`、`VersionCoordinator.flushFrozenOnce`、`RowStore.flushAndPublish`、`FrozenMemtable` / `PublishedState.Frozen`、`Session: BackgroundFlushはcommitをSST同期で待たせず凍結memtableを読める`。

### INV-88: Backup/Restoreは確定状態を検証してから公開する

バックアップとリストアは確定状態だけを扱い、壊れたバックアップを正常なDBとして公開しない。

担保: `Session.BackupTo`、`Backup.copySstable` / `copyBackup` / `restoreFrom`、`ManifestSnapshot.writeSnapshotDatabase`、`Session: BackupToは未commitを含めずRestoreFromで復元できる`。

### INV-89: SSTable圧縮は不正な圧縮データをCorruptionErrorにする

圧縮SSTableの展開長・伸縮比率・実長が不正なら`CorruptionError`になる。

担保: `SstFormat`、`SstWriter.writeToWithCompression`、`SstReader.decodeStoredBlock` / `verifyBlocks`、`Sstable: DeflateとBrotliで往復でき圧縮される`、`Session: BlockCompressionの設定でSSTableサイズが変わる`。

### INV-90: カタログは旧形式を読み未知の拡張タグを拒否する

カタログは拡張を持たない旧形式を拡張なしとして読み、未知の拡張タグを`CorruptionError`で拒否する。

担保: `CatalogSchemaCodec.encodeTable` / `decodeTable` / `readTableSuffixesLoop`、`decodePersistedExpr`、`Catalog.save / load: 保存したカタログを読み込める`、`Catalog.save / load: StorageNameを往復する`。

### INV-91: CHECK制約はFALSEだけを拒否する

`CHECK`制約は`FALSE`のときだけ`ConstraintViolation`にし、`TRUE`とUNKNOWNは通す。

担保: `TableSchema.ofCreateTable`、`DdlDefault.validateCheck`、`DmlWriteGuards.checkConstraints`、`SqlReference: CHECK制約はFALSEだけを拒否する`、`SqlReference: CHECK制約はUPDATEでも検査される`。

### INV-92: DECIMALの型引数は値を丸めずに検査する

`DECIMAL(p, s)`の値は位取り超過・精度超過を丸めずに`ConstraintViolation`にする。

担保: `TableSchema.checkTypeArguments`、`SqlReference: DECIMAL(3, 1) は収まらない値を拒否する`、`SqlReference: DECIMAL(10, 2) は再オープン後も使える`。

### INV-93: IDENTITYは行ごとに既存最大値と増分で採番する

`IDENTITY`列の値を省略した行は、同じtransaction内の既存行の最大値に増分を足した値で採番され、同じ文の複数行は異なる値になる。

担保: `DdlTable.validateColumnDefaults`、`InsertValues.fillIdentityValues` / `nextIdentityValue`、`SqlReference: IDENTITYは省略時に採番する`、`SqlReference: IDENTITYは初期値と増分を指定できる`。

### INV-94: RETURNINGは変更された行だけを変更後の状態で返す

`RETURNING`は変更された行だけを変更後の状態で返し、変更のない行や対象外の行を返さない。

担保: `Engine.returningBeforeRows` / `returningResult` / `ReturningMode`、`ParserDml.parseReturning`、`SqlReference: RETURNINGは変更後の行を返す`。

### INV-95: ON CONFLICTは対象の制約だけを扱う

`ON CONFLICT`は対象に指定した主キーまたは`UNIQUE`制約の衝突だけを扱い、一致しない制約の衝突は通常の制約違反になる。

担保: `InsertConflictTarget.validateConflictTarget` / `InsertConflictResolve.insertRowConflict` / `InsertConflictResolve.applyConflictUpdate`、`ParserDml.parseConflictClause`、`SqlReference: ON CONFLICT DO NOTHINGは衝突行をスキップする`、`SqlReference: ON CONFLICT DO UPDATEは既存行を更新する`。

### INV-96: 外部キーのON DELETE参照アクションは子孫にも適用する

`ON DELETE CASCADE`と`SET NULL`の参照アクションは、参照する子行だけでなく子孫にも再帰的に適用される。

担保: `ForeignKeyCheckParent.collectReferencingChildren` / `checkRestrictParentDeletes`、`DmlDelete.applyParentDeleteLoop`、`ForeignKeyCheckParent.prepareParentDeleteChecks`、`ForeignKey: ON DELETE CASCADEは子と孫を削除する`、`ForeignKey: ON DELETE SET NULLは子の外部キーをNULLにする`。

### INV-97: background flushのcommitはMANIFEST適用を待たない

background flush有効時のcommitは、compactionのMANIFEST適用中でも待たない。

担保: `RowStore.flushAndPublish`、`VersionCoordinator.install` / `publishSkippedInstall`、`DatabaseHost: compactionのMANIFEST適用中でもbackground flushのcommitは待たない`。

### INV-98: L0 backpressureはslowdownだけ待つ

L0のslowdownは待機するが、stopしきい値では待たずに`CapacityError`を返す。

担保: `HostRuntime.waitForWritePressure`、`VersionCoordinator.WaitForWritePressure` / `CheckWritePressureNonBlocking`、`VersionCoordinator: WaitForWritePressureはslowdownだけ待ち、stopしきい値では待たない（ストレージ非依存）`。

### INV-99: グループコミットは待機中のCOMMITを1回のWALバッチで原子適用する

待機中の書き込みCOMMITは1回のWALバッチで原子的に適用される。

担保: `HostRuntime.CommitQueue` / `HostCommit.drainCommitBatch` / `HostCommitBatch.planCommitRequests` / `HostCommitBatch.processCommitBatch` / `HostCommit.runCommitLeaderLoop`、`RowStoreWrite.writeBatchesWithCommitSeqWith`、`DatabaseHost: 待機中のcommitは1回のWALバッチにまとめて適用される`。

### INV-100: 範囲依存は境界内の書き込みだけを競合にする

`SERIALIZABLE`の走査と外部キーの親DELETE検査は、記録した範囲内への並行書き込みだけを競合にし、範囲外への書き込みは競合にしない。

担保: `Transaction.addReadRange` / `recordReadRange`、`TransactionManager.findRangeConflicts`、`TransactionManager.commit: SERIALIZABLEは範囲内の並行書き込みだけを競合にする`、`SessionPool: SERIALIZABLEは範囲読みへの並行挿入を競合にする`、`SessionPool: SERIALIZABLEは範囲読みの範囲外への並行挿入と競合しない`、`SessionPool: 外部キーの子索引参照は対象の外部キー値だけを競合にする`。

### INV-101: 範囲競合検査は範囲境界内のキーだけを走査する

`SERIALIZABLE`の範囲競合検査は、読み取り足跡が持つkeyspaceのうち記録した境界内のキーだけを走査し、範囲外・別keyspaceのキーを走査しない。

担保: `KeyHistory.rangeScan` / `add` / `filterSeq`、`TransactionManager.RangeHistory` / `TransactionHistory.updateAfterCommit` / `filterOldHistoryBoth` / `findRangeConflicts`、`TransactionManager.status` / `Session.Diagnostics().RangeConflictScannedKeys`、`TransactionManager.commit: 範囲競合検査は対象keyspaceのキーだけを走査する`、`TransactionManager.commit: 範囲境界内のキーだけを走査する`。

### INV-102: 凍結memtableの上限は書き込みを止める

凍結memtableの件数・合計バイトが上限に達したら、書き込みはflushが完了するまで待つか`CapacityError`で拒否され、上限を超えて凍結分が増え続けない。

担保: `CoordinatorSchedule.MaxFrozenCount` / `MaxFrozenBytes`、`VersionCoordinator.CheckWritePressure` / `WaitForWritePressure` / `CheckWritePressureNonBlocking`、`VersionCoordinator: 凍結memtableが上限なら書き込みをCapacityErrorで拒否する（ストレージ非依存）`、`VersionCoordinator: WaitForWritePressureは凍結memtableが減るまで待つ（ストレージ非依存）`。

### INV-103: 並列compactionは入力を重ねず、出力を重ねない

並列compactionの各workerは入力ファイルを予約して重複を避け、install時にも同レベルの既存ファイルと出力のキー範囲が重なる場合はinstallをスキップしてL1以降の非重複を守る。

担保: `CompactionPolicy.chooseJob` / `CompactionJobs.compactJobWithConfig`、`VersionCoordinator.tryReserveInputs` / `releaseReservedInputs` / `outputsOverlap`、`CoordinatorStorage.CompactReserved`、`VersionCoordinator: CompactionWorkers=2は独立入力を並列にcompactionする（ストレージ非依存）`。
