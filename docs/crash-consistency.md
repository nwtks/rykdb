# クラッシュ整合性

RykDbのクラッシュ整合性の契約と復旧手順をまとめる。
既定の`DurabilityProfile.ProcessCrash`はBCLのファイルfsyncだけを使い、ディレクトリ同期はしない。
電源断水準を要求する場合は`DurabilityProfile.PowerLoss`へ`IStorageSync`実装を渡す。
`NativeStorageSync`はLinux/macOS/WindowsのネイティブAPIをオプトインで使う。

## 1. 保証レベル

| レベル | 障害                                                                            | 保証                                                                                                                   |
| ------ | ------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------- |
| C1     | プロセスの異常終了（kill -9・例外）                                             | COMMITが成功して返ったtransactionの行は再オープン後にすべて見える。未COMMITの行は見えない。                            |
| C2     | OSの再起動（ファイルデータのfsyncは残り、create / rename / deleteが失われ得る） | 保持しているWALとMANIFESTから最善努力で復旧する。復旧できない場合は`CorruptionError`で停止し、黙ってデータを捨てない。 |
| C3     | 電源断（ライトキャッシュも失われ得る）                                          | 保証しない。C2と同じ復旧を行うが、新規ファイル名が失われるとcommit済みデータを失い得る。                               |

BCLはディレクトリのfsyncを公開しない
（`File.OpenHandle` / `FileStream`でディレクトリを開くと`UnauthorizedAccessException`）。
そのため既定の`ProcessCrash`ではC2/C3で`CURRENT`やファイル名の永続化を保証できない。
`DurabilityProfile.PowerLoss`にディレクトリ同期対応バックエンドを渡すと、
WAL / MANIFEST / SSTableの新規作成や削除の前に`IStorageSync.SyncDirectory`を呼び、
そのバックエンドの保証範囲でC2/C3を満たす。
`SupportsDirectorySync = false`のバックエンドを`PowerLoss`に指定した場合はopen時にエラーになる。

WALのfsyncが失敗したCOMMITは適用済みだが、`CommitOutcome.CommittedUnsynced`としてエラーを返す。
成功したCOMMITではないためC1の対象外。

## 2. 永続化の境界

| 操作                     | 使用するAPI                        | 意味                                                                    |
| ------------------------ | ---------------------------------- | ----------------------------------------------------------------------- |
| 既存ファイルへの追記     | `FileStream.Flush(true)`           | ファイルデータを安定媒体へ書き出す                                      |
| SSTable / MANIFESTの作成 | 書き込み後のfsyncと`SyncDirectory` | 内容を永続化する。`PowerLoss`ではファイル名も同期する                   |
| `CURRENT`の更新          | `CURRENT.A` / `CURRENT.B`の二世代  | manifest名とそのCRCを書き、renameせずに番号の新しい方を選ぶ             |
| 不要ファイルの削除       | `File.Delete`                      | 即時には行わず、復旧検証後のGCに回す                                    |
| ファイル内容の同期       | `IStorageSync.SyncFile`            | WALのcommit fsync。既定は`Flush(true)`、macOSのPowerLossは`F_FULLFSYNC` |
| ディレクトリの同期       | `IStorageSync.SyncDirectory`       | 既定はno-op。`PowerLoss`では新規ファイル名の永続化に使う                |

## 3. 復旧の手順

1. `CURRENT.A` / `CURRENT.B`を読む。
   両方が使えないか、指すMANIFESTが開けない場合だけ、ディスク上のMANIFESTを新しい順に試す。
   通常は`CURRENT`を優先し、未反映の新しいMANIFESTを採用しない。
2. MANIFESTの編集履歴を先頭から適用し、参照するSSTableがすべて存在する最後のVersionを選ぶ。
3. 現在のVersionが壊れていれば、そのVersionを新しいMANIFESTにスナップショットして復旧する。
   古いMANIFESTは削除しない。
4. 残っているWALをファイル番号順にすべて再生する。
   COMMITに到達したBatchだけを適用し、ABORTは捨てる。
   不完全な末尾は最後の完全なフレームまで切り詰める。
   古いWALの再適用はSeqNoの可視性で解決する。
5. `NextSeqNo`をWALとSSTableの最大SeqNo + 1、
   `NextTxnId`をWALの最大txnId + 1、
   `NextFileNumber`をMANIFESTの値とディスク上の最大ファイル番号 + 1の大きい方へ進める。
6. 復旧完了後に、参照されていないファイルを起動時GCの対象にする。

## 4. WALの形式

WAL v2は16バイトのファイルヘッダー（magic8・version4・header CRC4）と、
12バイトのフレームヘッダー（payload長・payload CRC・header CRC）を持つ。

- ヘッダーが途中で切れている → 書きかけとして扱い、フレームを読まない。
- magicが一致しない（v1を含む）・ヘッダーのCRC不一致 → `CorruptionError`。
- フレームヘッダーまたはpayloadが途中で切れている → torn writeとして切り詰める。
- フレームヘッダー・payloadのCRC不一致 → `CorruptionError`（長さ破損をtorn writeと誤認しない）。

## 5. 遅延削除

MANIFESTへ反映した直後には次のファイルを削除しない。

- WAL: rotate後も残し、起動時の復旧完了まで保持する。
- MANIFEST: rotation後も残し、新しい`CURRENT`の検証完了まで保持する。
- compactionの入力SSTable: 新しいVersionの出力が検証できるまで保持する。

削除は起動時のGCが行い、失敗しても次回の起動で再試行する。
削除が先に永続化されて新しいファイル名が失われるとデータ損失になるため、
削除は常に新しい状態の検証後に行う。

保持するのは最新3本のWALと最新4世代のMANIFESTだけ。
SSTableに未反映のWALはこの数を超えても残す。
真の孤児は削除せず`.orphans/`へ退避し、退避時刻から7日後に回収する。

## 6. 不変条件

復旧後に次を検査する。

- CC-1: COMMIT成功済みtransactionの全行が見える。
- CC-2: 未COMMITの行が見えない。
- CC-3: テスト専用の`TestHelpers.validateVersion`を通る。
- CC-4: MANIFESTが参照するSSTableが存在し、Footer・索引・読んだブロックのCRCが正しい。
- CC-5: `NextFileNumber`がディスク上の全SSTableのファイル番号より大きい
  （WALは`Wal.rotate`で独立した連番を使うため対象にしない）。
- CC-6: 復旧を2回繰り返しても同じ結果になる（冪等）。
- CC-7: 参照されないファイルは削除せず`.orphans/`へ退避する。
  古いMANIFESTが参照するファイルは残す。退避時にmtimeを更新し、7日を過ぎたものを起動時に回収する。
- CC-8: 復旧不能時は`CorruptionError` / `IoError`を返し、ユーザーデータを書き換えない。
- CC-9: DDLはカタログと行が原子的で、半端な索引・スキーマを残さない。
- CC-10: 復旧処理中に再度クラッシュしても、次のopenで同じ契約を満たす。

## 7. 検証

- `tests/RykDb.Tests/CrashConsistencyTests.fs`:
  CURRENTの片方破損・両方消失、
  未反映MANIFESTの無視、
  最新WAL / SSTable名の消失、
  compaction出力の消失、
  WALフレームヘッダー破損、
  復旧の冪等性を検査する。
- `tests/RykDb.Tests/WalTests.fs`:
  任意の位置で切断したWALのcommit済みprefix再生、
  不完全ヘッダーからの再作成、
  書きかけ末尾の切り捨て、
  deferred appendの同期を検査する。
- `Session.Verify()` / `SstReader.verifyBlocks`:
  現行Versionの全SSTableの全データブロックを読み、CRC・キー順・件数・MaxSeqNo・
  MANIFESTメタデータの一致を検証する（読み取り専用・修復なし）。
- `tests/RykDb.Tests/StorageSyncTests.fs` / `tests/RykDb.Tests/BackupTests.fs`:
  `NativeStorageSync`のファイル・ディレクトリ同期、`DurabilityProfile`の検証、
  `BackupTo` / `Backup.restoreFrom`、壊れたバックアップの拒否と一時ディレクトリの後始末を検査する。
- `tests/RykDb.Tests/BlockCacheTests.fs` / `tests/RykDb.Tests/SstWriterTests.fs` /
  `tests/RykDb.Tests/SstReaderTests.fs`: ブロックキャッシュと圧縮v7の往復・破損検出を検査する。
- `tests/RykDb.Tests/SessionTests.fs` / `tests/RykDb.Tests/VersionCoordinatorTests.fs`:
  background flushの凍結memtable、周期的なcompaction再試行、L0上限による書き込み拒否を検査する。
- `tests/RykDb.Tests/SyncOrderTests.fs`:
  `IStorageSync`の記録バックエンドで、COMMIT前のWAL `SyncFile`、
  flushのSSTable `SyncDirectory` → 旧WAL `SyncFile` → 新WAL `SyncDirectory` の順序、
  Close時のWAL同期を検査する。
  各同期位置で`IoError`を注入し、エラーが返ることと確定済み行が失われないことを検査する。
- `tests/RykDb.Tests/DurabilityImageTests.fs`:
  電源断モデルの耐久画像（`SyncFile`は名前を確定させず内容だけ更新し、
  `SyncDirectory`でディレクトリ全体を確定する。
  イベントprefixごとに画像を再生する）を検査する。
- `tests/RykDb.Tests/PowerLossTests.fs`:
  `DurabilityProfile.PowerLoss`＋`NativeStorageSync`を包んだ`ModelSync`で
  同期イベントごとのスナップショットを記録し、全prefixの耐久画像から復旧できることを検査する。
  対象はSQL（txn・autocommit・UPDATE/DELETE・ROLLBACK・CREATE INDEX・ALTER・Flush）と flush / L0→L1 compaction。
  モデルの前提（ファイル内容のfsync後に`SyncDirectory`を行う）は
  SyncOrderTestsで固定する。
- `tests/RykDb.Tests/DurabilityTests.fs` / `tools/RykDb.DurabilityWorker`:
  workerを子プロセスとして起動し、ACK / PHASEを待って`Process.Kill`
  （UnixはSIGKILL、WindowsはTerminateProcess）する。
  連続commit・autocommit・未COMMIT transaction・Flush・CREATE INDEX・ALTER・
  連続kill後の復旧と、ACK済みcommitの可視性・transactionのall-or-nothing・
  索引/スキーマの整合性を検査する。
  `RYKDB_DURABILITY_SOAK=1`で連続killのラウンド数を増やせる。
- `tests/RykDb.Tests/RecoveryCrashTests.fs`:
  `StorageEngineOpenOptions.RecoveryHook`（テスト専用、既定`None`）で復旧の
  チェックポイント（manifest-open / manifest-gc / orphan-quarantine / orphan-sweep /
  hydrate / wal-enumerated / WAL再生前後 / wal-collected / wal-state-ready /
  最終SyncDirectory前後）でworkerを即終了し、次のopenでCC-1〜CC-9を満たすことと、
  二重再クラッシュ後の復旧を検査する。

## 8. 残る限界

- 既定の`ProcessCrash`では、新規DB作成直後やWAL rotate直後の新ファイル名、
  MANIFEST snapshotの新ファイル名、SSTableの新ファイル名、遅延削除後の消失を保証しない。
  これらはC2/C3の範囲で、C1の保証には影響しない。
- 電源断水準が必要な場合は`DurabilityProfile.PowerLoss`とディレクトリ同期対応の
  `IStorageSync`を指定する。
  未対応OSで`NativeStorageSync`を使うと `SupportsDirectorySync = false`になり、
  `SessionOptions.validate`がエラーを返す。
- バックグラウンドflushはWALを即時にはrotateしないため、明示的な`Flush` / `Close`まで
  同じWALに追記が続く。
  クラッシュ時はWAL再生で復元できるが、WALサイズはflush頻度に依存する。
- 実ハードウェアの電源断そのものは自動テストで模擬しない。
  C1は子プロセスのkillで実証し、C2/C3は同期イベントごとの耐久画像を再現する
  テスト用モデルで実証する。
  モデルは「ディレクトリ同期は原子的」「ファイル内容はfsync後にディレクトリ同期を行う」
  という本ドキュメントの契約を前提にする。
