# クラッシュ整合性

RykDbのクラッシュ整合性の契約と復旧手順をまとめる。
実装は .NET BCLに限定し、ディレクトリfsync・P/Invoke・プラットフォーム固有の操作は使わない。

## 1. 保証レベル

| レベル | 障害                                                                            | 保証                                                                                                                   |
| ------ | ------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------- |
| C1     | プロセスの異常終了（kill -9・例外）                                             | COMMITが成功して返ったtransactionの行は再オープン後にすべて見える。未COMMITの行は見えない。                            |
| C2     | OSの再起動（ファイルデータのfsyncは残り、create / rename / deleteが失われ得る） | 保持しているWALとMANIFESTから最善努力で復旧する。復旧できない場合は`CorruptionError`で停止し、黙ってデータを捨てない。 |
| C3     | 電源断（ライトキャッシュも失われ得る）                                          | 保証しない。C2と同じ復旧を行うが、新規ファイル名が失われるとcommit済みデータを失い得る。                               |

BCLはディレクトリのfsyncを公開しない
（`File.OpenHandle` / `FileStream`でディレクトリを開くと`UnauthorizedAccessException`）。
そのためC2/C3で`CURRENT`やファイル名の永続化を保証できない。

WALのfsyncが失敗したCOMMITは適用済みだが、`CommitOutcome.CommittedUnsynced`としてエラーを返す。
成功したCOMMITではないためC1の対象外。

## 2. 永続化の境界

| 操作                     | 使用するAPI                       | 意味                                                        |
| ------------------------ | --------------------------------- | ----------------------------------------------------------- |
| 既存ファイルへの追記     | `FileStream.Flush(true)`          | ファイルデータを安定媒体へ書き出す                          |
| SSTable / MANIFESTの作成 | 書き込み後に`Flush(true)`         | 内容を永続化する（名前の永続化は保証しない）                |
| `CURRENT`の更新          | `CURRENT.A` / `CURRENT.B`の二世代 | manifest名とそのCRCを書き、renameせずに番号の新しい方を選ぶ |
| 不要ファイルの削除       | `File.Delete`                     | 即時には行わず、復旧検証後のGCに回す                        |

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
- CC-5: `NextFileNumber`がディスク上の全ファイル番号より大きい。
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
- `Session.Verify()` / `SstableReader.verifyBlocks`:
  現行Versionの全SSTableの全データブロックを読み、CRC・キー順・件数・MaxSeqNo・
  MANIFESTメタデータの一致を検証する（読み取り専用・修復なし）。
- テストコードなし:
  `Flush` / `File.Move` / `File.Delete`の順序を記録するテスト用フック、
  子プロセスをkillする試験、
  復旧中の再クラッシュ（CC-10）の自動試験。

## 8. 残る限界

- 新規DB作成直後、最初のファイル名が永続化される前の電源断。
- WAL rotate直後の新WAL名、MANIFEST snapshotの新ファイル名、SSTableの新ファイル名の消失。
- 遅延削除で古い世代を削除した後の電源断。
- macOSの`F_FULLFSYNC`に相当する保証はない（`Flush(true)`はfsyncのみ）。

これらはC2/C3の範囲で、C1の保証には影響しない。
厳密な電源断耐久性が必要なら、ディレクトリfsyncをプラットフォーム別プラグインとして追加する（実装範囲外）。
