// ===========================================================================
// TransactionTypes — transactionのsnapshot・savepoint状態・本体レコード。
// 依存: ReadTracker / SqlValue
// ===========================================================================

namespace RykDb.Core

/// 読み取りの可視性境界。
/// これより大きいSeqNoの書き込みは見えない。
type internal Snapshot = { SeqNo: SeqNo }

module internal Snapshot =
    /// このsnapshotから見えるSeqNoか（Optionで「制限なし」を表す）。
    let toVisible (snap: Snapshot) = Some snap.SeqNo

/// SAVEPOINT時点のtransaction状態。
/// 読み取り足跡とsavepoint自身は含めない
/// （読み取りはROLLBACK TO後も「観測した」ままにする）。
type internal SavepointState =
    {
        Buffers: Map<string, Map<byte array, SqlValue array option>>
        ApproxBytes: int64
        Reservations: Map<string, int>
        AdvisoryKeys: Set<string>
        ReadDependencies: Set<string>
        ReadRanges: ReadRange list
    }

/// 書き込み中のtransactionの内部状態。
/// commitまでDBから見えない。
type internal TransactionState =
    {
        TxnId: TxnId
        /// transaction開始時点の可視性境界
        Snapshot: Snapshot
        /// keyspace -> (キー -> 値)。
        /// 同一キーは最後の書き込みが勝つ。
        Buffers: Map<string, Map<byte array, SqlValue array option>>
        /// バッファの概算バイト数。
        ApproxBytes: int64
        /// UNIQUE索引値の論理予約キー → 参照カウント。
        /// 物理エントリは書かない。
        /// txn内で値が消えたら解放し、最終状態に残る値だけをcommitの競合検査へ入れる。
        Reservations: Map<string, int>
        /// 競合検査をしない「助言」の書き込みキー（統計の鮮度など）。
        /// 物理エントリはcommitで書くが、write-write競合の判定と `LastCommitted` には入れない
        /// （commitは `WriteGate` で直列なので、統計は最新カタログから畳み込めば正しい）。
        AdvisoryKeys: Set<string>
        /// 外部キー検査が読んだ親キー（`conflictKey`）。
        /// commit時に、snapshotより後に同じキーへの書き込みが無いことを検査する。
        ReadDependencies: Set<string>
        /// 外部キー検査が読んだ範囲（キー範囲指定・索引前置など）。
        ReadRanges: ReadRange list
        /// 分離レベル。
        Isolation: IsolationLevel
        /// SERIALIZABLEの読み取り足跡（SnapshotではNone）。
        Reads: ReadTracker option
        /// SAVEPOINTのスタック（新しい順）。
        Savepoints: (string * SavepointState) list
        /// このtransactionが保持できるバッファの上限。
        LimitBytes: int64
    }
