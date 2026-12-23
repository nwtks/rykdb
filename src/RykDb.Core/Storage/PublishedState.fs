// ===========================================================================
// PublishedState — MANIFESTに反映済みの公開状態と凍結memtable。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// バックグラウンドflush待ちの凍結memtable。
/// `Id` はDB内で一意な世代（freeze時のNextSeqNo）。
type internal FrozenMemtable = { Id: int64; Mem: Memtable }

/// MANIFESTに反映済みの現在状態
/// （background compactionが共有する）。
type internal PublishedState =
    {
        Version: Version
        /// 有効なmanifest番号
        ManifestNumber: ManifestNumber
        /// commit時に更新されるGC境界。0は「全版を残す」。
        ActiveSnapshot: uint64
        /// 最後に公開したcommitのSeqNo（読み取りsnapshotの再取得判定用）。
        /// 0は未commit（起動直後）。
        LastCommitSeqNo: uint64
        /// 直近のcompactionの失敗（成功したらNone）。
        LastCompactionError: DbError option
        /// 直近のcompaction成功時刻のUTC ticks（0は成功なし）。
        LastCompactionSucceededTicks: int64
        /// まだSSTableへ書き出していない凍結memtable（古い順）。
        Frozen: FrozenMemtable list
        /// publishのたびに増える世代番号。
        Generation: int64
    }

module internal PublishedState =
    /// 初期状態（Generation 0、GC境界0 = 全版を残す、commit SeqNo 0）。
    let initial (version: Version) (manifestNumber: ManifestNumber) =
        {
            Version = version
            ManifestNumber = manifestNumber
            ActiveSnapshot = 0UL
            LastCommitSeqNo = 0UL
            LastCompactionError = None
            LastCompactionSucceededTicks = 0L
            Frozen = []
            Generation = 0L
        }
