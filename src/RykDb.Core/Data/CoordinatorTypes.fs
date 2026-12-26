// ===========================================================================
// CoordinatorTypes — VersionCoordinatorの共有型・スケジュール設定。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// background workerのスケジュールとL0 backpressureの設定。
type internal CoordinatorSchedule =
    {
        /// compaction workerの定期起床間隔（ミリ秒。0で無効）。
        WakeIntervalMs: int
        /// エラー時の指数的backoffの上限（ミリ秒）。
        MaxBackoffMs: int
        /// compaction出力の平均レート上限（バイト/秒。0で無制限）。
        BytesPerSecond: int64
        /// L0ファイル数がこの値以上なら書き込みを待つ（0で無効）。
        L0SlowdownThreshold: int
        /// L0ファイル数がこの値以上なら書き込みを拒否する（0で無効）。
        L0StopThreshold: int
        /// 凍結memtable数の上限（0で無効）。
        MaxFrozenCount: int
        /// 凍結memtableの合計バイト上限（0で無効）。
        MaxFrozenBytes: int64
        /// 並列compactionのworker数（1で単一worker）。
        CompactionWorkers: int
    }

module internal CoordinatorSchedule =
    /// 既定のスケジュール設定。
    let Default =
        {
            WakeIntervalMs = 0
            MaxBackoffMs = 30000
            BytesPerSecond = 0L
            L0SlowdownThreshold = 0
            L0StopThreshold = 0
            MaxFrozenCount = 8
            MaxFrozenBytes = 256L * 1024L * 1024L
            CompactionWorkers = 1
        }

/// 凍結memtableをSSTableへ書き出すcallback。
type internal FrozenFlushOps =
    {
        WriteFrozen: FileNumber -> FrozenMemtable -> Result<FileMetaData, DbError>
    }

/// 1ファイルのpin / retired状態。
type internal FileRefState = { Pins: int; Retired: bool }

/// compaction workerの状態（未起動 / 起動中 / 実行中 / 停止を1つの値で持つ）。
[<RequireQualifiedAccess>]
type internal WorkerState =
    /// まだ起動していない。
    | NotStarted
    /// タスクを作成中（起動の並行呼び出しで2本目を走らせないための予約）。
    | Starting of bool
    /// 起動済み。`activity` は `Idle` / `Busy` / `Pending` のビット和。
    | Running of System.Threading.Tasks.Task * int
    /// 停止済み（終端）。
    | Stopped

/// installに必要な共有状態。
type internal InstallContext =
    {
        Storage: CoordinatorStorage
        InstallGate: System.Threading.SemaphoreSlim
        StateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>
        StateKey: string
        OldestSnapshot: unit -> uint64 option
        FileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>
    }

/// compaction 1サイクルに必要な共有状態。
type internal CycleContext =
    {
        Storage: CoordinatorStorage
        StateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>
        StateKey: string
        Cancel: System.Threading.CancellationTokenSource
        FileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>
        /// 凍結memtableを書き出すcallback（background flush用）。
        FrozenFlush: FrozenFlushOps option
        /// compaction出力の平均レート上限（バイト/秒。0で無制限）。
        BytesPerSecond: int64
        /// 並列compactionのworker数（1なら予約なしの通常経路）。
        CompactionWorkers: int
        /// 他workerが予約済みの入力ファイルか。
        IsReserved: FileNumber -> bool
        /// 入力ファイルを予約する（既に予約済みならfalse）。
        TryReserveInputs: FileMetaData list -> bool
        /// 入力ファイルの予約を解放する。
        ReleaseReserved: FileMetaData list -> unit
        /// 運用観測（background flush / compactionのメトリクスとログ）。
        Observability: Observability
    }
