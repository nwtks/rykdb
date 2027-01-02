// ===========================================================================
// SstScan — SSTable遅延走査のシグネチャ。
// 依存: Bytes / SstEntry
// ===========================================================================

namespace RykDb.Core

/// 走査の1ステップ。チャンク（配列の `[start, stop)` 区間）をまとめて返す。
/// 継続はチャンクごとに1回だけ作る。`start < stop` を満たす。
[<Struct; NoEquality; NoComparison>]
type internal SstStep<'T> =
    | SstStepEntries of entries: SstEntry array * start: int * stop: int * next: 'T
    | SstStepDone
    | SstStepError of error: DbError

/// SSTableの遅延走査（one-shot）。
[<Sealed>]
type internal SstScan =
    interface System.IDisposable

module internal SstScan =
    val Empty: SstScan
    val ofObjState: obj -> (obj -> SstStep<SstScan>) -> (obj -> unit) -> SstScan
    val nextStep: SstScan -> SstStep<SstScan>
    val dispose: SstScan -> unit
    val withScan: (SstScan -> Result<'a, DbError>) -> SstScan -> Result<'a, DbError>
    val toArray: SstScan -> Result<SstEntry array, DbError>
    val filter: (SstEntry -> bool) -> SstScan -> SstScan

/// 開いたソースのk-way merge。
type internal SstMerge

/// k-way mergeの1ステップ（1件ずつ）。
[<Struct; NoEquality; NoComparison>]
type internal SstMergeStep =
    | SstMergeEntry of entry: SstEntry * next: SstMerge
    | SstMergeDone
    | SstMergeError of error: DbError

module internal SstMerge =
    val EmptyDesc: SstMerge
    val insertScan: int -> SstScan -> SstMerge -> Result<SstMerge, DbError>
    val ofScans: SstScan array -> Result<SstMerge, DbError>
    val ofScansDesc: SstScan array -> Result<SstMerge, DbError>
    val top: SstMerge -> SstEntry option
    val next: SstMerge -> SstMergeStep
    val dispose: SstMerge -> unit
