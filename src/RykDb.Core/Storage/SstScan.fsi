// ===========================================================================
// SstScan — SSTable遅延走査のシグネチャ。
// 依存: Bytes / SstEntry
// ===========================================================================

namespace RykDb.Core

/// 走査の1ステップ（行ごとの Result・Some・組を作らない）。
[<Struct; NoEquality; NoComparison>]
type internal SstStep<'T> =
    | SstStepEntry of entry: SstEntry * next: 'T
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

module internal SstMerge =
    val EmptyDesc: SstMerge
    val insert: int -> SstEntry -> SstScan -> SstMerge -> SstMerge
    val ofScans: SstScan array -> Result<SstMerge, DbError>
    val ofScansDesc: SstScan array -> Result<SstMerge, DbError>
    val top: SstMerge -> SstEntry option
    val next: SstMerge -> SstStep<SstMerge>
    val dispose: SstMerge -> unit
