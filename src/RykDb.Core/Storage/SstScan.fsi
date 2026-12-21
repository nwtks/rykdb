// ===========================================================================
// SstScan — SSTable遅延走査のシグネチャ。
// 依存: Bytes / SstEntry
// ===========================================================================

namespace RykDb.Core

/// 走査の1ステップ（行ごとの Result・Some・組を作らない）。
[<Struct; NoEquality; NoComparison>]
type internal SstStep<'T> =
    | SstStepDone
    | SstStepError of error: DbError
    | SstStepEntry of entry: SstEntry * next: 'T

/// SSTableの遅延走査（one-shot）。
[<Sealed>]
type internal SstScan =
    interface System.IDisposable

module internal SstScan =
    val Empty: SstScan
    val ofStepWithClose: (unit -> SstStep<SstScan>) -> (unit -> unit) -> SstScan
    val ofArray: SstEntry array -> int -> int -> int -> (int -> SstStep<SstScan>) -> (unit -> unit) -> SstScan
    val ofState<'s> : 's -> ('s -> SstStep<SstScan>) -> ('s -> unit) -> SstScan
    val ofObjState: obj -> (obj -> SstStep<SstScan>) -> (obj -> unit) -> SstScan
    val nextStep: SstScan -> SstStep<SstScan>
    val next: SstScan -> Result<(SstEntry * SstScan) option, DbError>
    val dispose: SstScan -> unit
    val withResource: System.IDisposable -> SstScan -> SstScan
    val withScan: (SstScan -> Result<'a, DbError>) -> SstScan -> Result<'a, DbError>
    val scoped: ScanScope -> SstScan -> SstScan
    val emit: (unit -> SstScan) -> SstEntry -> SstScan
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
