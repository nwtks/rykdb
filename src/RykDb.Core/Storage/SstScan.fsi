// ===========================================================================
// SstScan — SSTable遅延走査のシグネチャ。
// 依存: Bytes / SstEntry
// ===========================================================================

namespace RykDb.Core

/// SSTableの遅延走査（one-shot）。
[<Sealed>]
type internal SstScan =
    interface System.IDisposable

module internal SstScan =
    val Empty: SstScan
    val ofStep: (unit -> Result<(SstEntry * SstScan) option, DbError>) -> SstScan
    val ofStepWithClose: (unit -> Result<(SstEntry * SstScan) option, DbError>) -> (unit -> unit) -> SstScan

    val ofArray:
        SstEntry array ->
        int ->
        int ->
        int ->
        (int -> Result<(SstEntry * SstScan) option, DbError>) ->
        (unit -> unit) ->
            SstScan

    val ofState<'s> : 's -> ('s -> Result<(SstEntry * SstScan) option, DbError>) -> ('s -> unit) -> SstScan
    val ofFilter: (SstEntry -> bool) -> SstScan -> SstScan
    val ofScoped: obj -> ScanScope -> SstScan -> SstScan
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
    val Empty: SstMerge
    val EmptyDesc: SstMerge
    val insert: int -> SstEntry -> SstScan -> SstMerge -> SstMerge
    val ofScans: SstScan array -> Result<SstMerge, DbError>
    val ofScansDesc: SstScan array -> Result<SstMerge, DbError>
    val top: SstMerge -> SstEntry option
    val next: SstMerge -> Result<(SstEntry * SstMerge) option, DbError>
    val dispose: SstMerge -> unit
