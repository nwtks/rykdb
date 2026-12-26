// ===========================================================================
// CompactionGC — 同一キーの版グループをGCし、マージからキーグループを取り出す。
// 依存: Bytes / SstEntry / SstMerge
// ===========================================================================

namespace RykDb.Core

module internal CompactionGC =
    /// 古い版1つをGCの判定に沿って取り込む。
    /// 状態は (残す版の逆順, 捨てた数, SeqNo <= snapshotの版を残したか)。
    /// `newest` がsnapshotより新しいときだけ、境界の1版を残す。
    let private gcStep
        (activeSnapshot: uint64)
        (newest: SstEntry)
        struct (kept: SstEntry list, dropped: int, keptVisible: bool)
        (item: SstEntry)
        =
        if activeSnapshot = 0UL || SstEntry.seqNo item > activeSnapshot then
            struct (item :: kept, dropped, keptVisible)
        elif SstEntry.seqNo newest > activeSnapshot && not keptVisible then
            struct (item :: kept, dropped, true)
        else
            struct (kept, dropped + 1, keptVisible)

    /// 最新版を残すか（tombstoneを落とす条件を満たすときだけ捨てる）。
    let private keepNewestOf (dropTombstones: bool) (keptOlder: SstEntry list) (newest: SstEntry) =
        not (SstEntry.isDelete newest && dropTombstones && List.isEmpty keptOlder)

    /// 最新版を足した残す版と、捨てたtombstone数。
    let private keptGroupOf (dropTombstones: bool) (keptOlder: SstEntry list) (newest: SstEntry) =
        if keepNewestOf dropTombstones keptOlder newest then
            newest :: keptOlder, 0
        else
            keptOlder, 1

    /// 同一キーの版グループをGCする（純粋関数）。
    /// `older` は `newest` より古い版（SeqNo降順）。
    /// 戻り値は (残す版, 捨てた版数, 捨てたtombstone数)。
    /// `activeSnapshot = 0` は「制限なし」を表す。
    let internal gcGroup (activeSnapshot: uint64) (dropTombstones: bool) (older: SstEntry list) (newest: SstEntry) =
        let struct (keptRev, dropped, _) =
            older |> List.fold (gcStep activeSnapshot newest) struct ([], 0, false)

        let keptOlder = List.rev keptRev
        let kept, droppedTombstones = keptGroupOf dropTombstones keptOlder newest
        kept, dropped, droppedTombstones

    type private GatherResult =
        | GatherStopped
        | Gathered of SstMerge * SstEntry list * int

    /// GC状態から集計結果を作る。
    let private gatheredOf (m: SstMerge) (state: struct (SstEntry list * int * bool)) =
        let struct (kept, dropped, _) = state
        Gathered(m, List.rev kept, dropped)

    /// 同じキーの版を集めながらGCする（停止要求時は中断）。
    /// 保持するのは残す版だけで、捨てる版は数だけを数える
    /// （ホットキーで版が多くてもメモリが版数に比例しない）。
    [<TailCall>]
    let rec private gatherGroup
        (shouldStop: unit -> bool)
        (activeSnapshot: uint64)
        (newest: SstEntry)
        (m: SstMerge)
        (state: struct (SstEntry list * int * bool))
        =
        if shouldStop () then
            ret GatherStopped
        else
            match SstMerge.top m with
            | Some e when Bytes.compare (SstEntry.key e) (SstEntry.key newest) = 0 ->
                if shouldStop () then
                    ret GatherStopped
                else
                    match SstMerge.next m with
                    | SstStepDone -> ret (gatheredOf m state)
                    | SstStepEntry(nxt, rest) ->
                        gatherGroup shouldStop activeSnapshot newest rest (gcStep activeSnapshot newest state nxt)
                    | SstStepError e -> err e
            | _ -> ret (gatheredOf m state)

    /// GCを適用した次のグループ。
    type NextGroup =
        | NextGroupDone
        | NextGroupStopped
        | NextGroup of SstEntry list * int * int * SstMerge

    /// GCを適用した次のグループを取り出す。
    let nextGroup (activeSnapshot: uint64) (shouldStop: unit -> bool) (dropTombstones: bool) (merge: SstMerge) =
        if shouldStop () then
            ret NextGroupStopped
        else
            match SstMerge.next merge with
            | SstStepDone -> ret NextGroupDone
            | SstStepEntry(newest, afterNewest) ->
                match gatherGroup shouldStop activeSnapshot newest afterNewest struct ([], 0, false) with
                | Ok GatherStopped -> ret NextGroupStopped
                | Ok(Gathered(rest, keptOlder, dropped)) ->
                    let kept, droppedTombstones = keptGroupOf dropTombstones keptOlder newest
                    ret (NextGroup(kept, dropped, droppedTombstones, rest))
                | Error e -> err e
            | SstStepError e -> err e
