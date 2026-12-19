// ===========================================================================
// EngineScan — memtableとSSTableをキー順の1本の走査にマージする。
// 依存: Bytes / FileMetaData / Memtable / SqlValue / SstEntry / SstMerge / SstReader / SstScan / Version
//
// visibleによる可視性、同一キーの古い版の読み飛ばし、tombstoneの除外、
// limitでの打ち切りはこのモジュールが担う。
// ファイルは必要になった時点で開き、`SstScan.next` を呼ぶまでブロックを読まない。
// ===========================================================================

namespace RykDb.Core

module internal EngineScan =
    /// 遅延走査の状態。
    /// `next` を呼ぶたびに、未オープンのファイルを必要な分だけ開き、
    /// マージから可視・最新・非tombstoneの1件を取り出す。
    type private ScanState =
        {
            /// まだ開いていないファイル（最小キー昇順）
            Pending: (int * byte array * FileMetaData) list
            /// 現在のk-way merge
            Merge: SstMerge
            /// 直前に出力したキー（同じキーの古い版を読み飛ばす）
            EmittedKey: byte array option
            /// 出力済みの件数（limit用。tombstoneは数えない）
            Count: int
        }

    /// 走査が持つマージのソースを閉じる。
    let private closeScanState (state: ScanState) = SstMerge.dispose state.Merge

    /// limitに達したか。
    let private limitReachedOf (limit: int) (state: ScanState) = limit > 0 && state.Count >= limit

    /// このファイルを先に開くか（現在の最上位より小さいキー範囲なら待つ）。
    let private shouldOpenPending (bound: byte array) (merge: SstMerge) =
        match SstMerge.top merge with
        | Some top when Bytes.compare bound (SstEntry.key top) > 0 -> false
        | _ -> true

    /// 部分読み走査をマスクに応じて開く。
    let private scanOfPending (startKey: byte array) (maskOpt: bool array option) (info: SstReadInfo) =
        match maskOpt with
        | None -> SstReader.rangeScanPartial startKey 0 info
        | Some mask when mask.Length = 0 -> SstReader.rangeScanPartialSkipped startKey 0 info
        | Some mask -> SstReader.rangeScanPartialMasked mask startKey 0 info

    /// 走査の先頭1件をマージへ登録する。
    let private insertFirstOf (index: int) (merge: SstMerge) (scan: SstScan) =
        match SstScan.next scan with
        | Ok None -> ret merge
        | Ok(Some(e, nxt)) -> ret (SstMerge.insert index e nxt merge)
        | Error e -> err e

    /// 読み取り情報にブロックキャッシュを紐づける。
    let private attachCache (cache: BlockCache option) (info: SstReadInfo) =
        match cache with
        | Some c -> { info with Cache = Some c }
        | None -> info

    /// 未オープンのファイルを開き、先頭1件をマージへ登録する。
    let private openPending
        (dir: string)
        (cache: BlockCache option)
        (startKey: byte array)
        (maskOpt: bool array option)
        (index: int)
        (f: FileMetaData)
        (merge: SstMerge)
        =
        FileMetaData.readInfo dir f
        |> Result.map (attachCache cache)
        >>= fun info -> scanOfPending startKey maskOpt info |> ret
        >>= insertFirstOf index merge

    /// 現在の最上位より小さいキー範囲のファイルを先に開く。
    [<TailCall>]
    let rec private prepareScan
        (dir: string)
        (cache: BlockCache option)
        (startKey: byte array)
        (maskOpt: bool array option)
        (merge: SstMerge)
        =
        function
        | [] -> ret (merge, [])
        | (index, bound, f) :: rest as pending ->
            if shouldOpenPending bound merge then
                match openPending dir cache startKey maskOpt index f merge with
                | Ok merge' -> prepareScan dir cache startKey maskOpt merge' rest
                | Error e -> err e
            else
                ret (merge, pending)

    /// 直前の出力と同じキーか。
    let private sameKeyAsEmitted (e: SstEntry) =
        function
        | Some k -> Bytes.compare k (SstEntry.key e) = 0
        | None -> false

    /// snapshotに対して可視かどうかを判定する。
    let private isVisibleEntry (e: SstEntry) =
        function
        | Some s -> SstEntry.seqNo e <= s
        | None -> true

    /// 同じキーか不可視なら読み飛ばす。
    let private shouldSkipOf (visible: uint64 option) (emitted: byte array option) (e: SstEntry) =
        sameKeyAsEmitted e emitted || not (isVisibleEntry e visible)

    /// 読み飛ばした後の状態。
    let private skippedState (remaining: (int * byte array * FileMetaData) list) (merge: SstMerge) (state: ScanState) =
        { state with
            Pending = remaining
            Merge = merge
        }

    /// 値があれば出力件数に数える。
    let private appendedOf (e: SstEntry) = (SstEntry.value e).IsSome

    /// 1件出力した後の状態。
    let private advancedState
        (remaining: (int * byte array * FileMetaData) list)
        (merge: SstMerge)
        (key: byte array)
        (appended: bool)
        (state: ScanState)
        =
        { state with
            Pending = remaining
            Merge = merge
            EmittedKey = Some key
            Count = if appended then state.Count + 1 else state.Count
        }

    /// マージから可視・最新・非tombstoneの1件を取り出す。
    let rec private stepScanState
        (dir: string)
        (cache: BlockCache option)
        (startKey: byte array)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        (state: ScanState)
        =
        if limitReachedOf limit state then
            closeScanState state
            ret None
        else
            match prepareScan dir cache startKey maskOpt state.Merge state.Pending with
            | Ok(ready, remaining) ->
                match SstMerge.next ready with
                | Ok None -> ret None
                | Ok(Some(e, merge')) ->
                    if shouldSkipOf visible state.EmittedKey e then
                        skippedState remaining merge' state
                        |> stepScanState dir cache startKey limit maskOpt visible
                    else
                        let appended = appendedOf e
                        let advanced = advancedState remaining merge' (SstEntry.key e) appended state

                        if appended then
                            Some(
                                e,
                                SstScan.ofState
                                    advanced
                                    (stepScanState dir cache startKey limit maskOpt visible)
                                    closeScanState
                            )
                            |> ret
                        else
                            stepScanState dir cache startKey limit maskOpt visible advanced
                | Error e -> err e
            | Error e -> err e

    /// ファイルの走査開始キーを、要求キーとの大きい方に取る。
    let private sourceBound (startKey: byte array) (f: FileMetaData) =
        if Bytes.compare f.Smallest startKey > 0 then
            f.Smallest
        else
            startKey

    /// 開始キー以降のファイルを、開始位置とともに列挙する。
    let private pendingFilesOf (startKey: byte array) (version: Version) (firstSource: int) =
        Version.allFiles version
        |> List.filter (fun f -> Bytes.compare f.Largest startKey >= 0)
        |> List.map (fun f -> sourceBound startKey f, f)
        |> List.sortWith (fun (a, _) (b, _) -> Bytes.compare a b)
        |> List.mapi (fun i (bound, f) -> i + firstSource, bound, f)

    /// memtableの行へ列マスクを適用した列挙を作る。
    let private maskedMemSeqOf (startKey: byte array) (maskOpt: bool array option) (mem: Memtable) =
        Memtable.rangeScan startKey 0 mem
        |> Seq.map (fun e ->
            let value =
                match maskOpt with
                | None -> e.Value
                | Some mask -> e.Value |> Option.map (SqlValue.maskRow mask)

            SstEntry.make e.Key e.SeqNo value)

    /// memtableの行をキー降順で列挙する（列マスク適用）。
    let private maskedMemSeqDescOf
        (startKey: byte array option)
        (endKey: byte array option)
        (maskOpt: bool array option)
        (mem: Memtable)
        =
        Memtable.rangeScanDesc startKey endKey 0 mem
        |> Seq.map (fun e ->
            let value =
                match maskOpt with
                | None -> e.Value
                | Some mask -> e.Value |> Option.map (SqlValue.maskRow mask)

            SstEntry.make e.Key e.SeqNo value)

    /// 行の列挙子から遅延走査を作る（終端で列挙子を閉じる）。
    [<TailCall>]
    let rec private pullFromEnumerator (e: System.Collections.Generic.IEnumerator<SstEntry>) =
        if e.MoveNext() then
            SstScan.emit (fun () -> pullFromEnumerator e) e.Current
        else
            (e :> System.IDisposable).Dispose() |> ignore
            SstScan.Empty

    /// 行列をSstScanに変換する。
    let private seqToScan (rows: SstEntry seq) =
        rows.GetEnumerator() |> pullFromEnumerator

    /// 複数memtableの昇順走査ソースを作る。
    let private memScansAscOf (startKey: byte array) (maskOpt: bool array option) (mems: Memtable list) =
        mems
        |> List.map (fun mem -> seqToScan (maskedMemSeqOf startKey maskOpt mem))
        |> Array.ofList

    /// 複数memtableの降順走査ソースを作る。
    let private memScansDescOf
        (startKey: byte array option)
        (endKey: byte array option)
        (maskOpt: bool array option)
        (mems: Memtable list)
        =
        mems
        |> List.map (fun mem -> seqToScan (maskedMemSeqDescOf startKey endKey maskOpt mem))

    /// 走査の初期状態。
    let private initialScanStateOf (pending: (int * byte array * FileMetaData) list) (merge: SstMerge) =
        {
            Pending = pending
            Merge = merge
            EmittedKey = None
            Count = 0
        }

    /// 範囲ルックアップ。
    /// キー昇順のpull（`SstScan`）を返す。
    /// `SstScan.next` を呼ぶまでSSTableのブロックを読まない。
    /// visibleがSome sのときはSeqNoがs以下の版を返す。
    /// limit > 0のときはlimit件を出力した時点で終端になる。
    /// 破損・欠落は、そのファイル・ブロックが必要になった `next` が `Error` を返す
    /// （呼び出し時点では検出しない。全件を読む演算子は最終結果を返す前に必ずErrorになる）。
    /// ヒープは1回だけ組み、以降は「取り出したソースの続きを戻す」だけにする
    /// （行ごとにソース列から作り直すとO(行数 × ファイル数logファイル数) になる）。
    /// マージとヒープは `SstMerge`（SstScan.fs）に集約する。
    let scanAtWithMemsWithCache
        (dir: string)
        (version: Version)
        (mems: Memtable list)
        (startKey: byte array)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        (cache: BlockCache option)
        =
        let memScans = memScansAscOf startKey maskOpt mems
        let pendingFiles = pendingFilesOf startKey version memScans.Length

        match SstMerge.ofScans memScans with
        | Error e -> err e
        | Ok merge ->
            SstScan.ofState
                (initialScanStateOf pendingFiles merge)
                (stepScanState dir cache startKey limit maskOpt visible)
                closeScanState
            |> ret

    /// 複数memtableをマージする範囲ルックアップ（キャッシュなし）。
    let scanAtWithMems
        (dir: string)
        (version: Version)
        (mems: Memtable list)
        (startKey: byte array)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        =
        scanAtWithMemsWithCache dir version mems startKey limit maskOpt visible None

    /// 範囲ルックアップ（単一memtable・キャッシュ付き）。
    let scanAtWithCache
        (dir: string)
        (version: Version)
        (mem: Memtable)
        (startKey: byte array)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        (cache: BlockCache option)
        =
        scanAtWithMemsWithCache dir version [ mem ] startKey limit maskOpt visible cache

    /// 範囲ルックアップ（キャッシュなし）。
    let scanAtWith
        (dir: string)
        (version: Version)
        (mem: Memtable)
        (startKey: byte array)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        =
        scanAtWithCache dir version mem startKey limit maskOpt visible None

    /// 逆順走査の状態。
    type private DescScanState = { Merge: SstMerge; Count: int }

    /// 逆順走査用にファイルを最大キーの降順で列挙する。
    let private pendingFilesDescOf (startKey: byte array option) (endKey: byte array option) (version: Version) =
        Version.allFiles version
        |> List.filter (fun f ->
            let belowLower =
                match startKey with
                | Some k -> Bytes.compare f.Largest k < 0
                | None -> false

            let aboveUpper =
                match endKey with
                | Some k -> Bytes.compare f.Smallest k > 0
                | None -> false

            not belowLower && not aboveUpper)
        |> List.sortWith (fun a b -> Bytes.compare b.Largest a.Largest)

    /// ファイルをキー降順で開く。
    let private scanOfPendingDesc
        (startKey: byte array option)
        (endKey: byte array option)
        (maskOpt: bool array option)
        (info: SstReadInfo)
        =
        match maskOpt with
        | None -> SstReader.rangeScanDescPartial startKey endKey info
        | Some mask when mask.Length = 0 -> SstReader.rangeScanDescPartialSkipped startKey endKey info
        | Some mask -> SstReader.rangeScanDescPartialMasked mask startKey endKey info

    /// 逆順マージの初期状態を作る（全ファイルを開く）。
    let private openDescSources
        (dir: string)
        (cache: BlockCache option)
        (startKey: byte array option)
        (endKey: byte array option)
        (maskOpt: bool array option)
        (mems: Memtable list)
        (files: FileMetaData list)
        =
        let memScans = memScansDescOf startKey endKey maskOpt mems

        files
        |> List.fold
            (fun acc f ->
                acc
                >>= fun scans ->
                    FileMetaData.readInfo dir f
                    |> Result.map (attachCache cache)
                    >>= fun info -> ret (scanOfPendingDesc startKey endKey maskOpt info :: scans))
            (ret (List.rev memScans))
        |> Result.map (List.rev >> Array.ofList)

    /// 可視な最新版を選ぶ（可視でなければNone）。
    let private betterVisible (visible: uint64 option) (best: SstEntry option) (candidate: SstEntry) =
        let visibleOk =
            match visible with
            | Some s -> SstEntry.seqNo candidate <= s
            | None -> true

        if not visibleOk then
            best
        else
            match best with
            | Some b when SstEntry.seqNo b >= SstEntry.seqNo candidate ->
                if SstEntry.seqNo b = SstEntry.seqNo candidate && (SstEntry.value b).IsNone then
                    Some candidate
                else
                    best
            | _ -> Some candidate

    /// 同じキーのエントリをすべて取り出し、可視な最新版を返す。
    [<TailCall>]
    let rec private drainKey (key: byte array) (visible: uint64 option) (best: SstEntry option) (merge: SstMerge) =
        match SstMerge.top merge with
        | Some top when Bytes.compare (SstEntry.key top) key = 0 ->
            match SstMerge.next merge with
            | Error e -> Error e
            | Ok(Some(entry, rest)) -> drainKey key visible (betterVisible visible best entry) rest
            | Ok None -> Ok(best, SstMerge.EmptyDesc)
        | _ -> Ok(best, merge)

    /// 逆順マージを閉じる。
    let private closeDescState (state: DescScanState) = SstMerge.dispose state.Merge

    /// 逆順の1件を取り出す。
    let rec private stepScanDesc
        (startKey: byte array option)
        (limit: int)
        (visible: uint64 option)
        (state: DescScanState)
        =
        if limit > 0 && state.Count >= limit then
            closeDescState state
            ret None
        else
            match SstMerge.next state.Merge with
            | Error e -> err e
            | Ok None -> ret None
            | Ok(Some(first, rest)) ->
                let key = SstEntry.key first

                let belowLower =
                    match startKey with
                    | Some k -> Bytes.compare key k < 0
                    | None -> false

                if belowLower then
                    SstMerge.dispose rest
                    ret None
                else
                    match drainKey key visible (betterVisible visible None first) rest with
                    | Error e -> err e
                    | Ok(best, merge') ->
                        let emitted =
                            match best with
                            | Some e when (SstEntry.value e).IsSome -> Some e
                            | _ -> None

                        match emitted with
                        | Some e ->
                            let advanced =
                                {
                                    Merge = merge'
                                    Count = state.Count + 1
                                }

                            ret (Some(e, SstScan.ofState advanced (stepScanDesc startKey limit visible) closeDescState))
                        | None -> stepScanDesc startKey limit visible { Merge = merge'; Count = state.Count }

    /// `[startKey, endKey]` をキー降順に走査する。
    /// 同一キーは1行にまとめ、可視な最新版がtombstoneならそのキーを出さない。
    let scanDescAtWithMemsWithCache
        (dir: string)
        (version: Version)
        (mems: Memtable list)
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        (cache: BlockCache option)
        =
        let files = pendingFilesDescOf startKey endKey version

        openDescSources dir cache startKey endKey maskOpt mems files
        >>= fun scans ->
            SstMerge.ofScansDesc scans
            >>= fun merge ->
                match SstMerge.top merge with
                | None -> ret SstScan.Empty
                | Some _ ->
                    ret (
                        SstScan.ofState { Merge = merge; Count = 0 } (stepScanDesc startKey limit visible) (fun state ->
                            SstMerge.dispose state.Merge)
                    )

    /// 複数memtableをマージする逆順ルックアップ（キャッシュなし）。
    let scanDescAtWithMems
        (dir: string)
        (version: Version)
        (mems: Memtable list)
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        =
        scanDescAtWithMemsWithCache dir version mems startKey endKey limit maskOpt visible None

    /// 逆順の範囲ルックアップ（単一memtable・キャッシュ付き）。
    let scanDescAtWithCache
        (dir: string)
        (version: Version)
        (mem: Memtable)
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        (cache: BlockCache option)
        =
        scanDescAtWithMemsWithCache dir version [ mem ] startKey endKey limit maskOpt visible cache

    /// 逆順の範囲ルックアップ（キャッシュなし）。
    let scanDescAtWith
        (dir: string)
        (version: Version)
        (mem: Memtable)
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (maskOpt: bool array option)
        (visible: uint64 option)
        =
        scanDescAtWithCache dir version mem startKey endKey limit maskOpt visible None
