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
    /// 昇順走査の固定設定（走査中は不変）。
    type private ScanConfig =
        {
            Dir: string
            Cache: BlockCache option
            StartKey: byte array
            Limit: int
            MaskOpt: Mask option
            Visible: uint64 option
        }

    type private ScanState =
        {
            /// 開き直しに使う固定設定
            Config: ScanConfig
            /// まだ開いていないファイル（最小キー昇順）
            Pending: (int * byte array * FileMetaData) list
            /// 現在のk-way merge
            Merge: SstMerge
            /// 直前に出力したキー（同じキーの古い版を読み飛ばす。未出力はValueNone）
            EmittedKey: byte array voption
            /// 出力済みの件数（limit用。tombstoneは数えない）
            Count: int
        }

    /// 走査が持つマージのソースを閉じる。
    let private closeScanStateObj (stateObj: obj) =
        let state = unbox<ScanState> stateObj
        SstMerge.dispose state.Merge

    /// limitに達したか。
    let private limitReachedOf (state: ScanState) =
        state.Config.Limit > 0 && state.Count >= state.Config.Limit

    /// このファイルを先に開くか（現在の最上位より小さいキー範囲なら待つ）。
    let private shouldOpenPending (bound: byte array) (merge: SstMerge) =
        match SstMerge.top merge with
        | Some top when Bytes.compare bound (SstEntry.key top) > 0 -> false
        | _ -> true

    /// 部分読み走査をマスクに応じて開く。
    let private scanOfPending (startKey: byte array) (maskOpt: Mask option) (info: SstReadInfo) =
        match maskOpt with
        | Some mask when mask.Length = 0 -> SstRange.rangeScanPartialSkipped startKey 0 info
        | Some mask -> SstRange.rangeScanPartialMasked mask startKey 0 info
        | None -> SstRange.rangeScanPartial startKey 0 info

    /// 走査の先頭チャンクをマージへ登録する。
    let private insertFirstOf (index: int) (merge: SstMerge) (scan: SstScan) = SstMerge.insertScan index scan merge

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
        (maskOpt: Mask option)
        (index: int)
        (f: FileMetaData)
        (merge: SstMerge)
        =
        FileMetaData.readInfo dir f
        |> Result.map (attachCache cache)
        >>= fun info -> scanOfPending startKey maskOpt info |> ret
        >>= insertFirstOf index merge

    /// ファイルを開く準備の結果（割当なしで返す）。
    [<Struct; NoEquality; NoComparison>]
    type private PrepareStep =
        | PrepareDone of SstMerge * (int * byte array * FileMetaData) list
        | PrepareError of DbError

    /// 現在の最上位より小さいキー範囲のファイルを先に開く。
    [<TailCall>]
    let rec private prepareScan
        (dir: string)
        (cache: BlockCache option)
        (startKey: byte array)
        (maskOpt: Mask option)
        (merge: SstMerge)
        =
        function
        | [] -> PrepareDone(merge, [])
        | (index, bound, f) :: rest as pending ->
            if shouldOpenPending bound merge then
                match openPending dir cache startKey maskOpt index f merge with
                | Ok merge' -> prepareScan dir cache startKey maskOpt merge' rest
                | Error e -> PrepareError e
            else
                PrepareDone(merge, pending)

    /// 直前の出力と同じキーか。
    let private sameKeyAsEmitted (e: SstEntry) (emitted: byte array voption) =
        match emitted with
        | ValueSome key -> Bytes.compare key (SstEntry.key e) = 0
        | ValueNone -> false

    /// snapshotに対して可視かどうかを判定する。
    let private isVisibleEntry (e: SstEntry) =
        function
        | Some s -> SstEntry.seqNo e <= s
        | None -> true

    /// 同じキーか不可視なら読み飛ばす。
    let private shouldSkipOf (visible: uint64 option) (emitted: byte array voption) (e: SstEntry) =
        sameKeyAsEmitted e emitted || not (isVisibleEntry e visible)

    /// 値があれば出力件数に数える。
    let private appendedOf (e: SstEntry) = (SstEntry.value e).IsSome

    /// 単一ソース走査の状態。
    /// メモリテーブルが空でファイルが1本のときはk-way mergeを使わず直接引く。
    type private SingleScanState =
        /// まだファイルを開いていない（最初のnextで開く）。
        | SinglePending of ScanConfig * FileMetaData
        /// ファイルを開き、先頭から読んでいる状態。
        | SingleActive of ScanConfig * SstScan * byte array voption * int

    /// 単一ソース走査のストリームを閉じる。
    let private closeSingleScanStateObj (stateObj: obj) =
        match unbox<SingleScanState> stateObj with
        | SinglePending _ -> ()
        | SingleActive(_, scan, _, _) -> SstScan.dispose scan

    /// チャンクの全エントリがそのまま出力できるか（重複・不可視・tombstoneが無い）。
    [<TailCall>]
    let rec private singleChunkAllEmitted
        (visible: uint64 option)
        (emittedKey: byte array voption)
        (entries: SstEntry array)
        (i: int)
        (stop: int)
        =
        if i >= stop then
            true
        else
            let e = entries.[i]

            if shouldSkipOf visible emittedKey e || not (appendedOf e) then
                false
            else
                singleChunkAllEmitted visible (ValueSome(SstEntry.key e)) entries (i + 1) stop

    /// チャンクから出力するエントリを順に選ぶ（フィルタが必要なときだけ使う）。
    /// 戻り値は（新しいemittedKey, 新しいcount, 出力エントリの逆順リスト）。
    [<TailCall>]
    let rec private collectSingleChunk
        (visible: uint64 option)
        (limit: int)
        (entries: SstEntry array)
        (i: int)
        (stop: int)
        (emittedKey: byte array voption)
        (count: int)
        (acc: SstEntry list)
        =
        if i >= stop || limit > 0 && count >= limit then
            emittedKey, count, acc
        else
            let e = entries.[i]
            let next = i + 1

            if shouldSkipOf visible emittedKey e then
                collectSingleChunk visible limit entries next stop emittedKey count acc
            else
                let key = ValueSome(SstEntry.key e)

                if appendedOf e then
                    collectSingleChunk visible limit entries next stop key (count + 1) (e :: acc)
                else
                    collectSingleChunk visible limit entries next stop key count acc

    /// 単一ソース走査から可視・最新・非tombstoneのチャンクを取り出す。
    let rec private stepSingleScanState (stateObj: obj) =
        match unbox<SingleScanState> stateObj with
        | SinglePending(cfg, f) ->
            match FileMetaData.readInfo cfg.Dir f with
            | Ok info ->
                let scan = scanOfPending cfg.StartKey cfg.MaskOpt (attachCache cfg.Cache info)
                stepSingleScanState (box (SingleActive(cfg, scan, ValueNone, 0)))
            | Error e -> SstStepError e
        | SingleActive(cfg, scan, emittedKey, count) ->
            if cfg.Limit > 0 && count >= cfg.Limit then
                SstScan.dispose scan
                SstStepDone
            else
                match SstScan.nextStep scan with
                | SstStepEntries(entries, start, stop0, rest) ->
                    let stop =
                        if cfg.Limit > 0 then
                            min stop0 (start + (cfg.Limit - count))
                        else
                            stop0

                    if start >= stop then
                        SstScan.dispose rest
                        SstStepDone
                    elif singleChunkAllEmitted cfg.Visible emittedKey entries start stop then
                        let advanced =
                            SingleActive(cfg, rest, ValueSome(SstEntry.key entries.[stop - 1]), count + (stop - start))

                        SstStepEntries(
                            entries,
                            start,
                            stop,
                            SstScan.ofObjState (box advanced) stepSingleScanState closeSingleScanStateObj
                        )
                    else
                        let key2, count2, acc =
                            collectSingleChunk cfg.Visible cfg.Limit entries start stop emittedKey count []

                        let advanced = SingleActive(cfg, rest, key2, count2)

                        if List.isEmpty acc then
                            stepSingleScanState (box advanced)
                        else
                            let out = acc |> List.rev |> List.toArray

                            SstStepEntries(
                                out,
                                0,
                                out.Length,
                                SstScan.ofObjState (box advanced) stepSingleScanState closeSingleScanStateObj
                            )
                | SstStepDone -> SstStepDone
                | SstStepError e -> SstStepError e

    /// マージ経路で1チャンクに溜める最大件数。
    [<Literal>]
    let private MergeChunkEntries = 32

    /// マージから次のチャンクを作る。
    /// 出力できるエントリが溜まるか、終端・limitに達するまで `SstMerge.next` を引く。
    [<TailCall>]
    let rec private buildMergeChunk
        (cfg: ScanConfig)
        (merge: SstMerge)
        (pending: (int * byte array * FileMetaData) list)
        (emittedKey: byte array voption)
        (count: int)
        (acc: SstEntry list)
        (room: int)
        =
        if room <= 0 || cfg.Limit > 0 && count >= cfg.Limit then
            ret (merge, pending, emittedKey, count, acc)
        else
            match prepareScan cfg.Dir cfg.Cache cfg.StartKey cfg.MaskOpt merge pending with
            | PrepareDone(ready, remaining) ->
                match SstMerge.next ready with
                | SstMergeEntry(e, merge') ->
                    if shouldSkipOf cfg.Visible emittedKey e then
                        buildMergeChunk cfg merge' remaining emittedKey count acc room
                    else
                        let key = ValueSome(SstEntry.key e)

                        if appendedOf e then
                            buildMergeChunk cfg merge' remaining key (count + 1) (e :: acc) (room - 1)
                        else
                            buildMergeChunk cfg merge' remaining key count acc room
                | SstMergeDone -> ret (ready, remaining, emittedKey, count, acc)
                | SstMergeError e -> err e
            | PrepareError e -> err e

    /// マージから可視・最新・非tombstoneのチャンクを取り出す。
    let rec private stepScanState (stateObj: obj) =
        let state = unbox<ScanState> stateObj
        let cfg = state.Config

        if limitReachedOf state then
            closeScanStateObj state
            SstStepDone
        else
            match buildMergeChunk cfg state.Merge state.Pending state.EmittedKey state.Count [] MergeChunkEntries with
            | Ok(merge', pending, emittedKey, count, acc) ->
                if List.isEmpty acc then
                    SstStepDone
                else
                    let out = acc |> List.rev |> List.toArray

                    let advanced =
                        { state with
                            Pending = pending
                            Merge = merge'
                            EmittedKey = emittedKey
                            Count = count
                        }

                    SstStepEntries(
                        out,
                        0,
                        out.Length,
                        SstScan.ofObjState (box advanced) stepScanState closeScanStateObj
                    )
            | Error e -> SstStepError e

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

    /// memtable走査の終端処理（資源を持たない）。
    let private memScanClose (_: obj) = ()

    /// memtableの走査状態を1段進め、SstStepへ変換する。
    /// 自分自身は継続の値として埋め込むだけで再帰呼び出ししない
    /// （次行は次の `nextStep` 呼び出しで1段だけ進むためスタックは積まれない）。
    let rec private memScanStep (stateObj: obj) =
        match Memtable.nextRangeScan (unbox<MemScanState> stateObj) with
        | MemScanEntry(e, next) ->
            SstStepEntries(
                [| SstEntry.make e.Key e.SeqNo e.Value |],
                0,
                1,
                SstScan.ofObjState (box next) memScanStep memScanClose
            )
        | MemScanDone -> SstStepDone

    /// memtableの昇順走査をSstScanにする。
    let private memScanOf (startKey: byte array) (maskOpt: Mask option) (mem: Memtable) =
        SstScan.ofObjState (box (Memtable.startRangeScan startKey 0 maskOpt mem)) memScanStep memScanClose

    /// memtableの降順走査をSstScanにする。
    let private memScanDescOf
        (startKey: byte array option)
        (endKey: byte array option)
        (maskOpt: Mask option)
        (mem: Memtable)
        =
        SstScan.ofObjState (box (Memtable.startRangeScanDesc startKey endKey 0 maskOpt mem)) memScanStep memScanClose

    /// 複数memtableの昇順走査ソースを作る。
    let private memScansAscOf (startKey: byte array) (maskOpt: Mask option) (mems: Memtable list) =
        mems |> List.map (fun mem -> memScanOf startKey maskOpt mem) |> Array.ofList

    /// 複数memtableの降順走査ソースを作る。
    let private memScansDescOf
        (startKey: byte array option)
        (endKey: byte array option)
        (maskOpt: Mask option)
        (mems: Memtable list)
        =
        mems |> List.map (fun mem -> memScanDescOf startKey endKey maskOpt mem)

    /// 走査の初期状態。
    let private initialScanStateOf
        (config: ScanConfig)
        (pending: (int * byte array * FileMetaData) list)
        (merge: SstMerge)
        =
        {
            Config = config
            Pending = pending
            Merge = merge
            EmittedKey = ValueNone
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
        (maskOpt: Mask option)
        (visible: uint64 option)
        (cache: BlockCache option)
        =
        let memEmpty = List.forall Memtable.isEmpty mems
        let pendingFiles = pendingFilesOf startKey version (List.length mems)

        let config =
            {
                Dir = dir
                Cache = cache
                StartKey = startKey
                Limit = limit
                MaskOpt = maskOpt
                Visible = visible
            }

        match memEmpty, pendingFiles with
        | true, [ _, _, f ] ->
            SstScan.ofObjState (box (SinglePending(config, f))) stepSingleScanState closeSingleScanStateObj
            |> ret
        | _ ->
            memScansAscOf startKey maskOpt mems
            |> SstMerge.ofScans
            >>= fun merge ->
                SstScan.ofObjState (box (initialScanStateOf config pendingFiles merge)) stepScanState closeScanStateObj
                |> ret

    /// 逆順走査の固定設定（走査中は不変）。
    type private DescScanConfig =
        {
            StartKey: byte array option
            Limit: int
            Visible: uint64 option
        }

    /// 逆順走査の状態。
    type private DescScanState =
        {
            Config: DescScanConfig
            Merge: SstMerge
            Count: int
        }

    /// 逆順走査用にファイルを最大キーの降順で列挙する。
    let private pendingFilesDescOf (startKey: byte array option) (endKey: byte array option) (version: Version) =
        Version.allFiles version
        |> List.filter (fun f ->
            not (startKey |> Option.exists (fun k -> Bytes.compare f.Largest k < 0))
            && not (endKey |> Option.exists (fun k -> Bytes.compare f.Smallest k > 0)))
        |> List.sortWith (fun a b -> Bytes.compare b.Largest a.Largest)

    /// ファイルをキー降順で開く。
    let private scanOfPendingDesc
        (startKey: byte array option)
        (endKey: byte array option)
        (maskOpt: Mask option)
        (info: SstReadInfo)
        =
        match maskOpt with
        | Some mask when mask.Length = 0 -> SstRange.rangeScanDescPartialSkipped startKey endKey info
        | Some mask -> SstRange.rangeScanDescPartialMasked mask startKey endKey info
        | None -> SstRange.rangeScanDescPartial startKey endKey info

    /// 逆順マージの初期状態を作る（全ファイルを開く）。
    let private openDescSources
        (dir: string)
        (cache: BlockCache option)
        (startKey: byte array option)
        (endKey: byte array option)
        (maskOpt: Mask option)
        (mems: Memtable list)
        (files: FileMetaData list)
        =
        let memScans = memScansDescOf startKey endKey maskOpt mems |> List.rev

        files
        |> List.fold
            (fun acc f ->
                acc
                >>= fun scans ->
                    FileMetaData.readInfo dir f
                    |> Result.map (attachCache cache)
                    >>= fun info -> ret (scanOfPendingDesc startKey endKey maskOpt info :: scans))
            (ret memScans)
        |> Result.map (List.rev >> Array.ofList)

    /// 可視な最新版を選ぶ（可視でなければNone）。
    let private betterVisible (visible: uint64 option) (best: SstEntry option) (candidate: SstEntry) =
        if not (visible |> Option.forall (fun s -> SstEntry.seqNo candidate <= s)) then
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
            | SstMergeEntry(entry, rest) -> drainKey key visible (betterVisible visible best entry) rest
            | SstMergeDone -> ret (best, SstMerge.EmptyDesc)
            | SstMergeError e -> err e
        | _ -> ret (best, merge)

    /// 逆順マージを閉じる。
    let private closeDescStateObj (stateObj: obj) =
        let state = unbox<DescScanState> stateObj
        SstMerge.dispose state.Merge

    /// 逆順の1件を取り出す。
    let rec private stepScanDesc (stateObj: obj) =
        let state = unbox<DescScanState> stateObj
        let cfg = state.Config

        if cfg.Limit > 0 && state.Count >= cfg.Limit then
            closeDescStateObj state
            SstStepDone
        else
            match SstMerge.next state.Merge with
            | SstMergeEntry(first, rest) ->
                let key = SstEntry.key first

                if cfg.StartKey |> Option.exists (fun k -> Bytes.compare key k < 0) then
                    SstMerge.dispose rest
                    SstStepDone
                else
                    match drainKey key cfg.Visible (betterVisible cfg.Visible None first) rest with
                    | Ok(best, merge') ->
                        let emitted =
                            match best with
                            | Some e when (SstEntry.value e).IsSome -> Some e
                            | _ -> None

                        match emitted with
                        | Some e ->
                            let advanced =
                                {
                                    Config = cfg
                                    Merge = merge'
                                    Count = state.Count + 1
                                }

                            SstStepEntries(
                                [| e |],
                                0,
                                1,
                                SstScan.ofObjState (box advanced) stepScanDesc closeDescStateObj
                            )
                        | None ->
                            stepScanDesc (
                                box
                                    {
                                        Config = cfg
                                        Merge = merge'
                                        Count = state.Count
                                    }
                            )
                    | Error e -> SstStepError e
            | SstMergeDone -> SstStepDone
            | SstMergeError e -> SstStepError e

    /// `[startKey, endKey]` をキー降順に走査する。
    /// 同一キーは1行にまとめ、可視な最新版がtombstoneならそのキーを出さない。
    let scanDescAtWithMemsWithCache
        (dir: string)
        (version: Version)
        (mems: Memtable list)
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (maskOpt: Mask option)
        (visible: uint64 option)
        (cache: BlockCache option)
        =
        pendingFilesDescOf startKey endKey version
        |> openDescSources dir cache startKey endKey maskOpt mems
        >>= fun scans ->
            SstMerge.ofScansDesc scans
            >>= fun merge ->
                match SstMerge.top merge with
                | Some _ ->
                    let config =
                        {
                            StartKey = startKey
                            Limit = limit
                            Visible = visible
                        }

                    SstScan.ofObjState
                        (box
                            {
                                Config = config
                                Merge = merge
                                Count = 0
                            })
                        stepScanDesc
                        closeDescStateObj
                    |> ret
                | None -> ret SstScan.Empty
