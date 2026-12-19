// ===========================================================================
// OpsDistinct — DISTINCT。
// 依存: Bytes / DbError / DbResult / ExtSort / KeyBuilder / MemoryBudget / Op / Spill / SpillRun / SqlValue / SqlValueCompare / ValueCodec
// ===========================================================================

namespace RykDb.Core

module internal OpsDistinct =
    /// パーティション状態（キー + 畳んだ行）の辞書エントリ1件あたりの上乗せ。
    [<Literal>]
    let private PartitionStateOverheadBytes = 64L

    /// DISTINCTの符号化キー。
    let private distinctEncode (row: Row) =
        match KeyBuilder.ofValues (Array.map SqlValueCompare.keyNormalize row) with
        | Error e -> DbErr e
        | Ok key -> DbOk key

    /// 退避済みキーのマーカー行を作る。
    let private distinctMarkerRowOf (k: byte array) =
        [| SqlValue.Blob k; SqlValue.Int System.Int64.MinValue |]

    /// 退避済みキーのマーカー行を1つ書き出す。
    let private distinctMarker (writer: SpillRun.PartitionWriter) (k: byte array) =
        writer.Write(SpillRun.partitionOfKey 0UL k, distinctMarkerRowOf k)

    /// 退避済みキーのマーカーをすべて書き出す。
    let private distinctWriteMarkers
        (writer: SpillRun.PartitionWriter)
        (seen: System.Collections.Generic.HashSet<byte array>)
        =
        (ret (), seen)
        ||> Seq.fold (fun acc k -> acc >>= fun () -> distinctMarker writer k)

    /// DISTINCTの退避行に連番を付ける。
    let private distinctFrame (s: int64) (r: Row) = Array.append [| SqlValue.Int s |] r

    /// 現在行と残りをパーティションへ書き出す。
    let private distinctWriteExternal
        (writer: SpillRun.PartitionWriter)
        (seen: System.Collections.Generic.HashSet<byte array>)
        (seq: int64)
        (row: Row)
        (key: byte array)
        (rest: Op)
        =
        distinctWriteMarkers writer seen
        >>= fun () -> writer.Write(SpillRun.partitionOfKey 0UL key, distinctFrame seq row)
        >>= fun () -> Spill.fillPartitions writer (distinctEncode >> DbResult.toResult) distinctFrame (seq + 1L) rest

    /// 書き込み失敗時に退避ライターを破棄する。
    let private distinctAbandon (writer: SpillRun.PartitionWriter) (e: DbError) =
        writer.Abandon()
        err e

    /// 退避ライターを閉じる（失敗時は破棄）。
    let private distinctCloseWriter (writer: SpillRun.PartitionWriter) =
        match writer.Close() with
        | Error e -> distinctAbandon writer e
        | Ok() -> ret ()

    /// DISTINCTの退避行から本体の行を取り出す。
    let private distinctRowOfFrame (f: Row) = Array.sub f 1 (f.Length - 1)

    /// DISTINCTの退避行からキーを取り出す。
    let private distinctKeyOfFrame (f: Row) =
        match f.[0] with
        | SqlValue.Blob b -> ret b
        | SqlValue.Int _ -> distinctEncode (distinctRowOfFrame f) |> DbResult.toResult
        | _ -> err (DbError.internalError "DISTINCTの退避行が不正です")

    /// DISTINCTのパーティション状態の初期値。
    let private distinctSeed () =
        struct (System.Int64.MaxValue, Array.empty<SqlValue>)

    /// 退避済みキーのマーカーを畳み込む。
    let private distinctAddMarker () =
        ret struct (System.Int64.MinValue, [||])

    /// 連番付きの行を畳み込み、最小連番だけを残す。
    let private distinctAddFrame struct (best: int64, bestRow: Row) (s: int64) (r: Row) =
        if s < best then
            ret struct (s, r)
        else
            ret struct (best, bestRow)

    /// DISTINCTのパーティション状態に1行を畳み込む。
    let private distinctAddOne struct (best: int64, bestRow: Row) (f: Row) =
        match f.[0] with
        | SqlValue.Blob _ -> distinctAddMarker ()
        | SqlValue.Int s -> distinctAddFrame struct (best, bestRow) s (distinctRowOfFrame f)
        | _ -> err (DbError.internalError "DISTINCTの退避行が不正です")

    /// DISTINCTのパーティション状態のバイト数。
    let private distinctStateBytes struct (_, r: Row) =
        int64 (ValueCodec.managedRowBytes r) + PartitionStateOverheadBytes

    /// DISTINCTのパーティション状態を出力行へ変換する。
    let private distinctEmitOne struct (best: int64, r: Row) =
        if best = System.Int64.MinValue then
            ret None
        else
            ret (Some(distinctFrame best r))

    /// DISTINCTの退避行を連番で比較する。
    let private compareDistinctSeq (a: Row) (b: Row) =
        match a.[0], b.[0] with
        | SqlValue.Int x, SqlValue.Int y -> compare x y
        | _ -> 0

    /// 退避パーティションをキーごとに畳み込む。
    let private distinctGroupExternal (budget: MemoryBudget) (stamp: string) (writer: SpillRun.PartitionWriter) =
        Spill.groupPartitions
            budget
            stamp
            distinctKeyOfFrame
            distinctSeed
            distinctAddOne
            distinctStateBytes
            distinctEmitOne
            []
            (writer.Paths |> Array.toList)

    /// 畳み込んだ退避行を連番順へ並べ、連番列を落とす。
    let private distinctSortFrames (budget: MemoryBudget) (rows: Op) =
        ExtSort.sortRows budget () (fun () _ -> DbOk()) compareDistinctSeq rows
        |> Result.map (Op.map (fun f -> DbOk(distinctRowOfFrame f)))

    /// メモリ上限を超えた分をパーティションへ退避してグループ化する。
    let private distinctExternalize
        (budget: MemoryBudget)
        (seen: System.Collections.Generic.HashSet<byte array>)
        (seq: int64)
        (row: Row)
        (key: byte array)
        (rest: Op)
        =
        let stamp = System.Guid.NewGuid().ToString "N"

        SpillRun.openPartitions budget.Directory stamp 0 SpillRun.Partitions
        >>= fun writer ->
            match distinctWriteExternal writer seen seq row key rest with
            | Error e -> distinctAbandon writer e
            | Ok _ ->
                match distinctCloseWriter writer with
                | Error e -> err e
                | Ok() -> distinctGroupExternal budget stamp writer >>= distinctSortFrames budget

    /// 行の概算バイト数。
    let private distinctRowSizeOf (row: Row) =
        int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

    /// 使用バイト数が上限を超えるか。
    let private distinctExceeded (budget: MemoryBudget) (used: int64) (size: int64) =
        MemoryBudget.exceeded (budget.Work, used + size)

    /// 新規キーを登録して使用量と連番を進める。
    let private distinctAdvance
        (seen: System.Collections.Generic.HashSet<byte array>)
        (key: byte array)
        (used: int64)
        (seq: int64)
        (size: int64)
        =
        seen.Add key |> ignore
        used + size, seq + 1L

    /// DISTINCTのストリーミング本体（使用バイト数と連番を明示する）。
    let rec private distinctProbe
        (budget: MemoryBudget)
        (seen: System.Collections.Generic.HashSet<byte array>)
        (used: int64)
        (seq: int64)
        (cur: Op)
        =
        Op.compute (fun () ->
            match Op.next cur with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpRow(row, nxt) ->
                match distinctEncode row with
                | DbErr e -> OpStep.OpError e
                | DbOk key ->
                    if seen.Contains key then
                        Op.next (distinctProbe budget seen used seq nxt)
                    else
                        let size = distinctRowSizeOf row

                        if distinctExceeded budget used size then
                            match distinctExternalize budget seen seq row key nxt with
                            | Error e -> OpStep.OpError e
                            | Ok op -> Op.next op
                        else
                            let used', seq' = distinctAdvance seen key used seq size
                            OpStep.OpRow(row, distinctProbe budget seen used' seq' nxt))

    /// 呼び出しごとの新規キー集合を作る。
    let private distinctNewSeen () =
        System.Collections.Generic.HashSet<byte array> HashIdentity.Structural

    /// 重複除去。
    /// 最初に現れた順序を保つ（SQLのDISTINCT）。
    /// <remarks>
    /// 上限内は符号化キーの `HashSet` でストリーミングし、
    /// 超えたら (連番, 行) をパーティションへ退避し、
    /// キーごとに最小連番の行だけを残して連番順に並べ直す（出現順を保つ）。
    /// 既に出した行はマーカー（`Blob` キー + `Int64.MinValue`）で伝える。
    /// `seen` は呼び出しごとに作る（クエリ間で共有すると後続クエリの行まで重複扱いになる）。
    /// `probe` は `Op.compute` の継続内の再帰で1行ごとに1段だけ進む。
    /// </remarks>
    let distinct (budget: MemoryBudget) (src: Op) =
        distinctProbe budget (distinctNewSeen ()) 0L 0L src

    /// 入力が全列昇順に並んでいるときの重複除去。
    /// 隣接行の符号化キーを比べるだけでよいので、HashSetと退避を使わない。
    /// キー順が崩れていると重複が残るため、呼び出し側が順序を保証すること。
    let rec private distinctOrderedLoop (previous: byte array option) (cur: Op) =
        Op.compute (fun () ->
            match Op.next cur with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpRow(row, nxt) ->
                match distinctEncode row with
                | DbErr e -> OpStep.OpError e
                | DbOk key ->
                    match previous with
                    | Some p when Bytes.compare p key = 0 -> Op.next (distinctOrderedLoop (Some key) nxt)
                    | _ -> OpStep.OpRow(row, distinctOrderedLoop (Some key) nxt))

    /// 順序付き入力の重複除去。
    let distinctOrdered = distinctOrderedLoop None
