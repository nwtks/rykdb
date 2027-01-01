// ===========================================================================
// OpsJoinHashSpill — ハッシュ結合の退避（初期パーティション分割・spool登録・salt付き再分割）。
// 依存: DbError / JoinKeyCodec / MemoryBudget / Op / OpsJoinHashTypes / SpillPartition / SpillSpool / ValueCodec
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinHashSpill =
    /// 再分割の深さ上限。
    [<Literal>]
    let private MaxPartitionDepth = 4

    /// 再分割の総数の上限（1回で両側16本ずつ作る）。
    [<Literal>]
    let private MaxPartitionSplits = 128

    /// メモリ上のバケットをPartitionWriterへ書き出す。
    let private writeBucketsOf (writer: PartitionWriter) (buckets: Row list array) =
        buckets
        |> Array.mapi (fun i rows ->
            rows
            |> List.rev
            |> List.fold (fun acc r -> acc >>= fun () -> writer.Write(i, r)) (OkUnit))
        |> Array.fold (fun acc step -> acc >>= fun () -> step) (OkUnit)

    /// PartitionWriterを閉じ、失敗時はabandonする。
    let private closePartitionsOf (writer: PartitionWriter) =
        match writer.Close() with
        | Ok() -> OkUnit
        | Error e ->
            writer.Abandon()
            err e

    /// 退避したspoolをスコープへ登録して台帳に積む。
    let private hashRegister (run: HashJoinRun) (spool: RowSpool) =
        SpillSpool.registerSpool run.Context.Budget.Scope spool
        run.Spools.Add spool
        spool

    /// 書き出したパーティションのspoolを作業スコープへ登録する。
    let private registerPartitionSpools (run: HashJoinRun) (writer: PartitionWriter) =
        writer.Paths
        |> Array.mapi (fun i p -> hashRegister run (RowSpool.Disk([ p ], writer.Counts.[i], writer.BytesWritten.[i])))

    /// 作業メモリを超えた左のバケットをパーティションへ書き出し、残りを同じ分割へ流す。
    let private spillLeftBuckets (run: HashJoinRun) (buckets: Row list array) (row: Row) (nxt: Op) =
        SpillPartition.openPartitions run.Context.Budget.Directory run.Stamp 0 SpillPartition.Partitions
        >>= fun writer ->
            let written = writeBucketsOf writer buckets

            match written with
            | Ok() ->
                match
                    SpillPartition.fillPartitions
                        writer
                        (JoinKeyCodec.encodePlanKey run.LeftKey)
                        (fun _ row -> row)
                        0L
                        (Op.emit row nxt)
                with
                | Ok _ -> closePartitionsOf writer >>= fun () -> registerPartitionSpools run writer |> ret
                | Error e ->
                    writer.Abandon()
                    err e
            | Error e ->
                writer.Abandon()
                err e

    /// メモリ上のバケットをMemory spoolへ変換する。
    let private memorySpoolsOf (buckets: Row list array) =
        buckets
        |> Array.map (fun rows -> RowSpool.Memory(List.rev rows |> List.toArray))

    /// 行の概算バイト数。
    let private rowBytesOf (row: Row) =
        int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

    /// 左側をメモリバケットへ溜め、上限超過時はspoolへ書き出す。
    [<TailCall>]
    let rec private hashPartitionLeftGather (run: HashJoinRun) (buckets: Row list array) (used: int64) (cur: Op) =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> memorySpoolsOf buckets |> ret
        | OpStep.OpRow(row, nxt) ->
            match JoinKeyCodec.encodePlanKey run.LeftKey row with
            | Ok key ->
                let size = rowBytesOf row

                if MemoryBudget.exceeded (run.Context.Budget.Work, used + size) then
                    spillLeftBuckets run buckets row nxt
                else
                    let p = SpillPartition.partitionOfKey 0UL key
                    buckets.[p] <- row :: buckets.[p]
                    hashPartitionLeftGather run buckets (used + size) nxt
            | Error e -> err e

    /// 左側をパーティションへ分割する。
    /// まずメモリ上の16バケットへ溜め、作業メモリに収まればrunを作らずに返す。
    /// 超えた時点で溜めた行を `PartitionWriter` へ書き出し、残りを既存経路で分割する
    /// （`Op` はone-shotなので、事前判定のために読み切ってからやり直すことはできない）。
    let hashPartitionLeft (run: HashJoinRun) (src: Op) =
        let buckets = Array.init SpillPartition.Partitions (fun _ -> [])
        hashPartitionLeftGather run buckets 0L src

    /// 片側をパーティションへ分割し、spoolとして登録する。
    let hashPartitionSide (run: HashJoinRun) (serial: int) (plan: JoinKeyPlan) (src: Op) =
        SpillPartition.openPartitions run.Context.Budget.Directory run.Stamp serial SpillPartition.Partitions
        >>= fun writer ->
            match SpillPartition.fillPartitions writer (JoinKeyCodec.encodePlanKey plan) (fun _ row -> row) 0L src with
            | Ok _ -> closePartitionsOf writer >>= fun () -> registerPartitionSpools run writer |> ret
            | Error e ->
                writer.Abandon()
                err e

    /// 再分割後のパーティション対を作る。
    /// INNER結合では左右どちらかが空の対を、LEFT結合では左が空の対を落とす。
    let private splitPairsOf
        (isLeft: bool)
        (depth: int)
        (salt: uint64)
        (lparts: RowSpool array)
        (rparts: RowSpool array)
        =
        Array.map2 (fun l r -> depth + 1, salt + 1UL, l, r) lparts rparts
        |> Array.filter (fun (_, _, l, r) -> SpillSpool.spoolCount l > 0 && (isLeft || SpillSpool.spoolCount r > 0))
        |> Array.toList

    /// さらに分割できるか。
    let canSplitOf (depth: int) (splits: int) =
        depth < MaxPartitionDepth && splits < MaxPartitionSplits

    /// 右パーティションをさらに分割する価値があるか。
    /// 16分割で子がほぼ1行になる行数では、子のrunファイル生成と削除のほうが
    /// マージ結合へのフォールバックより高くつくので分割しない。
    let worthSplitting (rightCount: int) = rightCount > SpillPartition.Partitions

    /// バケットをMemory spool列へ変換する。
    /// メモリ上の行をsalt付きパーティションへ振り分ける。
    [<TailCall>]
    let rec private splitMemory (salt: uint64) (plan: JoinKeyPlan) (buckets: Row list array) =
        function
        | [] -> memorySpoolsOf buckets |> ret
        | row :: rest ->
            match JoinKeyCodec.encodePlanKey plan row with
            | Ok key ->
                let p = SpillPartition.partitionOfKey salt key
                buckets.[p] <- row :: buckets.[p]
                splitMemory salt plan buckets rest
            | Error e -> err e

    /// ディスクspoolをsalt付きで再分割する。
    let private repartitionDiskOf (run: HashJoinRun) (salt: uint64) (side: string) (plan: JoinKeyPlan) (path: string) =
        let callStamp = System.Guid.NewGuid().ToString "N"

        SpillPartition.repartitionRun
            run.Context.Budget.Directory
            (sprintf "%s-%s-%s" run.Stamp side callStamp)
            0
            SpillPartition.Partitions
            salt
            (JoinKeyCodec.encodePlanKey plan)
            path
        |> Result.map (
            List.map (fun (p, count, bytes) -> hashRegister run (RowSpool.Disk([ p ], count, bytes)))
            >> Array.ofList
        )

    /// 1つのspoolをsalt付きで再分割する。
    let private hashRepartitionOne (run: HashJoinRun) (salt: uint64) (side: string) (plan: JoinKeyPlan) =
        function
        | RowSpool.Memory rows ->
            let buckets = Array.init SpillPartition.Partitions (fun _ -> [])
            splitMemory salt plan buckets (rows |> Array.toList)
        | RowSpool.Disk([ path ], _, _) -> repartitionDiskOf run salt side plan path
        | RowSpool.Disk _ -> DbError.internalError "hash join: パーティションが複数のrunです" |> err

    /// 左右のパーティションをsaltを変えて再分割する。
    let hashSplitBoth (run: HashJoinRun) (salt: uint64) (depth: int) lspool rspool =
        let parentLeft = SpillSpool.spoolCount lspool
        let parentRight = SpillSpool.spoolCount rspool

        hashRepartitionOne run salt "l" run.LeftKey lspool
        >>= fun lparts ->
            hashRepartitionOne run salt "r" run.RightKey rspool
            >>= fun rparts ->
                let pairs = splitPairsOf run.IsLeft depth salt lparts rparts

                let nextDepth =
                    match pairs with
                    | [ _, _, l, r ] when SpillSpool.spoolCount l = parentLeft && SpillSpool.spoolCount r = parentRight ->
                        MaxPartitionDepth
                    | _ -> depth + 1

                let pairs = pairs |> List.map (fun (_, s, l, r) -> nextDepth, s, l, r)
                ret (HashJoinSplit pairs)
