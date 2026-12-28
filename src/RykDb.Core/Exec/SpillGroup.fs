// ===========================================================================
// SpillGroup — 退避行のキーによる外部グルーピング（パーティション畳み込みと再分割）。
// 依存: Op / SpillTypes / SpillRun / SpillPartition
// ===========================================================================

namespace RykDb.Core

/// 退避した行をキーごとに畳み込み、結果行のOpを作る。
module internal SpillGroup =
    /// パーティションを分割し直す深さの上限。
    /// ここに達したら上限を無視して畳む（メモリはbest effort。失敗はさせない）。
    [<Literal>]
    let private MaxGroupDepth = 8

    /// 1本のrunを辞書に畳むループ本体。
    /// 1行をキーごとの状態へ畳み込む（上限超過はNone）。
    let private addEntryRow
        (budget: MemoryBudget)
        (keyOf: Row -> Result<byte array, DbError>)
        (seed: unit -> 'A)
        (add: 'A -> Row -> Result<'A, DbError>)
        (stateBytes: 'A -> int64)
        (dict: System.Collections.Generic.Dictionary<byte array, 'A>)
        (used: int64)
        (row: Row)
        =
        keyOf row
        >>= fun key ->
            let found, current =
                match dict.TryGetValue key with
                | true, v -> true, v
                | _ -> false, seed ()

            let before = stateBytes current

            if
                not found
                && dict.Count > 0
                && MemoryBudget.exceeded (budget.Work, used + before)
            then
                ret None
            else
                add current row
                >>= fun next ->
                    dict.[key] <- next
                    let grown = max 0L (stateBytes next - before)
                    let used = used + grown

                    if dict.Count > 1 && MemoryBudget.exceeded (budget.Work, used) then
                        ret None
                    else
                        ret (Some used)

    /// runを1行ずつ読み、キーごとの状態へ畳み込む（上限超過で打ち切る）。
    [<TailCall>]
    let rec private foldEntriesLoop
        (budget: MemoryBudget)
        (keyOf: Row -> Result<byte array, DbError>)
        (seed: unit -> 'A)
        (add: 'A -> Row -> Result<'A, DbError>)
        (stateBytes: 'A -> int64)
        (dict: System.Collections.Generic.Dictionary<byte array, 'A>)
        (used: int64)
        (st: RunState)
        =
        match st.Head with
        | Some row ->
            match addEntryRow budget keyOf seed add stateBytes dict used row with
            | Ok(Some used') ->
                match SpillRun.readRow st.Src with
                | Ok(Some head) ->
                    foldEntriesLoop budget keyOf seed add stateBytes dict used' { st with Head = Some head }
                | Ok None -> foldEntriesLoop budget keyOf seed add stateBytes dict used' { st with Head = None }
                | Error e ->
                    SpillRun.closeSource st.Src
                    err e
            | Ok None ->
                SpillRun.closeSource st.Src
                ret None
            | Error e ->
                SpillRun.closeSource st.Src
                err e
        | None ->
            SpillRun.closeSource st.Src
            ret (Some(dict |> Seq.map (fun kv -> kv.Key, kv.Value) |> List.ofSeq))

    /// パーティション1本をキーごとに畳む。
    /// 状態の合計が上限を超えたら `None` を返す（呼び出し側が分割し直す）。
    /// `seeds` は先に作られていた状態（引き継ぐ）。
    let private foldEntries
        (budget: MemoryBudget)
        (keyOf: Row -> Result<byte array, DbError>)
        (seed: unit -> 'A)
        (add: 'A -> Row -> Result<'A, DbError>)
        (stateBytes: 'A -> int64)
        (seeds: (byte array * 'A) list)
        (path: string)
        =
        let dict =
            System.Collections.Generic.Dictionary<byte array, 'A> HashIdentity.Structural

        seeds |> List.iter (fun (k, v) -> dict.[k] <- v)

        SpillRun.openRun path
        >>= foldEntriesLoop budget keyOf seed add stateBytes dict (seeds |> List.sumBy (snd >> stateBytes))

    /// パーティション畳み込みのパラメータ。
    type private FoldPartitionContext<'A> =
        {
            Budget: MemoryBudget
            Stamp: string
            KeyOf: Row -> Result<byte array, DbError>
            Seed: unit -> 'A
            Add: 'A -> Row -> Result<'A, DbError>
            StateBytes: 'A -> int64
            Emit: 'A -> Result<Row option, DbError>
        }

    /// 畳んだ状態を出力行へ変換する（`None` は行を出さない）。
    let private emitFoldedStates (ctx: FoldPartitionContext<'A>) (folded: (byte array * 'A) list) =
        folded
        |> List.map (fun (_, state) -> ctx.Emit state)
        |> all
        |> Result.map (fun emitted -> emitted |> List.choose id |> List.toArray)

    /// 状態をsaltで分割先のパーティションへ振り分ける。
    let private carriedByPartition (salt: uint64) (entries: (byte array * 'A) list) =
        entries
        |> List.groupBy (fun (k, _) -> SpillPartition.partitionOfKey salt k)
        |> Map.ofList

    /// 再分割で混ぜるsalt（深さごとに変える）。
    let private saltAt (depth: int) =
        uint64 (depth + 1) * 0x9E3779B97F4A7C15UL

    /// 収まらなかったパーティションを再分割し、子の作業項目を作る。
    let private repartitionChildren
        (ctx: FoldPartitionContext<'A>)
        (depth: int)
        (entries: (byte array * 'A) list)
        (path: string)
        =
        let salt = saltAt depth

        SpillPartition.repartitionRun
            ctx.Budget.Directory
            (sprintf "%s-d%d" ctx.Stamp (depth + 1))
            0
            SpillPartition.Partitions
            salt
            ctx.KeyOf
            path
        |> Result.map (fun subs ->
            let byPartition = carriedByPartition salt entries

            subs
            |> List.mapi (fun i (sub, _, _) ->
                let carried = byPartition |> Map.tryFind i |> Option.defaultValue []
                depth + 1, carried, sub))

    /// 深さ上限に達したら上限を無視する（best effort）。
    let private effectiveBudget (ctx: FoldPartitionContext<'A>) (depth: int) =
        if depth >= MaxGroupDepth then
            { ctx.Budget with Work = -1L }
        else
            ctx.Budget

    /// 残りのパーティションのrunを消す。
    let private abandonPaths (paths: ('a * 'b * string) list) =
        paths |> List.iter (fun (_, _, path) -> SpillRun.unlink path)

    /// `groupPartitions` の畳み込み（パーティションを1本ずつ遅延処理する）。
    /// 全グループをメモリに集めず、畳んだパーティションの出力行を順に返す。
    /// 再分割もここで行い、深さ上限に達したら上限を無視する（best effort）。
    /// 状態は残りの作業項目列で、行ごとにクロージャを作らず末尾再帰で進む。
    [<TailCall>]
    let rec private foldPartitionStep<'A> (ctxObj: obj) (workObj: obj) =
        let ctx = unbox<FoldPartitionContext<'A>> ctxObj
        let work = unbox<(int * (byte array * 'A) list * string) list> workObj

        let resume rest =
            Op.ofState ctxObj (box rest) foldPartitionStep<'A>

        match work with
        | [] -> OpStep.OpDone
        | (depth, entries, path) :: rest ->
            let effective = effectiveBudget ctx depth

            match foldEntries effective ctx.KeyOf ctx.Seed ctx.Add ctx.StateBytes entries path with
            | Ok(Some folded) ->
                SpillRun.unlink path

                match emitFoldedStates ctx folded with
                | Ok rows when Array.isEmpty rows -> foldPartitionStep<'A> ctxObj (box rest)
                | Ok rows ->
                    match rest with
                    | [] -> Op.next (Op.ofArray rows)
                    | _ -> Op.next (Op.append (Op.ofArray rows) (resume rest))
                | Error e ->
                    abandonPaths rest
                    OpStep.OpError e
            | Ok None ->
                match repartitionChildren ctx depth entries path with
                | Ok children -> foldPartitionStep<'A> ctxObj (box (children @ rest))
                | Error e ->
                    abandonPaths rest
                    OpStep.OpError e
            | Error e ->
                SpillRun.unlink path
                abandonPaths rest
                OpStep.OpError e

    /// 初期状態をパーティションごとに振り分けて作業項目を作る。
    let private initialPartitionWork (seeds: (byte array * 'A) list) (paths: string list) =
        paths
        |> List.mapi (fun i path ->
            let carried =
                seeds |> List.filter (fun (k, _) -> SpillPartition.partitionOfKey 0UL k = i)

            0, carried, path)

    /// 退避した行をキーごとに畳み、結果行のOpを作る。
    /// <remarks>
    /// パーティションを1本ずつ読み、上限に収まる範囲で辞書に畳み込む。
    /// 収まらないパーティションはsaltを変えて分割し直し、子を作業リストへ積む。
    /// `seeds` は上限内で先に作られていた状態で、該当するパーティションへ引き継ぐ
    /// （`PART` を超えない限り、上限内の状態と退避した行がここで合流する）。
    /// 出力順はパーティション順（呼び出し側が必要ならseqで並べ直す）。
    /// 再分割の深さは `MaxGroupDepth` で有界で、そこから先は上限を無視して畳む（best effort）。
    /// </remarks>
    let groupPartitions
        (budget: MemoryBudget)
        (stamp: string)
        (keyOf: Row -> Result<byte array, DbError>)
        (seed: unit -> 'A)
        (add: 'A -> Row -> Result<'A, DbError>)
        (stateBytes: 'A -> int64)
        (emit: 'A -> Result<Row option, DbError>)
        (seeds: (byte array * 'A) list)
        (paths: string list)
        =
        let ctx =
            {
                Budget = budget
                Stamp = stamp
                KeyOf = keyOf
                Seed = seed
                Add = add
                StateBytes = stateBytes
                Emit = emit
            }

        let work = initialPartitionWork seeds paths
        ret (Op.ofState (box ctx) (box work) foldPartitionStep<'A>)
