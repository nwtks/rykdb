// ===========================================================================
// Spill — 行を一時ファイルへ退避し、遅延読みする共通基盤。
// ORDER BY（ExtSort）・JOIN・GROUP BY / DISTINCTの外部アルゴリズムが共有する。
// ===========================================================================

namespace RykDb.Core

/// クエリが使ってよいメモリ作業領域とスピル先。
/// <remarks>
/// バイト数は管理メモリの概算で、負値は「無制限（スピルしない）」を意味する。
/// </remarks>
type internal MemoryBudget =
    {
        /// 演算子が作業用に保持してよい量（`ValueCodec.managedRowBytes` の合計）。
        Work: int64
        /// 1回のソートで受け皿に溜めてよい量。
        Sort: int64
        /// 一時ファイルの置き場所（`None` はOSの一時ディレクトリ）。
        Directory: string option
        /// このクエリの走査台帳。早期終了で開いたrunを閉じて消すために使う。
        Scope: ScanScope option
    }

module internal MemoryBudget =
    /// 既定（作業256MiB / ソート受け皿64MiB / OSの一時ディレクトリ）。
    let Default =
        {
            Work = 256L * 1024L * 1024L
            Sort = 64L * 1024L * 1024L
            Directory = None
            Scope = None
        }

    /// 上限なし（一切スピルしない）。
    let Unlimited =
        {
            Work = -1L
            Sort = -1L
            Directory = None
            Scope = None
        }

    /// 上限を超えたか（負の上限は無制限）。
    let exceeded (limit: int64, used: int64) = limit >= 0L && used > limit

/// 何度でも先頭から読める行の並び。
/// 上限内ならメモリ、超過したらrunファイルへ退避する。
[<RequireQualifiedAccess>]
type internal RowSpool =
    /// メモリに収まっている行。
    | Memory of SqlValue array array
    /// runファイルへ退避した行（パスの並びは入力順）。
    /// `bytes` は書き出し時の管理メモリ概算。会計しない経路は -1（不明）。
    | Disk of paths: string list * count: int * bytes: int64

/// 行を一時ファイルへ書き出し、そこから遅延読みする。
module internal Spill =
    /// パーティション分割の本数（`SpillRun.Partitions` の再エクスポート）。
    let Partitions = SpillRun.Partitions

    /// 行数。
    let spoolCount =
        function
        | RowSpool.Memory rows -> rows.Length
        | RowSpool.Disk(_, count, _) -> count

    /// 退避時の管理メモリ概算バイト数（メモリspoolは0、不明なrunは -1）。
    let spoolBytes =
        function
        | RowSpool.Memory _ -> 0L
        | RowSpool.Disk(_, _, bytes) -> bytes

    /// ディスクへ退避したか。
    let internal isSpilled =
        function
        | RowSpool.Memory _ -> false
        | RowSpool.Disk _ -> true

    /// 退避したrunを消す（メモリなら何もしない）。
    let deleteSpool =
        function
        | RowSpool.Memory _ -> ()
        | RowSpool.Disk(paths, _, _) -> SpillRun.forget paths

    /// 退避したspoolをScanScopeに登録する。
    /// 早期終了でファイルを消すための後始末を一緒に登録する。
    let registerSpool (scope: ScanScope option) (spool: RowSpool) =
        match scope, spool with
        | Some s, RowSpool.Disk(paths, _, _) ->
            let cleanup =
                { new System.IDisposable with
                    member _.Dispose() = SpillRun.forget paths
                }

            s.Register(box spool, cleanup)
        | _ -> ()

    /// 通常終了: spoolの登録を外す（ファイルは呼び出し側が消す）。
    let forgetSpool (scope: ScanScope option) (spool: RowSpool) =
        match scope with
        | Some s -> s.Forget(box spool)
        | None -> ()

    /// 退避したrunを順に開く。
    [<TailCall>]
    let rec private reopenOpenNext (scope: ScanScope option) (deleteRun: bool) =
        function
        | [] -> Op.Empty
        | path :: tail ->
            match SpillRun.openTracked scope path with
            | Error e -> Op.compute (fun () -> OpStep.OpError e)
            | Ok st -> reopenStream scope deleteRun tail st

    /// 退避した行を1行ずつ遅延して返す。
    and private reopenStream (scope: ScanScope option) (deleteRun: bool) (rest: string list) (st: RunState) =
        match st.Head with
        | None ->
            SpillRun.closeTracked scope deleteRun st
            reopenOpenNext scope deleteRun rest
        | Some row ->
            Op.compute (fun () ->
                match SpillRun.readRow st.Src with
                | Error e ->
                    SpillRun.closeTracked scope deleteRun st
                    OpStep.OpError e
                | Ok None ->
                    SpillRun.closeTracked scope deleteRun st
                    OpStep.OpRow(row, reopenOpenNext scope deleteRun rest)
                | Ok(Some head) -> OpStep.OpRow(row, reopenStream scope deleteRun rest { st with Head = Some head }))

    /// 退避した行を先頭から読むOpを作る（`deleteRun` なら尽きたrunを消す）。
    /// <remarks>
    /// `reopenOpenNext` / `reopenStream` は `Op.compute` の継続の中で呼ぶので、
    /// 1行ごとに1段だけ進み、スタックは積み上がらない。
    /// </remarks>
    let private reopenWith (deleteRun: bool) (scope: ScanScope option) =
        function
        | RowSpool.Memory rows -> ret (Op.ofArray rows)
        | RowSpool.Disk(paths, _, _) -> ret (reopenOpenNext scope deleteRun paths)

    /// 退避した行を先頭から読むOpを作る。
    /// `scope` を渡すと、途中で捨てられても開いたファイルを閉じられる。
    /// 尽きたrunは閉じて消す（何度でも呼べる）。
    let reopen (scope: ScanScope option) (spool: RowSpool) = reopenWith true scope spool

    /// `reopen` と同じだが、runを消さない。
    /// 同じ行を何度も読み直すとき（JOINの右側を左行ごとに走査するなど）に使い、
    /// 使い終わったら `deleteSpool` で消す。
    let reopenKeep (scope: ScanScope option) (spool: RowSpool) = reopenWith false scope spool

    /// 1行の管理メモリ概算（`spoolLoop` と同じ会計）。
    let private spoolRowBytes (row: SqlValue array) =
        int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

    /// runを上限まで読み込む本体。
    /// 上限超過でもsourceを閉じ、runは消さない。
    [<TailCall>]
    let rec private loadRunLimited (limit: int64) (acc: SqlValue array list) (used: int64) (st: RunState) =
        match st.Head with
        | None ->
            SpillRun.closeSource st.Src
            ret (Some(acc, used))
        | Some row ->
            let size = spoolRowBytes row

            if MemoryBudget.exceeded (limit, used + size) then
                SpillRun.closeSource st.Src
                ret None
            else
                match SpillRun.readRow st.Src with
                | Error e ->
                    SpillRun.closeSource st.Src
                    err e
                | Ok None ->
                    SpillRun.closeSource st.Src
                    ret (Some(row :: acc, used + size))
                | Ok(Some head) -> loadRunLimited limit (row :: acc) (used + size) { st with Head = Some head }

    /// 複数のrunを上限まで読み込む本体（まだ開いていないrunは触らない）。
    [<TailCall>]
    let rec private loadPathsLimited (limit: int64) (acc: SqlValue array list) (used: int64) =
        function
        | [] -> ret (Some(List.rev acc |> List.toArray))
        | path :: rest ->
            match SpillRun.openRun path with
            | Error e -> err e
            | Ok st ->
                match loadRunLimited limit acc used st with
                | Error e -> err e
                | Ok None -> ret None
                | Ok(Some(acc', used')) -> loadPathsLimited limit acc' used' rest

    /// スプールの全行を上限までメモリへ読み込む。
    /// 上限超過なら `None`。
    /// 読み取り元は必ず閉じ、runは消さない（呼び出し側が再分割または通常終了の後始末で消す）。
    /// `reopenKeep` を `Op.toArrayLimited` で途中打ち切りにすると開いたままのsourceが残り、
    /// Windowsでは後続の `unlink` が共有違反で失敗するため、上限判定はこの同期経路で行う。
    let loadSpoolLimited (limit: int64) =
        function
        | RowSpool.Memory rows ->
            let used = rows |> Array.sumBy spoolRowBytes

            if MemoryBudget.exceeded (limit, used) then
                ret None
            else
                ret (Some rows)
        | RowSpool.Disk(paths, _, _) -> loadPathsLimited limit [] 0L paths

    /// スプールの終端処理（残りの受け皿を書き出してRowSpoolを作る）。
    let private finishSpool
        (budget: MemoryBudget)
        (stamp: string)
        (buf: SqlValue array list)
        (bufCount: int)
        (bufBytes: int64)
        (written: int)
        (writtenBytes: int64)
        (serial: int)
        (paths: string list)
        =
        (if List.isEmpty paths then
             ret (RowSpool.Memory(List.rev buf |> List.toArray))
         elif List.isEmpty buf then
             ret (RowSpool.Disk(List.rev paths, written, writtenBytes))
         else
             match SpillRun.writeChunk budget.Directory stamp serial (List.rev buf |> List.toArray) with
             | Error e ->
                 SpillRun.forget paths
                 err e
             | Ok last -> ret (RowSpool.Disk(List.rev (last :: paths), written + bufCount, writtenBytes + bufBytes)))
        |> Result.map (fun spool ->
            registerSpool budget.Scope spool
            spool)

    /// `src` の全行を上限までメモリに溜め、超えたらrunへ退避する。
    /// 入力を1回だけ消費する（JOINの右側・同一キーのグループなどに使う）。
    [<TailCall>]
    let rec private spoolLoop
        (budget: MemoryBudget)
        (stamp: string)
        (buf: SqlValue array list)
        (bufCount: int)
        (bufBytes: int64)
        (written: int)
        (writtenBytes: int64)
        (serial: int)
        (paths: string list)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e ->
            SpillRun.forget paths
            err e
        | OpStep.OpDone -> finishSpool budget stamp buf bufCount bufBytes written writtenBytes serial paths
        | OpStep.OpRow(row, nxt) ->
            let size = int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

            if not (List.isEmpty buf) && MemoryBudget.exceeded (budget.Work, bufBytes + size) then
                match SpillRun.writeChunk budget.Directory stamp serial (List.rev buf |> List.toArray) with
                | Error e ->
                    SpillRun.forget paths
                    err e
                | Ok p ->
                    spoolLoop
                        budget
                        stamp
                        []
                        0
                        0L
                        (written + bufCount)
                        (writtenBytes + bufBytes)
                        (serial + 1)
                        (p :: paths)
                        (Op.emit row nxt)
            else
                spoolLoop
                    budget
                    stamp
                    (row :: buf)
                    (bufCount + 1)
                    (bufBytes + size)
                    written
                    writtenBytes
                    serial
                    paths
                    nxt

    /// Opをスプールへ書き出す（読み直しで何度でも列挙できる）。
    let spool (budget: MemoryBudget) (src: Op) =
        let stamp = System.Guid.NewGuid().ToString "N"
        spoolLoop budget stamp [] 0 0L 0 0L 0 [] src

    /// パーティションを分割し直す深さの上限。
    /// ここに達したら上限を無視して畳む（メモリはbest effort。失敗はさせない）。
    [<Literal>]
    let private MaxGroupDepth = 8

    /// 再分割で混ぜるsalt（深さごとに変える）。
    let private saltAt (depth: int) =
        uint64 (depth + 1) * 0x9E3779B97F4A7C15UL

    /// 1本のrunを辞書に畳むループ本体。
    /// 1行をキーごとの状態へ畳み込む（上限超過はNone）。
    let private addEntryRow
        (budget: MemoryBudget)
        (keyOf: SqlValue array -> Result<byte array, DbError>)
        (seed: unit -> 'A)
        (add: 'A -> SqlValue array -> Result<'A, DbError>)
        (stateBytes: 'A -> int64)
        (dict: System.Collections.Generic.Dictionary<byte array, 'A>)
        (used: int64)
        (row: SqlValue array)
        =
        keyOf row
        >>= fun key ->
            let isNew = not (dict.ContainsKey key)
            let current = if isNew then seed () else dict.[key]
            let before = stateBytes current

            if isNew && MemoryBudget.exceeded (budget.Work, used + before) then
                ret None
            else
                add current row
                >>= fun next ->
                    dict.[key] <- next
                    let grown = max 0L (stateBytes next - before)
                    let used = used + grown

                    if MemoryBudget.exceeded (budget.Work, used) then
                        ret None
                    else
                        ret (Some used)

    /// runを1行ずつ読み、キーごとの状態へ畳み込む（上限超過で打ち切る）。
    [<TailCall>]
    let rec private foldEntriesLoop
        (budget: MemoryBudget)
        (keyOf: SqlValue array -> Result<byte array, DbError>)
        (seed: unit -> 'A)
        (add: 'A -> SqlValue array -> Result<'A, DbError>)
        (stateBytes: 'A -> int64)
        (dict: System.Collections.Generic.Dictionary<byte array, 'A>)
        (used: int64)
        (st: RunState)
        =
        match st.Head with
        | None ->
            SpillRun.closeSource st.Src
            ret (Some(dict |> Seq.map (fun kv -> kv.Key, kv.Value) |> List.ofSeq))
        | Some row ->
            match addEntryRow budget keyOf seed add stateBytes dict used row with
            | Error e ->
                SpillRun.closeSource st.Src
                err e
            | Ok None ->
                SpillRun.closeSource st.Src
                ret None
            | Ok(Some used') ->
                match SpillRun.readRow st.Src with
                | Error e ->
                    SpillRun.closeSource st.Src
                    err e
                | Ok None -> foldEntriesLoop budget keyOf seed add stateBytes dict used' { st with Head = None }
                | Ok(Some head) ->
                    foldEntriesLoop budget keyOf seed add stateBytes dict used' { st with Head = Some head }

    /// パーティション1本をキーごとに畳む。
    /// 状態の合計が上限を超えたら `None` を返す（呼び出し側が分割し直す）。
    /// `seeds` は先に作られていた状態（引き継ぐ）。
    let private foldEntries
        (budget: MemoryBudget)
        (keyOf: SqlValue array -> Result<byte array, DbError>)
        (seed: unit -> 'A)
        (add: 'A -> SqlValue array -> Result<'A, DbError>)
        (stateBytes: 'A -> int64)
        (seeds: (byte array * 'A) list)
        (path: string)
        =
        let dict =
            System.Collections.Generic.Dictionary<byte array, 'A> HashIdentity.Structural

        seeds |> List.iter (fun (k, v) -> dict.[k] <- v)

        SpillRun.openRun path
        >>= foldEntriesLoop budget keyOf seed add stateBytes dict (seeds |> List.sumBy (snd >> stateBytes))

    /// 残りのパーティションのrunを消す。
    let private abandonPaths (paths: ('a * 'b * string) list) =
        paths |> List.iter (fun (_, _, path) -> SpillRun.unlink path)

    /// パーティション畳み込みのパラメータ。
    type private FoldPartitionContext<'A> =
        {
            Budget: MemoryBudget
            Stamp: string
            KeyOf: SqlValue array -> Result<byte array, DbError>
            Seed: unit -> 'A
            Add: 'A -> SqlValue array -> Result<'A, DbError>
            StateBytes: 'A -> int64
            Emit: 'A -> Result<SqlValue array option, DbError>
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
        |> List.groupBy (fun (k, _) -> SpillRun.partitionOfKey salt k)
        |> Map.ofList

    /// 収まらなかったパーティションを再分割し、子の作業項目を作る。
    let private repartitionChildren
        (ctx: FoldPartitionContext<'A>)
        (depth: int)
        (entries: (byte array * 'A) list)
        (path: string)
        =
        let salt = saltAt depth

        SpillRun.repartitionRun
            ctx.Budget.Directory
            (sprintf "%s-d%d" ctx.Stamp (depth + 1))
            0
            Partitions
            salt
            ctx.KeyOf
            path
        |> Result.map (fun subs ->
            let byPartition = carriedByPartition salt entries

            subs
            |> List.mapi (fun i (sub, _) ->
                let carried = byPartition |> Map.tryFind i |> Option.defaultValue []
                depth + 1, carried, sub))

    /// `groupPartitions` の畳み込み（パーティションを1本ずつ遅延処理する）。
    /// 全グループをメモリに集めず、畳んだパーティションの出力行を順に返す。
    /// 再分割もここで行う。再帰は `Op.compute` の継続内で1パーティションずつ進む
    /// 深さ上限に達したら上限を無視する（best effort）。
    let private effectiveBudget (ctx: FoldPartitionContext<'A>) (depth: int) =
        if depth >= MaxGroupDepth then
            { ctx.Budget with Work = -1L }
        else
            ctx.Budget

    /// パーティションの作業項目を1つずつ畳み、Opとして遅延出力する。
    let rec private foldPartitionOp
        (ctx: FoldPartitionContext<'A>)
        (work: (int * (byte array * 'A) list * string) list)
        =
        Op.compute (fun () ->
            match work with
            | [] -> OpStep.OpDone
            | (depth, entries, path) :: rest ->
                let effective = effectiveBudget ctx depth

                match foldEntries effective ctx.KeyOf ctx.Seed ctx.Add ctx.StateBytes entries path with
                | Error e ->
                    SpillRun.unlink path
                    abandonPaths rest
                    OpStep.OpError e
                | Ok(Some folded) ->
                    SpillRun.unlink path

                    match emitFoldedStates ctx folded with
                    | Error e ->
                        abandonPaths rest
                        OpStep.OpError e
                    | Ok rows -> Op.next (Op.append (Op.ofArray rows) (foldPartitionOp ctx rest))
                | Ok None ->
                    match repartitionChildren ctx depth entries path with
                    | Error e ->
                        abandonPaths rest
                        OpStep.OpError e
                    | Ok children -> Op.next (foldPartitionOp ctx (children @ rest)))

    /// 初期状態をパーティションごとに振り分けて作業項目を作る。
    let private initialPartitionWork (seeds: (byte array * 'A) list) (paths: string list) =
        paths
        |> List.mapi (fun i path ->
            let carried = seeds |> List.filter (fun (k, _) -> SpillRun.partitionOfKey 0UL k = i)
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
        (keyOf: SqlValue array -> Result<byte array, DbError>)
        (seed: unit -> 'A)
        (add: 'A -> SqlValue array -> Result<'A, DbError>)
        (stateBytes: 'A -> int64)
        (emit: 'A -> Result<SqlValue array option, DbError>)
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

        ret (foldPartitionOp ctx (initialPartitionWork seeds paths))

    /// 行に連番を振ってパーティションへ書き出す本体。
    [<TailCall>]
    let rec private fillPartition
        (writer: SpillRun.PartitionWriter)
        (keyOf: SqlValue array -> Result<byte array, DbError>)
        (frame: int64 -> SqlValue array -> SqlValue array)
        (seq: int64)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret seq
        | OpStep.OpRow(row, nxt) ->
            match keyOf row with
            | Ok key ->
                match writer.Write(SpillRun.partitionOfKey 0UL key, frame seq row) with
                | Ok() -> fillPartition writer keyOf frame (seq + 1L) nxt
                | Error e -> err e
            | Error e -> err e

    /// `src` の各行に連番を振ってパーティションへ書き出す。
    /// 枠は `frame seq row` で作り、振り分けは `keyOf row` で決める。
    /// 返り値は次に使える連番。
    let fillPartitions
        (writer: SpillRun.PartitionWriter)
        (keyOf: SqlValue array -> Result<byte array, DbError>)
        (frame: int64 -> SqlValue array -> SqlValue array)
        =
        fillPartition writer keyOf frame
