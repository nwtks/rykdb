// ===========================================================================
// SpillSpool — 退避した行（RowSpool）の生成・読み戻し・寿命管理。
// 依存: Op / SpillTypes / SpillRun / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// 行を一時ファイルへ書き出し、そこから遅延読みする。
module internal SpillSpool =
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
        scope |> Option.iter _.Forget(box spool)

    /// 退避したrunを順に開く。
    [<TailCall>]
    let rec private reopenOpenNext (scope: ScanScope option) (deleteRun: bool) =
        function
        | [] -> Op.Empty
        | path :: tail ->
            match SpillRun.openTracked scope path with
            | Ok st -> reopenStream scope deleteRun tail st
            | Error e -> Op.compute (fun () -> OpStep.OpError e)

    /// 退避した行を1行ずつ遅延して返す。
    and private reopenStream (scope: ScanScope option) (deleteRun: bool) (rest: string list) (st: RunState) =
        match st.Head with
        | Some row ->
            Op.compute (fun () ->
                match SpillRun.readRow st.Src with
                | Ok(Some head) -> OpStep.OpRow(row, reopenStream scope deleteRun rest { st with Head = Some head })
                | Ok None ->
                    SpillRun.closeTracked scope deleteRun st
                    OpStep.OpRow(row, reopenOpenNext scope deleteRun rest)
                | Error e ->
                    SpillRun.closeTracked scope deleteRun st
                    OpStep.OpError e)
        | None ->
            SpillRun.closeTracked scope deleteRun st
            reopenOpenNext scope deleteRun rest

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
    let private spoolRowBytes (row: Row) =
        int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

    /// runを上限まで読み込む本体。
    /// 上限超過でもsourceを閉じ、runは消さない。
    [<TailCall>]
    let rec private loadRunLimited (limit: int64) (acc: Row list) (used: int64) (st: RunState) =
        match st.Head with
        | Some row ->
            let size = spoolRowBytes row

            if used > 0L && MemoryBudget.exceeded (limit, used + size) then
                SpillRun.closeSource st.Src
                ret None
            else
                match SpillRun.readRow st.Src with
                | Ok(Some head) -> loadRunLimited limit (row :: acc) (used + size) { st with Head = Some head }
                | Ok None ->
                    SpillRun.closeSource st.Src
                    ret (Some(row :: acc, used + size))
                | Error e ->
                    SpillRun.closeSource st.Src
                    err e
        | None ->
            SpillRun.closeSource st.Src
            ret (Some(acc, used))

    /// 複数のrunを上限まで読み込む本体（まだ開いていないrunは触らない）。
    [<TailCall>]
    let rec private loadPathsLimited (limit: int64) (acc: Row list) (used: int64) =
        function
        | [] -> ret (Some(List.rev acc |> List.toArray))
        | path :: rest ->
            match SpillRun.openRun path with
            | Ok st ->
                match loadRunLimited limit acc used st with
                | Ok(Some(acc', used')) -> loadPathsLimited limit acc' used' rest
                | Ok None -> ret None
                | Error e -> err e
            | Error e -> err e

    /// スプールの全行を上限までメモリへ読み込む。
    /// 上限超過なら `None`。
    /// 読み取り元は必ず閉じ、runは消さない（呼び出し側が再分割または通常終了の後始末で消す）。
    /// `reopenKeep` を `Op.toArrayLimited` で途中打ち切りにすると開いたままのsourceが残り、
    /// Windowsでは後続の `unlink` が共有違反で失敗するため、上限判定はこの同期経路で行う。
    let loadSpoolLimited (limit: int64) =
        function
        | RowSpool.Memory rows ->
            let used = rows |> Array.sumBy spoolRowBytes

            if rows.Length > 1 && MemoryBudget.exceeded (limit, used) then
                ret None
            else
                ret (Some rows)
        | RowSpool.Disk(paths, _, _) -> loadPathsLimited limit [] 0L paths

    /// スプールの終端処理（残りの受け皿を書き出してRowSpoolを作る）。
    let private finishSpool
        (budget: MemoryBudget)
        (stamp: string)
        (buf: Row list)
        (bufCount: int)
        (bufBytes: int64)
        (written: int)
        (writtenBytes: int64)
        (serial: int)
        (paths: string list)
        =
        if List.isEmpty paths then
            ret (RowSpool.Memory(List.rev buf |> List.toArray))
        elif List.isEmpty buf then
            ret (RowSpool.Disk(List.rev paths, written, writtenBytes))
        else
            match SpillRun.writeChunk budget.Directory stamp serial (List.rev buf |> List.toArray) with
            | Ok last -> ret (RowSpool.Disk(List.rev (last :: paths), written + bufCount, writtenBytes + bufBytes))
            | Error e ->
                SpillRun.forget paths
                err e
        |> Result.map (fun spool ->
            registerSpool budget.Scope spool
            spool)

    /// `src` の全行を上限までメモリに溜め、超えたらrunへ退避する。
    /// 入力を1回だけ消費する（JOINの右側・同一キーのグループなどに使う）。
    [<TailCall>]
    let rec private spoolLoop
        (buf: Row list)
        (bufCount: int)
        (bufBytes: int64)
        (written: int)
        (writtenBytes: int64)
        (serial: int)
        (paths: string list)
        (stamp: string)
        (budget: MemoryBudget)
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
                | Ok p ->
                    spoolLoop
                        []
                        0
                        0L
                        (written + bufCount)
                        (writtenBytes + bufBytes)
                        (serial + 1)
                        (p :: paths)
                        stamp
                        budget
                        (Op.emit row nxt)
                | Error e ->
                    SpillRun.forget paths
                    err e
            else
                spoolLoop
                    (row :: buf)
                    (bufCount + 1)
                    (bufBytes + size)
                    written
                    writtenBytes
                    serial
                    paths
                    stamp
                    budget
                    nxt

    /// Opをスプールへ書き出す（読み直しで何度でも列挙できる）。
    let spool (budget: MemoryBudget) (src: Op) =
        let stamp = System.Guid.NewGuid().ToString "N"
        spoolLoop [] 0 0L 0 0L 0 [] stamp budget src
