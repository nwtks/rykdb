// ===========================================================================
// ExtSort — SQLレベルの行を一時ファイルへ溢らせる外部マージソート。
//
// ソートは入力全体をメモリに載せられない。
// そこで次のように処理する。
//
//   1. 受け皿（バジェット）に収まるうちはメモリに溜める
//   2. バジェットを超えたら「今の受け皿を整列して1本のrunファイルへ吐く」
//   3. 全部読み終えたらrunをk-way mergeして1本の有序列を得る
//
// メモリ使用量は「受け皿1枚 + runごとの先頭1行」に比例し、
// 入力全体のサイズには比例しない。
// ===========================================================================

namespace RykDb.Core

/// 外部マージソート。
/// <remarks>
/// 入力を1行ずつ受け、バジェットを超えるとrunとして溢らし、最後にk-way mergeする。
/// 比較関数は呼び出し側（`OpsSort.sortBy`）が渡す。
/// `check` は「これまでの代表値 → 行 → 次の代表値」を返す不変のfoldで、
/// 比較不能な型などを早い段階でErrorにする（状態は値として持ち回る）。
/// </remarks>
module internal ExtSort =
    /// 同時に開くrun数の上限。
    /// runが多い場合は最大fan-in本ずつ中間runにマージし、
    /// 最後に最大fan-in本をk-way mergeする（file descriptorの枯渇防止）。
    [<Literal>]
    let private MaxFanIn = 32

    /// runを走査台帳に登録して開く。
    let private openRun (budget: MemoryBudget) (path: string) = SpillRun.openTracked budget.Scope path

    /// runを閉じて走査台帳から外す（ファイルも削除する）。
    let private closeRun (budget: MemoryBudget) (st: RunState) =
        SpillRun.closeTracked budget.Scope true st

    /// 開いているrunをすべて閉じる。
    let private closeAll = closeRun >> Array.iter

    /// 開きかけのrunを閉じ、残りのpathを忘れる。
    let private abandonOpenAll (budget: MemoryBudget) (acc: RunState list) (rest: string list) =
        acc |> List.iter (closeRun budget)
        SpillRun.forget rest

    /// runファイルをすべて開く（失敗時は開いた分を閉じて忘れる）。
    [<TailCall>]
    let rec private openAll (budget: MemoryBudget) (acc: RunState list) =
        function
        | [] -> ret (List.rev acc |> List.toArray)
        | p :: tail as rest ->
            match openRun budget p with
            | Error e ->
                abandonOpenAll budget acc rest
                err e
            | Ok state -> openAll budget (state :: acc) tail

    /// 候補の先頭行が現在の最良より小さいか。
    let private isBetterHead (compareRows: Row -> Row -> int) (best: Row option) (h: Row) =
        match best with
        | Some b when compareRows h b >= 0 -> false
        | _ -> true

    /// 先頭行が最小のrunの添字を選ぶ。
    /// runの状態は配列で持ち、選んだ添字の先頭行だけを差し替える
    /// （リストの分割と連結を行ごとに作り直さない）。
    [<TailCall>]
    let rec private scan
        (compareRows: Row -> Row -> int)
        (states: RunState array)
        (i: int)
        (bestIdx: int)
        (best: Row option)
        =
        if i >= states.Length then
            bestIdx
        else
            match states.[i].Head with
            | None -> scan compareRows states (i + 1) bestIdx best
            | Some h ->
                if isBetterHead compareRows best h then
                    scan compareRows states (i + 1) i (Some h)
                else
                    scan compareRows states (i + 1) bestIdx best

    /// 選んだrunの先頭を進め、空になったら閉じる。
    let private advanceRunState (budget: MemoryBudget) (idx: int) (states: RunState array) (chosen: RunState) =
        function
        | None ->
            closeRun budget chosen
            states.[idx] <- { chosen with Head = None }
        | Some row -> states.[idx] <- { chosen with Head = Some row }

    /// 最小のrunからsinkへ行を書き出し、全runが空になるまで続ける。
    [<TailCall>]
    let rec private writeMerged
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (sink: Sink)
        (states: RunState array)
        =
        let idx = scan compareRows states 0 -1 None

        if idx < 0 then
            closeAll budget states
            ret ()
        else
            let chosen = states.[idx]

            match chosen.Head with
            | None ->
                closeAll budget states
                ret ()
            | Some row ->
                match SpillRun.writeRow row sink with
                | Error e ->
                    closeAll budget states
                    err e
                | Ok() ->
                    match SpillRun.readRow chosen.Src with
                    | Error e ->
                        closeAll budget states
                        err e
                    | Ok nxt ->
                        advanceRunState budget idx states chosen nxt
                        writeMerged budget compareRows sink states

    /// マージ済みsinkを閉じてrun pathを確定する。
    let private finishMergedSink (sink: Sink) (path: string) =
        match SpillRun.closeSinkResult sink with
        | Ok() -> ret path
        | Error e ->
            SpillRun.forget [ path ]
            err e

    /// 複数のrunを1本にマージして新しいrunを作る。
    let private mergeToRun
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (stamp: string)
        (serial: int)
        (paths: string list)
        =
        match openAll budget [] paths with
        | Error e ->
            SpillRun.forget paths
            err e
        | Ok states ->
            let path = SpillRun.runPath budget.Directory stamp serial

            match SpillRun.openSink path with
            | Error e ->
                closeAll budget states
                err e
            | Ok sink ->
                match writeMerged budget compareRows sink states with
                | Error e ->
                    SpillRun.closeSink sink
                    SpillRun.forget [ path ]
                    err e
                | Ok() -> finishMergedSink sink path

    /// 開いたrunから1行取り出し、残りの状態を返す。
    let private pull (budget: MemoryBudget) (compareRows: Row -> Row -> int) (states: RunState array) =
        let idx = scan compareRows states 0 -1 None

        if idx < 0 then
            closeAll budget states
            ret None
        else
            let chosen = states.[idx]

            match chosen.Head with
            | None -> ret None
            | Some row ->
                match SpillRun.readRow chosen.Src with
                | Error e ->
                    closeAll budget states
                    err e
                | Ok nxt ->
                    advanceRunState budget idx states chosen nxt
                    ret (Some(row, states))

    /// マージ済みのrunから行を順に返すOpを組み立てる。
    let rec private mergeRuns (budget: MemoryBudget) (compareRows: Row -> Row -> int) (states: RunState array) =
        Op.compute (fun () ->
            match pull budget compareRows states with
            | Error e -> OpStep.OpError e
            | Ok None -> OpStep.OpDone
            | Ok(Some(row, rest)) -> OpStep.OpRow(row, mergeRuns budget compareRows rest))

    /// 受け皿をメモリ上で整列する。
    let private inMemory (compareRows: Row -> Row -> int) (buf: Row list) =
        buf |> List.toArray |> Array.sortWith compareRows |> Op.ofArray

    /// fan-inを超えたrunを段階的にマージする。
    [<TailCall>]
    let rec private reduceRuns
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (stamp: string)
        (nextSerial: int)
        (known: string list)
        (paths: string list)
        =
        if List.length paths <= MaxFanIn then
            ret paths
        else
            combine budget compareRows stamp nextSerial known 0 [] (List.chunkBySize MaxFanIn paths)

    /// `reduceRuns` の1段分（相互再帰）。
    and [<TailCall>] private combine
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (stamp: string)
        (nextSerial: int)
        (known: string list)
        (count: int)
        (outputs: string list)
        =
        function
        | [] ->
            let outputs = List.rev outputs
            reduceRuns budget compareRows stamp (nextSerial + count) (known @ outputs) outputs
        | group :: rest ->
            match mergeToRun budget compareRows stamp (nextSerial + count) group with
            | Error e ->
                SpillRun.forget (List.concat rest)
                SpillRun.forget known
                SpillRun.forget outputs
                err e
            | Ok path -> combine budget compareRows stamp nextSerial known (count + 1) (path :: outputs) rest

    /// 残りの受け皿をrunとして書き出す。
    let private flushBufferOf
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (stamp: string)
        (written: int)
        (buf: Row list)
        (paths: string list)
        =
        if List.isEmpty buf then
            ret paths
        else
            SpillRun.writeRun budget.Directory stamp written compareRows (buf |> List.rev |> List.toArray)
            |> Result.map (fun p -> paths @ [ p ])

    /// 確定したrunを段階的に減らしてマージOpを作る。
    let private mergeFinalRunsOf
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (stamp: string)
        (written: int)
        (runPaths: string list)
        =
        match reduceRuns budget compareRows stamp (written + 1) runPaths runPaths with
        | Error e ->
            SpillRun.forget runPaths
            err e
        | Ok reduced ->
            match openAll budget [] reduced with
            | Error e ->
                SpillRun.forget reduced
                err e
            | Ok states -> ret (mergeRuns budget compareRows states)

    /// 入力の読み終わりにrunを確定してマージする。
    let private finish
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (stamp: string)
        (buf: Row list)
        (written: int)
        (paths: string list)
        =
        if List.isEmpty paths then
            ret (inMemory compareRows buf)
        else
            match flushBufferOf budget compareRows stamp written buf paths with
            | Error e ->
                SpillRun.forget paths
                err e
            | Ok runPaths -> mergeFinalRunsOf budget compareRows stamp written runPaths

    /// 受け皿をrunとして書き出す。
    let private writeBufferRun
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (stamp: string)
        (written: int)
        (buf: Row list)
        =
        SpillRun.writeRun budget.Directory stamp written compareRows (buf |> List.rev |> List.toArray)

    /// 入力を1行ずつ受け、バジェット超過時にrunを書き出す（末尾再帰）。
    [<TailCall>]
    let rec private ingest
        (budget: MemoryBudget)
        (check: 'S -> Row -> DbResult<'S>)
        (compareRows: Row -> Row -> int)
        (stamp: string)
        (buf: Row list)
        (bufBytes: int64)
        (written: int)
        (paths: string list)
        (state: 'S)
        (next: Op)
        =
        match Op.next next with
        | OpStep.OpError e ->
            SpillRun.forget paths
            err e
        | OpStep.OpDone -> finish budget compareRows stamp buf written paths
        | OpStep.OpRow(row, tail) ->
            match check state row with
            | DbErr e ->
                SpillRun.forget paths
                err e
            | DbOk state' ->
                let size = int64 (ValueCodec.managedRowBytes row)

                if not (List.isEmpty buf) && MemoryBudget.exceeded (budget.Sort, bufBytes + size) then
                    match writeBufferRun budget compareRows stamp written buf with
                    | Error e ->
                        SpillRun.forget paths
                        err e
                    | Ok p ->
                        ingest budget check compareRows stamp [] 0L (written + 1) (p :: paths) state' (Op.emit row tail)
                else
                    ingest budget check compareRows stamp (row :: buf) (bufBytes + size) written paths state' tail

    /// 入力を整列して返す。
    /// `budget.Sort` が負ならスピルせずメモリだけで整列する。
    let sortRows
        (budget: MemoryBudget)
        (init: 'S)
        (check: 'S -> Row -> DbResult<'S>)
        (compareRows: Row -> Row -> int)
        (src: Op)
        =
        let stamp = System.Guid.NewGuid().ToString "N"
        ingest budget check compareRows stamp [] 0L 0 [] init src
