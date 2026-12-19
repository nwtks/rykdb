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
// 依存: MemoryBudget / Op / SpillRun / ValueCodec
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

    /// メモリ上でtop-Nを保持する上限。
    /// これ以下のLIMITは全件を溜めずに先頭n行だけを保持する。
    [<Literal>]
    let private TopNMaxLimit = 64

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
    /// `limit` に達したら残りのrunを閉じ、一時ファイルを残さずに終了する。
    let rec private mergeRuns
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (limit: int option)
        (states: RunState array)
        =
        match limit with
        | Some n when n <= 0 ->
            closeAll budget states
            Op.Empty
        | _ ->
            Op.compute (fun () ->
                match pull budget compareRows states with
                | Error e -> OpStep.OpError e
                | Ok None -> OpStep.OpDone
                | Ok(Some(row, rest)) ->
                    match limit with
                    | Some 1 ->
                        closeAll budget rest
                        OpStep.OpRow(row, Op.Empty)
                    | _ ->
                        let nextLimit = limit |> Option.map (fun n -> n - 1)
                        OpStep.OpRow(row, mergeRuns budget compareRows nextLimit rest))

    /// 受け皿をメモリ上で整列する（top-Nなら先頭だけを返す）。
    let private inMemory (compareRows: Row -> Row -> int) (limit: int option) (buf: Row list) =
        let sorted = buf |> List.toArray |> Array.sortWith compareRows

        let limited =
            match limit with
            | Some n when n <= 0 -> [||]
            | Some n when sorted.Length > n -> Array.sub sorted 0 n
            | _ -> sorted

        Op.ofArray limited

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

    /// 残りの受け皿をrunとして書き出す（top-Nなら整列後の先頭だけを残す）。
    let private flushBufferOf
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (limit: int option)
        (stamp: string)
        (written: int)
        (buf: Row list)
        (paths: string list)
        =
        if List.isEmpty buf then
            ret paths
        else
            buf
            |> List.rev
            |> List.toArray
            |> SpillRun.writeRun budget.Directory stamp written compareRows limit
            |> Result.map (fun p -> paths @ [ p ])

    /// 確定したrunを段階的に減らしてマージOpを作る。
    let private mergeFinalRunsOf
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (limit: int option)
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
            | Ok states -> ret (mergeRuns budget compareRows limit states)

    /// 入力の読み終わりにrunを確定してマージする。
    let private finish
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (limit: int option)
        (stamp: string)
        (buf: Row list)
        (written: int)
        (paths: string list)
        =
        if List.isEmpty paths then
            ret (inMemory compareRows limit buf)
        else
            match flushBufferOf budget compareRows limit stamp written buf paths with
            | Error e ->
                SpillRun.forget paths
                err e
            | Ok runPaths -> mergeFinalRunsOf budget compareRows limit stamp written runPaths

    /// 受け皿をrunとして書き出す（top-Nなら整列後の先頭だけを残す）。
    let private writeBufferRun
        (budget: MemoryBudget)
        (compareRows: Row -> Row -> int)
        (limit: int option)
        (stamp: string)
        (written: int)
        (buf: Row list)
        =
        buf
        |> List.rev
        |> List.toArray
        |> SpillRun.writeRun budget.Directory stamp written compareRows limit

    /// 入力を1行ずつ受け、バジェット超過時にrunを書き出す（末尾再帰）。
    [<TailCall>]
    let rec private ingest
        (budget: MemoryBudget)
        (check: 'S -> Row -> DbResult<'S>)
        (compareRows: Row -> Row -> int)
        (limit: int option)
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
        | OpStep.OpDone -> finish budget compareRows limit stamp buf written paths
        | OpStep.OpRow(row, tail) ->
            match check state row with
            | DbErr e ->
                SpillRun.forget paths
                err e
            | DbOk state' ->
                let size = int64 (ValueCodec.managedRowBytes row)

                if not (List.isEmpty buf) && MemoryBudget.exceeded (budget.Sort, bufBytes + size) then
                    match writeBufferRun budget compareRows limit stamp written buf with
                    | Error e ->
                        SpillRun.forget paths
                        err e
                    | Ok p ->
                        ingest
                            budget
                            check
                            compareRows
                            limit
                            stamp
                            []
                            0L
                            (written + 1)
                            (p :: paths)
                            state'
                            (Op.emit row tail)
                else
                    ingest budget check compareRows limit stamp (row :: buf) (bufBytes + size) written paths state' tail

    /// 昇順の先頭リストへ1行を挿入し、上限を超えた末尾を落とす。
    [<TailCall>]
    let rec private insertBest (compareRows: Row -> Row -> int) (row: Row) (acc: Row list) (rest: Row list) =
        match rest with
        | [] -> List.rev (row :: acc)
        | head :: tail ->
            if compareRows row head < 0 then
                List.rev acc @ (row :: rest)
            else
                insertBest compareRows row (head :: acc) tail

    /// 入力を1回走査し、先頭n行だけをメモリに保持する。
    [<TailCall>]
    let rec private topNLoop
        (check: 'S -> Row -> DbResult<'S>)
        (compareRows: Row -> Row -> int)
        (limit: int)
        (state: 'S)
        (best: Row list)
        (next: Op)
        =
        match Op.next next with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (Op.ofArray (Array.ofList best))
        | OpStep.OpRow(row, tail) ->
            match check state row with
            | DbErr e -> err e
            | DbOk state' ->
                let inserted = insertBest compareRows row [] best

                let limited =
                    if List.length inserted > limit then
                        List.truncate limit inserted
                    else
                        inserted

                topNLoop check compareRows limit state' limited tail

    /// 入力を整列して返す。
    /// `budget.Sort` が負ならスピルせずメモリだけで整列する。
    /// `limit` を指定すると先頭n行だけを残す（top-N）。
    let sortRowsWithLimit
        (budget: MemoryBudget)
        (init: 'S)
        (check: 'S -> Row -> DbResult<'S>)
        (compareRows: Row -> Row -> int)
        (limit: int option)
        (src: Op)
        =
        match limit with
        | Some n when n >= 0 && n <= TopNMaxLimit -> topNLoop check compareRows n init [] src
        | _ ->
            let stamp = System.Guid.NewGuid().ToString "N"
            ingest budget check compareRows limit stamp [] 0L 0 [] init src

    /// 入力を整列して返す（件数制限なし）。既存の呼び出し互換API。
    let sortRows
        (budget: MemoryBudget)
        (init: 'S)
        (check: 'S -> Row -> DbResult<'S>)
        (compareRows: Row -> Row -> int)
        (src: Op)
        =
        sortRowsWithLimit budget init check compareRows None src
