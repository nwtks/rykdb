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
// メモリ使用量は「受け皿1枚 + runごとの先頭1行」に比例し、入力全体のサイズには比例しない。
// 依存: MemoryBudget / Op / SpillRun / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// 外部マージソート。
module internal ExtSort =
    /// 同時に開くrun数の上限。
    /// runが多い場合は最大fan-in本ずつ中間runにマージし、最後に最大fan-in本をk-way mergeする
    /// （file descriptorの枯渇防止）。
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
            | Ok state -> openAll budget (state :: acc) tail
            | Error e ->
                abandonOpenAll budget acc rest
                err e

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
            | Some h ->
                if isBetterHead compareRows best h then
                    scan compareRows states (i + 1) i (Some h)
                else
                    scan compareRows states (i + 1) bestIdx best
            | None -> scan compareRows states (i + 1) bestIdx best

    /// 選んだrunの先頭を進め、空になったら閉じる。
    let private advanceRunState (budget: MemoryBudget) (idx: int) (states: RunState array) (chosen: RunState) =
        function
        | Some row -> states.[idx] <- { chosen with Head = Some row }
        | None ->
            closeRun budget chosen
            states.[idx] <- { chosen with Head = None }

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
            OkUnit
        else
            let chosen = states.[idx]

            match chosen.Head with
            | Some row ->
                match SpillRun.writeRow row sink with
                | Ok() ->
                    match SpillRun.readRow chosen.Src with
                    | Ok nxt ->
                        advanceRunState budget idx states chosen nxt
                        writeMerged budget compareRows sink states
                    | Error e ->
                        closeAll budget states
                        err e
                | Error e ->
                    closeAll budget states
                    err e
            | None ->
                closeAll budget states
                OkUnit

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
        | Ok states ->
            let path = SpillRun.runPath budget.Directory stamp serial

            match SpillRun.openSink path with
            | Ok sink ->
                match writeMerged budget compareRows sink states with
                | Ok() -> finishMergedSink sink path
                | Error e ->
                    SpillRun.closeSink sink
                    SpillRun.forget [ path ]
                    err e
            | Error e ->
                closeAll budget states
                err e
        | Error e ->
            SpillRun.forget paths
            err e

    /// 開いたrunから1行取り出し、残りの状態を返す。
    let private pull (budget: MemoryBudget) (compareRows: Row -> Row -> int) (states: RunState array) =
        let idx = scan compareRows states 0 -1 None

        if idx < 0 then
            closeAll budget states
            ret None
        else
            let chosen = states.[idx]

            match chosen.Head with
            | Some row ->
                match SpillRun.readRow chosen.Src with
                | Ok nxt ->
                    advanceRunState budget idx states chosen nxt
                    ret (Some(row, states))
                | Error e ->
                    closeAll budget states
                    err e
            | None -> ret None

    /// マージOpの固定設定。
    type private MergeConfig =
        {
            Budget: MemoryBudget
            CompareRows: Row -> Row -> int
        }

    /// マージOpの状態（run配列は要素の先頭行だけを差し替える）。
    type private MergeState =
        {
            Limit: int option
            States: RunState array
        }

    /// マージ済みのrunから行を順に返すOpの1ステップ（`Op.ofState` 用）。
    let rec private mergeRunsStep (configObj: obj) (stateObj: obj) =
        let config = unbox<MergeConfig> configObj
        let state = unbox<MergeState> stateObj

        match pull config.Budget config.CompareRows state.States with
        | Ok(Some(row, rest)) ->
            match state.Limit with
            | Some 1 ->
                closeAll config.Budget rest
                OpStep.OpRow(row, Op.Empty)
            | _ ->
                let nextLimit = state.Limit |> Option.map (fun n -> n - 1)
                let nextState = { Limit = nextLimit; States = rest }
                OpStep.OpRow(row, Op.ofState configObj (box nextState) mergeRunsStep)
        | Ok None -> OpStep.OpDone
        | Error e -> OpStep.OpError e

    /// マージ済みのrunから行を順に返すOpを組み立てる。
    /// `limit` に達したら残りのrunを閉じ、一時ファイルを残さずに終了する。
    /// 行ごとにクロージャを作らず、状態だけを差し替えて進む。
    let private mergeRuns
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
            let config =
                {
                    Budget = budget
                    CompareRows = compareRows
                }

            let state = { Limit = limit; States = states }
            Op.ofState (box config) (box state) mergeRunsStep

    /// 受け皿をメモリ上で整列する（top-Nなら先頭だけを返す）。
    let private inMemory (compareRows: Row -> Row -> int) (limit: int option) (buf: Row list) =
        let sorted = buf |> List.toArray |> Array.sortWith compareRows

        match limit with
        | Some n when n <= 0 -> [||]
        | Some n when sorted.Length > n -> Array.sub sorted 0 n
        | _ -> sorted
        |> Op.ofArray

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
            | Ok path -> combine budget compareRows stamp nextSerial known (count + 1) (path :: outputs) rest
            | Error e ->
                SpillRun.forget (List.concat rest)
                SpillRun.forget known
                SpillRun.forget outputs
                err e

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
        | Ok reduced ->
            match openAll budget [] reduced with
            | Ok states -> ret (mergeRuns budget compareRows limit states)
            | Error e ->
                SpillRun.forget reduced
                err e
        | Error e ->
            SpillRun.forget runPaths
            err e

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
            | Ok runPaths -> mergeFinalRunsOf budget compareRows limit stamp written runPaths
            | Error e ->
                SpillRun.forget paths
                err e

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

    /// 入力を1行ずつ受け、バジェット超過時にrunを書き出す。
    [<TailCall>]
    let rec private ingest
        (buf: Row list)
        (bufBytes: int64)
        (written: int)
        (paths: string list)
        (stamp: string)
        (budget: MemoryBudget)
        (check: 'S -> Row -> DbResult<'S>)
        (compareRows: Row -> Row -> int)
        (limit: int option)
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
            | DbOk state' ->
                let size = int64 (ValueCodec.managedRowBytes row)

                if not (List.isEmpty buf) && MemoryBudget.exceeded (budget.Sort, bufBytes + size) then
                    match writeBufferRun budget compareRows limit stamp written buf with
                    | Ok p ->
                        ingest
                            []
                            0L
                            (written + 1)
                            (p :: paths)
                            stamp
                            budget
                            check
                            compareRows
                            limit
                            state'
                            (Op.emit row tail)
                    | Error e ->
                        SpillRun.forget paths
                        err e
                else
                    ingest (row :: buf) (bufBytes + size) written paths stamp budget check compareRows limit state' tail
            | DbErr e ->
                SpillRun.forget paths
                err e

    /// 昇順の先頭配列へ挿入する位置を求める（等しい行は後ろへ入れる）。
    [<TailCall>]
    let rec private topNPositionOf (compareRows: Row -> Row -> int) (row: Row) (best: Row array) (i: int) =
        if i >= best.Length then i
        elif compareRows row best.[i] < 0 then i
        else topNPositionOf compareRows row best (i + 1)

    /// 昇順の先頭配列へ1行を挿入する。
    /// 上限に達していて入らない行は同じ配列を返す（割当なし）。
    let private insertTopN (compareRows: Row -> Row -> int) (limit: int) (best: Row array) (row: Row) =
        let count = best.Length
        let pos = topNPositionOf compareRows row best 0

        if pos >= count && count >= limit then
            best
        else
            let nextCount = min limit (count + 1)
            let next = Array.zeroCreate<Row> nextCount

            if pos > 0 then
                Array.blit best 0 next 0 pos

            next.[pos] <- row
            let tailCount = nextCount - pos - 1

            if tailCount > 0 then
                Array.blit best pos next (pos + 1) tailCount

            next

    /// 入力を1回走査し、先頭n行だけをメモリに保持する。
    [<TailCall>]
    let rec private topNLoop
        (check: 'S -> Row -> DbResult<'S>)
        (compareRows: Row -> Row -> int)
        (limit: int)
        (state: 'S)
        (best: Row array)
        (next: Op)
        =
        match Op.next next with
        | OpStep.OpRow(row, tail) ->
            match check state row with
            | DbOk state' -> topNLoop check compareRows limit state' (insertTopN compareRows limit best row) tail
            | DbErr e -> err e
        | OpStep.OpDone -> ret (Op.ofArray best)
        | OpStep.OpError e -> err e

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
        | Some n when n >= 0 && n <= TopNMaxLimit -> topNLoop check compareRows n init [||] src
        | _ ->
            let stamp = System.Guid.NewGuid().ToString "N"
            ingest [] 0L 0 [] stamp budget check compareRows limit init src
