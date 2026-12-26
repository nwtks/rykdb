// ===========================================================================
// Op — 1行取り出すpull演算子（Volcano方式）。
//
// Done             = 終わった
// Step (row, next) = rowを返した。続きはnext
// Compute f        = fを呼んで1行取り出す
//
// Computeが「ソースだけを包む1段」であることが要点。
// 変換・フィルタ・結合はすべて「上流のOpを受け取って、`unit -> ...` を返す関数」として書けるので、
// ソース側の状態を壊さずに不変のまま合成できる。
// `Compute` の関数は `next` を呼ぶまで評価されないので、無限長でもメモリは1行分だけ
// （`Step` の継続は構築時に評価済み）。
// 依存: DbError / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// 1行取り出すpull演算子。
/// <remarks>
/// one-shot: 値は1回だけ消費する。
/// `next` が返した継続（組の2番目）だけを次の行に使い、
/// 元の `Op` をもう一度 `next` してはいけない
/// （`Step` は同じ行を再び返し、`Compute` は継続を巻き戻す）。
/// 構築はこのモジュールの関数に限る
/// （`.fsi` でケースを隠して守る）。
/// </remarks>
[<RequireQualifiedAccess>]
type internal Op =
    | Done
    /// 1行と「その次」。
    /// nextは評価されるので長い連鎖を組むには向かない
    /// （遅延が必要なときはcomputeを使う）。
    | Step of Row * Op
    /// 「次に1行を返す関数」。
    /// 引数はunitなので遅延評価される。
    /// ソース側が「まだ計算していない」長い系列を表すときは必ずこれを使う。
    | Compute of (unit -> OpStep)
    /// 状態と共有ステップ関数を持つ遅延演算。
    /// 行ごとにクロージャを作らず、状態だけを差し替える。
    /// 2つの状態を直接持つことで、組の確保を避ける。
    | State of obj * obj * (obj -> obj -> OpStep)
    /// ソースの次の1行を継続へ渡す遅延演算。
    /// `compute` で包むと行ごとにクロージャを確保するため、専用のケースを持つ。
    | Pull of cont: (Row -> Op -> OpStep) * src: Op
    /// ソースのOpと整数カウンタを持つ遅延演算（take / skip）。
    /// 行ごとにクロージャも箱も作らず、状態だけを差し替える。
    | StateOp of cur: Op * count: int * step: (Op -> int -> OpStep)
    /// 一定間隔でキャンセルを確認しながらソースを流す遅延演算。
    /// 行ごとにクロージャを作らず、状態だけを差し替える。
    | Cancellable of cancel: System.Threading.CancellationToken * interval: int * count: int * cur: Op
    /// 配列の残りを順に返す状態。
    | ArrayState of rows: Row array * index: int
    /// ResizeArrayの残りを順に返す状態。
    | ResizeState of rows: ResizeArray<Row> * index: int

and [<Struct; NoEquality; NoComparison; RequireQualifiedAccess>] internal OpStep =
    | OpDone
    | OpError of error: DbError
    | OpRow of row: Row * next: Op

module internal Op =
    /// 空の演算子。
    let Empty = Op.Done

    /// 1行だけの演算子。
    let ofRow (row: Row) = Op.Step(row, Op.Done)

    /// 1行と「その次」を返す。
    /// `nxt` には `next` が返した継続をそのまま渡す（one-shot）。
    let emit (row: Row) (nxt: Op) = Op.Step(row, nxt)

    /// 「次に1行を返す関数」から演算子を作る。
    /// 関数は1回だけ呼ばれる想定（one-shot）。
    /// 返す値は `OpStep`（成功値は構造体なので `Ok` を確保しない）。
    let compute (f: unit -> OpStep) = Op.Compute f

    /// 状態と共有ステップ関数から演算子を作る。
    let ofState (state: obj) (extra: obj) (step: obj -> obj -> OpStep) = Op.State(state, extra, step)

    /// 配列を順に返す演算子。
    let ofArray (rows: Row array) =
        if Array.isEmpty rows then Empty else Op.ArrayState(rows, 0)

    /// ResizeArrayをコピーせず順に返す演算子。
    /// ハッシュ表のバケットのように、構築後に変更されない可変コレクションに使う。
    let ofResizeArray (rows: ResizeArray<Row>) =
        if rows.Count = 0 then Empty else Op.ResizeState(rows, 0)

    /// `next` の継続フレーム（ヒープ上の明示スタック）。
    /// `Pull` と `Cancellable` はソースの1行を引いてから結果を加工するため、
    /// 再帰呼び出しを末尾にできない。フレームを積んで反復処理にする。
    type private NextFrame =
        | PullFrame of (Row -> Op -> OpStep)
        | CancelFrame of System.Threading.CancellationToken * int * int

    /// 返ってきた `OpStep` へ、積んだフレームを内側から順に適用する（末尾再帰）。
    [<TailCall>]
    let rec private applyFrames (frames: NextFrame list) (step: OpStep) =
        match step with
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpRow(row, nxt) ->
            match frames with
            | [] -> OpStep.OpRow(row, nxt)
            | PullFrame cont :: [] -> cont row nxt
            | PullFrame cont :: rest -> applyFrames rest (cont row nxt)
            | CancelFrame(cancel, interval, count) :: rest ->
                applyFrames rest (OpStep.OpRow(row, Op.Cancellable(cancel, interval, count, nxt)))

    /// `Op` を1段進め、継続が必要ならフレームを積んでからソースへ進む（末尾再帰）。
    /// フレームが空のときは `Compute` / `State` / `StateOp` の本体を末尾呼び出しする。
    /// `applyFrames` へ渡すと本体が戻るまでフレームが残り、
    /// 本体が `Op.next` を自己再帰（`Op.compute` の継続内ループ）すると1行ごとに積まれる。
    [<TailCall>]
    let rec private drive (frames: NextFrame list) (op: Op) =
        match op with
        | Op.Done -> applyFrames frames OpStep.OpDone
        | Op.Step(row, nxt) -> applyFrames frames (OpStep.OpRow(row, nxt))
        | Op.Compute f ->
            match frames with
            | [] -> f ()
            | _ -> applyFrames frames (f ())
        | Op.Pull(cont, src) -> drive (PullFrame cont :: frames) src
        | Op.State(state, extra, step) ->
            match frames with
            | [] -> step state extra
            | _ -> applyFrames frames (step state extra)
        | Op.StateOp(cur, count, step) ->
            match frames with
            | [] -> step cur count
            | _ -> applyFrames frames (step cur count)
        | Op.Cancellable(cancel, interval, count, cur) ->
            let nextCount = count + 1
            let checkDue = nextCount >= interval
            let countAfter = if checkDue then 0 else nextCount

            if checkDue && cancel.IsCancellationRequested then
                applyFrames frames (OpStep.OpError(DbError.cancelled "クエリはキャンセルされました"))
            else
                drive (CancelFrame(cancel, interval, countAfter) :: frames) cur
        | Op.ArrayState(rows, i) ->
            if i < rows.Length then
                applyFrames frames (OpStep.OpRow(rows.[i], Op.ArrayState(rows, i + 1)))
            else
                applyFrames frames OpStep.OpDone
        | Op.ResizeState(rows, i) ->
            if i < rows.Count then
                applyFrames frames (OpStep.OpRow(rows.[i], Op.ResizeState(rows, i + 1)))
            else
                applyFrames frames OpStep.OpDone

    /// 1行取り出す。
    /// `Pull` / `Cancellable` の継続はヒープ上のフレームへ退避し、
    /// `drive` / `applyFrames` はともに末尾再帰でスタックを積まない。
    let next (op: Op) = drive [] op

    /// ソースの次の1行を引き出して継続に渡す。
    /// 継続は「行と残りのOp」を受け取り、返した `OpStep` をそのまま返す。
    /// 返した「その行の次」のOpが演算子の残りになる。
    let pull (cont: Row -> Op -> OpStep) (src: Op) = Op.Pull(cont, src)

    /// 行を1つ変換するステップ本体。
    /// 自分自身を継続として渡すため `[<TailCall>]` にはできない（TailAudit 既知）。
    let rec private mapStep (fObj: obj) (curObj: obj) =
        let f = unbox<Row -> DbResult<Row>> fObj
        let cur = unbox<Op> curObj

        match next cur with
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpRow(row, nxt) ->
            match f row with
            | DbErr e -> OpStep.OpError e
            | DbOk r -> OpStep.OpRow(r, Op.State(fObj, box nxt, mapStep))

    /// 行を1つ変換する。
    /// 失敗したら打切ってError。
    /// 変換後の行の「次」はmapを通した残りにする
    /// （nxtをそのまま渡すと変換が1行だけに効き、次から元に戻る）。
    let map (f: Row -> DbResult<Row>) (src: Op) = Op.State(box f, box src, mapStep)

    /// 述語に合う行まで読み飛ばすステップ本体。
    /// 自分自身を継続として渡すため `[<TailCall>]` にはできない（TailAudit 既知）。
    let rec private filterStep (pObj: obj) (curObj: obj) =
        let p = unbox<Row -> DbResult<bool>> pObj
        let cur = unbox<Op> curObj

        match next cur with
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpRow(row, nxt) ->
            match p row with
            | DbOk true -> OpStep.OpRow(row, Op.State(pObj, box nxt, filterStep))
            | DbOk false -> filterStep pObj (box nxt)
            | DbErr e -> OpStep.OpError e

    /// 述語で弾く。
    /// 偽の行は読み飛ばして次へ進む。
    let filter (p: Row -> DbResult<bool>) (src: Op) = Op.State(box p, box src, filterStep)

    /// `take` のステップ本体。
    /// 自分自身は継続の値として埋め込むだけで再帰呼び出ししない
    /// （次行は次の `next` 呼び出しで1段だけ進むためスタックは積まれない）。
    /// 関数値を引数に渡すため `[<TailCall>]` は付けられない。
    let rec private takeStep (cur: Op) (remaining: int) =
        if remaining <= 0 then
            OpStep.OpDone
        else
            match next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(row, nxt) -> OpStep.OpRow(row, Op.StateOp(nxt, remaining - 1, takeStep))

    /// 先頭n行だけ。
    /// n <= 0は0行（`LIMIT 0` は0行）。
    /// 「制限なし」は呼び出し側がtakeを呼ばないこと表す。
    let take (n: int) (src: Op) =
        if n <= 0 then Empty else Op.StateOp(src, n, takeStep)

    /// `skip` のステップ本体。
    [<TailCall>]
    let rec private skipStep (cur: Op) (remaining: int) =
        if remaining <= 0 then
            next cur
        else
            match next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(_, nxt) -> skipStep nxt (remaining - 1)

    /// 先頭n行を読み飛ばす。
    let skip (left: int) (cur: Op) =
        if left <= 0 then cur else Op.StateOp(cur, left, skipStep)

    /// `append` のステップ本体。
    /// 自分自身は継続の値として埋め込むだけで再帰呼び出ししない
    /// （次行は次の `next` 呼び出しで1段だけ進むためスタックは積まれない）。
    /// 関数値を引数に渡すため `[<TailCall>]` は付けられない。
    let rec private appendStep (secondObj: obj) (firstObj: obj) =
        let second = unbox<Op> secondObj
        let first = unbox<Op> firstObj

        match next first with
        | OpStep.OpDone -> next second
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpRow(row, nxt) -> OpStep.OpRow(row, Op.State(secondObj, box nxt, appendStep))

    /// 2つの演算子を順に連結する（左をすべて出してから右）。
    /// 右は左が尽きるまで評価しない（`State` の遅延を保つ）。
    let append (first: Op) (second: Op) =
        Op.State(box second, box first, appendStep)

    /// 一定間隔でキャンセルを確認する（キャンセル済みなら `Cancelled` を返す）。
    /// `CanBeCanceled` が偽なら包まずにそのまま返す（通常経路の割当を増やさない）。
    let cancellable (cancel: System.Threading.CancellationToken) (checkEvery: int) (src: Op) =
        if not cancel.CanBeCanceled then
            src
        else
            Op.Cancellable(cancel, max 1 checkEvery, 0, src)

    /// 上限超過のエラーを作る。
    let private resultTooLarge (maxRows: int64) (maxBytes: int64) =
        sprintf
            "SELECT結果が上限を超えました（上限: %s行 / %sバイト）。LIMITを付けるか、SessionOptionsで上限を変更するか、Session.TryOpenReaderで1行ずつ読んでください"
            (if maxRows >= 0L then sprintf "%d" maxRows else "無制限")
            (if maxBytes >= 0L then sprintf "%d" maxBytes else "無制限")
        |> DbError.capacity
        |> err

    /// 上限つきmaterializeの走査本体（末尾再帰）。
    [<TailCall>]
    let rec private drainRows
        (rowLimit: bool)
        (byteLimit: bool)
        (maxRows: int64)
        (maxBytes: int64)
        (acc: Row list)
        (count: int64)
        (bytes: int64)
        (cur: Op)
        =
        match next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (List.rev acc |> List.toArray)
        | OpStep.OpRow(row, nxt) ->
            if rowLimit && count >= maxRows then
                resultTooLarge maxRows maxBytes
            else
                let rowBytes = int64 (ValueCodec.managedRowBytes row)

                if byteLimit && rowBytes > maxBytes - bytes then
                    resultTooLarge maxRows maxBytes
                else
                    drainRows rowLimit byteLimit maxRows maxBytes (row :: acc) (count + 1L) (bytes + rowBytes) nxt

    /// 全行を上限つきで配列にmaterializeする。
    /// 上限を超えたら `CapacityError` を返し、部分結果は返さない。
    /// 上限が負なら無制限（`SessionOptions` の `-1`、または `ResultLimits.Unlimited`）。
    let toArrayLimited (maxRows: int64) (maxBytes: int64) (op: Op) =
        drainRows (maxRows >= 0L) (maxBytes >= 0L) maxRows maxBytes [] 0L 0L op
