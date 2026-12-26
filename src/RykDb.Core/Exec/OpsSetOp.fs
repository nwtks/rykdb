// ===========================================================================
// OpsSetOp — 集合演算（UNION / INTERSECT / EXCEPT）。
//
// UNION ALLは枝の単純な連結（`Op.append`）なのでOptimizerが行う。
// ここでは重複を除くUNION、INTERSECT、EXCEPTを実装する。
// 行の等値はDISTINCTと同じ `SqlValueCompare.keyNormalize` + KeyBuilderの符号化キーで判定する。
// INTERSECT / EXCEPTは両入力を符号化キー順に整列し（ExtSortが上限超過を退避する）、
// 重複を落としてから1行ずつ突き合わせる。
// 依存: Bytes / DbError / ExtSort / KeyBuilder / Op / OpsDistinct / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal OpsSetOp =
    /// キー列で比較する（整列用）。
    let private compareKeyed (a: Row) (b: Row) =
        match a.[a.Length - 1], b.[b.Length - 1] with
        | SqlValue.Blob x, SqlValue.Blob y -> Bytes.compare x y
        | _ -> 0

    /// 行の符号化キーを作る。
    let private keyBytesOf (row: Row) =
        KeyBuilder.ofValues (Array.map SqlValueCompare.keyNormalize row)

    /// 行末に符号化キーを足した行。
    /// 整列と突き合わせの間だけキーを保持し、出力の直前に剥がす。
    let private addKey (row: Row) =
        match keyBytesOf row with
        | Error e -> DbErr e
        | Ok key -> DbOk(Array.append row [| SqlValue.Blob key |])

    /// キー列つきの行を符号化キー順に整列する。
    let private sortKeyedRows (budget: MemoryBudget) (src: Op) =
        ExtSort.sortRowsWithLimit budget () (fun () _ -> DbOk()) compareKeyed None (Op.map addKey src)

    /// キー列（末尾のBLOB）を取り出す。
    let private keyOf (row: Row) =
        match row.[row.Length - 1] with
        | SqlValue.Blob key -> Ok key
        | _ -> Error(DbError.internalError "集合演算の行にキー列がありません")

    /// 直前のキーと同じか（整列済みなので隣接だけ見る）。
    let private isSameKey (prev: byte array option) (key: byte array) =
        match prev with
        | Some p -> Bytes.compare p key = 0
        | None -> false

    /// キー順のストリームから同じキーの重複を落とす（キー列は残す）。
    /// 整列済みなので隣接する同じキーだけを見ればよい。
    let rec private dedupeKeyed (prev: byte array option) (cur: Op) =
        Op.pull
            (fun row nxt ->
                match keyOf row with
                | Error e -> OpStep.OpError e
                | Ok key ->
                    if isSameKey prev key then
                        Op.next (dedupeKeyed prev nxt)
                    else
                        OpStep.OpRow(row, dedupeKeyed (Some key) nxt))
            cur

    /// 整列済みストリームの重複を落とす。
    let private dedupeSorted = dedupeKeyed None

    /// 入力を符号化キー順に整列して重複を落とす（キー列つき）。
    /// `ExtSort` が作業メモリの上限を超えた分を一時ファイルへ退避する。
    let private sortDistinctKeyed (budget: MemoryBudget) (src: Op) =
        sortKeyedRows budget src |> Result.map dedupeSorted

    /// キー列を除いた行。
    let private rowOf (row: Row) = Array.sub row 0 (row.Length - 1)

    /// 突き合わせの現在行。
    type private Peeked =
        {
            Row: Row
            Key: byte array
            /// この行の次（未読の続き）。
            Rest: Op
        }

    /// キー列つきの1行を保留行へ変換する。
    let private peekedOf (row: Row) (rest: Op) =
        match keyOf row with
        | Error e -> Error e
        | Ok key ->
            Ok(
                Some
                    {
                        Row = rowOf row
                        Key = key
                        Rest = rest
                    }
            )

    /// 1行読む（キー列は取り出して保持する）。
    let private peek (src: Op) =
        match Op.next src with
        | OpStep.OpError e -> Error e
        | OpStep.OpDone -> Ok None
        | OpStep.OpRow(row, rest) -> peekedOf row rest

    /// 保留行が無いときに次を読む。
    let private ensureFromRest (rest: Op) =
        match peek rest with
        | Error e -> Error e
        | Ok None -> Ok(None, Op.Empty)
        | Ok(Some p) -> Ok(Some p, p.Rest)

    /// 現在行を用意する。
    /// `rest` は「保留行の次」を指す（保留行を消費したらそのまま次へ進めばよい）。
    let private ensure (pending: Peeked option) (rest: Op) =
        match pending with
        | Some p -> Ok(Some p, rest)
        | None -> ensureFromRest rest

    /// 突き合わせの次の動作。
    type private MergeAction =
        | MergeDone
        | MergeEmit of Row * Peeked option * Op * Peeked option * Op
        | MergeSkip of Peeked option * Op * Peeked option * Op

    /// 左右の現在行から次の動作を決める（再帰は呼び出し側へ残す）。
    let private mergeActionOf (matches: bool) (left: Peeked) (nextLeft: Op) (right: Peeked option) (nextRight: Op) =
        match right with
        | None ->
            if matches then
                MergeDone
            else
                MergeEmit(left.Row, None, nextLeft, None, Op.Empty)
        | Some r ->
            match Bytes.compare left.Key r.Key with
            | 0 ->
                if matches then
                    MergeEmit(left.Row, None, nextLeft, None, nextRight)
                else
                    MergeSkip(None, nextLeft, None, nextRight)
            | c when c < 0 ->
                if matches then
                    MergeSkip(None, nextLeft, Some r, nextRight)
                else
                    MergeEmit(left.Row, None, nextLeft, Some r, nextRight)
            | _ -> MergeSkip(Some left, nextLeft, None, nextRight)

    /// INTERSECT / EXCEPTの突き合わせ本体。
    /// `matches` は「一致した行を出す」= INTERSECT、「一致しない行を出す」= EXCEPT。
    /// 両入力はキー順に整列済みで、同じキーの行は1つだけである。
    let rec private mergeStep
        (matches: bool)
        (leftPending: Peeked option)
        (leftRest: Op)
        (rightPending: Peeked option)
        (rightRest: Op)
        =
        Op.compute (fun () ->
            match ensure leftPending leftRest with
            | Error e -> OpStep.OpError e
            | Ok(None, _) -> OpStep.OpDone
            | Ok(Some left, nextLeft) ->
                match ensure rightPending rightRest with
                | Error e -> OpStep.OpError e
                | Ok(None, _) ->
                    match mergeActionOf matches left nextLeft None Op.Empty with
                    | MergeDone -> OpStep.OpDone
                    | MergeEmit(row, lp, lr, rp, rr) -> OpStep.OpRow(row, mergeStep matches lp lr rp rr)
                    | MergeSkip(lp, lr, rp, rr) -> Op.next (mergeStep matches lp lr rp rr)
                | Ok(Some right, nextRight) ->
                    match mergeActionOf matches left nextLeft (Some right) nextRight with
                    | MergeDone -> OpStep.OpDone
                    | MergeEmit(row, lp, lr, rp, rr) -> OpStep.OpRow(row, mergeStep matches lp lr rp rr)
                    | MergeSkip(lp, lr, rp, rr) -> Op.next (mergeStep matches lp lr rp rr))

    /// 両入力を整列・重複除去してから突き合わせる。
    let private mergeSorted (budget: MemoryBudget) (matches: bool) (left: Op) (right: Op) =
        sortDistinctKeyed budget left
        >>= fun l ->
            sortDistinctKeyed budget right
            >>= fun r -> ret (mergeStep matches None l None r)

    /// 枝のOpを出現順に連結する。
    let private concat =
        function
        | [] -> Op.Empty
        | first :: rest -> List.fold (fun acc branch -> Op.append acc branch) first rest

    /// UNION ALLは枝を連結するだけ。
    let private unionAllBranches (branches: Op list) = ret (concat branches)

    /// UNIONは連結してDISTINCTをかける。
    let private unionBranches (budget: MemoryBudget) (branches: Op list) =
        ret (OpsDistinct.distinct budget (concat branches))

    /// INTERSECT（両方に現れる行を左の値で返す）。
    let private intersect (budget: MemoryBudget) (left: Op) (right: Op) = mergeSorted budget true left right

    /// EXCEPT（左にだけ現れる行を左の値で返す）。
    let private except (budget: MemoryBudget) (left: Op) (right: Op) = mergeSorted budget false left right

    /// 左から順に二項演算で畳み込む。
    let private foldBranches (step: Op -> Op -> Result<Op, DbError>) =
        function
        | [] -> ret Op.Empty
        | first :: rest -> foldOk (fun acc branch -> step acc branch) first rest

    /// 集合演算の枝のOpを1つにまとめる。
    /// - `UNION ALL` は連結のみ。
    /// - `UNION` は連結してDISTINCT（`OpsDistinct` が退避も行う）。
    /// - `INTERSECT` / `EXCEPT` は左から順に突き合わせる。
    let combine (budget: MemoryBudget) (kind: SetOperationKind) (branches: Op list) =
        match kind with
        | SetOperationKind.UnionAll -> unionAllBranches branches
        | SetOperationKind.Union -> unionBranches budget branches
        | SetOperationKind.Intersect -> foldBranches (intersect budget) branches
        | SetOperationKind.Except -> foldBranches (except budget) branches
