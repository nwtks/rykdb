// ===========================================================================
// OpsSetOp — 集合演算（UNION / INTERSECT / EXCEPT）。
//
// UNION ALL は枝の単純な連結（`Op.append`）なので Optimizer が行う。
// ここでは重複を除く UNION、INTERSECT、EXCEPT を実装する。
// 行の等値は DISTINCT と同じ `SqlValue.keyNormalize` + KeyBuilder の符号化キーで判定する。
// INTERSECT / EXCEPT は両入力を符号化キー順に整列し（ExtSort が上限超過を退避する）、
// 重複を落としてから 1行ずつ突き合わせる。
// ===========================================================================

namespace RykDb.Core

module internal OpsSetOp =
    /// 行末に符号化キーを足した行。
    /// 整列と突き合わせの間だけキーを保持し、出力の直前に剥がす。
    let private addKey (row: SqlValue array) =
        match KeyBuilder.ofValues (Array.map SqlValue.keyNormalize row) with
        | Error e -> DbErr e
        | Ok key -> DbOk(Array.append row [| SqlValue.Blob key |])

    /// キー列（末尾の BLOB）を取り出す。
    let private keyOf (row: SqlValue array) =
        match row.[row.Length - 1] with
        | SqlValue.Blob key -> Ok key
        | _ -> Error(DbError.internalError "集合演算の行にキー列がありません")

    /// キー列を除いた行。
    let private rowOf (row: SqlValue array) = Array.sub row 0 (row.Length - 1)

    /// キー列で比較する（整列用）。
    let private compareKeyed (a: SqlValue array) (b: SqlValue array) =
        match a.[a.Length - 1], b.[b.Length - 1] with
        | SqlValue.Blob x, SqlValue.Blob y -> Bytes.compare x y
        | _ -> 0

    /// キー順のストリームから同じキーの重複を落とす（キー列は残す）。
    /// 整列済みなので隣接する同じキーだけを見ればよい。
    let rec private dedupeKeyed (prev: byte array option) (cur: Op) =
        Op.pull
            (fun row nxt ->
                match keyOf row with
                | Error e -> OpStep.OpError e
                | Ok key ->
                    match prev with
                    | Some p when Bytes.compare p key = 0 -> Op.next (dedupeKeyed prev nxt)
                    | _ -> OpStep.OpRow(row, dedupeKeyed (Some key) nxt))
            cur

    /// 入力を符号化キー順に整列して重複を落とす（キー列つき）。
    /// `ExtSort` が作業メモリの上限を超えた分を一時ファイルへ退避する。
    let private sortDistinctKeyed (budget: MemoryBudget) (src: Op) =
        ExtSort.sortRows budget () (fun () _ -> DbOk()) compareKeyed (Op.map addKey src)
        |> Result.map (dedupeKeyed None)

    /// 突き合わせの現在行。
    type private Peeked =
        {
            Row: SqlValue array
            Key: byte array
            /// この行の次（未読の続き）。
            Rest: Op
        }

    /// 1行読む（キー列は取り出して保持する）。
    let private peek (src: Op) =
        match Op.next src with
        | OpStep.OpError e -> Error e
        | OpStep.OpDone -> Ok None
        | OpStep.OpRow(row, rest) ->
            match keyOf row with
            | Error e -> Error e
            | Ok key ->
                Some
                    {
                        Row = rowOf row
                        Key = key
                        Rest = rest
                    }
                |> Ok

    /// 現在行を用意する。
    /// `rest` は「保留行の次」を指す（保留行を消費したらそのまま次へ進めばよい）。
    let private ensure (pending: Peeked option) (rest: Op) =
        match pending with
        | Some p -> Ok(Some p, rest)
        | None ->
            match peek rest with
            | Error e -> Error e
            | Ok None -> Ok(None, Op.Empty)
            | Ok(Some p) -> Ok(Some p, p.Rest)

    /// INTERSECT / EXCEPT の突き合わせ本体。
    /// `matches` は「一致した行を出す」= INTERSECT、「一致しない行を出す」= EXCEPT。
    /// 両入力はキー順に整列済みで、同じキーの行は 1つだけである。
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
                    if matches then
                        OpStep.OpDone
                    else
                        OpStep.OpRow(left.Row, mergeStep matches None nextLeft None Op.Empty)
                | Ok(Some right, nextRight) ->
                    match Bytes.compare left.Key right.Key with
                    | 0 ->
                        if matches then
                            OpStep.OpRow(left.Row, mergeStep matches None nextLeft None nextRight)
                        else
                            Op.next (mergeStep matches None nextLeft None nextRight)
                    | c when c < 0 ->
                        if matches then
                            Op.next (mergeStep matches None nextLeft (Some right) nextRight)
                        else
                            OpStep.OpRow(left.Row, mergeStep matches None nextLeft (Some right) nextRight)
                    | _ -> Op.next (mergeStep matches (Some left) nextLeft None nextRight))

    /// 左から順に二項演算で畳み込む。
    let private foldBranches (step: Op -> Op -> Result<Op, DbError>) =
        function
        | [] -> ret Op.Empty
        | first :: rest -> foldOk (fun acc branch -> step acc branch) first rest

    /// INTERSECT（両方に現れる行を左の値で返す）。
    let private intersect (budget: MemoryBudget) (left: Op) (right: Op) =
        sortDistinctKeyed budget left
        >>= fun l -> sortDistinctKeyed budget right >>= fun r -> ret (mergeStep true None l None r)

    /// EXCEPT（左にだけ現れる行を左の値で返す）。
    let private except (budget: MemoryBudget) (left: Op) (right: Op) =
        sortDistinctKeyed budget left
        >>= fun l -> sortDistinctKeyed budget right >>= fun r -> ret (mergeStep false None l None r)

    /// 枝の Op を出現順に連結する。
    let private concat =
        function
        | [] -> Op.Empty
        | first :: rest -> List.fold (fun acc branch -> Op.append acc branch) first rest

    /// 集合演算の枝の Op を 1つにまとめる。
    /// - `UNION ALL` は連結のみ。
    /// - `UNION` は連結して DISTINCT（`OpsDistinct` が退避も行う）。
    /// - `INTERSECT` / `EXCEPT` は左から順に突き合わせる。
    let combine (budget: MemoryBudget) (kind: SetOperationKind) (branches: Op list) =
        match kind with
        | SetOperationKind.UnionAll -> ret (concat branches)
        | SetOperationKind.Union -> ret (OpsDistinct.distinct budget (concat branches))
        | SetOperationKind.Intersect -> foldBranches (intersect budget) branches
        | SetOperationKind.Except -> foldBranches (except budget) branches
