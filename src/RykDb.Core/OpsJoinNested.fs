// ===========================================================================
// OpsJoinNested — 入れ子ループ / 索引入れ子ループのJOIN。
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinNested =
    /// nested loop結合の内側ループ（1つの左行 × 右の全行）を回す共通処理。
    /// `resolve` は呼び出し側で1回だけ準備する（左行ごとに作り直さない）。
    /// onExhausted matchedは右を最後まで試し終えたときのOp。
    /// onError error matchedはON句の評価が失敗したときのOp。
    /// matchedは「この左行で既に一致を出したか」。
    /// INNERはどちらもmatchedを無視し、LEFTだけがNULL拡張と継続を使い分ける。
    /// 結合述語を左右の行へ評価する。
    let private joinPred (resolve: Prepared) (on: Expr) (l: SqlValue array) (r: SqlValue array) =
        Eval.matchesJoinedV resolve l r on

    /// nested loopの1ステップを遅延して作る。
    [<TailCall>]
    let rec private joinLoopGo
        (onExhausted: bool -> Op)
        (onError: DbError -> bool -> Op)
        (lrow: SqlValue array)
        (rightRows: SqlValue array array)
        (resolve: Prepared)
        (on: Expr)
        (matched: bool)
        (i: int)
        =
        Op.compute (fun () -> joinLoopAdvance onExhausted onError lrow rightRows resolve on matched i)

    /// nested loopの内側を1行進める。
    and private joinLoopAdvance
        (onExhausted: bool -> Op)
        (onError: DbError -> bool -> Op)
        (lrow: SqlValue array)
        (rightRows: SqlValue array array)
        (resolve: Prepared)
        (on: Expr)
        (matched: bool)
        (j: int)
        =
        if j >= rightRows.Length then
            Op.next (onExhausted matched)
        else
            let rrow = rightRows.[j]

            match joinPred resolve on lrow rrow with
            | DbOk true ->
                OpStep.OpRow(
                    Array.append lrow rrow,
                    joinLoopGo onExhausted onError lrow rightRows resolve on true (j + 1)
                )
            | DbOk false -> joinLoopAdvance onExhausted onError lrow rightRows resolve on matched (j + 1)
            | DbErr e -> Op.next (onError e matched)

    /// 入れ子ループの本体（一致ごとにemitする）。
    let private joinLoop
        (onExhausted: bool -> Op)
        (onError: DbError -> bool -> Op)
        (lrow: SqlValue array)
        (rightRows: SqlValue array array)
        (resolve: Prepared)
        (on: Expr)
        =
        joinLoopGo onExhausted onError lrow rightRows resolve on false 0

    /// INNERの内側ループ（左行を1つずつ進める）。
    let rec private innerJoinRows (resolve: Prepared) (rightRows: SqlValue array array) (on: Expr) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                Op.next (
                    joinLoop
                        (fun _ -> innerJoinRows resolve rightRows on lnext)
                        (fun e _ -> Op.compute (fun () -> OpStep.OpError e))
                        lrow
                        rightRows
                        resolve
                        on
                ))
            cur

    /// INNER結合（左右とも配列）。
    let private innerJoinArrays
        (leftSchema: Schema)
        (left: Op)
        (rightSchema: Schema)
        (rightRows: SqlValue array array)
        (on: Expr)
        =
        let resolve = Eval.prepare (Schema.concat leftSchema rightSchema) [ on ]
        innerJoinRows resolve rightRows on left

    /// ON句評価失敗時のOp。
    let private leftJoinOnError (e: DbError) _ = Op.compute (fun () -> OpStep.OpError e)

    /// LEFT JOINの内側ループ（左行を1つずつ進める）。
    [<TailCall>]
    let rec private leftJoinRows
        (resolve: Prepared)
        (rightRows: SqlValue array array)
        (on: Expr)
        (width: int)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                Op.next (
                    joinLoop
                        (leftJoinOnExhausted resolve rightRows on width lrow lnext)
                        leftJoinOnError
                        lrow
                        rightRows
                        resolve
                        on
                ))
            cur

    /// 右が尽きたときのNULL拡張と継続を作る。
    and private leftJoinOnExhausted
        (resolve: Prepared)
        (rightRows: SqlValue array array)
        (on: Expr)
        (width: int)
        (lrow: SqlValue array)
        (lnext: Op)
        (matched: bool)
        =
        if matched then
            leftJoinRows resolve rightRows on width lnext
        else
            Op.emit (OpsJoinShared.padWithNulls lrow width) (leftJoinRows resolve rightRows on width lnext)

    /// LEFT結合（左右とも配列）。
    let private leftJoinArrays
        (leftSchema: Schema)
        (left: Op)
        (rightSchema: Schema)
        (rightRows: SqlValue array array)
        (on: Expr)
        =
        let resolve = Eval.prepare (Schema.concat leftSchema rightSchema) [ on ]
        leftJoinRows resolve rightRows on rightSchema.Columns.Length left

    /// 退避右側の入れ子ループ（ブロック単位）。
    /// 左をブロックに溜め、右はブロックごとに1回だけ先頭から読む。
    /// I/OはO((左行数 / ブロック行数) × 右行数) に減る（旧実装は左行ごとに再読込）。
    /// 出力順は右行優先（1右行に対してブロック内の左を回す）で、
    /// `ORDER BY` が無い限りSQLは行順を保証しない。
    /// <remarks>
    /// 各ステップは `Op.compute` の継続内で1段だけ進み、スタックは積み上がらない。
    /// `matched` はブロック局所のスクラッチで、演算子の外へ出さない。
    /// </remarks>
    let rec private spilledBlockLoad
        (isLeft: bool)
        (budget: MemoryBudget)
        (spool: RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (width: int)
        (acc: ResizeArray<SqlValue array>)
        (cur: Op)
        =
        if acc.Count >= OpsJoinShared.SpilledBlockRows then
            spilledBlockStart isLeft budget spool resolve on width (acc.ToArray()) cur
        else
            Op.compute (fun () ->
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone ->
                    if acc.Count = 0 then
                        Spill.forgetSpool budget.Scope spool
                        Spill.deleteSpool spool
                        OpStep.OpDone
                    else
                        Op.next (spilledBlockStart isLeft budget spool resolve on width (acc.ToArray()) cur)
                | OpStep.OpRow(lrow, nxt) ->
                    acc.Add lrow
                    Op.next (spilledBlockLoad isLeft budget spool resolve on width acc nxt))

    /// 退避した右を1ブロック読み、左の各行との照合を始める。
    and private spilledBlockStart
        (isLeft: bool)
        (budget: MemoryBudget)
        (spool: RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (width: int)
        (leftRows: SqlValue array array)
        (lnext: Op)
        =
        match Spill.reopenKeep budget.Scope spool with
        | Error e -> Op.compute (fun () -> OpStep.OpError e)
        | Ok rows ->
            let matched = Array.create leftRows.Length false

            Op.compute (fun () ->
                Op.next (spilledBlockNext isLeft budget spool resolve on width leftRows lnext matched rows))

    /// 右の次の行へ進め、ブロック終端で左の次のブロックへ移る。
    and private spilledBlockNext
        (isLeft: bool)
        (budget: MemoryBudget)
        (spool: RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (width: int)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        (rows: Op)
        =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                Op.next (spilledBlockFinish isLeft budget spool resolve on width leftRows lnext matched 0)
            | OpStep.OpRow(rrow, rest) ->
                Op.next (spilledBlockCompare isLeft budget spool resolve on width leftRows lnext matched rest rrow 0))

    /// 左の1行と右の1行を比較し、一致なら出力する。
    and private spilledBlockCompare
        (isLeft: bool)
        (budget: MemoryBudget)
        (spool: RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (width: int)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        (rows: Op)
        (rrow: SqlValue array)
        (i: int)
        =
        if i >= leftRows.Length then
            spilledBlockNext isLeft budget spool resolve on width leftRows lnext matched rows
        else
            match Eval.matchesJoinedV resolve leftRows.[i] rrow on with
            | DbErr e -> Op.compute (fun () -> OpStep.OpError e)
            | DbOk false ->
                spilledBlockCompare isLeft budget spool resolve on width leftRows lnext matched rows rrow (i + 1)
            | DbOk true ->
                matched.[i] <- true

                Op.emit
                    (Array.append leftRows.[i] rrow)
                    (spilledBlockCompare isLeft budget spool resolve on width leftRows lnext matched rows rrow (i + 1))

    /// 左ブロックの照合を終え、未一致行のNULL拡張を行う。
    and private spilledBlockFinish
        (isLeft: bool)
        (budget: MemoryBudget)
        (spool: RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (width: int)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        (i: int)
        =
        if i >= leftRows.Length then
            spilledBlockLoad isLeft budget spool resolve on width (ResizeArray<SqlValue array>()) lnext
        elif isLeft && not matched.[i] then
            Op.emit
                (OpsJoinShared.padWithNulls leftRows.[i] width)
                (spilledBlockFinish isLeft budget spool resolve on width leftRows lnext matched (i + 1))
        else
            spilledBlockFinish isLeft budget spool resolve on width leftRows lnext matched (i + 1)

    /// INNER結合（右をスプールから読む）。
    let private innerJoinSpilled
        (budget: MemoryBudget)
        (spool: RowSpool)
        (leftSchema: Schema)
        (left: Op)
        (rightSchema: Schema)
        (on: Expr)
        =
        let resolve = Eval.prepare (Schema.concat leftSchema rightSchema) [ on ]
        spilledBlockLoad false budget spool resolve on 0 (ResizeArray<SqlValue array>()) left

    /// 右側を退避したときのLEFT JOIN。
    let private leftJoinSpilled
        (budget: MemoryBudget)
        (spool: RowSpool)
        (leftSchema: Schema)
        (left: Op)
        (rightSchema: Schema)
        (on: Expr)
        =
        let width = rightSchema.Columns.Length
        let resolve = Eval.prepare (Schema.concat leftSchema rightSchema) [ on ]
        spilledBlockLoad true budget spool resolve on width (ResizeArray<SqlValue array>()) left

    /// INNER JOIN（nested loop）。
    /// 右側は内側ループごとに先頭から引き直す。
    /// 一致が無い左行は捨て、ON句の評価が失敗したらクエリ全体をErrorで落とす。
    let innerJoin (budget: MemoryBudget) (leftSchema: Schema) (left: Op) (rightSchema: Schema) (right: Op) (on: Expr) =
        match OpsJoinShared.checkExprs leftSchema rightSchema [ on ] with
        | Error e -> err e
        | Ok() ->
            Spill.spool budget right
            >>= function
                | RowSpool.Memory rightRows -> ret (innerJoinArrays leftSchema left rightSchema rightRows on)
                | spool -> ret (innerJoinSpilled budget spool leftSchema left rightSchema on)

    /// LEFT JOIN。
    /// 左の行に右が1行も無ければNULLで埋める。
    /// ON句の評価が失敗したらクエリ全体をErrorで落とす。
    let leftJoin (budget: MemoryBudget) (leftSchema: Schema) (left: Op) (rightSchema: Schema) (right: Op) (on: Expr) =
        match OpsJoinShared.checkExprs leftSchema rightSchema [ on ] with
        | Error e -> err e
        | Ok() ->
            Spill.spool budget right
            >>= function
                | RowSpool.Memory rightRows -> ret (leftJoinArrays leftSchema left rightSchema rightRows on)
                | spool -> ret (leftJoinSpilled budget spool leftSchema left rightSchema on)


    /// INNER JOIN（インデックス入れ子ループ）。
    /// 索引検索の結果はmaterializeせず1行ずつ流す。
    let innerJoinIndexed
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (residual: Expr option)
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        =
        match OpsJoinShared.checkResidual leftSchema rightSchema residual with
        | Error e -> err e
        | Ok() ->
            ret (
                OpsJoinHash.joinProbe
                    false
                    leftSchema
                    left
                    leftKeys
                    rightSchema
                    residual
                    (fun row -> Ok(OpsJoinShared.keyOf row leftKeys))
                    lookupRows
            )

    /// LEFT JOIN（インデックス入れ子ループ）。
    let leftJoinIndexed
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (residual: Expr option)
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        =
        match OpsJoinShared.checkResidual leftSchema rightSchema residual with
        | Error e -> err e
        | Ok() ->
            ret (
                OpsJoinHash.joinProbe
                    true
                    leftSchema
                    left
                    leftKeys
                    rightSchema
                    residual
                    (fun row -> Ok(OpsJoinShared.keyOf row leftKeys))
                    lookupRows
            )
