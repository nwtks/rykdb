// ===========================================================================
// OpsJoinNested — 入れ子ループ / 索引入れ子ループのJOIN。
// 依存: Eval / EvalPrepare / JoinKeyCodec / Op / OpsJoinHash / Schema / SpillSpool
// ===========================================================================

namespace RykDb.Core

/// 入れ子ループ結合の共通引数。
type internal NestedJoinContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        RightSchema: Schema
        Right: Op
        On: Expr
    }

/// 索引入れ子ループの共通引数。
type internal IndexedJoinContext =
    {
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Residual: Expr option
        LookupRows: Row -> Result<Op, DbError>
        /// バッチ版のlookup（指定時は左行をブロック単位でまとめて引く）。
        LookupBatch: (SqlValue array array -> Result<Op array, DbError>) option
        /// 1バッチの左行数（0ならLookupRowsを1件ずつ呼ぶ）。
        BatchSize: int
    }

module internal OpsJoinNested =
    /// 右側の列数（NULL埋めの幅）。
    let private nestedWidthOf (ctx: NestedJoinContext) = ctx.RightSchema.Columns.Length

    /// nested loop結合の内側ループ（1つの左行 × 右の全行）を回す共通処理。
    /// `resolve` は呼び出し側で1回だけ準備する（左行ごとに作り直さない）。
    /// onExhausted matchedは右を最後まで試し終えたときのOp。
    /// onError error matchedはON句の評価が失敗したときのOp。
    /// matchedは「この左行で既に一致を出したか」。
    /// INNERはどちらもmatchedを無視し、LEFTだけがNULL拡張と継続を使い分ける。
    /// 結合述語を左右の行へ評価する。
    let private joinPred (ctx: NestedJoinContext) (resolve: Prepared) (l: Row) (r: Row) =
        Eval.matchesJoinedV resolve l r ctx.On

    /// ON句の評価失敗をOpにする。
    let private joinOnError (e: DbError) = Op.compute (fun () -> OpStep.OpError e)

    /// nested loopの1ステップを遅延して作る。
    [<TailCall>]
    let rec private joinLoopGo
        (ctx: NestedJoinContext)
        (onExhausted: bool -> Op)
        (lrow: Row)
        (rightRows: Row array)
        (resolve: Prepared)
        (matched: bool)
        (i: int)
        =
        Op.compute (fun () -> joinLoopAdvance ctx onExhausted lrow rightRows resolve matched i)

    /// nested loopの内側を1行進める。
    and private joinLoopAdvance
        (ctx: NestedJoinContext)
        (onExhausted: bool -> Op)
        (lrow: Row)
        (rightRows: Row array)
        (resolve: Prepared)
        (matched: bool)
        (j: int)
        =
        if j >= rightRows.Length then
            Op.next (onExhausted matched)
        else
            let rrow = rightRows.[j]

            match joinPred ctx resolve lrow rrow with
            | DbOk true ->
                OpStep.OpRow(Array.append lrow rrow, joinLoopGo ctx onExhausted lrow rightRows resolve true (j + 1))
            | DbOk false -> joinLoopAdvance ctx onExhausted lrow rightRows resolve matched (j + 1)
            | DbErr e -> Op.next (joinOnError e)

    /// 入れ子ループの本体（一致ごとにemitする）。
    let private joinLoop
        (ctx: NestedJoinContext)
        (onExhausted: bool -> Op)
        (lrow: Row)
        (rightRows: Row array)
        (resolve: Prepared)
        =
        joinLoopGo ctx onExhausted lrow rightRows resolve false 0

    /// 退避右側の入れ子ループ（ブロック単位）。
    /// 左をブロックに溜め、右はブロックごとに1回だけ先頭から読む。
    /// I/OはO((左行数 / ブロック行数) × 右行数) に減る（旧実装は左行ごとに再読込）。
    /// 出力順は右行優先（1右行に対してブロック内の左を回す）で、
    /// `ORDER BY` が無い限りSQLは行順を保証しない。
    /// <remarks>
    /// 各ステップは `Op.compute` の継続内で1段だけ進み、スタックは積み上がらない。
    /// `matched` はブロック局所のスクラッチで、演算子の外へ出さない。
    /// </remarks>
    /// 退避spoolを忘れて削除する。
    let private spilledForgetSpoolOf (ctx: NestedJoinContext) (spool: RowSpool) =
        SpillSpool.forgetSpool ctx.Budget.Scope spool
        SpillSpool.deleteSpool spool

    /// 退避spoolを作業スコープで開き直す。
    let private spilledReopenRowsOf (ctx: NestedJoinContext) (spool: RowSpool) =
        SpillSpool.reopenKeep ctx.Budget.Scope spool

    /// 左1行と右1行を照合し、一致ならフラグを立てる。
    let private spilledCompareOne
        (ctx: NestedJoinContext)
        (resolve: Prepared)
        (leftRows: Row array)
        (matched: bool array)
        (rrow: Row)
        (i: int)
        =
        match Eval.matchesJoinedV resolve leftRows.[i] rrow ctx.On with
        | DbErr e -> DbErr e
        | DbOk false -> DbOk false
        | DbOk true ->
            matched.[i] <- true
            DbOk true

    /// 一致行は `左 ++ 右` の列順で作る。
    let private spilledJoinedRowOf (leftRows: Row array) (i: int) (rrow: Row) = Array.append leftRows.[i] rrow

    /// 未一致の左行を右幅までNULLで埋める。
    let private spilledPaddedRowOf (ctx: NestedJoinContext) (leftRows: Row array) (i: int) =
        JoinKeyCodec.padWithNulls leftRows.[i] (nestedWidthOf ctx)

    /// 退避した右入力を左ブロック分だけ読み込む本体。
    let rec private spilledBlockLoad
        (ctx: NestedJoinContext)
        (isLeft: bool)
        (spool: RowSpool)
        (resolve: Prepared)
        (acc: Row list)
        (cur: Op)
        =
        if acc.Length >= JoinKeyCodec.SpilledBlockRows then
            spilledBlockStart ctx isLeft spool resolve (List.rev acc |> List.toArray) cur
        else
            Op.compute (fun () ->
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone ->
                    if acc.Length = 0 then
                        spilledForgetSpoolOf ctx spool
                        OpStep.OpDone
                    else
                        Op.next (spilledBlockStart ctx isLeft spool resolve (List.rev acc |> List.toArray) cur)
                | OpStep.OpRow(lrow, nxt) -> Op.next (spilledBlockLoad ctx isLeft spool resolve (lrow :: acc) nxt))

    /// 退避した右を1ブロック読み、左の各行との照合を始める。
    and private spilledBlockStart
        (ctx: NestedJoinContext)
        (isLeft: bool)
        (spool: RowSpool)
        (resolve: Prepared)
        (leftRows: Row array)
        (lnext: Op)
        =
        match spilledReopenRowsOf ctx spool with
        | Error e -> Op.compute (fun () -> OpStep.OpError e)
        | Ok rows ->
            let matched = Array.create leftRows.Length false
            Op.compute (fun () -> Op.next (spilledBlockNext ctx isLeft spool resolve leftRows lnext matched rows))

    /// 右の次の行へ進め、ブロック終端で左の次のブロックへ移る。
    and private spilledBlockNext
        (ctx: NestedJoinContext)
        (isLeft: bool)
        (spool: RowSpool)
        (resolve: Prepared)
        (leftRows: Row array)
        (lnext: Op)
        (matched: bool array)
        (rows: Op)
        =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> Op.next (spilledBlockFinish ctx isLeft spool resolve leftRows lnext matched 0)
            | OpStep.OpRow(rrow, rest) ->
                Op.next (spilledBlockCompare ctx isLeft spool resolve leftRows lnext matched rest rrow 0))

    /// 左の1行と右の1行を比較し、一致なら出力する。
    and private spilledBlockCompare
        (ctx: NestedJoinContext)
        (isLeft: bool)
        (spool: RowSpool)
        (resolve: Prepared)
        (leftRows: Row array)
        (lnext: Op)
        (matched: bool array)
        (rows: Op)
        (rrow: Row)
        (i: int)
        =
        if i >= leftRows.Length then
            spilledBlockNext ctx isLeft spool resolve leftRows lnext matched rows
        else
            match spilledCompareOne ctx resolve leftRows matched rrow i with
            | DbErr e -> Op.compute (fun () -> OpStep.OpError e)
            | DbOk false -> spilledBlockCompare ctx isLeft spool resolve leftRows lnext matched rows rrow (i + 1)
            | DbOk true ->
                Op.emit
                    (spilledJoinedRowOf leftRows i rrow)
                    (spilledBlockCompare ctx isLeft spool resolve leftRows lnext matched rows rrow (i + 1))

    /// 左ブロックの照合を終え、未一致行のNULL拡張を行う。
    and private spilledBlockFinish
        (ctx: NestedJoinContext)
        (isLeft: bool)
        (spool: RowSpool)
        (resolve: Prepared)
        (leftRows: Row array)
        (lnext: Op)
        (matched: bool array)
        (i: int)
        =
        if i >= leftRows.Length then
            spilledBlockLoad ctx isLeft spool resolve [] lnext
        elif isLeft && not matched.[i] then
            Op.emit
                (spilledPaddedRowOf ctx leftRows i)
                (spilledBlockFinish ctx isLeft spool resolve leftRows lnext matched (i + 1))
        else
            spilledBlockFinish ctx isLeft spool resolve leftRows lnext matched (i + 1)

    /// ON句の評価器を1回だけ準備する。
    let private nestedResolveOf (ctx: NestedJoinContext) =
        EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) [ ctx.On ]

    /// INNERの内側ループ（左行を1つずつ進める）。
    let rec private innerJoinRows (ctx: NestedJoinContext) (resolve: Prepared) (rightRows: Row array) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                Op.next (joinLoop ctx (fun _ -> innerJoinRows ctx resolve rightRows lnext) lrow rightRows resolve))
            cur

    /// INNER結合（左右とも配列）。
    let private innerJoinArrays (ctx: NestedJoinContext) (rightRows: Row array) =
        innerJoinRows ctx (nestedResolveOf ctx) rightRows ctx.Left

    /// メモリ上の右でINNER入れ子ループを回す。
    let private innerJoinMemoryOf (ctx: NestedJoinContext) (rightRows: Row array) = ret (innerJoinArrays ctx rightRows)

    /// INNER結合（右をスプールから読む）。
    let private innerJoinSpilled (ctx: NestedJoinContext) (spool: RowSpool) =
        ret (spilledBlockLoad ctx false spool (nestedResolveOf ctx) [] ctx.Left)

    /// INNER JOIN（nested loop）。
    /// 右側は内側ループごとに先頭から引き直す。
    /// 一致が無い左行は捨て、ON句の評価が失敗したらクエリ全体をErrorで落とす。
    let innerJoin (ctx: NestedJoinContext) =
        match JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema [ ctx.On ] with
        | Error e -> err e
        | Ok() ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> innerJoinMemoryOf ctx rightRows
                | spool -> innerJoinSpilled ctx spool

    /// LEFT JOINの内側ループ（左行を1つずつ進める）。
    [<TailCall>]
    let rec private leftJoinRows
        (ctx: NestedJoinContext)
        (resolve: Prepared)
        (rightRows: Row array)
        (width: int)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                Op.next (
                    joinLoop ctx (leftJoinOnExhausted ctx resolve rightRows width lrow lnext) lrow rightRows resolve
                ))
            cur

    /// 右が尽きたときのNULL拡張と継続を作る。
    and private leftJoinOnExhausted
        (ctx: NestedJoinContext)
        (resolve: Prepared)
        (rightRows: Row array)
        (width: int)
        (lrow: Row)
        (lnext: Op)
        (matched: bool)
        =
        if matched then
            leftJoinRows ctx resolve rightRows width lnext
        else
            Op.emit (JoinKeyCodec.padWithNulls lrow width) (leftJoinRows ctx resolve rightRows width lnext)

    /// LEFT結合（左右とも配列）。
    let private leftJoinArrays (ctx: NestedJoinContext) (rightRows: Row array) =
        leftJoinRows ctx (nestedResolveOf ctx) rightRows (nestedWidthOf ctx) ctx.Left

    /// メモリ上の右でLEFT入れ子ループを回す。
    let private leftJoinMemoryOf (ctx: NestedJoinContext) (rightRows: Row array) = ret (leftJoinArrays ctx rightRows)

    /// 右側を退避したときのLEFT JOIN。
    let private leftJoinSpilled (ctx: NestedJoinContext) (spool: RowSpool) =
        ret (spilledBlockLoad ctx true spool (nestedResolveOf ctx) [] ctx.Left)

    /// LEFT JOIN。
    /// 左の行に右が1行も無ければNULLで埋める。
    /// ON句の評価が失敗したらクエリ全体をErrorで落とす。
    let leftJoin (ctx: NestedJoinContext) =
        match JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema [ ctx.On ] with
        | Error e -> err e
        | Ok() ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> leftJoinMemoryOf ctx rightRows
                | spool -> leftJoinSpilled ctx spool

    /// 索引入れ子ループのprobe引数を作る。
    let private indexedProbeOf (isLeft: bool) (ctx: IndexedJoinContext) =
        {
            IsLeft = isLeft
            LeftSchema = ctx.LeftSchema
            Left = ctx.Left
            LeftKeys = ctx.LeftKeys
            RightSchema = ctx.RightSchema
            Residual = ctx.Residual
            KeyFor = fun row -> Ok(JoinKeyCodec.keyOf row ctx.LeftKeys)
            LookupRows = ctx.LookupRows
            LookupBatch = ctx.LookupBatch
            BatchSize = ctx.BatchSize
            LeftKeyMaybeNull = None
        }

    /// 索引入れ子ループの共通本体。
    let private indexedJoinWith (isLeft: bool) (ctx: IndexedJoinContext) =
        match JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual with
        | Error e -> err e
        | Ok() -> ret (OpsJoinHash.joinProbe (indexedProbeOf isLeft ctx))

    /// INNER JOIN（インデックス入れ子ループ）。
    /// 索引検索の結果はmaterializeせず1行ずつ流す。
    let innerJoinIndexed = indexedJoinWith false

    /// LEFT JOIN（インデックス入れ子ループ）。
    let leftJoinIndexed = indexedJoinWith true
