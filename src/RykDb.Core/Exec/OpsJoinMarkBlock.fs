// ===========================================================================
// OpsJoinMarkBlock — マーク結合の行判定と退避時のブロック走査（状態機械）。
// 依存: Eval / EvalPrepare / Expr / JoinKeyCodec / MemoryBudget / Op / SpillSpool / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinMarkBlock =
    /// マーク結合のマーカー値。
    let markValue (matched: bool) (hasUnknown: bool) =
        if matched then SqlValue.ofBool true
        elif hasUnknown then SqlValue.Null
        else SqlValue.ofBool false

    /// 左行へマーカー列を1つ付ける。
    let markJoinedRowOf (lrow: Row) (marker: SqlValue) = Array.append lrow [| marker |]

    /// キーが無い左行のマーカー行を作る。
    let markFalseRowOf (lrow: Row) =
        markJoinedRowOf lrow (markValue false false)

    /// 左1行と右1行のマーク判定。
    type internal MarkRowHit =
        | MarkMiss
        | MarkMatched
        | MarkUnknown

    /// キー等値を評価する（条件が無ければ真）。
    let private markKeyHitOf (keyResolve: Prepared option) (keyOn: Expr option) (lrow: Row) (rrow: Row) =
        match keyResolve, keyOn with
        | Some resolve, Some pred -> Eval.matchesJoinedV resolve lrow rrow pred
        | _ -> DbOk true

    /// NULL条件を評価する（条件が無ければ偽）。
    let private markNullHitOf (nullResolve: Prepared option) (nullKey: Expr option) (lrow: Row) (rrow: Row) =
        match nullResolve, nullKey with
        | Some resolve, Some pred -> Eval.matchesJoinedV resolve lrow rrow pred
        | _ -> DbOk false

    /// 左1行と右1行をマーカーの観点で分類する。
    /// `whereOn` を通り、キー等値があれば一致、無ければNULL条件でUNKNOWNかを決める。
    let classifyMarkRow
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (lrow: Row)
        (rrow: Row)
        =
        match Eval.matchesJoinedV whereResolve lrow rrow whereOn with
        | DbOk true ->
            match markKeyHitOf keyResolve keyOn lrow rrow with
            | DbOk true -> DbOk MarkMatched
            | DbOk false ->
                match markNullHitOf nullResolve nullKey lrow rrow with
                | DbOk true -> DbOk MarkUnknown
                | DbOk false -> DbOk MarkMiss
                | DbErr e -> DbErr e
            | DbErr e -> DbErr e
        | DbOk false -> DbOk MarkMiss
        | DbErr e -> DbErr e

    /// 退避版マーク結合のブロック走査で共通して回す値。
    type internal MarkBlockRun =
        {
            Budget: MemoryBudget
            Spool: RowSpool
            WhereResolve: Prepared
            WhereOn: Expr
            KeyResolve: Prepared option
            KeyOn: Expr option
            NullResolve: Prepared option
            NullKey: Expr option
        }

    /// 退避版の走査引数をまとめる。
    let markBlockRunOf
        (budget: MemoryBudget)
        (spool: RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        =
        {
            Budget = budget
            Spool = spool
            WhereResolve = whereResolve
            WhereOn = whereOn
            KeyResolve = keyResolve
            KeyOn = keyOn
            NullResolve = nullResolve
            NullKey = nullKey
        }

    /// 右行1つ分、左ブロックのフラグを立てる（退避版の1行分）。
    let private markBlockMarkOne
        (run: MarkBlockRun)
        (leftRows: Row array)
        (matched: bool array)
        (hasUnknown: bool array)
        (rrow: Row)
        (i: int)
        =
        match
            classifyMarkRow
                run.WhereResolve
                run.WhereOn
                run.KeyResolve
                run.KeyOn
                run.NullResolve
                run.NullKey
                leftRows.[i]
                rrow
        with
        | DbOk hit ->
            match hit with
            | MarkMiss -> ()
            | MarkMatched -> matched.[i] <- true
            | MarkUnknown -> hasUnknown.[i] <- true

            DbOk hit
        | DbErr e -> DbErr e

    /// 退避版の1行をマーカー付きで作る。
    let private markBlockRowOf (leftRows: Row array) (matched: bool array) (hasUnknown: bool array) (i: int) =
        markJoinedRowOf leftRows.[i] (markValue matched.[i] hasUnknown.[i])

    /// 退避spoolを忘れて削除する。
    let private markBlockForgetSpoolOf (budget: MemoryBudget) (spool: RowSpool) =
        SpillSpool.forgetSpool budget.Scope spool
        SpillSpool.deleteSpool spool

    /// 退避spoolを作業スコープで開き直す。
    let private markBlockReopenRowsOf (budget: MemoryBudget) (spool: RowSpool) =
        SpillSpool.reopenKeep budget.Scope spool

    /// 右行1つ分、左ブロックのフラグを立てる（退避版）。
    [<TailCall>]
    let rec private markMarkBlock
        (run: MarkBlockRun)
        (leftRows: Row array)
        (matched: bool array)
        (hasUnknown: bool array)
        (rrow: Row)
        (i: int)
        =
        if i >= leftRows.Length then
            DbOk()
        else
            match markBlockMarkOne run leftRows matched hasUnknown rrow i with
            | DbOk _ -> markMarkBlock run leftRows matched hasUnknown rrow (i + 1)
            | DbErr e -> DbErr e

    /// 退避版マーク結合の状態。
    /// `Op.ofState` のステップ関数で1行ずつ進め、行ごとにクロージャを作らない。
    type private MarkBlockState =
        /// 左を64行ずつ溜める（蓄積行の逆順リストと残りの左Op）。
        | Load of Row list * Op
        /// 左ブロックを1つ取り、右の退避spoolを開き直す。
        | StartBlock of Row array * Op
        /// 右を先頭から1回だけ流してフラグを立てる。
        | Scan of Row array * Op * bool array * bool array * Op
        /// 左ブロックの出力（マーカー付き）。
        | Emit of Row array * Op * bool array * bool array * int

    /// 退避版マーク結合のステップ本体。
    [<TailCall>]
    let rec private markBlockStep (runObj: obj) (stateObj: obj) =
        let run = unbox<MarkBlockRun> runObj
        let state = unbox<MarkBlockState> stateObj
        let resume s = Op.ofState runObj (box s) markBlockStep

        match state with
        | Load(acc, cur) ->
            if acc.Length >= JoinKeyCodec.SpilledBlockRows then
                markBlockStep runObj (box (StartBlock(List.rev acc |> List.toArray, cur)))
            else
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone ->
                    if acc.Length = 0 then
                        markBlockForgetSpoolOf run.Budget run.Spool
                        OpStep.OpDone
                    else
                        markBlockStep runObj (box (StartBlock(List.rev acc |> List.toArray, cur)))
                | OpStep.OpRow(lrow, nxt) -> markBlockStep runObj (box (Load(lrow :: acc, nxt)))
        | StartBlock(leftRows, lnext) ->
            match markBlockReopenRowsOf run.Budget run.Spool with
            | Ok rows ->
                let matched = Array.create leftRows.Length false
                let hasUnknown = Array.create leftRows.Length false
                markBlockStep runObj (box (Scan(leftRows, lnext, matched, hasUnknown, rows)))
            | Error e -> OpStep.OpError e
        | Scan(leftRows, lnext, matched, hasUnknown, rows) ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> markBlockStep runObj (box (Emit(leftRows, lnext, matched, hasUnknown, 0)))
            | OpStep.OpRow(rrow, rest) ->
                match markMarkBlock run leftRows matched hasUnknown rrow 0 with
                | DbOk() -> markBlockStep runObj (box (Scan(leftRows, lnext, matched, hasUnknown, rest)))
                | DbErr e -> OpStep.OpError e
        | Emit(leftRows, lnext, matched, hasUnknown, i) ->
            if i >= leftRows.Length then
                markBlockStep runObj (box (Load([], lnext)))
            else
                OpStep.OpRow(
                    markBlockRowOf leftRows matched hasUnknown i,
                    resume (Emit(leftRows, lnext, matched, hasUnknown, i + 1))
                )

    /// 退避版マーク結合のOpを作る。
    let markBlockOp (run: MarkBlockRun) (left: Op) =
        Op.ofState (box run) (box (Load([], left))) markBlockStep
