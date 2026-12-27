// ===========================================================================
// OpsJoinMark — マーク結合（真偽値として使うEXISTS / IN）。
// 依存: Eval / EvalPrepare / Expr / JoinKeyCodec / Op / OpsJoinSemiAnti / Schema / SpillSpool / SqlValue
// ===========================================================================

namespace RykDb.Core

/// 入れ子ループ版マーク結合の共通引数。
type internal MarkNestedContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        RightSchema: Schema
        Right: Op
        WhereOn: Expr
        KeyOn: Expr option
        NullKey: Expr option
    }

/// ハッシュ版マーク結合の共通引数。
type internal MarkHashContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        WhereOn: Expr
        Residual: Expr option
        KeyOn: Expr option
        NullKey: Expr option
    }

/// キー引きマーク結合の共通引数。
type internal MarkKeyedContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        WhereOn: Expr
        KeyOn: Expr
        NullKey: Expr
    }

module internal OpsJoinMark =
    // -----------------------------------------------------------------------
    // マーク結合（真偽値として使うEXISTS / IN）
    //
    // 出力は「左の行 + マーカー列1個」。
    // マーカーは 一致 = TRUE、一致なし & NULL条件 = NULL、それ以外 = FALSE。
    // EXISTSはキー等値もNULL条件も持たない（2値）、INは両方持つ（3値）。
    // -----------------------------------------------------------------------

    /// マーク結合のマーカー値。
    let private markValue (matched: bool) (hasUnknown: bool) =
        if matched then SqlValue.ofBool true
        elif hasUnknown then SqlValue.Null
        else SqlValue.ofBool false

    /// 左行へマーカー列を1つ付ける。
    let private markJoinedRowOf (lrow: Row) (marker: SqlValue) = Array.append lrow [| marker |]

    /// 左1行と右1行のマーク判定。
    type private MarkRowHit =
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
    let private classifyMarkRow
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
    type private MarkBlockRun =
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
    let private markBlockRunOf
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
    let private markBlockOp (run: MarkBlockRun) (left: Op) =
        Op.ofState (box run) (box (Load([], left))) markBlockStep

    /// 左ブロック1行分のマーカーを求める素材。
    type private MarkProbe =
        {
            WhereResolve: Prepared
            WhereOn: Expr
            KeyResolve: Prepared option
            KeyOn: Expr option
            NullResolve: Prepared option
            NullKey: Expr option
            RightRows: Row array
        }

    /// 右の1行を読んで、左1行の一致 / NULLフラグを更新する（配列版の走査）。
    [<TailCall>]
    let rec private markScanRow (probe: MarkProbe) (lrow: Row) (i: int) (matched: bool) (hasUnknown: bool) =
        if matched then
            DbOk(true, hasUnknown)
        elif i >= probe.RightRows.Length then
            DbOk(matched, hasUnknown)
        else
            match
                classifyMarkRow
                    probe.WhereResolve
                    probe.WhereOn
                    probe.KeyResolve
                    probe.KeyOn
                    probe.NullResolve
                    probe.NullKey
                    lrow
                    probe.RightRows.[i]
            with
            | DbOk MarkMiss -> markScanRow probe lrow (i + 1) matched hasUnknown
            | DbOk MarkMatched -> markScanRow probe lrow (i + 1) true hasUnknown
            | DbOk MarkUnknown -> markScanRow probe lrow (i + 1) matched true
            | DbErr e -> DbErr e

    /// マーク結合の本体（右はメモリ上の配列）。
    /// 自己再帰は `OpStep.OpRow` の引数なのでTailAuditは非末尾と数える（1行ずつ遅延される）。
    let rec private markJoinRows (probe: MarkProbe) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                match markScanRow probe lrow 0 false false with
                | DbOk(matched, hasUnknown) ->
                    OpStep.OpRow(Array.append lrow [| markValue matched hasUnknown |], markJoinRows probe lnext)
                | DbErr e -> OpStep.OpError e)
            cur

    /// マーク結合で使う3つの評価器をまとめて準備する。
    let private markResolves (ctx: MarkNestedContext) =
        let joined = Schema.concat ctx.LeftSchema ctx.RightSchema
        let whereResolve = EvalPrepare.prepare joined [ ctx.WhereOn ]
        let keyResolve = ctx.KeyOn |> Option.map (fun p -> EvalPrepare.prepare joined [ p ])

        let nullResolve =
            ctx.NullKey |> Option.map (fun p -> EvalPrepare.prepare joined [ p ])

        whereResolve, keyResolve, nullResolve

    /// メモリ版の走査素材を組み立てる。
    let private markProbeOf (ctx: MarkNestedContext) (rightRows: Row array) =
        let whereResolve, keyResolve, nullResolve = markResolves ctx

        {
            WhereResolve = whereResolve
            WhereOn = ctx.WhereOn
            KeyResolve = keyResolve
            KeyOn = ctx.KeyOn
            NullResolve = nullResolve
            NullKey = ctx.NullKey
            RightRows = rightRows
        }

    /// メモリに収まった右で入れ子ループを回す。
    let private markNestedMemory (ctx: MarkNestedContext) (rightRows: Row array) =
        ret (markJoinRows (markProbeOf ctx rightRows) ctx.Left)

    /// 退避した右をブロック読み込みする。
    let private markNestedSpilled (ctx: MarkNestedContext) (spool: RowSpool) =
        let whereResolve, keyResolve, nullResolve = markResolves ctx

        let run =
            markBlockRunOf ctx.Budget spool whereResolve ctx.WhereOn keyResolve ctx.KeyOn nullResolve ctx.NullKey

        ret (markBlockOp run ctx.Left)

    /// マーク結合（入れ子ループ。右が退避したらブロック単位で流す）。
    let markJoin (ctx: MarkNestedContext) =
        let exprs = ctx.WhereOn :: (Option.toList ctx.KeyOn @ Option.toList ctx.NullKey)

        JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema exprs
        >>= fun () ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> markNestedMemory ctx rightRows
                | spool -> markNestedSpilled ctx spool

    /// キーが無い左行のマーカー行を作る。
    let private markFalseRowOf (lrow: Row) =
        markJoinedRowOf lrow (markValue false false)

    /// ハッシュ版の述語を評価する（`Literal` は「条件なし」）。
    let private markHashEvalOf (resolve: Prepared) (lrow: Row) (rrow: Row) (pred: Expr option) =
        match pred with
        | Some(Expr.Literal _) -> ret false
        | Some p ->
            match Eval.matchesJoinedV resolve lrow rrow p with
            | DbOk b -> ret b
            | DbErr e -> err e
        | None -> ret false

    /// ハッシュ版の候補1行を、マーカーの観点で分類する。
    /// `keyOn` / `nullKey` が `Literal` のときは「条件なし」を表す（`markJoinHash` の呼び出し規約）。
    let private classifyHashCandidate
        (resolve: Prepared)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (lrow: Row)
        (rrow: Row)
        (hasUnknown: bool)
        =
        let evaluate = markHashEvalOf resolve lrow rrow

        match keyOn with
        | Some _ -> evaluate keyOn
        | None -> ret true
        >>= function
            | true -> ret MarkMatched
            | false ->
                if hasUnknown then
                    ret MarkMiss
                else
                    evaluate nullKey
                    >>= function
                        | true -> ret MarkUnknown
                        | false -> ret MarkMiss

    /// 候補の分類結果から次のフラグを決める。
    let private markHashNextOf (hit: MarkRowHit) (matched: bool) (hasUnknown: bool) =
        match hit with
        | MarkMatched -> true, hasUnknown
        | MarkUnknown -> matched, true
        | MarkMiss -> matched, hasUnknown

    type private HashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>

    /// ハッシュ版の本体。
    let rec private markHashRows (ctx: MarkHashContext) (table: HashTable) (resolve: Prepared) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                if JoinKeyCodec.hasNullKey lrow ctx.LeftKeys then
                    OpStep.OpRow(markFalseRowOf lrow, markHashRows ctx table resolve lnext)
                else
                    match JoinKeyCodec.encodeNormalizedKey lrow ctx.LeftKeys with
                    | Ok key ->
                        match table.TryGetValue key with
                        | true, bucket -> Op.next (markHashProbe ctx table resolve lrow lnext bucket 0 false false)
                        | _ -> OpStep.OpRow(markFalseRowOf lrow, markHashRows ctx table resolve lnext)
                    | Error e -> OpStep.OpError e)
            cur

    /// ハッシュ表から候補を引き、残差（WHEREの残り）で一致を確かめる。
    and private markHashProbe
        (ctx: MarkHashContext)
        (table: HashTable)
        (resolve: Prepared)
        (lrow: Row)
        (lnext: Op)
        (bucket: ResizeArray<Row>)
        (i: int)
        (matched: bool)
        (hasUnknown: bool)
        =
        Op.compute (fun () ->
            if matched || i >= bucket.Count then
                OpStep.OpRow(
                    Array.append lrow [| markValue matched hasUnknown |],
                    markHashRows ctx table resolve lnext
                )
            else
                let rrow = bucket.[i]

                match JoinKeyCodec.residualMatches resolve lrow rrow ctx.Residual with
                | DbOk true ->
                    match classifyHashCandidate resolve ctx.KeyOn ctx.NullKey lrow rrow hasUnknown with
                    | Ok hit ->
                        let nextMatched, nextUnknown = markHashNextOf hit matched hasUnknown
                        Op.next (markHashProbe ctx table resolve lrow lnext bucket (i + 1) nextMatched nextUnknown)
                    | Error e -> OpStep.OpError e
                | DbOk false -> Op.next (markHashProbe ctx table resolve lrow lnext bucket (i + 1) matched hasUnknown)
                | DbErr e -> OpStep.OpError e)

    /// ハッシュ版の残差評価器を準備する。
    let private markHashResolveOf (ctx: MarkHashContext) =
        EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (JoinKeyCodec.residualExprs ctx.Residual)

    /// メモリに収まった右からハッシュ表を組み、マーク走査を返す。
    let private markHashMemory (ctx: MarkHashContext) (rightRows: Row array) =
        OpsJoinSemiAnti.semiHashBuild JoinKeyCodec.encodeNormalizedKey rightRows ctx.RightKeys
        |> Result.map (fun table -> markHashRows ctx table (markHashResolveOf ctx) ctx.Left)

    /// 退避した右をブロック読み込みするマーク走査を返す。
    let private markHashSpilled (ctx: MarkHashContext) (spool: RowSpool) =
        let joined = Schema.concat ctx.LeftSchema ctx.RightSchema
        let whereResolve = EvalPrepare.prepare joined [ ctx.WhereOn ]
        let keyResolve = ctx.KeyOn |> Option.map (fun p -> EvalPrepare.prepare joined [ p ])

        let nullResolve =
            ctx.NullKey |> Option.map (fun p -> EvalPrepare.prepare joined [ p ])

        let run =
            markBlockRunOf ctx.Budget spool whereResolve ctx.WhereOn keyResolve ctx.KeyOn nullResolve ctx.NullKey

        ret (markBlockOp run ctx.Left)

    /// マーク結合（ハッシュ。右をbuildし、相関キーで引く）。
    /// `whereOn` は分割前の内側WHEREで、右が退避したときの入れ子ループに使う。
    let markJoinHash (ctx: MarkHashContext) =
        ctx.WhereOn :: (Option.toList ctx.KeyOn @ Option.toList ctx.NullKey)
        |> JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema
        >>= fun () ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> markHashMemory ctx rightRows
                | spool -> markHashSpilled ctx spool

    /// 内側の行のうち、`whereOn` を通るものがあるかを調べる。
    /// `IN` のマーカーが `NULL` になるか（内側にNULLがあるか・集合が空か）の判定に使う。
    [<TailCall>]
    let rec private markAnyRow (resolve: Prepared) (whereOn: Expr) (lrow: Row) (rows: Row array) (i: int) =
        if i >= rows.Length then
            DbOk false
        else
            match Eval.matchesJoinedV resolve lrow rows.[i] whereOn with
            | DbOk true -> DbOk true
            | DbOk false -> markAnyRow resolve whereOn lrow rows (i + 1)
            | DbErr e -> DbErr e

    /// バケットの中に `whereOn` を通る行があるかを調べる。
    [<TailCall>]
    let rec private markAnyBucket (resolve: Prepared) (whereOn: Expr) (lrow: Row) (bucket: ResizeArray<Row>) (i: int) =
        if i >= bucket.Count then
            DbOk false
        else
            match Eval.matchesJoinedV resolve lrow bucket.[i] whereOn with
            | DbOk true -> DbOk true
            | DbOk false -> markAnyBucket resolve whereOn lrow bucket (i + 1)
            | DbErr e -> DbErr e

    /// 左1行のマーカーを決める。
    let private markKeyedDecideOf
        (ctx: MarkKeyedContext)
        (table: HashTable)
        (nullRows: Row array)
        (allRows: Row array)
        (resolve: Prepared)
        (lrow: Row)
        =
        if JoinKeyCodec.hasNullKey lrow ctx.LeftKeys then
            match markAnyRow resolve ctx.WhereOn lrow allRows 0 with
            | DbOk hit -> ret (markValue false hit)
            | DbErr e -> err e
        else
            JoinKeyCodec.encodeNormalizedKey lrow ctx.LeftKeys
            >>= fun key ->
                let matched =
                    match table.TryGetValue key with
                    | true, bucket -> markAnyBucket resolve ctx.WhereOn lrow bucket 0
                    | _ -> DbOk false

                match matched with
                | DbOk true -> ret (markValue true false)
                | DbOk false ->
                    match markAnyRow resolve ctx.WhereOn lrow nullRows 0 with
                    | DbOk hit -> ret (markValue false hit)
                    | DbErr e -> err e
                | DbErr e -> err e

    /// キーで引くマーク結合の本体。
    /// 一致は「同じキーで `whereOn` を通る行がある」こと、`NULL` は
    /// 「一致せず、キーがNULLの行が `whereOn` を通る」こと（左辺がNULLなら全行が対象）。
    let rec private markKeyedRows
        (ctx: MarkKeyedContext)
        (table: HashTable)
        (nullRows: Row array)
        (allRows: Row array)
        (resolve: Prepared)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                match markKeyedDecideOf ctx table nullRows allRows resolve lrow with
                | Ok marker ->
                    OpStep.OpRow(markJoinedRowOf lrow marker, markKeyedRows ctx table nullRows allRows resolve lnext)
                | Error e -> OpStep.OpError e)
            cur

    /// キー引き版のWHERE評価器を準備する。
    let private markKeyedResolveOf (ctx: MarkKeyedContext) =
        EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) [ ctx.WhereOn ]

    /// 右側のNULLキー行を集める。
    let private markKeyedNullRowsOf (ctx: MarkKeyedContext) (rightRows: Row array) =
        rightRows
        |> Array.filter (fun rrow -> JoinKeyCodec.hasNullKey rrow ctx.RightKeys)

    /// キー引き版のメモリ側: ハッシュ表とNULL行を作って走査を返す。
    let private markKeyedMemory (ctx: MarkKeyedContext) (rightRows: Row array) =
        OpsJoinSemiAnti.semiHashBuild JoinKeyCodec.encodeNormalizedKey rightRows ctx.RightKeys
        |> Result.map (fun table ->
            markKeyedRows ctx table (markKeyedNullRowsOf ctx rightRows) rightRows (markKeyedResolveOf ctx) ctx.Left)

    /// キー引き版の退避側: ブロック読み込みへ落とす。
    let private markKeyedSpilled (ctx: MarkKeyedContext) (spool: RowSpool) =
        let joined = Schema.concat ctx.LeftSchema ctx.RightSchema
        let whereResolve = markKeyedResolveOf ctx
        let keyResolve = EvalPrepare.prepare joined [ ctx.KeyOn ]
        let nullResolve = EvalPrepare.prepare joined [ ctx.NullKey ]

        let run =
            markBlockRunOf
                ctx.Budget
                spool
                whereResolve
                ctx.WhereOn
                (Some keyResolve)
                (Some ctx.KeyOn)
                (Some nullResolve)
                (Some ctx.NullKey)

        ret (markBlockOp run ctx.Left)

    /// マーク結合（`IN` のキーでハッシュ。相関に等値キーが無いときの経路）。
    /// 左右のキー列の型が同じときだけ選ばれる（符号化の等値がSQLの等値と一致するため）。
    /// 右が作業メモリを超えたら、`markJoin` と同じブロック単位の入れ子ループへ落とす。
    let markJoinKeyed (ctx: MarkKeyedContext) =
        JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema [ ctx.WhereOn; ctx.KeyOn; ctx.NullKey ]
        >>= fun () ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> markKeyedMemory ctx rightRows
                | spool -> markKeyedSpilled ctx spool
