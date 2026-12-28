// ===========================================================================
// OpsJoinMark — マーク結合（真偽値として使うEXISTS / IN）の各実行経路。
// 依存: Eval / EvalPrepare / Expr / JoinKeyCodec / Op / OpsJoinMarkBlock / OpsJoinSemiAnti / Schema / SpillSpool / SqlValue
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
                OpsJoinMarkBlock.classifyMarkRow
                    probe.WhereResolve
                    probe.WhereOn
                    probe.KeyResolve
                    probe.KeyOn
                    probe.NullResolve
                    probe.NullKey
                    lrow
                    probe.RightRows.[i]
            with
            | DbOk OpsJoinMarkBlock.MarkMiss -> markScanRow probe lrow (i + 1) matched hasUnknown
            | DbOk OpsJoinMarkBlock.MarkMatched -> markScanRow probe lrow (i + 1) true hasUnknown
            | DbOk OpsJoinMarkBlock.MarkUnknown -> markScanRow probe lrow (i + 1) matched true
            | DbErr e -> DbErr e

    /// マーク結合の本体の1ステップ（右はメモリ上の配列、`Op.ofState` 用）。
    let rec private markJoinStep (probeObj: obj) (curObj: obj) =
        let probe = unbox<MarkProbe> probeObj
        let cur = unbox<Op> curObj

        match Op.next cur with
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpRow(lrow, lnext) ->
            match markScanRow probe lrow 0 false false with
            | DbOk(matched, hasUnknown) ->
                OpStep.OpRow(
                    Array.append lrow [| OpsJoinMarkBlock.markValue matched hasUnknown |],
                    Op.ofState probeObj (box lnext) markJoinStep
                )
            | DbErr e -> OpStep.OpError e

    /// マーク結合の本体（右はメモリ上の配列）。
    let private markJoinRows (probe: MarkProbe) (cur: Op) =
        Op.ofState (box probe) (box cur) markJoinStep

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
            OpsJoinMarkBlock.markBlockRunOf
                ctx.Budget
                spool
                whereResolve
                ctx.WhereOn
                keyResolve
                ctx.KeyOn
                nullResolve
                ctx.NullKey

        ret (OpsJoinMarkBlock.markBlockOp run ctx.Left)

    /// マーク結合（入れ子ループ。右が退避したらブロック単位で流す）。
    let markJoin (ctx: MarkNestedContext) =
        let exprs = ctx.WhereOn :: (Option.toList ctx.KeyOn @ Option.toList ctx.NullKey)

        JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema exprs
        >>= fun () ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> markNestedMemory ctx rightRows
                | spool -> markNestedSpilled ctx spool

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
            | true -> ret OpsJoinMarkBlock.MarkMatched
            | false ->
                if hasUnknown then
                    ret OpsJoinMarkBlock.MarkMiss
                else
                    evaluate nullKey
                    >>= function
                        | true -> ret OpsJoinMarkBlock.MarkUnknown
                        | false -> ret OpsJoinMarkBlock.MarkMiss

    /// 候補の分類結果から次のフラグを決める。
    let private markHashNextOf (matched: bool) (hasUnknown: bool) =
        function
        | OpsJoinMarkBlock.MarkMatched -> true, hasUnknown
        | OpsJoinMarkBlock.MarkUnknown -> matched, true
        | OpsJoinMarkBlock.MarkMiss -> matched, hasUnknown

    type private HashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>

    /// ハッシュ版の走査設定。
    type private MarkHashConfig =
        {
            Context: MarkHashContext
            Table: HashTable
            Resolve: Prepared
        }

    /// ハッシュ版の走査状態。
    type private MarkHashState =
        /// 左の次の行を読む。
        | Scan of Op
        /// 候補バケットを走査してマーカーを決める。
        | Probe of Row * Op * ResizeArray<Row> * int * bool * bool

    /// ハッシュ版の走査ステップ本体（`Op.ofState` 用）。
    let rec private markHashStep (configObj: obj) (stateObj: obj) =
        let config = unbox<MarkHashConfig> configObj
        let state = unbox<MarkHashState> stateObj

        match state with
        | Scan cur ->
            match Op.next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(lrow, lnext) ->
                if JoinKeyCodec.hasNullKey lrow config.Context.LeftKeys then
                    OpStep.OpRow(
                        OpsJoinMarkBlock.markFalseRowOf lrow,
                        Op.ofState configObj (box (Scan lnext)) markHashStep
                    )
                else
                    match JoinKeyCodec.encodeNormalizedKey lrow config.Context.LeftKeys with
                    | Ok key ->
                        match config.Table.TryGetValue key with
                        | true, bucket -> markHashStep configObj (box (Probe(lrow, lnext, bucket, 0, false, false)))
                        | _ ->
                            OpStep.OpRow(
                                OpsJoinMarkBlock.markFalseRowOf lrow,
                                Op.ofState configObj (box (Scan lnext)) markHashStep
                            )
                    | Error e -> OpStep.OpError e
        | Probe(lrow, lnext, bucket, i, matched, hasUnknown) ->
            if matched || i >= bucket.Count then
                OpStep.OpRow(
                    Array.append lrow [| OpsJoinMarkBlock.markValue matched hasUnknown |],
                    Op.ofState configObj (box (Scan lnext)) markHashStep
                )
            else
                let rrow = bucket.[i]

                match JoinKeyCodec.residualMatches config.Resolve lrow rrow config.Context.Residual with
                | DbOk true ->
                    match
                        classifyHashCandidate
                            config.Resolve
                            config.Context.KeyOn
                            config.Context.NullKey
                            lrow
                            rrow
                            hasUnknown
                    with
                    | Ok hit ->
                        let nextMatched, nextUnknown = markHashNextOf matched hasUnknown hit
                        markHashStep configObj (box (Probe(lrow, lnext, bucket, i + 1, nextMatched, nextUnknown)))
                    | Error e -> OpStep.OpError e
                | DbOk false -> markHashStep configObj (box (Probe(lrow, lnext, bucket, i + 1, matched, hasUnknown)))
                | DbErr e -> OpStep.OpError e

    /// ハッシュ版の本体。
    let private markHashRows (ctx: MarkHashContext) (table: HashTable) (resolve: Prepared) (cur: Op) =
        let config =
            {
                Context = ctx
                Table = table
                Resolve = resolve
            }

        Op.ofState (box config) (box (Scan cur)) markHashStep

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
            OpsJoinMarkBlock.markBlockRunOf
                ctx.Budget
                spool
                whereResolve
                ctx.WhereOn
                keyResolve
                ctx.KeyOn
                nullResolve
                ctx.NullKey

        ret (OpsJoinMarkBlock.markBlockOp run ctx.Left)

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
            | DbOk hit -> ret (OpsJoinMarkBlock.markValue false hit)
            | DbErr e -> err e
        else
            JoinKeyCodec.encodeNormalizedKey lrow ctx.LeftKeys
            >>= fun key ->
                let matched =
                    match table.TryGetValue key with
                    | true, bucket -> markAnyBucket resolve ctx.WhereOn lrow bucket 0
                    | _ -> DbOk false

                match matched with
                | DbOk true -> ret (OpsJoinMarkBlock.markValue true false)
                | DbOk false ->
                    match markAnyRow resolve ctx.WhereOn lrow nullRows 0 with
                    | DbOk hit -> ret (OpsJoinMarkBlock.markValue false hit)
                    | DbErr e -> err e
                | DbErr e -> err e

    /// キーで引くマーク結合の走査設定。
    type private MarkKeyedConfig =
        {
            Context: MarkKeyedContext
            Table: HashTable
            NullRows: Row array
            AllRows: Row array
            Resolve: Prepared
        }

    /// キーで引くマーク結合の1ステップ（`Op.ofState` 用）。
    let rec private markKeyedStep (configObj: obj) (curObj: obj) =
        let config = unbox<MarkKeyedConfig> configObj
        let cur = unbox<Op> curObj

        match Op.next cur with
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpRow(lrow, lnext) ->
            match markKeyedDecideOf config.Context config.Table config.NullRows config.AllRows config.Resolve lrow with
            | Ok marker ->
                OpStep.OpRow(
                    OpsJoinMarkBlock.markJoinedRowOf lrow marker,
                    Op.ofState configObj (box lnext) markKeyedStep
                )
            | Error e -> OpStep.OpError e

    /// キーで引くマーク結合の本体。
    /// 一致は「同じキーで `whereOn` を通る行がある」こと、`NULL` は
    /// 「一致せず、キーがNULLの行が `whereOn` を通る」こと（左辺がNULLなら全行が対象）。
    let private markKeyedRows
        (ctx: MarkKeyedContext)
        (table: HashTable)
        (nullRows: Row array)
        (allRows: Row array)
        (resolve: Prepared)
        (cur: Op)
        =
        let config =
            {
                Context = ctx
                Table = table
                NullRows = nullRows
                AllRows = allRows
                Resolve = resolve
            }

        Op.ofState (box config) (box cur) markKeyedStep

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
            OpsJoinMarkBlock.markBlockRunOf
                ctx.Budget
                spool
                whereResolve
                ctx.WhereOn
                (Some keyResolve)
                (Some ctx.KeyOn)
                (Some nullResolve)
                (Some ctx.NullKey)

        ret (OpsJoinMarkBlock.markBlockOp run ctx.Left)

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
