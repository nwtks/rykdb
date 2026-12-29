// ===========================================================================
// OpsJoinMarkHash — ハッシュ版マーク結合（右をbuildし、相関キーで引く）。
// 依存: Eval / EvalPrepare / Expr / JoinKeyCodec / Op / OpsJoinMarkBlock / OpsJoinMarkTypes / OpsJoinSemiAnti / Schema / SpillSpool
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinMarkHash =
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


    /// ハッシュ版の走査設定。
    type private MarkHashConfig =
        {
            Context: MarkHashContext
            Table: MarkHashTable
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
    let private markHashRows (ctx: MarkHashContext) (table: MarkHashTable) (resolve: Prepared) (cur: Op) =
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
