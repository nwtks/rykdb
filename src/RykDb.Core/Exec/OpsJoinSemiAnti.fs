// ===========================================================================
// OpsJoinSemiAnti — セミ / アンチ結合（EXISTS / NOT EXISTSのdecorrelation）。
// 依存: Eval / EvalPrepare / JoinKeyCodec / Op / OpsJoinSemiNullAware / OpsJoinSemiTypes / Schema / SpillSpool
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinSemiAnti =
    // -----------------------------------------------------------------------
    // セミ結合 / アンチ結合（EXISTS / NOT EXISTSのdecorrelation）
    //
    // 出力は左の行だけ。セミは「一致する右が1行以上ある左行」、
    // アンチは「一致する右が1行もない左行」を返す。
    // 右の行は出力しないが、ONの評価には右の列が要るため
    // `Schema.concat left right` の位置で評価する（`Eval.matchesJoinedV`）。
    // -----------------------------------------------------------------------

    /// 1つの右行について、左ブロックの一致フラグを立てる。
    /// 左1行と右1行を照合し、一致ならフラグを立てる。
    let private semiMarkOne
        (ctx: SemiJoinContext)
        (resolve: Prepared)
        (leftRows: Row array)
        (matched: bool array)
        (rrow: Row)
        (i: int)
        =
        match Eval.matchesJoinedV resolve leftRows.[i] rrow ctx.On with
        | DbOk true ->
            matched.[i] <- true
            DbOk()
        | DbOk false -> DbOk()
        | DbErr e -> DbErr e

    /// 左ブロックの各行に対する右行の一致を記録する。
    [<TailCall>]
    let rec private semiMarkBlock
        (ctx: SemiJoinContext)
        (resolve: Prepared)
        (leftRows: Row array)
        (matched: bool array)
        (rrow: Row)
        (i: int)
        =
        if i >= leftRows.Length then
            DbOk()
        else
            match semiMarkOne ctx resolve leftRows matched rrow i with
            | DbOk() -> semiMarkBlock ctx resolve leftRows matched rrow (i + 1)
            | DbErr e -> DbErr e

    /// 退避版セミ/アンチ結合の不変設定。
    type private SemiBlockConfig =
        {
            Context: SemiJoinContext
            Spool: RowSpool
            Resolve: Prepared
        }

    /// 退避版セミ/アンチ結合の状態。
    type private SemiBlockState =
        /// 左を64行ずつ溜める（蓄積行の逆順リストと残りの左Op）。
        | Load of Row list * Op
        /// 左ブロックを1つ取り、右の退避spoolを開き直す。
        | StartBlock of Row array * Op
        /// 右を先頭から1回だけ流して一致フラグを立てる。
        | Scan of Row array * Op * bool array * Op
        /// 左ブロックの順に出力する（セミは一致行、アンチは未一致行）。
        | Emit of Row array * Op * bool array * int

    /// 退避版セミ/アンチ結合のステップ本体。
    [<TailCall>]
    let rec private semiBlockStep (configObj: obj) (stateObj: obj) =
        let config = unbox<SemiBlockConfig> configObj
        let state = unbox<SemiBlockState> stateObj
        let ctx = config.Context
        let spool = config.Spool
        let resolve = config.Resolve

        let resume s =
            Op.ofState configObj (box s) semiBlockStep

        match state with
        | Load(acc, cur) ->
            if acc.Length >= JoinKeyCodec.SpilledBlockRows then
                semiBlockStep configObj (box (StartBlock(List.rev acc |> List.toArray, cur)))
            else
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone ->
                    if acc.Length = 0 then
                        SpillSpool.forgetSpool ctx.Budget.Scope spool
                        SpillSpool.deleteSpool spool
                        OpStep.OpDone
                    else
                        semiBlockStep configObj (box (StartBlock(List.rev acc |> List.toArray, cur)))
                | OpStep.OpRow(lrow, nxt) -> semiBlockStep configObj (box (Load(lrow :: acc, nxt)))
        | StartBlock(leftRows, lnext) ->
            match SpillSpool.reopenKeep ctx.Budget.Scope spool with
            | Ok rows ->
                let matched = Array.create leftRows.Length false
                semiBlockStep configObj (box (Scan(leftRows, lnext, matched, rows)))
            | Error e -> OpStep.OpError e
        | Scan(leftRows, lnext, matched, rows) ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> semiBlockStep configObj (box (Emit(leftRows, lnext, matched, 0)))
            | OpStep.OpRow(rrow, rest) ->
                match semiMarkBlock ctx resolve leftRows matched rrow 0 with
                | DbOk() -> semiBlockStep configObj (box (Scan(leftRows, lnext, matched, rest)))
                | DbErr e -> OpStep.OpError e
        | Emit(leftRows, lnext, matched, i) ->
            if i >= leftRows.Length then
                semiBlockStep configObj (box (Load([], lnext)))
            elif OpsJoinSemiTypes.keepOf ctx.IsAnti matched.[i] then
                OpStep.OpRow(leftRows.[i], resume (Emit(leftRows, lnext, matched, i + 1)))
            else
                semiBlockStep configObj (box (Emit(leftRows, lnext, matched, i + 1)))

    /// 退避版セミ/アンチ結合のOpを作る（出力順は左ブロックの昇順）。
    let private semiBlockOp (ctx: SemiJoinContext) (spool: RowSpool) (resolve: Prepared) =
        let config =
            {
                Context = ctx
                Spool = spool
                Resolve = resolve
            }

        Op.ofState (box config) (box (Load([], ctx.Left))) semiBlockStep

    /// セミ/アンチ結合のハッシュ表（キー → 右の一致行）。
    type private HashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>

    /// 右行をキーでハッシュ表へ積む（NULLキーは登録しない）。
    /// キーは符号化したバイト列なので、配列の中身で比較する `HashIdentity.Structural` を使う
    /// （既定の配列比較は参照等価で、同じキーでも一致しなくなる）。
    /// `encode` は左右で同じものを使う（型が違うキーは `encodeNormalizedKey`）。
    /// 右行1つをハッシュ表へ登録する（NULLキーは無視）。
    let private semiHashAdd
        (table: HashTable)
        (encode: Row -> int array -> Result<byte array, DbError>)
        (rightKeys: int array)
        (rrow: Row)
        =
        if JoinKeyCodec.hasNullKey rrow rightKeys then
            OkUnit
        else
            encode rrow rightKeys
            >>= fun key ->
                match table.TryGetValue key with
                | true, bucket -> bucket.Add rrow
                | _ ->
                    let bucket = ResizeArray<Row>()
                    bucket.Add rrow
                    table.[key] <- bucket

                OkUnit

    /// 右行からセミ/アンチ結合用のハッシュ表を組み立てる。
    let semiHashBuild
        (encode: Row -> int array -> Result<byte array, DbError>)
        (rightRows: Row array)
        (rightKeys: int array)
        =
        let table =
            System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>> HashIdentity.Structural

        rightRows
        |> foldOk (fun () rrow -> semiHashAdd table encode rightKeys rrow) ()
        |> Result.map (fun () -> table)

    /// 入れ子ループ版のON評価器を準備する。
    let private semiResolveOf (ctx: SemiJoinContext) =
        EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) [ ctx.On ]

    /// 右行を1行ずつ見て、ONが真になる行があるかを調べる。
    [<TailCall>]
    let rec private anyMatchGo (resolve: Prepared) (on: Expr) (lrow: Row) (rightRows: Row array) (i: int) =
        if i >= rightRows.Length then
            DbOk false
        else
            match Eval.matchesJoinedV resolve lrow rightRows.[i] on with
            | DbOk true -> DbOk true
            | DbOk false -> anyMatchGo resolve on lrow rightRows (i + 1)
            | DbErr e -> DbErr e

    /// メモリ版セミ/アンチ結合の固定設定。
    type private SemiJoinConfig =
        {
            Context: SemiJoinContext
            Resolve: Prepared
            RightRows: Row array
        }

    /// メモリ版セミ/アンチ結合の1ステップ（`Op.ofState` 用）。
    let rec private semiJoinStep (configObj: obj) (curObj: obj) =
        let config = unbox<SemiJoinConfig> configObj
        let cur = unbox<Op> curObj

        match Op.next cur with
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpRow(lrow, lnext) ->
            match anyMatchGo config.Resolve config.Context.On lrow config.RightRows 0 with
            | DbOk matched ->
                if OpsJoinSemiTypes.keepOf config.Context.IsAnti matched then
                    OpStep.OpRow(lrow, Op.ofState configObj (box lnext) semiJoinStep)
                else
                    semiJoinStep configObj (box lnext)
            | DbErr e -> OpStep.OpError e

    /// セミ/アンチ結合の本体（右はメモリ上の配列）。
    let private semiJoinRows (ctx: SemiJoinContext) (resolve: Prepared) (rightRows: Row array) (cur: Op) =
        let config =
            {
                Context = ctx
                Resolve = resolve
                RightRows = rightRows
            }

        Op.ofState (box config) (box cur) semiJoinStep

    /// セミ/アンチ結合（入れ子ループ）。
    /// NULL-aware NOT INのアンチ結合は等値キーでハッシュ化する。
    /// 右は先頭から引き直す。メモリに載らない右はブロック単位で流す。
    let semiJoin (ctx: SemiJoinContext) =
        JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema [ ctx.On ]
        >>= fun () ->
            let nullAwarePlan =
                if ctx.IsAnti then
                    OpsJoinSemiNullAware.tryNullAwarePlan ctx.LeftSchema ctx.RightSchema ctx.On
                else
                    None

            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows ->
                    match nullAwarePlan with
                    | Some plan -> OpsJoinSemiNullAware.semiNullAwareMemoryOf ctx plan rightRows
                    | None -> ret (semiJoinRows ctx (semiResolveOf ctx) rightRows ctx.Left)
                | spool -> ret (semiBlockOp ctx spool (semiResolveOf ctx))

    /// ハッシュ版セミ/アンチ結合の固定設定。
    type private SemiHashConfig =
        {
            Context: SemiHashContext
            Table: HashTable
            Resolve: Prepared
        }

    /// ハッシュ版セミ/アンチ結合の状態。
    type private SemiHashState =
        /// 左の次の行を読む。
        | ReadLeft of Op
        /// 候補バケットを残差で確かめる。
        | ProbeBucket of Row * Op * ResizeArray<Row> * int
        /// 一致の有無から左行を残すか決める。
        | DecideHash of Row * Op * bool

    /// ハッシュ版セミ/アンチ結合のステップ本体（`Op.ofState` 用）。
    let rec private semiHashStep (configObj: obj) (stateObj: obj) =
        let config = unbox<SemiHashConfig> configObj
        let state = unbox<SemiHashState> stateObj

        match state with
        | ReadLeft cur ->
            match Op.next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(lrow, lnext) ->
                if JoinKeyCodec.hasNullKey lrow config.Context.LeftKeys then
                    semiHashStep configObj (box (DecideHash(lrow, lnext, false)))
                else
                    match JoinKeyCodec.encodeNormalizedKey lrow config.Context.LeftKeys with
                    | Ok key ->
                        match config.Table.TryGetValue key with
                        | true, bucket -> semiHashStep configObj (box (ProbeBucket(lrow, lnext, bucket, 0)))
                        | _ -> semiHashStep configObj (box (DecideHash(lrow, lnext, false)))
                    | Error e -> OpStep.OpError e
        | ProbeBucket(lrow, lnext, bucket, i) ->
            if i >= bucket.Count then
                semiHashStep configObj (box (DecideHash(lrow, lnext, false)))
            else
                match JoinKeyCodec.residualMatches config.Resolve lrow bucket.[i] config.Context.Residual with
                | DbOk true -> semiHashStep configObj (box (DecideHash(lrow, lnext, true)))
                | DbOk false -> semiHashStep configObj (box (ProbeBucket(lrow, lnext, bucket, i + 1)))
                | DbErr e -> OpStep.OpError e
        | DecideHash(lrow, lnext, matched) ->
            if OpsJoinSemiTypes.keepOf config.Context.IsAnti matched then
                OpStep.OpRow(lrow, Op.ofState configObj (box (ReadLeft lnext)) semiHashStep)
            else
                semiHashStep configObj (box (ReadLeft lnext))

    /// セミ/アンチ結合のハッシュprobe（左行を1つずつ進める）。
    let private semiHashRows (ctx: SemiHashContext) (table: HashTable) (resolve: Prepared) (cur: Op) =
        let config =
            {
                Context = ctx
                Table = table
                Resolve = resolve
            }

        Op.ofState (box config) (box (ReadLeft cur)) semiHashStep

    /// ハッシュ版の残差評価器を準備する。
    let private semiHashResolveOf (ctx: SemiHashContext) =
        EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (JoinKeyCodec.residualExprs ctx.Residual)

    /// メモリ上の右でハッシュprobeする。
    let private semiHashMemoryOf (ctx: SemiHashContext) (rightRows: Row array) =
        semiHashBuild JoinKeyCodec.encodeNormalizedKey rightRows ctx.RightKeys
        |> Result.map (fun table -> semiHashRows ctx table (semiHashResolveOf ctx) ctx.Left)

    /// ハッシュ版から入れ子ループ版の引数を作る。
    let private nestedOfHash (ctx: SemiHashContext) =
        {
            Budget = ctx.Budget
            IsAnti = ctx.IsAnti
            LeftSchema = ctx.LeftSchema
            Left = ctx.Left
            RightSchema = ctx.RightSchema
            Right = ctx.Right
            On = ctx.On
        }

    /// 退避した右はハッシュ表を作れないので入れ子ループへ落とす。
    let private semiHashSpilledOf (ctx: SemiHashContext) (spool: RowSpool) =
        let nested = nestedOfHash ctx
        ret (semiBlockOp nested spool (semiResolveOf nested))

    /// セミ/アンチ結合（ハッシュ結合。右をbuildする）。
    /// 右が退避した場合はハッシュ表を作れないので、ブロック単位の入れ子ループへ落とす。
    let semiJoinHash (ctx: SemiHashContext) =
        JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema (JoinKeyCodec.residualExprs ctx.Residual)
        >>= fun () ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> semiHashMemoryOf ctx rightRows
                | spool -> semiHashSpilledOf ctx spool

    /// 索引版セミ/アンチ結合の固定設定。
    type private SemiIndexedConfig =
        {
            Context: SemiIndexedContext
            Resolve: Prepared
        }

    /// 索引版セミ/アンチ結合の状態。
    type private SemiIndexedState =
        /// 左の次の行を読む。
        | ReadIndexed of Op
        /// 索引で引いた候補を残差で確かめる。
        | ProbeIndexed of Row * Op * Op
        /// 一致の有無から左行を残すか決める。
        | DecideIndexed of Row * Op * bool

    /// 一致が見つかった時点で打ち切るIndex Nested Loopのセミ/アンチ結合のステップ本体（`Op.ofState` 用）。
    let rec private semiIndexedStep (configObj: obj) (stateObj: obj) =
        let config = unbox<SemiIndexedConfig> configObj
        let state = unbox<SemiIndexedState> stateObj

        match state with
        | ReadIndexed cur ->
            match Op.next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(lrow, lnext) ->
                if JoinKeyCodec.hasNullKey lrow config.Context.LeftKeys then
                    semiIndexedStep configObj (box (DecideIndexed(lrow, lnext, false)))
                else
                    match config.Context.LookupRows(JoinKeyCodec.keyOf lrow config.Context.LeftKeys) with
                    | Ok rows -> semiIndexedStep configObj (box (ProbeIndexed(lrow, lnext, rows)))
                    | Error e -> OpStep.OpError e
        | ProbeIndexed(lrow, lnext, rows) ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> semiIndexedStep configObj (box (DecideIndexed(lrow, lnext, false)))
            | OpStep.OpRow(rrow, rest) ->
                match JoinKeyCodec.residualMatches config.Resolve lrow rrow config.Context.Residual with
                | DbOk true -> semiIndexedStep configObj (box (DecideIndexed(lrow, lnext, true)))
                | DbOk false -> semiIndexedStep configObj (box (ProbeIndexed(lrow, lnext, rest)))
                | DbErr e -> OpStep.OpError e
        | DecideIndexed(lrow, lnext, matched) ->
            if OpsJoinSemiTypes.keepOf config.Context.IsAnti matched then
                OpStep.OpRow(lrow, Op.ofState configObj (box (ReadIndexed lnext)) semiIndexedStep)
            else
                semiIndexedStep configObj (box (ReadIndexed lnext))

    /// 左行を1つずつ進める。
    let private semiIndexedLoop (ctx: SemiIndexedContext) (resolve: Prepared) (cur: Op) =
        let config = { Context = ctx; Resolve = resolve }
        Op.ofState (box config) (box (ReadIndexed cur)) semiIndexedStep

    /// 索引版の残差評価器を準備する。
    let private semiIndexedResolveOf (ctx: SemiIndexedContext) =
        EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (JoinKeyCodec.residualExprs ctx.Residual)

    /// セミ/アンチ結合（インデックス入れ子ループ）。
    /// 右は索引 / 主キーで引き、一致が1行見つかった時点で残りを読まない。
    let semiJoinIndexed (ctx: SemiIndexedContext) =
        JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual
        >>= fun () -> ret (semiIndexedLoop ctx (semiIndexedResolveOf ctx) ctx.Left)
