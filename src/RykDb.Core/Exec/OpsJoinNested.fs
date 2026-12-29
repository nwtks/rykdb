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

    /// メモリ版入れ子ループの固定設定。
    type private NestedMemoryConfig =
        {
            Context: NestedJoinContext
            Resolve: Prepared
            RightRows: Row array
            IsLeft: bool
            Width: int
        }

    /// メモリ版入れ子ループの状態。
    type private NestedMemoryState =
        /// 次の左行を読む。
        | NextLeft of Op
        /// 左1行と右配列のindex番目を照合する（一致済みかも持つ）。
        | Probe of Row * Op * int * bool

    /// メモリ版入れ子ループのステップ本体。
    let rec private nestedMemoryStep (configObj: obj) (stateObj: obj) =
        let config = unbox<NestedMemoryConfig> configObj
        let state = unbox<NestedMemoryState> stateObj

        match state with
        | NextLeft cur ->
            match Op.next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(lrow, lnext) -> nestedMemoryStep configObj (box (Probe(lrow, lnext, 0, false)))
        | Probe(lrow, lnext, i, matched) ->
            if i >= config.RightRows.Length then
                if config.IsLeft && not matched then
                    OpStep.OpRow(
                        JoinKeyCodec.padWithNulls lrow config.Width,
                        Op.ofState configObj (box (NextLeft lnext)) nestedMemoryStep
                    )
                else
                    nestedMemoryStep configObj (box (NextLeft lnext))
            else
                let rrow = config.RightRows.[i]

                match Eval.matchesJoinedV config.Resolve lrow rrow config.Context.On with
                | DbOk true ->
                    OpStep.OpRow(
                        Array.append lrow rrow,
                        Op.ofState configObj (box (Probe(lrow, lnext, i + 1, true))) nestedMemoryStep
                    )
                | DbOk false -> nestedMemoryStep configObj (box (Probe(lrow, lnext, i + 1, matched)))
                | DbErr e -> OpStep.OpError e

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
        | DbOk true ->
            matched.[i] <- true
            DbOk true
        | DbOk false -> DbOk false
        | DbErr e -> DbErr e

    /// 退避版入れ子ループの不変設定。
    type private SpilledBlockConfig =
        {
            Context: NestedJoinContext
            IsLeft: bool
            Spool: RowSpool
            Resolve: Prepared
        }

    /// 退避版入れ子ループの状態。
    type private SpilledBlockState =
        /// 左を64行ずつ溜める（蓄積行の逆順リストと残りの左Op）。
        | Load of Row list * Op
        /// 左ブロックを1つ取り、右の退避spoolを開き直す。
        | StartBlock of Row array * Op
        /// 右の次の行を読む。
        | Next of Row array * Op * bool array * Op
        /// 右1行に対してブロック内の左を照合する（右行優先・左昇順）。
        | Compare of Row array * Op * bool array * Op * Row * int
        /// 左ブロックの未一致行をNULL拡張する。
        | Finish of Row array * Op * bool array * int

    /// 退避版入れ子ループのステップ本体。
    [<TailCall>]
    let rec private spilledBlockStep (configObj: obj) (stateObj: obj) =
        let config = unbox<SpilledBlockConfig> configObj
        let state = unbox<SpilledBlockState> stateObj
        let ctx = config.Context
        let isLeft = config.IsLeft
        let spool = config.Spool
        let resolve = config.Resolve

        let resume s =
            Op.ofState configObj (box s) spilledBlockStep

        match state with
        | Load(acc, cur) ->
            if acc.Length >= JoinKeyCodec.SpilledBlockRows then
                spilledBlockStep configObj (box (StartBlock(List.rev acc |> List.toArray, cur)))
            else
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone ->
                    if acc.Length = 0 then
                        SpillSpool.forgetSpool ctx.Budget.Scope spool
                        SpillSpool.deleteSpool spool
                        OpStep.OpDone
                    else
                        spilledBlockStep configObj (box (StartBlock(List.rev acc |> List.toArray, cur)))
                | OpStep.OpRow(lrow, nxt) -> spilledBlockStep configObj (box (Load(lrow :: acc, nxt)))
        | StartBlock(leftRows, lnext) ->
            match SpillSpool.reopenKeep ctx.Budget.Scope spool with
            | Ok rows ->
                let matched = Array.create leftRows.Length false
                spilledBlockStep configObj (box (Next(leftRows, lnext, matched, rows)))
            | Error e -> OpStep.OpError e
        | Next(leftRows, lnext, matched, rows) ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> spilledBlockStep configObj (box (Finish(leftRows, lnext, matched, 0)))
            | OpStep.OpRow(rrow, rest) ->
                spilledBlockStep configObj (box (Compare(leftRows, lnext, matched, rest, rrow, 0)))
        | Compare(leftRows, lnext, matched, rows, rrow, i) ->
            if i >= leftRows.Length then
                spilledBlockStep configObj (box (Next(leftRows, lnext, matched, rows)))
            else
                match spilledCompareOne ctx resolve leftRows matched rrow i with
                | DbOk true ->
                    OpStep.OpRow(
                        Array.append leftRows.[i] rrow,
                        resume (Compare(leftRows, lnext, matched, rows, rrow, i + 1))
                    )
                | DbOk false -> spilledBlockStep configObj (box (Compare(leftRows, lnext, matched, rows, rrow, i + 1)))
                | DbErr e -> OpStep.OpError e
        | Finish(leftRows, lnext, matched, i) ->
            if i >= leftRows.Length then
                spilledBlockStep configObj (box (Load([], lnext)))
            elif isLeft && not matched.[i] then
                OpStep.OpRow(
                    JoinKeyCodec.padWithNulls leftRows.[i] (nestedWidthOf ctx),
                    resume (Finish(leftRows, lnext, matched, i + 1))
                )
            else
                spilledBlockStep configObj (box (Finish(leftRows, lnext, matched, i + 1)))

    /// 退避版入れ子ループのOpを作る（出力順は右行優先・ブロック内は左昇順）。
    let private spilledBlockOp (ctx: NestedJoinContext) (isLeft: bool) (spool: RowSpool) (resolve: Prepared) =
        let config =
            {
                Context = ctx
                IsLeft = isLeft
                Spool = spool
                Resolve = resolve
            }

        Op.ofState (box config) (box (Load([], ctx.Left))) spilledBlockStep

    /// ON句の評価器を1回だけ準備する。
    let private nestedResolveOf (ctx: NestedJoinContext) =
        EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) [ ctx.On ]

    /// メモリ版入れ子ループの設定を作る。
    let private nestedMemoryConfigOf
        (ctx: NestedJoinContext)
        (resolve: Prepared)
        (rightRows: Row array)
        (isLeft: bool)
        (width: int)
        =
        {
            Context = ctx
            Resolve = resolve
            RightRows = rightRows
            IsLeft = isLeft
            Width = width
        }

    /// INNERの内側ループ（左行を1つずつ進める）。
    let private innerJoinRows (ctx: NestedJoinContext) (resolve: Prepared) (rightRows: Row array) (cur: Op) =
        let config = nestedMemoryConfigOf ctx resolve rightRows false (nestedWidthOf ctx)
        Op.ofState (box config) (box (NextLeft cur)) nestedMemoryStep

    /// INNER JOIN（nested loop）。
    /// 右側は内側ループごとに先頭から引き直す。
    /// 一致が無い左行は捨て、ON句の評価が失敗したらクエリ全体をErrorで落とす。
    let innerJoin (ctx: NestedJoinContext) =
        JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema [ ctx.On ]
        >>= fun () ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> ret (innerJoinRows ctx (nestedResolveOf ctx) rightRows ctx.Left)
                | spool -> ret (spilledBlockOp ctx false spool (nestedResolveOf ctx))

    /// LEFT JOINの内側ループ（左行を1つずつ進める）。
    let private leftJoinRows
        (ctx: NestedJoinContext)
        (resolve: Prepared)
        (rightRows: Row array)
        (width: int)
        (cur: Op)
        =
        let config = nestedMemoryConfigOf ctx resolve rightRows true width
        Op.ofState (box config) (box (NextLeft cur)) nestedMemoryStep

    /// LEFT JOIN。
    /// 左の行に右が1行も無ければNULLで埋める。
    /// ON句の評価が失敗したらクエリ全体をErrorで落とす。
    let leftJoin (ctx: NestedJoinContext) =
        JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema [ ctx.On ]
        >>= fun () ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows ->
                    ret (leftJoinRows ctx (nestedResolveOf ctx) rightRows (nestedWidthOf ctx) ctx.Left)
                | spool -> ret (spilledBlockOp ctx true spool (nestedResolveOf ctx))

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
        JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual
        >>= fun () -> ret (OpsJoinProbe.joinProbe (indexedProbeOf isLeft ctx))

    /// INNER JOIN（インデックス入れ子ループ）。
    /// 索引検索の結果はmaterializeせず1行ずつ流す。
    let innerJoinIndexed = indexedJoinWith false

    /// LEFT JOIN（インデックス入れ子ループ）。
    let leftJoinIndexed = indexedJoinWith true
