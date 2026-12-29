// ===========================================================================
// OpsJoinMarkKeyed — INのキーで引くマーク結合（相関に等値キーが無いときの経路）。
// 依存: Eval / EvalPrepare / Expr / JoinKeyCodec / Op / OpsJoinMarkBlock / OpsJoinMarkTypes / OpsJoinSemiAnti / Schema / SpillSpool
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinMarkKeyed =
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
        (table: MarkHashTable)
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
            Table: MarkHashTable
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
        (table: MarkHashTable)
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
