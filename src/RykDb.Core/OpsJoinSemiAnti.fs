// ===========================================================================
// OpsJoinSemiAnti — セミ / アンチ結合（EXISTS / NOT EXISTSのdecorrelation）。
// ===========================================================================

namespace RykDb.Core

/// 入れ子ループ版セミ/アンチ結合の共通引数。
type internal SemiJoinContext =
    {
        Budget: MemoryBudget
        IsAnti: bool
        LeftSchema: Schema
        Left: Op
        RightSchema: Schema
        Right: Op
        On: Expr
    }

/// ハッシュ版セミ/アンチ結合の共通引数。
type internal SemiHashContext =
    {
        Budget: MemoryBudget
        IsAnti: bool
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        On: Expr
        Residual: Expr option
    }

/// 索引セミ/アンチ結合の共通引数。
type internal SemiIndexedContext =
    {
        IsAnti: bool
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Residual: Expr option
        LookupRows: Row -> Result<Op, DbError>
    }

module internal OpsJoinSemiAnti =
    // -----------------------------------------------------------------------
    // セミ結合 / アンチ結合（EXISTS / NOT EXISTSのdecorrelation）
    //
    // 出力は左の行だけ。セミは「一致する右が1行以上ある左行」、
    // アンチは「一致する右が1行もない左行」を返す。
    // 右の行は出力しないが、ONの評価には右の列が要るため
    // `Schema.concat left right` の位置で評価する（`Eval.matchesJoinedV`）。
    // -----------------------------------------------------------------------

    /// セミは一致行を、アンチは未一致行を残す。
    let private keepOf (isAnti: bool) (matched: bool) = if isAnti then not matched else matched

    /// 1つの右行について、左ブロックの一致フラグを立てる。
    /// 左1行と右1行を照合し、一致ならフラグを立てる。
    let private semiMarkOne
        (ctx: SemiJoinContext)
        (resolve: Prepared)
        (leftRows: Row array)
        (matched: bool array)
        (rrow: Row)
        (i: int)
        : DbResult<unit> =
        match Eval.matchesJoinedV resolve leftRows.[i] rrow ctx.On with
        | DbErr e -> DbErr e
        | DbOk false -> DbOk()
        | DbOk true ->
            matched.[i] <- true
            DbOk()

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
            | DbErr e -> DbErr e
            | DbOk() -> semiMarkBlock ctx resolve leftRows matched rrow (i + 1)

    /// 退避spoolを作業スコープで開き直す。
    let private semiReopenRowsOf (ctx: SemiJoinContext) (spool: RowSpool) = Spill.reopenKeep ctx.Budget.Scope spool

    /// 退避spoolを忘れて削除する。
    let private semiForgetSpoolOf (ctx: SemiJoinContext) (spool: RowSpool) =
        Spill.forgetSpool ctx.Budget.Scope spool
        Spill.deleteSpool spool

    /// 退避した右の走査が終わったときの出力（左ブロックの順に出す）。
    /// ブロック内の行数（64）だけ `Op.emit` を重ねるので、再帰の深さはブロック行数で頭打ちになる。
    let rec private semiBlockEmit
        (ctx: SemiJoinContext)
        (spool: RowSpool)
        (resolve: Prepared)
        (leftRows: Row array)
        (lnext: Op)
        (matched: bool array)
        (i: int)
        =
        if i >= leftRows.Length then
            semiBlockLoad ctx spool resolve (ResizeArray<Row>()) lnext
        else
            let keep = keepOf ctx.IsAnti matched.[i]

            if keep then
                Op.emit leftRows.[i] (semiBlockEmit ctx spool resolve leftRows lnext matched (i + 1))
            else
                semiBlockEmit ctx spool resolve leftRows lnext matched (i + 1)

    /// 左ブロックの走査が終わったら次のブロックへ。
    and private semiBlockFinishLoad
        (ctx: SemiJoinContext)
        (spool: RowSpool)
        (resolve: Prepared)
        (leftRows: Row array)
        (lnext: Op)
        (matched: bool array)
        =
        Op.next (semiBlockEmit ctx spool resolve leftRows lnext matched 0)

    /// 右の1行を読む。
    and private semiBlockScan
        (ctx: SemiJoinContext)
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
            | OpStep.OpDone -> semiBlockFinishLoad ctx spool resolve leftRows lnext matched
            | OpStep.OpRow(rrow, rest) ->
                match semiMarkBlock ctx resolve leftRows matched rrow 0 with
                | DbErr e -> OpStep.OpError e
                | DbOk() -> Op.next (semiBlockScan ctx spool resolve leftRows lnext matched rest))

    /// 左ブロックを1つ取り、右を先頭から1回だけ流す。
    and private semiBlockStart
        (ctx: SemiJoinContext)
        (spool: RowSpool)
        (resolve: Prepared)
        (leftRows: Row array)
        (lnext: Op)
        =
        match semiReopenRowsOf ctx spool with
        | Error e -> Op.compute (fun () -> OpStep.OpError e)
        | Ok rows ->
            let matched = Array.create leftRows.Length false
            Op.compute (fun () -> Op.next (semiBlockScan ctx spool resolve leftRows lnext matched rows))

    /// 左ブロックを溜める（64行ごとに右を流す）。
    and private semiBlockLoad
        (ctx: SemiJoinContext)
        (spool: RowSpool)
        (resolve: Prepared)
        (acc: ResizeArray<Row>)
        (cur: Op)
        =
        if acc.Count >= OpsJoinShared.SpilledBlockRows then
            semiBlockStart ctx spool resolve (acc.ToArray()) cur
        else
            Op.compute (fun () ->
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone ->
                    if acc.Count = 0 then
                        semiForgetSpoolOf ctx spool
                        OpStep.OpDone
                    else
                        Op.next (semiBlockStart ctx spool resolve (acc.ToArray()) cur)
                | OpStep.OpRow(lrow, nxt) ->
                    acc.Add lrow
                    Op.next (semiBlockLoad ctx spool resolve acc nxt))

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
        if OpsJoinShared.hasNullKey rrow rightKeys then
            OkUnit
        else
            match encode rrow rightKeys with
            | Error e -> err e
            | Ok key ->
                match table.TryGetValue key with
                | true, bucket -> bucket.Add rrow
                | _ ->
                    let bucket = ResizeArray<Row>()
                    bucket.Add rrow
                    table.[key] <- bucket

                OkUnit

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
        Eval.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) [ ctx.On ]

    /// 右行を1行ずつ見て、ONが真になる行があるかを調べる。
    [<TailCall>]
    let rec private anyMatchGo (resolve: Prepared) (on: Expr) (lrow: Row) (rightRows: Row array) (i: int) =
        if i >= rightRows.Length then
            DbOk false
        else
            match Eval.matchesJoinedV resolve lrow rightRows.[i] on with
            | DbErr e -> DbErr e
            | DbOk true -> DbOk true
            | DbOk false -> anyMatchGo resolve on lrow rightRows (i + 1)

    /// セミ/アンチ結合の本体（右はメモリ上の配列）。
    /// 自己再帰は `OpStep.OpRow` の構築引数なので末尾ではない（1行ずつ遅延される）。
    let rec private semiJoinRows (ctx: SemiJoinContext) (resolve: Prepared) (rightRows: Row array) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                match anyMatchGo resolve ctx.On lrow rightRows 0 with
                | DbErr e -> OpStep.OpError e
                | DbOk matched ->
                    let keep = keepOf ctx.IsAnti matched

                    if keep then
                        OpStep.OpRow(lrow, semiJoinRows ctx resolve rightRows lnext)
                    else
                        Op.next (semiJoinRows ctx resolve rightRows lnext))
            cur

    /// セミ/アンチ結合（右をメモリ上の配列として持つ）。
    let private semiJoinArrays (ctx: SemiJoinContext) (rightRows: Row array) =
        semiJoinRows ctx (semiResolveOf ctx) rightRows ctx.Left

    /// メモリ上の右で入れ子ループを回す。
    let private semiJoinMemoryOf (ctx: SemiJoinContext) (rightRows: Row array) = ret (semiJoinArrays ctx rightRows)

    /// 退避した右をブロック単位で流す。
    let private semiJoinSpilledOf (ctx: SemiJoinContext) (spool: RowSpool) =
        ret (semiBlockLoad ctx spool (semiResolveOf ctx) (ResizeArray<Row>()) ctx.Left)

    /// セミ/アンチ結合（入れ子ループ）。
    /// 右は先頭から引き直す。メモリに載らない右はブロック単位で流す。
    let semiJoin (ctx: SemiJoinContext) =
        match OpsJoinShared.checkExprs ctx.LeftSchema ctx.RightSchema [ ctx.On ] with
        | Error e -> err e
        | Ok() ->
            Spill.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> semiJoinMemoryOf ctx rightRows
                | spool -> semiJoinSpilledOf ctx spool

    /// ハッシュ候補の残差を評価する。
    let private semiHashMatchOf (ctx: SemiHashContext) (resolve: Prepared) (lrow: Row) (rrow: Row) =
        OpsJoinShared.residualMatches resolve lrow rrow ctx.Residual

    /// キー一致の候補を1つずつ残差で確かめる。
    /// 自己再帰は `Op.next` の引数なので末尾ではない（候補はバケット内だけ）。
    let rec private semiHashProbe
        (ctx: SemiHashContext)
        (table: HashTable)
        (resolve: Prepared)
        (lrow: Row)
        (lnext: Op)
        (bucket: ResizeArray<Row>)
        (i: int)
        =
        Op.compute (fun () ->
            if i >= bucket.Count then
                semiHashResult ctx table resolve false lrow lnext
            else
                match semiHashMatchOf ctx resolve lrow bucket.[i] with
                | DbErr e -> OpStep.OpError e
                | DbOk true -> semiHashResult ctx table resolve true lrow lnext
                | DbOk false -> Op.next (semiHashProbe ctx table resolve lrow lnext bucket (i + 1)))

    /// 一致の有無から左行を残すかを決める。
    and private semiHashResult
        (ctx: SemiHashContext)
        (table: HashTable)
        (resolve: Prepared)
        (matched: bool)
        (lrow: Row)
        (lnext: Op)
        =
        let keep = keepOf ctx.IsAnti matched

        if keep then
            OpStep.OpRow(lrow, semiHashRows ctx table resolve lnext)
        else
            Op.next (semiHashRows ctx table resolve lnext)

    /// セミ/アンチ結合のハッシュprobe（左行を1つずつ進める）。
    and private semiHashRows (ctx: SemiHashContext) (table: HashTable) (resolve: Prepared) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                if OpsJoinShared.hasNullKey lrow ctx.LeftKeys then
                    semiHashResult ctx table resolve false lrow lnext
                else
                    match OpsJoinShared.encodeNormalizedKey lrow ctx.LeftKeys with
                    | Error e -> OpStep.OpError e
                    | Ok key ->
                        match table.TryGetValue key with
                        | true, bucket -> Op.next (semiHashProbe ctx table resolve lrow lnext bucket 0)
                        | _ -> semiHashResult ctx table resolve false lrow lnext)
            cur

    /// ハッシュ版の残差評価器を準備する。
    let private semiHashResolveOf (ctx: SemiHashContext) =
        Eval.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (OpsJoinShared.residualExprs ctx.Residual)

    /// メモリ上の右でハッシュprobeする。
    let private semiHashMemoryOf (ctx: SemiHashContext) (rightRows: Row array) =
        semiHashBuild OpsJoinShared.encodeNormalizedKey rightRows ctx.RightKeys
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
        ret (semiBlockLoad nested spool (semiResolveOf nested) (ResizeArray<Row>()) nested.Left)

    /// セミ/アンチ結合（ハッシュ結合。右をbuildする）。
    /// 右が退避した場合はハッシュ表を作れないので、ブロック単位の入れ子ループへ落とす。
    let semiJoinHash (ctx: SemiHashContext) =
        match OpsJoinShared.checkExprs ctx.LeftSchema ctx.RightSchema (OpsJoinShared.residualExprs ctx.Residual) with
        | Error e -> err e
        | Ok() ->
            Spill.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> semiHashMemoryOf ctx rightRows
                | spool -> semiHashSpilledOf ctx spool

    /// 一致が見つかった時点で打ち切るIndex Nested Loopのセミ/アンチ結合。
    let rec private semiIndexedProbe (ctx: SemiIndexedContext) (resolve: Prepared) (lrow: Row) (lnext: Op) (rows: Op) =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> semiIndexedResult ctx resolve false lrow lnext
            | OpStep.OpRow(rrow, rest) ->
                match OpsJoinShared.residualMatches resolve lrow rrow ctx.Residual with
                | DbErr e -> OpStep.OpError e
                | DbOk true -> semiIndexedResult ctx resolve true lrow lnext
                | DbOk false -> Op.next (semiIndexedProbe ctx resolve lrow lnext rest))

    /// 一致の有無から左行を残すかを決める。
    and private semiIndexedResult
        (ctx: SemiIndexedContext)
        (resolve: Prepared)
        (matched: bool)
        (lrow: Row)
        (lnext: Op)
        =
        let keep = keepOf ctx.IsAnti matched

        if keep then
            OpStep.OpRow(lrow, semiIndexedLoop ctx resolve lnext)
        else
            Op.next (semiIndexedLoop ctx resolve lnext)

    /// 左行を1つずつ進める。
    and private semiIndexedLoop (ctx: SemiIndexedContext) (resolve: Prepared) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                if OpsJoinShared.hasNullKey lrow ctx.LeftKeys then
                    semiIndexedResult ctx resolve false lrow lnext
                else
                    match ctx.LookupRows(OpsJoinShared.keyOf lrow ctx.LeftKeys) with
                    | Error e -> OpStep.OpError e
                    | Ok rows -> Op.next (semiIndexedProbe ctx resolve lrow lnext rows))
            cur

    /// 索引版の残差評価器を準備する。
    let private semiIndexedResolveOf (ctx: SemiIndexedContext) =
        Eval.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (OpsJoinShared.residualExprs ctx.Residual)

    /// セミ/アンチ結合（インデックス入れ子ループ）。
    /// 右は索引 / 主キーで引き、一致が1行見つかった時点で残りを読まない。
    let semiJoinIndexed (ctx: SemiIndexedContext) =
        match OpsJoinShared.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual with
        | Error e -> err e
        | Ok() -> ret (semiIndexedLoop ctx (semiIndexedResolveOf ctx) ctx.Left)
