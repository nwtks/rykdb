// ===========================================================================
// OpsJoinSemiAnti — セミ / アンチ結合（EXISTS / NOT EXISTS の decorrelation）。
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinSemiAnti =
    // -----------------------------------------------------------------------
    // セミ結合 / アンチ結合（EXISTS / NOT EXISTS の decorrelation）
    //
    // 出力は左の行だけ。セミは「一致する右が 1行以上ある左行」、
    // アンチは「一致する右が 1行もない左行」を返す。
    // 右の行は出力しないが、ON の評価には右の列が要るため
    // `Schema.concat left right` の位置で評価する（`Eval.matchesJoinedV`）。
    // -----------------------------------------------------------------------

    /// 右行を 1行ずつ見て、ON が真になる行があるかを調べる。
    [<TailCall>]
    let rec private anyMatchGo
        (resolve: Prepared)
        (on: Expr)
        (lrow: SqlValue array)
        (rightRows: SqlValue array array)
        (i: int)
        =
        if i >= rightRows.Length then
            DbOk false
        else
            match Eval.matchesJoinedV resolve lrow rightRows.[i] on with
            | DbErr e -> DbErr e
            | DbOk true -> DbOk true
            | DbOk false -> anyMatchGo resolve on lrow rightRows (i + 1)

    /// セミ/アンチ結合の本体（右はメモリ上の配列）。
    /// 自己再帰は `OpStep.OpRow` の構築引数なので末尾ではない（1行ずつ遅延される）。
    let rec private semiJoinRows
        (isAnti: bool)
        (resolve: Prepared)
        (rightRows: SqlValue array array)
        (on: Expr)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                match anyMatchGo resolve on lrow rightRows 0 with
                | DbErr e -> OpStep.OpError e
                | DbOk matched ->
                    let keep = if isAnti then not matched else matched

                    if keep then
                        OpStep.OpRow(lrow, semiJoinRows isAnti resolve rightRows on lnext)
                    else
                        Op.next (semiJoinRows isAnti resolve rightRows on lnext))
            cur

    /// セミ/アンチ結合（右をメモリ上の配列として持つ）。
    let private semiJoinArrays
        (isAnti: bool)
        (leftSchema: Schema)
        (left: Op)
        (rightSchema: Schema)
        (rightRows: SqlValue array array)
        (on: Expr)
        =
        let resolve = Eval.prepare (Schema.concat leftSchema rightSchema) [ on ]
        semiJoinRows isAnti resolve rightRows on left

    /// 1つの右行について、左ブロックの一致フラグを立てる。
    [<TailCall>]
    let rec private semiMarkBlock
        (resolve: Prepared)
        (on: Expr)
        (leftRows: SqlValue array array)
        (matched: bool array)
        (rrow: SqlValue array)
        (i: int)
        =
        if i >= leftRows.Length then
            DbOk()
        else
            match Eval.matchesJoinedV resolve leftRows.[i] rrow on with
            | DbErr e -> DbErr e
            | DbOk false -> semiMarkBlock resolve on leftRows matched rrow (i + 1)
            | DbOk true ->
                matched.[i] <- true
                semiMarkBlock resolve on leftRows matched rrow (i + 1)

    // 以降のセミ/アンチ結合のループは、既存の `joinLoopGo` / `joinProbeLoop` と同じ形で
    // 「1行進むたびに `Op.compute` / `Op.pull` の継続へ戻る」ので、TailAudit は非末尾と数えるが
    // スタックは行数に依存しない（退避ブロックの出力だけは `Op.emit` を重ねるため 64 行で頭打ち）。

    /// 退避した右の走査が終わったときの出力（左ブロックの順に出す）。
    /// ブロック内の行数（64）だけ `Op.emit` を重ねるので、再帰の深さはブロック行数で頭打ちになる。
    let rec private semiBlockEmit
        (isAnti: bool)
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        (i: int)
        =
        if i >= leftRows.Length then
            semiBlockLoad isAnti budget spool resolve on (ResizeArray<SqlValue array>()) lnext
        else
            let keep = if isAnti then not matched.[i] else matched.[i]

            if keep then
                Op.emit leftRows.[i] (semiBlockEmit isAnti budget spool resolve on leftRows lnext matched (i + 1))
            else
                semiBlockEmit isAnti budget spool resolve on leftRows lnext matched (i + 1)

    /// 左ブロックの走査が終わったら次のブロックへ。
    and private semiBlockFinishLoad
        (isAnti: bool)
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        =
        Op.next (semiBlockEmit isAnti budget spool resolve on leftRows lnext matched 0)

    /// 右の 1行を読む。
    and private semiBlockScan
        (isAnti: bool)
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        (rows: Op)
        =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> semiBlockFinishLoad isAnti budget spool resolve on leftRows lnext matched
            | OpStep.OpRow(rrow, rest) ->
                match semiMarkBlock resolve on leftRows matched rrow 0 with
                | DbErr e -> OpStep.OpError e
                | DbOk() -> Op.next (semiBlockScan isAnti budget spool resolve on leftRows lnext matched rest))

    /// 左ブロックを 1つ取り、右を先頭から 1回だけ流す。
    and private semiBlockStart
        (isAnti: bool)
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (leftRows: SqlValue array array)
        (lnext: Op)
        =
        match Spill.reopenKeep budget.Scope spool with
        | Error e -> Op.compute (fun () -> OpStep.OpError e)
        | Ok rows ->
            let matched = Array.create leftRows.Length false
            Op.compute (fun () -> Op.next (semiBlockScan isAnti budget spool resolve on leftRows lnext matched rows))

    /// 左ブロックを溜める（64 行ごとに右を流す）。
    and private semiBlockLoad
        (isAnti: bool)
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (resolve: Prepared)
        (on: Expr)
        (acc: ResizeArray<SqlValue array>)
        (cur: Op)
        =
        if acc.Count >= OpsJoinShared.SpilledBlockRows then
            semiBlockStart isAnti budget spool resolve on (acc.ToArray()) cur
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
                        Op.next (semiBlockStart isAnti budget spool resolve on (acc.ToArray()) cur)
                | OpStep.OpRow(lrow, nxt) ->
                    acc.Add lrow
                    Op.next (semiBlockLoad isAnti budget spool resolve on acc nxt))

    /// セミ/アンチ結合のハッシュ表（キー → 右の一致行）。
    type private HashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<SqlValue array>>

    /// 右行をキーでハッシュ表へ積む（NULL キーは登録しない）。
    /// キーは符号化したバイト列なので、配列の中身で比較する `HashIdentity.Structural` を使う
    /// （既定の配列比較は参照等価で、同じキーでも一致しなくなる）。
    /// `encode` は左右で同じものを使う（型が違うキーは `encodeNormalizedKey`）。
    let semiHashBuild
        (encode: SqlValue array -> int array -> Result<byte array, DbError>)
        (rightRows: SqlValue array array)
        (rightKeys: int array)
        =
        let table =
            System.Collections.Generic.Dictionary<byte array, ResizeArray<SqlValue array>> HashIdentity.Structural

        rightRows
        |> foldOk
            (fun () rrow ->
                if OpsJoinShared.hasNullKey rrow rightKeys then
                    OkUnit
                else
                    match encode rrow rightKeys with
                    | Error e -> err e
                    | Ok key ->
                        match table.TryGetValue key with
                        | true, bucket -> bucket.Add rrow
                        | _ ->
                            let bucket = ResizeArray<SqlValue array>()
                            bucket.Add rrow
                            table.[key] <- bucket

                        OkUnit)
            ()
        |> Result.map (fun () -> table)

    /// キー一致の候補を 1つずつ残差で確かめる。
    /// 自己再帰は `Op.next` の引数なので末尾ではない（候補はバケット内だけ）。
    let rec private semiHashProbe
        (isAnti: bool)
        (leftKeys: int array)
        (table: HashTable)
        (resolve: Prepared)
        (residual: Expr option)
        (lrow: SqlValue array)
        (lnext: Op)
        (bucket: ResizeArray<SqlValue array>)
        (i: int)
        =
        Op.compute (fun () ->
            if i >= bucket.Count then
                semiHashResult isAnti leftKeys table resolve residual false lrow lnext
            else
                match OpsJoinShared.residualMatches resolve lrow bucket.[i] residual with
                | DbErr e -> OpStep.OpError e
                | DbOk true -> semiHashResult isAnti leftKeys table resolve residual true lrow lnext
                | DbOk false ->
                    Op.next (semiHashProbe isAnti leftKeys table resolve residual lrow lnext bucket (i + 1)))

    /// 一致の有無から左行を残すかを決める。
    and private semiHashResult
        (isAnti: bool)
        (leftKeys: int array)
        (table: HashTable)
        (resolve: Prepared)
        (residual: Expr option)
        (matched: bool)
        (lrow: SqlValue array)
        (lnext: Op)
        =
        let keep = if isAnti then not matched else matched

        if keep then
            OpStep.OpRow(lrow, semiHashRows isAnti leftKeys table resolve residual lnext)
        else
            Op.next (semiHashRows isAnti leftKeys table resolve residual lnext)

    /// セミ/アンチ結合のハッシュ probe（左行を 1つずつ進める）。
    and private semiHashRows
        (isAnti: bool)
        (leftKeys: int array)
        (table: HashTable)
        (resolve: Prepared)
        (residual: Expr option)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                if OpsJoinShared.hasNullKey lrow leftKeys then
                    semiHashResult isAnti leftKeys table resolve residual false lrow lnext
                else
                    match OpsJoinShared.encodeNormalizedKey lrow leftKeys with
                    | Error e -> OpStep.OpError e
                    | Ok key ->
                        match table.TryGetValue key with
                        | true, bucket ->
                            Op.next (semiHashProbe isAnti leftKeys table resolve residual lrow lnext bucket 0)
                        | _ -> semiHashResult isAnti leftKeys table resolve residual false lrow lnext)
            cur

    /// セミ/アンチ結合（入れ子ループ）。
    /// 右は先頭から引き直す。メモリに載らない右はブロック単位で流す。
    let semiJoin
        (budget: MemoryBudget)
        (isAnti: bool)
        (leftSchema: Schema)
        (left: Op)
        (rightSchema: Schema)
        (right: Op)
        (on: Expr)
        =
        match OpsJoinShared.checkExprs leftSchema rightSchema [ on ] with
        | Error e -> err e
        | Ok() ->
            Spill.spool budget right
            >>= function
                | Spill.RowSpool.Memory rightRows ->
                    ret (semiJoinArrays isAnti leftSchema left rightSchema rightRows on)
                | spool ->
                    let resolve = Eval.prepare (Schema.concat leftSchema rightSchema) [ on ]
                    ret (semiBlockLoad isAnti budget spool resolve on (ResizeArray<SqlValue array>()) left)

    /// セミ/アンチ結合（ハッシュ結合。右を build する）。
    /// 右が退避した場合はハッシュ表を作れないので、ブロック単位の入れ子ループへ落とす。
    let semiJoinHash
        (budget: MemoryBudget)
        (isAnti: bool)
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (right: Op)
        (rightKeys: int array)
        (on: Expr)
        (residual: Expr option)
        =
        match OpsJoinShared.checkExprs leftSchema rightSchema (OpsJoinShared.residualExprs residual) with
        | Error e -> err e
        | Ok() ->
            Spill.spool budget right
            >>= function
                | Spill.RowSpool.Memory rightRows ->
                    semiHashBuild OpsJoinShared.encodeNormalizedKey rightRows rightKeys
                    |> Result.map (fun table ->
                        let resolve =
                            Eval.prepare (Schema.concat leftSchema rightSchema) (OpsJoinShared.residualExprs residual)

                        semiHashRows isAnti leftKeys table resolve residual left)
                | spool ->
                    let resolve = Eval.prepare (Schema.concat leftSchema rightSchema) [ on ]
                    ret (semiBlockLoad isAnti budget spool resolve on (ResizeArray<SqlValue array>()) left)

    /// 一致が見つかった時点で打ち切る Index Nested Loop のセミ/アンチ結合。
    let rec private semiIndexedProbe
        (isAnti: bool)
        (leftKeys: int array)
        (resolve: Prepared)
        (residual: Expr option)
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        (lrow: SqlValue array)
        (lnext: Op)
        (rows: Op)
        =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> semiIndexedResult isAnti leftKeys resolve residual lookupRows false lrow lnext
            | OpStep.OpRow(rrow, rest) ->
                match OpsJoinShared.residualMatches resolve lrow rrow residual with
                | DbErr e -> OpStep.OpError e
                | DbOk true -> semiIndexedResult isAnti leftKeys resolve residual lookupRows true lrow lnext
                | DbOk false -> Op.next (semiIndexedProbe isAnti leftKeys resolve residual lookupRows lrow lnext rest))

    /// 一致の有無から左行を残すかを決める。
    and private semiIndexedResult
        (isAnti: bool)
        (leftKeys: int array)
        (resolve: Prepared)
        (residual: Expr option)
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        (matched: bool)
        (lrow: SqlValue array)
        (lnext: Op)
        =
        let keep = if isAnti then not matched else matched

        if keep then
            OpStep.OpRow(lrow, semiIndexedLoop isAnti leftKeys resolve residual lookupRows lnext)
        else
            Op.next (semiIndexedLoop isAnti leftKeys resolve residual lookupRows lnext)

    /// 左行を 1つずつ進める。
    and private semiIndexedLoop
        (isAnti: bool)
        (leftKeys: int array)
        (resolve: Prepared)
        (residual: Expr option)
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                if OpsJoinShared.hasNullKey lrow leftKeys then
                    semiIndexedResult isAnti leftKeys resolve residual lookupRows false lrow lnext
                else
                    match lookupRows (OpsJoinShared.keyOf lrow leftKeys) with
                    | Error e -> OpStep.OpError e
                    | Ok rows -> Op.next (semiIndexedProbe isAnti leftKeys resolve residual lookupRows lrow lnext rows))
            cur

    /// セミ/アンチ結合（インデックス入れ子ループ）。
    /// 右は索引 / 主キーで引き、一致が 1行見つかった時点で残りを読まない。
    let semiJoinIndexed
        (isAnti: bool)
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
            let resolve =
                Eval.prepare (Schema.concat leftSchema rightSchema) (OpsJoinShared.residualExprs residual)

            ret (semiIndexedLoop isAnti leftKeys resolve residual lookupRows left)
