// ===========================================================================
// OpsJoin — セミ / アンチ / マーク結合。
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinSemi =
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

module internal OpsJoinMark =
    // -----------------------------------------------------------------------
    // マーク結合（真偽値として使う EXISTS / IN）
    //
    // 出力は「左の行 + マーカー列 1個」。
    // マーカーは 一致 = TRUE、一致なし & NULL 条件 = NULL、それ以外 = FALSE。
    // EXISTS はキー等値も NULL 条件も持たない（2値）、IN は両方持つ（3値）。
    // -----------------------------------------------------------------------

    /// マーク結合のマーカー値。
    let private markValue (matched: bool) (hasUnknown: bool) =
        if matched then SqlValue.ofBool true
        elif hasUnknown then SqlValue.Null
        else SqlValue.ofBool false

    /// 左ブロック 1行分のマーカーを求める素材。
    type private MarkProbe =
        {
            WhereResolve: Prepared
            WhereOn: Expr
            KeyResolve: Prepared option
            KeyOn: Expr option
            NullResolve: Prepared option
            NullKey: Expr option
            RightRows: SqlValue array array
        }

    /// 左 1 行と右 1 行のマーク判定。
    type private MarkRowHit =
        | MarkMiss
        | MarkMatched
        | MarkUnknown

    /// 左 1 行と右 1 行をマーカーの観点で分類する。
    /// `whereOn` を通り、キー等値があれば一致、無ければ NULL 条件で UNKNOWN かを決める。
    let private classifyMarkRow
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (lrow: SqlValue array)
        (rrow: SqlValue array)
        =
        match Eval.matchesJoinedV whereResolve lrow rrow whereOn with
        | DbErr e -> DbErr e
        | DbOk false -> DbOk MarkMiss
        | DbOk true ->
            let keyHit =
                match keyResolve, keyOn with
                | Some resolve, Some pred ->
                    match Eval.matchesJoinedV resolve lrow rrow pred with
                    | DbErr e -> DbErr e
                    | DbOk b -> DbOk b
                | _ -> DbOk true

            match keyHit with
            | DbErr e -> DbErr e
            | DbOk true -> DbOk MarkMatched
            | DbOk false ->
                let nullHit =
                    match nullResolve, nullKey with
                    | Some resolve, Some pred ->
                        match Eval.matchesJoinedV resolve lrow rrow pred with
                        | DbErr e -> DbErr e
                        | DbOk b -> DbOk b
                    | _ -> DbOk false

                match nullHit with
                | DbErr e -> DbErr e
                | DbOk true -> DbOk MarkUnknown
                | DbOk false -> DbOk MarkMiss

    /// 右の 1行を読んで、左 1行の一致 / NULL フラグを更新する（配列版の走査）。
    [<TailCall>]
    let rec private markScanRow (probe: MarkProbe) (lrow: SqlValue array) (i: int) (matched: bool) (hasUnknown: bool) =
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
            | DbErr e -> DbErr e
            | DbOk MarkMiss -> markScanRow probe lrow (i + 1) matched hasUnknown
            | DbOk MarkMatched -> markScanRow probe lrow (i + 1) true hasUnknown
            | DbOk MarkUnknown -> markScanRow probe lrow (i + 1) matched true

    /// マーク結合の本体（右はメモリ上の配列）。
    /// 自己再帰は `OpStep.OpRow` の引数なので TailAudit は非末尾と数える（1行ずつ遅延される）。
    let rec private markJoinRows (probe: MarkProbe) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                match markScanRow probe lrow 0 false false with
                | DbErr e -> OpStep.OpError e
                | DbOk(matched, hasUnknown) ->
                    OpStep.OpRow(Array.append lrow [| markValue matched hasUnknown |], markJoinRows probe lnext))
            cur

    /// 右行 1 つ分、左ブロックのフラグを立てる（退避版）。
    [<TailCall>]
    let rec private markMarkBlock
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (leftRows: SqlValue array array)
        (matched: bool array)
        (hasUnknown: bool array)
        (rrow: SqlValue array)
        (i: int)
        =
        if i >= leftRows.Length then
            DbOk()
        else
            match classifyMarkRow whereResolve whereOn keyResolve keyOn nullResolve nullKey leftRows.[i] rrow with
            | DbErr e -> DbErr e
            | DbOk MarkMiss ->
                markMarkBlock
                    whereResolve
                    whereOn
                    keyResolve
                    keyOn
                    nullResolve
                    nullKey
                    leftRows
                    matched
                    hasUnknown
                    rrow
                    (i + 1)
            | DbOk MarkMatched ->
                matched.[i] <- true

                markMarkBlock
                    whereResolve
                    whereOn
                    keyResolve
                    keyOn
                    nullResolve
                    nullKey
                    leftRows
                    matched
                    hasUnknown
                    rrow
                    (i + 1)
            | DbOk MarkUnknown ->
                hasUnknown.[i] <- true

                markMarkBlock
                    whereResolve
                    whereOn
                    keyResolve
                    keyOn
                    nullResolve
                    nullKey
                    leftRows
                    matched
                    hasUnknown
                    rrow
                    (i + 1)

    /// 退避版: 左ブロックの出力（マーカー付き）。
    let rec private markBlockEmit
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        (hasUnknown: bool array)
        (i: int)
        =
        if i >= leftRows.Length then
            markBlockLoad
                budget
                spool
                whereResolve
                whereOn
                keyResolve
                keyOn
                nullResolve
                nullKey
                (ResizeArray<SqlValue array>())
                lnext
        else
            let row = Array.append leftRows.[i] [| markValue matched.[i] hasUnknown.[i] |]

            Op.emit
                row
                (markBlockEmit
                    budget
                    spool
                    whereResolve
                    whereOn
                    keyResolve
                    keyOn
                    nullResolve
                    nullKey
                    leftRows
                    lnext
                    matched
                    hasUnknown
                    (i + 1))

    /// 退避版: 右の 1 行を読む。
    and private markBlockScan
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        (hasUnknown: bool array)
        (rows: Op)
        =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                Op.next (
                    markBlockEmit
                        budget
                        spool
                        whereResolve
                        whereOn
                        keyResolve
                        keyOn
                        nullResolve
                        nullKey
                        leftRows
                        lnext
                        matched
                        hasUnknown
                        0
                )
            | OpStep.OpRow(rrow, rest) ->
                match
                    markMarkBlock
                        whereResolve
                        whereOn
                        keyResolve
                        keyOn
                        nullResolve
                        nullKey
                        leftRows
                        matched
                        hasUnknown
                        rrow
                        0
                with
                | DbErr e -> OpStep.OpError e
                | DbOk() ->
                    Op.next (
                        markBlockScan
                            budget
                            spool
                            whereResolve
                            whereOn
                            keyResolve
                            keyOn
                            nullResolve
                            nullKey
                            leftRows
                            lnext
                            matched
                            hasUnknown
                            rest
                    ))

    /// 退避版: 左ブロックを 1 つ取り、右を先頭から 1 回だけ流す。
    and private markBlockStart
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (leftRows: SqlValue array array)
        (lnext: Op)
        =
        match Spill.reopenKeep budget.Scope spool with
        | Error e -> Op.compute (fun () -> OpStep.OpError e)
        | Ok rows ->
            let matched = Array.create leftRows.Length false
            let hasUnknown = Array.create leftRows.Length false

            Op.compute (fun () ->
                Op.next (
                    markBlockScan
                        budget
                        spool
                        whereResolve
                        whereOn
                        keyResolve
                        keyOn
                        nullResolve
                        nullKey
                        leftRows
                        lnext
                        matched
                        hasUnknown
                        rows
                ))

    /// 退避版: 左を 64 行ずつのブロックに溜める。
    and private markBlockLoad
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (acc: ResizeArray<SqlValue array>)
        (cur: Op)
        =
        if acc.Count >= OpsJoinShared.SpilledBlockRows then
            markBlockStart budget spool whereResolve whereOn keyResolve keyOn nullResolve nullKey (acc.ToArray()) cur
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
                        Op.next (
                            markBlockStart
                                budget
                                spool
                                whereResolve
                                whereOn
                                keyResolve
                                keyOn
                                nullResolve
                                nullKey
                                (acc.ToArray())
                                cur
                        )
                | OpStep.OpRow(lrow, nxt) ->
                    acc.Add lrow

                    Op.next (
                        markBlockLoad budget spool whereResolve whereOn keyResolve keyOn nullResolve nullKey acc nxt
                    ))

    /// マーク結合（入れ子ループ。右が退避したらブロック単位で流す）。
    let markJoin
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (left: Op)
        (rightSchema: Schema)
        (right: Op)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        =
        let exprs = whereOn :: (Option.toList keyOn @ Option.toList nullKey)

        match OpsJoinShared.checkExprs leftSchema rightSchema exprs with
        | Error e -> err e
        | Ok() ->
            let joined = Schema.concat leftSchema rightSchema
            let whereResolve = Eval.prepare joined [ whereOn ]
            let keyResolve = keyOn |> Option.map (fun p -> Eval.prepare joined [ p ])
            let nullResolve = nullKey |> Option.map (fun p -> Eval.prepare joined [ p ])

            Spill.spool budget right
            >>= function
                | Spill.RowSpool.Memory rightRows ->
                    let probe =
                        {
                            WhereResolve = whereResolve
                            WhereOn = whereOn
                            KeyResolve = keyResolve
                            KeyOn = keyOn
                            NullResolve = nullResolve
                            NullKey = nullKey
                            RightRows = rightRows
                        }

                    ret (markJoinRows probe left)
                | spool ->
                    ret (
                        markBlockLoad
                            budget
                            spool
                            whereResolve
                            whereOn
                            keyResolve
                            keyOn
                            nullResolve
                            nullKey
                            (ResizeArray<SqlValue array>())
                            left
                    )

    /// ハッシュ版の候補 1 行を、マーカーの観点で分類する。
    /// `keyOn` / `nullKey` が `Literal` のときは「条件なし」を表す（`markJoinHash` の呼び出し規約）。
    let private classifyHashCandidate
        (resolve: Prepared)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (lrow: SqlValue array)
        (rrow: SqlValue array)
        (hasUnknown: bool)
        =
        let evaluate (pred: Expr option) =
            match pred with
            | None -> Ok false
            | Some(Expr.Literal _) -> Ok false
            | Some p ->
                match Eval.matchesJoinedV resolve lrow rrow p with
                | DbErr e -> Error e
                | DbOk b -> Ok b

        let keyHit =
            match keyOn with
            | None -> Ok true
            | Some _ -> evaluate keyOn

        match keyHit with
        | Error e -> Error e
        | Ok true -> Ok MarkMatched
        | Ok false ->
            if hasUnknown then
                Ok MarkMiss
            else
                match evaluate nullKey with
                | Error e -> Error e
                | Ok true -> Ok MarkUnknown
                | Ok false -> Ok MarkMiss

    type private HashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<SqlValue array>>

    /// ハッシュ表から候補を引き、残差（WHERE の残り）で一致を確かめる。
    let rec private markHashProbe
        (leftKeys: int array)
        (table: HashTable)
        (resolve: Prepared)
        (residual: Expr option)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (lrow: SqlValue array)
        (lnext: Op)
        (bucket: ResizeArray<SqlValue array>)
        (i: int)
        (matched: bool)
        (hasUnknown: bool)
        =
        Op.compute (fun () ->
            if matched || i >= bucket.Count then
                OpStep.OpRow(
                    Array.append lrow [| markValue matched hasUnknown |],
                    markHashRows leftKeys table resolve residual keyOn nullKey lnext
                )
            else
                let rrow = bucket.[i]

                match OpsJoinShared.residualMatches resolve lrow rrow residual with
                | DbErr e -> OpStep.OpError e
                | DbOk false ->
                    Op.next (
                        markHashProbe
                            leftKeys
                            table
                            resolve
                            residual
                            keyOn
                            nullKey
                            lrow
                            lnext
                            bucket
                            (i + 1)
                            matched
                            hasUnknown
                    )
                | DbOk true ->
                    match classifyHashCandidate resolve keyOn nullKey lrow rrow hasUnknown with
                    | Error e -> OpStep.OpError e
                    | Ok hit ->
                        let nextMatched, nextUnknown =
                            match hit with
                            | MarkMatched -> true, hasUnknown
                            | MarkUnknown -> matched, true
                            | MarkMiss -> matched, hasUnknown

                        Op.next (
                            markHashProbe
                                leftKeys
                                table
                                resolve
                                residual
                                keyOn
                                nullKey
                                lrow
                                lnext
                                bucket
                                (i + 1)
                                nextMatched
                                nextUnknown
                        ))

    /// ハッシュ版の本体。
    and private markHashRows
        (leftKeys: int array)
        (table: HashTable)
        (resolve: Prepared)
        (residual: Expr option)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                if OpsJoinShared.hasNullKey lrow leftKeys then
                    OpStep.OpRow(
                        Array.append lrow [| markValue false false |],
                        markHashRows leftKeys table resolve residual keyOn nullKey lnext
                    )
                else
                    match OpsJoinShared.encodeNormalizedKey lrow leftKeys with
                    | Error e -> OpStep.OpError e
                    | Ok key ->
                        match table.TryGetValue key with
                        | true, bucket ->
                            Op.next (
                                markHashProbe
                                    leftKeys
                                    table
                                    resolve
                                    residual
                                    keyOn
                                    nullKey
                                    lrow
                                    lnext
                                    bucket
                                    0
                                    false
                                    false
                            )
                        | _ ->
                            OpStep.OpRow(
                                Array.append lrow [| markValue false false |],
                                markHashRows leftKeys table resolve residual keyOn nullKey lnext
                            ))
            cur

    /// マーク結合（ハッシュ。右を build し、相関キーで引く）。
    /// `whereOn` は分割前の内側 WHERE で、右が退避したときの入れ子ループに使う。
    let markJoinHash
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (right: Op)
        (rightKeys: int array)
        (whereOn: Expr)
        (residual: Expr option)
        (keyOn: Expr option)
        (nullKey: Expr option)
        =
        let exprs = whereOn :: (Option.toList keyOn @ Option.toList nullKey)

        match OpsJoinShared.checkExprs leftSchema rightSchema exprs with
        | Error e -> err e
        | Ok() ->
            Spill.spool budget right
            >>= function
                | Spill.RowSpool.Memory rightRows ->
                    OpsJoinSemi.semiHashBuild OpsJoinShared.encodeNormalizedKey rightRows rightKeys
                    |> Result.map (fun table ->
                        let resolve =
                            Eval.prepare (Schema.concat leftSchema rightSchema) (OpsJoinShared.residualExprs residual)

                        markHashRows leftKeys table resolve residual keyOn nullKey left)
                | spool ->
                    let joined = Schema.concat leftSchema rightSchema
                    let whereResolve = Eval.prepare joined [ whereOn ]
                    let keyResolve = keyOn |> Option.map (fun p -> Eval.prepare joined [ p ])
                    let nullResolve = nullKey |> Option.map (fun p -> Eval.prepare joined [ p ])

                    ret (
                        markBlockLoad
                            budget
                            spool
                            whereResolve
                            whereOn
                            keyResolve
                            keyOn
                            nullResolve
                            nullKey
                            (ResizeArray<SqlValue array>())
                            left
                    )

    /// 内側の行のうち、`whereOn` を通るものがあるかを調べる。
    /// `IN` のマーカーが `NULL` になるか（内側に NULL があるか・集合が空か）の判定に使う。
    [<TailCall>]
    let rec private markAnyRow
        (resolve: Prepared)
        (whereOn: Expr)
        (lrow: SqlValue array)
        (rows: SqlValue array array)
        (i: int)
        =
        if i >= rows.Length then
            DbOk false
        else
            match Eval.matchesJoinedV resolve lrow rows.[i] whereOn with
            | DbErr e -> DbErr e
            | DbOk true -> DbOk true
            | DbOk false -> markAnyRow resolve whereOn lrow rows (i + 1)

    /// バケットの中に `whereOn` を通る行があるかを調べる。
    [<TailCall>]
    let rec private markAnyBucket
        (resolve: Prepared)
        (whereOn: Expr)
        (lrow: SqlValue array)
        (bucket: ResizeArray<SqlValue array>)
        (i: int)
        =
        if i >= bucket.Count then
            DbOk false
        else
            match Eval.matchesJoinedV resolve lrow bucket.[i] whereOn with
            | DbErr e -> DbErr e
            | DbOk true -> DbOk true
            | DbOk false -> markAnyBucket resolve whereOn lrow bucket (i + 1)

    /// キーで引くマーク結合の本体。
    /// 一致は「同じキーで `whereOn` を通る行がある」こと、`NULL` は
    /// 「一致せず、キーが NULL の行が `whereOn` を通る」こと（左辺が NULL なら全行が対象）。
    let rec private markKeyedRows
        (leftKeys: int array)
        (table: HashTable)
        (nullRows: SqlValue array array)
        (allRows: SqlValue array array)
        (resolve: Prepared)
        (whereOn: Expr)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                let decided =
                    if OpsJoinShared.hasNullKey lrow leftKeys then
                        match markAnyRow resolve whereOn lrow allRows 0 with
                        | DbErr e -> Error e
                        | DbOk hit -> Ok(markValue false hit)
                    else
                        match OpsJoinShared.encodeNormalizedKey lrow leftKeys with
                        | Error e -> Error e
                        | Ok key ->
                            let matched =
                                match table.TryGetValue key with
                                | true, bucket -> markAnyBucket resolve whereOn lrow bucket 0
                                | _ -> DbOk false

                            match matched with
                            | DbErr e -> Error e
                            | DbOk true -> Ok(markValue true false)
                            | DbOk false ->
                                match markAnyRow resolve whereOn lrow nullRows 0 with
                                | DbErr e -> Error e
                                | DbOk hit -> Ok(markValue false hit)

                match decided with
                | Error e -> OpStep.OpError e
                | Ok marker ->
                    OpStep.OpRow(
                        Array.append lrow [| marker |],
                        markKeyedRows leftKeys table nullRows allRows resolve whereOn lnext
                    ))
            cur

    /// マーク結合（`IN` のキーでハッシュ。相関に等値キーが無いときの経路）。
    /// 左右のキー列の型が同じときだけ選ばれる（符号化の等値が SQL の等値と一致するため）。
    /// 右が作業メモリを超えたら、`markJoin` と同じブロック単位の入れ子ループへ落とす。
    let markJoinKeyed
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (right: Op)
        (rightKeys: int array)
        (whereOn: Expr)
        (keyOn: Expr)
        (nullKey: Expr)
        =
        match OpsJoinShared.checkExprs leftSchema rightSchema [ whereOn; keyOn; nullKey ] with
        | Error e -> err e
        | Ok() ->
            let joined = Schema.concat leftSchema rightSchema

            Spill.spool budget right
            >>= function
                | Spill.RowSpool.Memory rightRows ->
                    OpsJoinSemi.semiHashBuild OpsJoinShared.encodeNormalizedKey rightRows rightKeys
                    |> Result.map (fun table ->
                        let nullRows =
                            rightRows |> Array.filter (fun rrow -> OpsJoinShared.hasNullKey rrow rightKeys)

                        let resolve = Eval.prepare joined [ whereOn ]
                        markKeyedRows leftKeys table nullRows rightRows resolve whereOn left)
                | spool ->
                    let whereResolve = Eval.prepare joined [ whereOn ]
                    let keyResolve = Eval.prepare joined [ keyOn ]
                    let nullResolve = Eval.prepare joined [ nullKey ]

                    ret (
                        markBlockLoad
                            budget
                            spool
                            whereResolve
                            whereOn
                            (Some keyResolve)
                            (Some keyOn)
                            (Some nullResolve)
                            (Some nullKey)
                            (ResizeArray<SqlValue array>())
                            left
                    )
