// ===========================================================================
// OpsJoinSemiAnti — セミ / アンチ結合（EXISTS / NOT EXISTSのdecorrelation）。
// 依存: Eval / EvalPrepare / JoinKeyCodec / Op / Schema / SpillSpool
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

    /// 退避spoolを作業スコープで開き直す。
    let private semiReopenRowsOf (ctx: SemiJoinContext) (spool: RowSpool) =
        SpillSpool.reopenKeep ctx.Budget.Scope spool

    /// 退避spoolを忘れて削除する。
    let private semiForgetSpoolOf (ctx: SemiJoinContext) (spool: RowSpool) =
        SpillSpool.forgetSpool ctx.Budget.Scope spool
        SpillSpool.deleteSpool spool

    /// 左ブロックを溜める（64行ごとに右を流す）。
    let rec private semiBlockLoad
        (ctx: SemiJoinContext)
        (spool: RowSpool)
        (resolve: Prepared)
        (acc: Row list)
        (cur: Op)
        =
        if acc.Length >= JoinKeyCodec.SpilledBlockRows then
            semiBlockStart ctx spool resolve (List.rev acc |> List.toArray) cur
        else
            Op.compute (fun () ->
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone ->
                    if acc.Length = 0 then
                        semiForgetSpoolOf ctx spool
                        OpStep.OpDone
                    else
                        Op.next (semiBlockStart ctx spool resolve (List.rev acc |> List.toArray) cur)
                | OpStep.OpRow(lrow, nxt) -> Op.next (semiBlockLoad ctx spool resolve (lrow :: acc) nxt))

    /// 左ブロックを1つ取り、右を先頭から1回だけ流す。
    and private semiBlockStart
        (ctx: SemiJoinContext)
        (spool: RowSpool)
        (resolve: Prepared)
        (leftRows: Row array)
        (lnext: Op)
        =
        match semiReopenRowsOf ctx spool with
        | Ok rows ->
            let matched = Array.create leftRows.Length false
            Op.compute (fun () -> Op.next (semiBlockScan ctx spool resolve leftRows lnext matched rows))
        | Error e -> Op.compute (fun () -> OpStep.OpError e)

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
                | DbOk() -> Op.next (semiBlockScan ctx spool resolve leftRows lnext matched rest)
                | DbErr e -> OpStep.OpError e)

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

    /// 退避した右の走査が終わったときの出力（左ブロックの順に出す）。
    /// ブロック内の行数（64）だけ `Op.emit` を重ねるので、再帰の深さはブロック行数で頭打ちになる。
    and private semiBlockEmit
        (ctx: SemiJoinContext)
        (spool: RowSpool)
        (resolve: Prepared)
        (leftRows: Row array)
        (lnext: Op)
        (matched: bool array)
        (i: int)
        =
        if i >= leftRows.Length then
            semiBlockLoad ctx spool resolve [] lnext
        else if keepOf ctx.IsAnti matched.[i] then
            Op.emit leftRows.[i] (semiBlockEmit ctx spool resolve leftRows lnext matched (i + 1))
        else
            semiBlockEmit ctx spool resolve leftRows lnext matched (i + 1)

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
            match encode rrow rightKeys with
            | Ok key ->
                match table.TryGetValue key with
                | true, bucket -> bucket.Add rrow
                | _ ->
                    let bucket = ResizeArray<Row>()
                    bucket.Add rrow
                    table.[key] <- bucket

                OkUnit
            | Error e -> err e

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

    /// セミ/アンチ結合の本体（右はメモリ上の配列）。
    /// 自己再帰は `OpStep.OpRow` の構築引数なので末尾ではない（1行ずつ遅延される）。
    let rec private semiJoinRows (ctx: SemiJoinContext) (resolve: Prepared) (rightRows: Row array) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                match anyMatchGo resolve ctx.On lrow rightRows 0 with
                | DbOk matched ->
                    if keepOf ctx.IsAnti matched then
                        OpStep.OpRow(lrow, semiJoinRows ctx resolve rightRows lnext)
                    else
                        Op.next (semiJoinRows ctx resolve rightRows lnext)
                | DbErr e -> OpStep.OpError e)
            cur

    /// セミ/アンチ結合（右をメモリ上の配列として持つ）。
    let private semiJoinArrays (ctx: SemiJoinContext) (rightRows: Row array) =
        semiJoinRows ctx (semiResolveOf ctx) rightRows ctx.Left

    /// メモリ上の右で入れ子ループを回す。
    let private semiJoinMemoryOf (ctx: SemiJoinContext) (rightRows: Row array) = ret (semiJoinArrays ctx rightRows)

    /// 退避した右をブロック単位で流す。
    let private semiJoinSpilledOf (ctx: SemiJoinContext) (spool: RowSpool) =
        ret (semiBlockLoad ctx spool (semiResolveOf ctx) [] ctx.Left)

    /// NOT IN のNULL-awareアンチ結合でハッシュするキー評価器。
    type private NullAwareAntiPlan =
        {
            LeftKeyPlan: JoinKeyPlan
            RightKeyPlan: JoinKeyPlan
            /// 候補行に評価する述語（Noneなら相関なしで常に真）。
            /// 数値正規化が粗いfloatキーでは元のON全体、それ以外は相関だけ。
            MatchPredicate: Expr option
        }

    /// 連言へ分解する作業リストを回す。
    [<TailCall>]
    let rec private splitConjunctsLoop (acc: Expr list) =
        function
        | [] -> List.rev acc
        | Expr.Binary(BinaryOp.And, a, b) :: rest -> splitConjunctsLoop acc (a :: b :: rest)
        | x :: rest -> splitConjunctsLoop (x :: acc) rest

    /// 連言へ分解する（`Predicate.splitConjuncts` のExec版）。
    let private splitConjuncts (on: Expr) = splitConjunctsLoop [] [ on ]

    /// NULL-aware述語 `(a IS NULL OR b IS NULL OR a = b)` を取り出す。
    let private nullAwareConjunctOf =
        function
        | Expr.Binary(BinaryOp.Or,
                      Expr.Binary(BinaryOp.Or, Expr.IsNull(a, false), Expr.IsNull(b, false)),
                      Expr.Binary(BinaryOp.Eq, c, d)) when
            Expr.toDisplayString a = Expr.toDisplayString c
            && Expr.toDisplayString b = Expr.toDisplayString d
            ->
            Some(a, b)
        | _ -> None

    /// 連言リストを1つの式へ戻す（空ならNone）。
    let private conjunctionOf =
        function
        | [] -> None
        | x :: rest -> rest |> List.fold (fun acc e -> Expr.Binary(BinaryOp.And, acc, e)) x |> Some

    /// 比較可能な型の左右式からNULL-awareアンチ結合のキー評価器を作る。
    let private nullAwarePlanOf
        (leftSchema: Schema)
        (rightSchema: Schema)
        (leftExpr: Expr)
        (rightExpr: Expr)
        (ta: DataType)
        (tb: DataType)
        (on: Expr)
        (others: Expr list)
        =
        if ta = tb || JoinKeyCodec.hashComparableTypes ta tb then
            let floatKey = JoinKeyCodec.hashFloatKey ta tb

            let leftPlan =
                JoinKeyCodec.keyPlanOf leftSchema [| -1 |] [| Some leftExpr |] [| floatKey |]

            let rightPlan =
                JoinKeyCodec.keyPlanOf rightSchema [| -1 |] [| Some rightExpr |] [| floatKey |]

            let matchPredicate = if floatKey then Some on else conjunctionOf others

            Some
                {
                    LeftKeyPlan = leftPlan
                    RightKeyPlan = rightPlan
                    MatchPredicate = matchPredicate
                }
        else
            None

    /// 連言を先頭から調べ、NULL-awareキー対を作る。
    /// `othersRev` はNULL-aware以外の先行連言（逆順）。
    [<TailCall>]
    let rec private nullAwarePlanLoop (leftSchema: Schema) (rightSchema: Schema) (on: Expr) (othersRev: Expr list) =
        function
        | [] -> None
        | conjunct :: rest ->
            match nullAwareConjunctOf conjunct with
            | Some(a, b) ->
                let others = List.rev othersRev @ rest

                match
                    JoinKeyCodec.exprSideTypeOf leftSchema rightSchema a,
                    JoinKeyCodec.exprSideTypeOf leftSchema rightSchema b
                with
                | Some(true, ta), Some(false, tb) -> nullAwarePlanOf leftSchema rightSchema a b ta tb on others
                | Some(false, ta), Some(true, tb) -> nullAwarePlanOf leftSchema rightSchema b a tb ta on others
                | _ -> None
            | None -> nullAwarePlanLoop leftSchema rightSchema on (conjunct :: othersRev) rest

    /// ONからNULL-awareアンチ結合のハッシュキー対を取り出す。
    /// 型が静的に分かって比較可能な式だけをキーにし、意味は元のONの評価で保証する。
    let private tryNullAwarePlan (leftSchema: Schema) (rightSchema: Schema) (on: Expr) =
        nullAwarePlanLoop leftSchema rightSchema on [] (splitConjuncts on)

    /// 右行をキーごとのバケットとNULL行へ振り分ける本体。
    [<TailCall>]
    let rec private nullAwareBuildLoop
        (plan: NullAwareAntiPlan)
        (rightRows: Row array)
        (table: System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>)
        (nullRows: ResizeArray<Row>)
        (i: int)
        =
        if i >= rightRows.Length then
            Ok(table, nullRows)
        else
            let rrow = rightRows.[i]

            match JoinKeyCodec.encodeExprKey plan.RightKeyPlan rrow with
            | Ok(Some key) ->
                match table.TryGetValue key with
                | true, bucket -> bucket.Add rrow
                | _ ->
                    let bucket = ResizeArray<Row>()
                    bucket.Add rrow
                    table.[key] <- bucket

                nullAwareBuildLoop plan rightRows table nullRows (i + 1)
            | Ok None ->
                nullRows.Add rrow
                nullAwareBuildLoop plan rightRows table nullRows (i + 1)
            | Error e -> err e

    /// NULL-awareアンチ結合の右をキーごとのバケットとNULL行へ分ける。
    let private nullAwareBuild (plan: NullAwareAntiPlan) (rightRows: Row array) =
        let table =
            System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>> HashIdentity.Structural

        let nullRows = ResizeArray<Row>()
        nullAwareBuildLoop plan rightRows table nullRows 0

    /// 候補行1つを述語で照合する（述語なしは常に一致）。
    let private matchCandidate (resolve: Prepared) (predicate: Expr option) (lrow: Row) (rrow: Row) =
        match predicate with
        | Some on -> Eval.matchesJoinedV resolve lrow rrow on
        | None -> DbOk true

    /// 配列の右行を順に述語で照合する（左キーがNULLのとき全行が候補）。
    [<TailCall>]
    let rec private anyMatchArray (resolve: Prepared) (predicate: Expr option) (lrow: Row) (rows: Row array) (i: int) =
        if i >= rows.Length then
            DbOk false
        else
            match matchCandidate resolve predicate lrow rows.[i] with
            | DbOk true -> DbOk true
            | DbOk false -> anyMatchArray resolve predicate lrow rows (i + 1)
            | DbErr e -> DbErr e

    /// バケットの右行を順に述語で照合する。
    [<TailCall>]
    let rec private anyMatchBucket
        (resolve: Prepared)
        (predicate: Expr option)
        (lrow: Row)
        (rows: ResizeArray<Row>)
        (i: int)
        =
        if i >= rows.Count then
            DbOk false
        else
            match matchCandidate resolve predicate lrow rows.[i] with
            | DbOk true -> DbOk true
            | DbOk false -> anyMatchBucket resolve predicate lrow rows (i + 1)
            | DbErr e -> DbErr e

    /// 一致するバケットとNULL行を照合する（左キーが非NULLのとき）。
    let private matchedCandidatesOf
        (resolve: Prepared)
        (predicate: Expr option)
        (lrow: Row)
        (table: System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>)
        (key: byte array)
        (nullRows: ResizeArray<Row>)
        =
        let bucketResult =
            match table.TryGetValue key with
            | true, bucket -> anyMatchBucket resolve predicate lrow bucket 0
            | _ -> DbOk false

        match bucketResult with
        | DbOk true -> DbOk true
        | DbOk false -> anyMatchBucket resolve predicate lrow nullRows 0
        | DbErr e -> DbErr e

    /// NULL-awareアンチ結合の本体（右はメモリ上の配列）。
    let rec private semiNullAwareRows
        (ctx: SemiJoinContext)
        (plan: NullAwareAntiPlan)
        (resolve: Prepared)
        (table: System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>)
        (nullRows: ResizeArray<Row>)
        (rightRows: Row array)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                match JoinKeyCodec.encodeExprKey plan.LeftKeyPlan lrow with
                | Ok None ->
                    match anyMatchArray resolve plan.MatchPredicate lrow rightRows 0 with
                    | DbOk matched ->
                        if keepOf ctx.IsAnti matched then
                            OpStep.OpRow(lrow, semiNullAwareRows ctx plan resolve table nullRows rightRows lnext)
                        else
                            Op.next (semiNullAwareRows ctx plan resolve table nullRows rightRows lnext)
                    | DbErr e -> OpStep.OpError e
                | Ok(Some key) ->
                    match matchedCandidatesOf resolve plan.MatchPredicate lrow table key nullRows with
                    | DbOk matched ->
                        if keepOf ctx.IsAnti matched then
                            OpStep.OpRow(lrow, semiNullAwareRows ctx plan resolve table nullRows rightRows lnext)
                        else
                            Op.next (semiNullAwareRows ctx plan resolve table nullRows rightRows lnext)
                    | DbErr e -> OpStep.OpError e
                | Error e -> OpStep.OpError e)
            cur

    /// メモリ上の右でNULL-awareアンチ結合を行う。
    let private semiNullAwareMemoryOf (ctx: SemiJoinContext) (plan: NullAwareAntiPlan) (rightRows: Row array) =
        match nullAwareBuild plan rightRows with
        | Ok(table, nullRows) ->
            let resolve =
                EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (Option.toList plan.MatchPredicate)

            ret (semiNullAwareRows ctx plan resolve table nullRows rightRows ctx.Left)
        | Error e -> err e

    /// セミ/アンチ結合（入れ子ループ）。
    /// NULL-aware NOT INのアンチ結合は等値キーでハッシュ化する。
    /// 右は先頭から引き直す。メモリに載らない右はブロック単位で流す。
    let semiJoin (ctx: SemiJoinContext) =
        match JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema [ ctx.On ] with
        | Ok() ->
            let nullAwarePlan =
                if ctx.IsAnti then
                    tryNullAwarePlan ctx.LeftSchema ctx.RightSchema ctx.On
                else
                    None

            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows ->
                    match nullAwarePlan with
                    | Some plan -> semiNullAwareMemoryOf ctx plan rightRows
                    | None -> semiJoinMemoryOf ctx rightRows
                | spool -> semiJoinSpilledOf ctx spool
        | Error e -> err e

    /// ハッシュ候補の残差を評価する。
    let private semiHashMatchOf (ctx: SemiHashContext) (resolve: Prepared) (lrow: Row) (rrow: Row) =
        JoinKeyCodec.residualMatches resolve lrow rrow ctx.Residual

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
                | DbOk true -> semiHashResult ctx table resolve true lrow lnext
                | DbOk false -> Op.next (semiHashProbe ctx table resolve lrow lnext bucket (i + 1))
                | DbErr e -> OpStep.OpError e)

    /// 一致の有無から左行を残すかを決める。
    and private semiHashResult
        (ctx: SemiHashContext)
        (table: HashTable)
        (resolve: Prepared)
        (matched: bool)
        (lrow: Row)
        (lnext: Op)
        =
        if keepOf ctx.IsAnti matched then
            OpStep.OpRow(lrow, semiHashRows ctx table resolve lnext)
        else
            Op.next (semiHashRows ctx table resolve lnext)

    /// セミ/アンチ結合のハッシュprobe（左行を1つずつ進める）。
    and private semiHashRows (ctx: SemiHashContext) (table: HashTable) (resolve: Prepared) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                if JoinKeyCodec.hasNullKey lrow ctx.LeftKeys then
                    semiHashResult ctx table resolve false lrow lnext
                else
                    match JoinKeyCodec.encodeNormalizedKey lrow ctx.LeftKeys with
                    | Ok key ->
                        match table.TryGetValue key with
                        | true, bucket -> Op.next (semiHashProbe ctx table resolve lrow lnext bucket 0)
                        | _ -> semiHashResult ctx table resolve false lrow lnext
                    | Error e -> OpStep.OpError e)
            cur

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
        ret (semiBlockLoad nested spool (semiResolveOf nested) [] nested.Left)

    /// セミ/アンチ結合（ハッシュ結合。右をbuildする）。
    /// 右が退避した場合はハッシュ表を作れないので、ブロック単位の入れ子ループへ落とす。
    let semiJoinHash (ctx: SemiHashContext) =
        match JoinKeyCodec.checkExprs ctx.LeftSchema ctx.RightSchema (JoinKeyCodec.residualExprs ctx.Residual) with
        | Ok() ->
            SpillSpool.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> semiHashMemoryOf ctx rightRows
                | spool -> semiHashSpilledOf ctx spool
        | Error e -> err e

    /// 一致が見つかった時点で打ち切るIndex Nested Loopのセミ/アンチ結合。
    let rec private semiIndexedProbe (ctx: SemiIndexedContext) (resolve: Prepared) (lrow: Row) (lnext: Op) (rows: Op) =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> semiIndexedResult ctx resolve false lrow lnext
            | OpStep.OpRow(rrow, rest) ->
                match JoinKeyCodec.residualMatches resolve lrow rrow ctx.Residual with
                | DbOk true -> semiIndexedResult ctx resolve true lrow lnext
                | DbOk false -> Op.next (semiIndexedProbe ctx resolve lrow lnext rest)
                | DbErr e -> OpStep.OpError e)

    /// 一致の有無から左行を残すかを決める。
    and private semiIndexedResult
        (ctx: SemiIndexedContext)
        (resolve: Prepared)
        (matched: bool)
        (lrow: Row)
        (lnext: Op)
        =
        if keepOf ctx.IsAnti matched then
            OpStep.OpRow(lrow, semiIndexedLoop ctx resolve lnext)
        else
            Op.next (semiIndexedLoop ctx resolve lnext)

    /// 左行を1つずつ進める。
    and private semiIndexedLoop (ctx: SemiIndexedContext) (resolve: Prepared) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                if JoinKeyCodec.hasNullKey lrow ctx.LeftKeys then
                    semiIndexedResult ctx resolve false lrow lnext
                else
                    match ctx.LookupRows(JoinKeyCodec.keyOf lrow ctx.LeftKeys) with
                    | Ok rows -> Op.next (semiIndexedProbe ctx resolve lrow lnext rows)
                    | Error e -> OpStep.OpError e)
            cur

    /// 索引版の残差評価器を準備する。
    let private semiIndexedResolveOf (ctx: SemiIndexedContext) =
        EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (JoinKeyCodec.residualExprs ctx.Residual)

    /// セミ/アンチ結合（インデックス入れ子ループ）。
    /// 右は索引 / 主キーで引き、一致が1行見つかった時点で残りを読まない。
    let semiJoinIndexed (ctx: SemiIndexedContext) =
        match JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual with
        | Ok() -> ret (semiIndexedLoop ctx (semiIndexedResolveOf ctx) ctx.Left)
        | Error e -> err e
