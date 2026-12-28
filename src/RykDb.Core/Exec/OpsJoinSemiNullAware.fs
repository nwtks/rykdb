// ===========================================================================
// OpsJoinSemiNullAware — NULL-aware NOT IN アンチ結合のハッシュ経路。
// 依存: DataType / Eval / EvalPrepare / Expr / JoinKeyCodec / Op / OpsJoinSemiTypes / Schema / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinSemiNullAware =
    /// NOT IN のNULL-awareアンチ結合でハッシュするキー評価器。
    type internal NullAwareAntiPlan =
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
    let tryNullAwarePlan (leftSchema: Schema) (rightSchema: Schema) (on: Expr) =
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
            ret (table, nullRows)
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

    /// NULL-awareアンチ結合の固定設定。
    type private SemiNullAwareConfig =
        {
            Context: SemiJoinContext
            Plan: NullAwareAntiPlan
            Resolve: Prepared
            Table: System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>
            NullRows: ResizeArray<Row>
            RightRows: Row array
        }

    /// NULL-awareアンチ結合の1ステップ（`Op.ofState` 用）。
    /// <remarks>
    /// 継続として自分自身を `Op.ofState` に渡すため `[<TailCall>]` は付けられない。
    /// 除外行の読み飛ばしは末尾再帰で行う。
    /// </remarks>
    let rec private semiNullAwareStep (configObj: obj) (curObj: obj) =
        let config = unbox<SemiNullAwareConfig> configObj
        let cur = unbox<Op> curObj

        match Op.next cur with
        | OpStep.OpError e -> OpStep.OpError e
        | OpStep.OpDone -> OpStep.OpDone
        | OpStep.OpRow(lrow, lnext) ->
            let matchedResult =
                match JoinKeyCodec.encodeExprKey config.Plan.LeftKeyPlan lrow with
                | Ok(Some key) ->
                    matchedCandidatesOf config.Resolve config.Plan.MatchPredicate lrow config.Table key config.NullRows
                | Ok None -> anyMatchArray config.Resolve config.Plan.MatchPredicate lrow config.RightRows 0
                | Error e -> DbErr e

            match matchedResult with
            | DbOk matched ->
                if OpsJoinSemiTypes.keepOf config.Context.IsAnti matched then
                    OpStep.OpRow(lrow, Op.ofState configObj (box lnext) semiNullAwareStep)
                else
                    semiNullAwareStep configObj (box lnext)
            | DbErr e -> OpStep.OpError e

    /// NULL-awareアンチ結合の本体（右はメモリ上の配列）。
    let private semiNullAwareRows
        (ctx: SemiJoinContext)
        (plan: NullAwareAntiPlan)
        (resolve: Prepared)
        (table: System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>)
        (nullRows: ResizeArray<Row>)
        (rightRows: Row array)
        (cur: Op)
        =
        let config =
            {
                Context = ctx
                Plan = plan
                Resolve = resolve
                Table = table
                NullRows = nullRows
                RightRows = rightRows
            }

        Op.ofState (box config) (box cur) semiNullAwareStep

    /// メモリ上の右でNULL-awareアンチ結合を行う。
    let semiNullAwareMemoryOf (ctx: SemiJoinContext) (plan: NullAwareAntiPlan) (rightRows: Row array) =
        nullAwareBuild plan rightRows
        >>= fun (table, nullRows) ->
            let resolve =
                EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (Option.toList plan.MatchPredicate)

            ret (semiNullAwareRows ctx plan resolve table nullRows rightRows ctx.Left)
