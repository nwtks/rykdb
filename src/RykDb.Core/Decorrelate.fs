// ===========================================================================
// Decorrelate — 相関サブクエリのセミ/アンチ・マーク結合への書き換え。
// ===========================================================================

namespace RykDb.Core

/// 相関サブクエリの種類（後段の decorrelation 用）。
[<RequireQualifiedAccess>]
type internal CorrelatedKind =
    | Scalar
    | Exists
    | InSubquery of bool

/// 計画時の相関サブクエリのメタデータ。
/// `CorrelatedSubquery.Id` から `ExecContext.CorrelatedPlans` 経由で引く。
type internal CorrelatedPlanInfo =
    {
        Statement: SelectStatement
        Plan: PlannedQuery
        Kind: CorrelatedKind
        /// `IN` の左辺（`Kind = InSubquery` のときだけ `Some`）。
        /// 相関 IN は左辺の式をメタデータへ移す（`CorrelatedSubquery` は左辺を持たない）。
        Left: Expr option
        /// 外側参照のスコープ位置（0 = 直近の外側）。
        OuterRefs: int list
        /// 1始まりの依存深さ。
        Depths: int list
    }

/// 論理木の後段 decorrelation パス。
/// `Filter` の述語に現れる相関 `EXISTS` / `NOT EXISTS` を
/// セミ結合 / アンチ結合（右は派生テーブル）へ置き換える。

module internal Decorrelate =
    /// 式の列参照がスキーマで解決できるか。
    let private exprResolvable (schema: Schema) (e: Expr) =
        Expr.fold
            (fun ok x ->
                ok
                && match x with
                   | Expr.Column c -> Schema.resolve c schema |> Result.isOk
                   | Expr.Name n -> Schema.resolve { Qualifier = None; Name = n } schema |> Result.isOk
                   | _ -> true)
            true
            e

    [<TailCall>]
    let rec private treeResolvableLoop schema =
        function
        | [] -> true
        | (Logical.SetOp _ | Logical.Derived _) :: _ -> false
        | t :: rest ->
            let exprs, kids =
                match t with
                | Logical.Filter(e, c) -> [ e ], [ c ]
                | Logical.Project(items, c) -> items |> List.map _.Expression, [ c ]
                | Logical.Join(_, _, on, l, r) -> [ on ], [ l; r ]
                | Logical.SemiJoin(on, l, r)
                | Logical.AntiJoin(on, l, r) -> [ on ], [ l; r ]
                | Logical.MarkJoin(_, whereOn, keyOn, nullKey, l, r) ->
                    whereOn :: (Option.toList keyOn @ Option.toList nullKey), [ l; r ]
                | Logical.Aggregate(g, aggs, c) -> g @ (aggs |> List.map (fun (_, _, _, e) -> e)), [ c ]
                | Logical.Having(h, aggs, g, c) -> h :: ((aggs |> List.map (fun (_, _, _, e) -> e)) @ g), [ c ]
                | Logical.Sort(keys, c) -> keys |> List.map _.Expression, [ c ]
                | Logical.Distinct c
                | Logical.Limit(_, _, c) -> [], [ c ]
                | Logical.Scan _
                | Logical.Values _
                | Logical.Derived _
                | Logical.SetOp _ -> [], []

            let ok =
                exprs
                |> List.forall (fun e -> not (Expr.hasAnySubquery e) && exprResolvable schema e)

            if ok then
                treeResolvableLoop schema (kids @ rest)
            else
                false

    /// 木の各式がスキーマで解決できるか（サブクエリを含む式は置換対象外）。
    /// 内側の木に外側参照が残っている（または入れ子の相関がある）なら置き換えない。
    let private treeResolvable (schema: Schema) (tree: Logical) = treeResolvableLoop schema [ tree ]

    /// 集約サブクエリの木から `Project` / `Sort` / `Distinct` を剥がして集約ノードを取り出す。
    /// 集約の (GROUP BY, 集約呼び出し) と、集約へ入る木を返す。
    [<TailCall>]
    let rec private peelToAggregate =
        function
        | Logical.Project(_, c)
        | Logical.Sort(_, c)
        | Logical.Distinct c -> peelToAggregate c
        | Logical.Aggregate(groupBy, aggs, child) -> Some(groupBy, aggs, child)
        | _ -> None

    /// 内側の木から `Project` / `Sort` / `Distinct` を剥がし、
    /// 先頭の `Filter`（無ければ `None`）と残りの木、剥がした式を返す。
    [<TailCall>]
    let rec private peelNode (wrappers: Expr list) =
        function
        | Logical.Project(items, c) -> peelNode ((items |> List.map _.Expression) @ wrappers) c
        | Logical.Sort(keys, c) -> peelNode ((keys |> List.map _.Expression) @ wrappers) c
        | Logical.Distinct c -> peelNode wrappers c
        | Logical.Filter(pred, child) -> Some(Some pred, child, wrappers)
        | tree -> Some(None, tree, wrappers)

    /// 相関サブクエリの右側（内側の計画）を子ノードから組み立てる。
    let private derivedRightOf (plan: PlannedQuery) (child: Logical) (childSchema: Schema) =
        { plan with
            Tree = child
            Output = childSchema
            Header = childSchema
        }

    /// 論理木の出力スキーマを求める。
    let private outputOfTree (ctx: ExecContext) (inSchema: Schema) (tree: Logical) =
        OptimizerShared.outputOf ctx inSchema tree

    /// プランから `Project` / `Sort` / `Distinct` を剥がし、子とその出力スキーマを返す。
    let private peeledPlanOf (plan: PlannedQuery) =
        match peelNode [] plan.Tree with
        | Some(whereOpt, child, wrappers) -> Some(whereOpt, child, wrappers, outputOfTree plan.Context plan.Input child)
        | None -> None

    /// 式の列参照のスコープ（decorrelation 用）。
    type private ExprSide =
        | ExprInner
        | ExprOuter

    /// 式が内側だけ / 外側だけを参照するかを判定する。
    /// 定数式は内側（内側の Filter に残してよい）。サブクエリを含む式と混在する式は対象外。
    let private sideOf (inner: Schema) (outer: Schema) (e: Expr) =
        if Expr.hasAnySubquery e then
            None
        else
            let refs =
                Expr.fold
                    (fun acc x ->
                        match x with
                        | Expr.Column c -> c :: acc
                        | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                        | _ -> acc)
                    []
                    e

            let innerHit (r: ColumnRef) = Schema.resolve r inner |> Result.isOk

            let outerHit (r: ColumnRef) =
                not (innerHit r) && Schema.resolve r outer |> Result.isOk

            match refs with
            | [] -> Some ExprInner
            | _ when refs |> List.forall innerHit -> Some ExprInner
            | _ when refs |> List.forall outerHit -> Some ExprOuter
            | _ -> None

    /// 相関 EXISTS のメタデータから、セミ/アンチ結合の (述語, 右の計画) を作る。
    /// 内側の木から最上位の Filter を剥がし、その述語を結合述語にする。
    let private semiExistsSourceOf (ctx: ExecContext) (leftSchema: Schema) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths with
            | CorrelatedKind.Exists, [ 1 ] ->
                let plan = info.Plan

                match peeledPlanOf plan with
                | Some(Some on, child, wrappers, childSchema) ->
                    if Expr.hasAnySubquery on then
                        None
                    elif not (treeResolvable childSchema child) then
                        None
                    elif not (wrappers |> List.forall (exprResolvable childSchema)) then
                        None
                    elif not (exprResolvable (Schema.concat leftSchema childSchema) on) then
                        None
                    else
                        Some(on, derivedRightOf plan child childSchema)
                | _ -> None
            | _ -> None
        | _ -> None

    /// 相関 IN の結合述語が安全か（サブクエリ残り・木・列解決）。
    let private inCorrelationValid
        (childSchema: Schema)
        (leftSchema: Schema)
        (child: Logical)
        (innerKey: Expr)
        (leftExpr: Expr)
        (whereConjuncts: Expr list)
        (on: Expr option)
        =
        not (Expr.hasAnySubquery innerKey)
        && not (whereConjuncts |> List.exists Expr.hasAnySubquery)
        && treeResolvable childSchema child
        && exprResolvable childSchema innerKey
        && exprResolvable leftSchema leftExpr
        && (match on with
            | Some on -> exprResolvable (Schema.concat leftSchema childSchema) on
            | None -> false)

    /// 正の相関 IN のメタデータから、セミ結合の (述語, 右の計画) を作る。
    /// 内側の投影 1 列と左辺の等値、内側の WHERE を結合述語にする。
    /// `NOT IN` は NULL の三値論理が変わるので対象外（Apply に残す）。
    let private semiInSourceOf (ctx: ExecContext) (leftSchema: Schema) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths, info.Left with
            | CorrelatedKind.InSubquery false, [ 1 ], Some leftExpr ->
                let plan = info.Plan

                match peeledPlanOf plan with
                | Some(whereOpt, child, [ innerKey ], childSchema) ->
                    let whereConjuncts =
                        match whereOpt with
                        | None -> []
                        | Some w -> Predicate.splitConjuncts w

                    let on =
                        Predicate.joinConjuncts (whereConjuncts @ [ Expr.Binary(BinaryOp.Eq, leftExpr, innerKey) ])

                    if inCorrelationValid childSchema leftSchema child innerKey leftExpr whereConjuncts on then
                        on |> Option.map (fun on -> on, derivedRightOf plan child childSchema)
                    else
                        None
                | _ -> None
            | _ -> None
        | _ -> None

    /// 相関 NOT IN のメタデータから、NULL-aware アンチ結合の (述語, 右の計画) を作る。
    /// <remarks>
    /// 外側行 t・左辺 v・内側の集合 S = { u.x : 内側 WHERE(t) } に対して、
    /// `v NOT IN S` が TRUE（行を残す）になるのは
    /// 「t は NULL ではなく、S が空」または「t は NULL ではなく、S に NULL が無く、v が S に無い」とき。
    /// アンチ結合は「ON が TRUE になる内側行が 1 つも無い」ときに行を残すので、
    /// ON を `内側 WHERE AND (v IS NULL OR u.x IS NULL OR v = u.x)` にすると意味が一致する。
    ///   * v が NULL で S が空でない → 先頭の内側行で ON が TRUE になり落ちる（UNKNOWN）。
    ///   * S に NULL がある → その行で ON が TRUE になり落ちる（UNKNOWN または FALSE）。
    ///   * v が S にある → 一致で落ちる（FALSE）。
    /// 内側の相関が NULL のときは内側 WHERE が UNKNOWN になり S が空になるので、
    /// ハッシュ結合が NULL キーを一致させない性質とそのまま揃う。
    /// </remarks>
    let private antiInSourceOf (ctx: ExecContext) (leftSchema: Schema) (negated: bool) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths, info.Left with
            | CorrelatedKind.InSubquery n, [ 1 ], Some leftExpr when n = negated ->
                let plan = info.Plan

                match peeledPlanOf plan with
                | Some(whereOpt, child, [ innerExpr ], childSchema) ->
                    let whereConjuncts =
                        match whereOpt with
                        | None -> []
                        | Some w -> Predicate.splitConjuncts w

                    let nullAware =
                        Expr.Binary(
                            BinaryOp.Or,
                            Expr.Binary(BinaryOp.Or, Expr.IsNull(leftExpr, false), Expr.IsNull(innerExpr, false)),
                            Expr.Binary(BinaryOp.Eq, leftExpr, innerExpr)
                        )

                    let on = Predicate.joinConjuncts (whereConjuncts @ [ nullAware ])

                    if inCorrelationValid childSchema leftSchema child innerExpr leftExpr whereConjuncts on then
                        on |> Option.map (fun on -> on, derivedRightOf plan child childSchema)
                    else
                        None
                | _ -> None
            | _ -> None
        | _ -> None

    /// 集約結果の型（分かる範囲で）。結合キーの型判定に使う。
    let private aggregateResultType (argType: DataType option) =
        function
        | AggFunc.Count -> Some DataType.Integer
        | AggFunc.Avg -> Some DataType.Real
        | AggFunc.Sum ->
            match argType with
            | Some DataType.Real -> Some DataType.Real
            | Some DataType.Integer
            | Some DataType.Decimal -> Some DataType.Decimal
            | _ -> None
        | AggFunc.Min
        | AggFunc.Max -> argType

    /// 式が単一の列参照なら、スキーマでの型を返す。
    let private columnTypeOf (schema: Schema) =
        function
        | Expr.Column c ->
            match Schema.resolve c schema with
            | Ok i -> schema.Columns.[i].DataType
            | Error _ -> None
        | _ -> None

    /// スカラー相関集約として扱える文か（GROUP BY / HAVING / LIMIT / OFFSET / 集合演算 / DISTINCT を持たない）。
    let private isPlainScalarAggregate (stmt: SelectStatement) =
        stmt.GroupBy.IsEmpty
        && stmt.Having.IsNone
        && stmt.Limit.IsNone
        && stmt.Offset.IsNone
        && stmt.SetOperations.IsEmpty
        && not stmt.Distinct

    /// 連言から「内側キー = 外側式」の等値 1 つと、残りの連言を取り出す。
    let private scalarCorrelationOf (childSchema: Schema) (leftSchema: Schema) (conjuncts: Expr list) =
        let correlations =
            conjuncts
            |> List.indexed
            |> List.choose (fun (i, c) ->
                match c with
                | Expr.Binary(BinaryOp.Eq, a, b) ->
                    match sideOf childSchema leftSchema a, sideOf childSchema leftSchema b with
                    | Some ExprInner, Some ExprOuter -> Some(i, a, b)
                    | Some ExprOuter, Some ExprInner -> Some(i, b, a)
                    | _ -> None
                | _ -> None)

        match correlations with
        | [ i, innerKey, outerKey ] ->
            let others =
                conjuncts
                |> List.indexed
                |> List.choose (fun (j, c) -> if j = i then None else Some c)

            Some(innerKey, outerKey, others)
        | _ -> None

    /// スカラー相関集約の右側（相関キー列 + 集約値列）のスキーマ。
    let private scalarAggregateSchema (slot: int) (childSchema: Schema) (innerKey: Expr) (arg: Expr) (f: AggFunc) =
        { Schema.Empty with
            Columns =
                [|
                    {
                        Name = sprintf "__corr%d_key" slot
                        Qualifier = None
                        DataType = columnTypeOf childSchema innerKey
                    }
                    {
                        Name = sprintf "__corr%d_val" slot
                        Qualifier = None
                        DataType = aggregateResultType (columnTypeOf childSchema arg) f
                    }
                |]
        }

    /// スカラー相関集約の置換式。COUNT は一致する行が無いときに 0 へ揃える。
    let private scalarReplacement (f: AggFunc) (valueRef: Expr) =
        match f with
        | AggFunc.Count -> Expr.FuncCall("COALESCE", [ valueRef; Expr.Literal(Literal.Int 0L) ])
        | _ -> valueRef

    /// スカラー相関集約の右の計画（GROUP BY 相関キー + 集約値列）を作る。
    let private scalarAggregateRight
        (plan: PlannedQuery)
        (slot: int)
        (childSchema: Schema)
        (child: Logical)
        (innerKey: Expr)
        (others: Expr list)
        (aggSpec: AggFunc * bool * bool * Expr)
        =
        let f, _, _, arg = aggSpec
        let output = scalarAggregateSchema slot childSchema innerKey arg f

        let innerTree =
            match Predicate.joinConjuncts others with
            | None -> child
            | Some p -> Logical.Filter(p, child)

        let aggNode = Logical.Aggregate([ innerKey ], [ aggSpec ], innerTree)
        derivedRightOf plan aggNode output

    /// スカラー相関集約の置換が安全か（残り述語・集約引数・木・外側キーが解決できるか）。
    let private scalarCorrelationValid
        (childSchema: Schema)
        (leftSchema: Schema)
        (child: Logical)
        (arg: Expr)
        (outerKey: Expr)
        (others: Expr list)
        =
        let othersInner =
            others
            |> List.forall (fun c -> sideOf childSchema leftSchema c = Some ExprInner)

        let argSide =
            match arg with
            | Expr.Star -> Some ExprInner
            | _ -> sideOf childSchema leftSchema arg

        othersInner
        && argSide = Some ExprInner
        && treeResolvable childSchema child
        && exprResolvable leftSchema outerKey

    /// スカラー相関集約から、(結合述語, 右の計画, 集約値の置換式) を作る。
    /// 対象は `GROUP BY` / `HAVING` / `LIMIT` / `OFFSET` / 集合演算 / `DISTINCT` を持たず、
    /// 投影が単一の集約呼び出しで、相関が 1 つの等値だけの形。
    /// 集約の GROUP BY は相関キーなので、合致するグループは高々 1 つ
    /// （スカラーサブクエリの「2 行以上でエラー」は起こらない）。
    let private scalarSourceOf (ctx: ExecContext) (leftSchema: Schema) (id: string) (slot: int) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths with
            | CorrelatedKind.Scalar, [ 1 ] when isPlainScalarAggregate info.Statement ->
                let plan = info.Plan

                match peelToAggregate plan.Tree with
                | Some([], [ f, star, distinct, arg ], aggChild) ->
                    match peelNode [] aggChild with
                    | Some(whereOpt, child, wrappers) when wrappers.IsEmpty ->
                        let childSchema = outputOfTree plan.Context plan.Input child

                        let conjuncts =
                            match whereOpt with
                            | None -> []
                            | Some w -> Predicate.splitConjuncts w

                        match scalarCorrelationOf childSchema leftSchema conjuncts with
                        | None -> None
                        | Some(innerKey, outerKey, others) ->
                            if not (scalarCorrelationValid childSchema leftSchema child arg outerKey others) then
                                None
                            else
                                let right =
                                    scalarAggregateRight
                                        plan
                                        slot
                                        childSchema
                                        child
                                        innerKey
                                        others
                                        (f, star, distinct, arg)

                                let keyRef: Expr =
                                    Expr.Column
                                        {
                                            Qualifier = None
                                            Name = sprintf "__corr%d_key" slot
                                        }

                                let valueRef: Expr =
                                    Expr.Column
                                        {
                                            Qualifier = None
                                            Name = sprintf "__corr%d_val" slot
                                        }

                                let on = Expr.Binary(BinaryOp.Eq, outerKey, keyRef)

                                Some(on, right, scalarReplacement f valueRef)
                    | _ -> None
                | _ -> None
            | _ -> None
        | _ -> None

    /// 式の葉にある相関サブクエリの Id を出現順に集める（重複は除く）。
    let private correlatedLeafIds =
        List.collect (
            Expr.fold
                (fun acc x ->
                    match x with
                    | Expr.CorrelatedSubquery info -> info.Id :: acc
                    | _ -> acc)
                []
            >> List.rev
        )
        >> List.distinct

    /// 式の中の相関サブクエリ 1つを、木へ足すノードと置換式の組にする。
    type private SubquerySource =
        {
            /// 積み上げ中の木の上へノードを 1つ足す。
            Apply: Logical -> Logical
            /// サブクエリの式を置き換える式。
            Replacement: Expr
        }

    /// マーク結合の右側（内側の計画）を子ノードから組み立てる。
    let private markRightOf (info: CorrelatedPlanInfo) (child: Logical) (childSchema: Schema) =
        derivedRightOf info.Plan child childSchema

    /// `EXISTS` のマーク結合素材。キー等値と NULL 条件は持たない（2値）。
    let private markExistsSourceOf (leftSchema: Schema) (slot: int) (info: CorrelatedPlanInfo) =
        match peeledPlanOf info.Plan with
        | Some(whereOpt, child, wrappers, childSchema) ->
            let whereOn =
                match whereOpt with
                | None -> Expr.Literal(Literal.Bool true)
                | Some w -> w

            if Expr.hasAnySubquery whereOn then
                None
            elif not (treeResolvable childSchema child) then
                None
            elif not (wrappers |> List.forall (exprResolvable childSchema)) then
                None
            elif not (exprResolvable (Schema.concat leftSchema childSchema) whereOn) then
                None
            else
                Some(sprintf "__mark%d" slot, whereOn, None, None, markRightOf info child childSchema)
        | _ -> None

    /// `IN` のマーク結合素材。キー等値と NULL 条件を持つ（3値）。
    let private markInSourceOf (leftSchema: Schema) (slot: int) (info: CorrelatedPlanInfo) =
        match info.Left, peeledPlanOf info.Plan with
        | Some leftExpr, Some(whereOpt, child, [ innerKey ], childSchema) ->
            let whereOn =
                match whereOpt with
                | None -> Expr.Literal(Literal.Bool true)
                | Some w -> w

            let whereConjuncts =
                match whereOpt with
                | None -> []
                | Some w -> Predicate.splitConjuncts w

            let keyOn = Expr.Binary(BinaryOp.Eq, leftExpr, innerKey)

            let nullKey =
                Expr.Binary(BinaryOp.Or, Expr.IsNull(innerKey, false), Expr.IsNull(leftExpr, false))

            let ok =
                not (Expr.hasAnySubquery innerKey)
                && not (whereConjuncts |> List.exists Expr.hasAnySubquery)
                && treeResolvable childSchema child
                && exprResolvable childSchema innerKey
                && exprResolvable leftSchema leftExpr

            let joined = Schema.concat leftSchema childSchema

            if
                ok
                && exprResolvable joined whereOn
                && exprResolvable joined keyOn
                && exprResolvable joined nullKey
            then
                Some(
                    sprintf "__mark%d" slot,
                    whereOn,
                    keyOn |> Some,
                    nullKey |> Some,
                    markRightOf info child childSchema
                )
            else
                None
        | _ -> None

    /// マーク結合の素材 (マーカー名, WHERE, キー等値, NULL 条件, 右の計画)。
    /// `EXISTS` はキー等値と NULL 条件を持たない（2値）、`IN` は持つ（3値）。
    let private markSourceOf (ctx: ExecContext) (leftSchema: Schema) (slot: int) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths with
            | CorrelatedKind.Exists, [ 1 ] -> markExistsSourceOf leftSchema slot info
            | CorrelatedKind.InSubquery _, [ 1 ] -> markInSourceOf leftSchema slot info
            | _ -> None
        | _ -> None

    /// 相関サブクエリ 1つを、木へ足すノードと置換式の組にする。
    /// スカラー集約は LeftJoin + 値列、`EXISTS` / `IN` はマーク結合 + マーカー列。
    let private subquerySourceOf (ctx: ExecContext) (leftSchema: Schema) (slot: int) (id: string) =
        match scalarSourceOf ctx leftSchema id slot with
        | Some(on, right, value) ->
            Some
                {
                    Apply =
                        fun tree ->
                            let joined = Logical.Join(JoinKind.Left, "__corr", on, tree, Logical.Derived right)
                            ctx.Origins.[box joined] <- "SCALAR->LEFT"
                            joined
                    Replacement = value
                }
        | None ->
            match markSourceOf ctx leftSchema slot id with
            | None -> None
            | Some(markerName, whereOn, keyOn, nullKey, right) ->
                let markerColumn: Expr = Expr.Column { Qualifier = None; Name = markerName }

                let negated =
                    match ctx.CorrelatedPlans.TryGetValue id with
                    | true, (:? CorrelatedPlanInfo as info) ->
                        match info.Kind with
                        | CorrelatedKind.InSubquery n -> n
                        | _ -> false
                    | _ -> false

                let replacement =
                    if negated then
                        Expr.Unary(UnaryOp.Not, markerColumn)
                    else
                        markerColumn

                Some
                    {
                        Apply =
                            fun tree ->
                                let joined =
                                    Logical.MarkJoin(markerName, whereOn, keyOn, nullKey, tree, Logical.Derived right)

                                ctx.Origins.[box joined] <- "EXISTS/IN->MARK"
                                joined
                        Replacement = replacement
                    }

    /// 置換表（Id -> 置換式）。
    let private replaceSubqueryExprs (ids: string list) (replacements: Expr list) (e: Expr) =
        let rewritten =
            Expr.rewrite
                (fun x ->
                    match x with
                    | Expr.CorrelatedSubquery info ->
                        match ids |> List.tryFindIndex (fun rid -> rid = info.Id) with
                        | Some i -> replacements.[i]
                        | None -> x
                    | _ -> x)
                e

        match rewritten with
        | Ok e' -> e'
        | Error _ -> e

    /// 式に含まれる相関サブクエリ（スカラー集約・EXISTS・IN）を
    /// 結合（LeftJoin / MarkJoin）と列参照へ置き換える。
    /// 1つでも置き換えられないものがあれば全体を諦める（部分置換を避ける）。
    /// 戻り値は (ノードを積んだ木, 置換後の式)。
    let private rewriteSubqueryExprs (ctx: ExecContext) (leftSchema: Schema) (tree: Logical) (exprs: Expr list) =
        let ids = correlatedLeafIds exprs

        let sources =
            ids
            |> List.indexed
            |> List.map (fun (i, id) -> subquerySourceOf ctx leftSchema i id)

        if ids.IsEmpty then
            Some(tree, exprs)
        elif sources |> List.exists Option.isNone then
            None
        else
            let sources' = sources |> List.choose id
            let tree' = sources' |> List.fold (fun t s -> s.Apply t) tree
            let replacements = sources' |> List.map _.Replacement
            Some(tree', List.map (replaceSubqueryExprs ids replacements) exprs)

    /// 述語の conjunct 1つをセミ/アンチ結合へ置き換える候補に変換する。
    /// 相関サブクエリは種類をメタデータで見分ける（式の形だけでは区別できない）。
    let private conjunctJoin (ctx: ExecContext) (leftSchema: Schema) =
        function
        | Expr.CorrelatedSubquery info ->
            match semiExistsSourceOf ctx leftSchema info.Id with
            | Some(on, right) -> Some(false, on, right, "EXISTS->SEMI")
            | None ->
                match semiInSourceOf ctx leftSchema info.Id with
                | Some(on, right) -> Some(false, on, right, "IN->SEMI")
                | None ->
                    antiInSourceOf ctx leftSchema true info.Id
                    |> Option.map (fun (on, right) -> true, on, right, "NOT-IN->ANTI")
        | Expr.Unary(UnaryOp.Not, Expr.CorrelatedSubquery info) ->
            match semiExistsSourceOf ctx leftSchema info.Id with
            | Some(on, right) -> Some(true, on, right, "NOT-EXISTS->ANTI")
            | None ->
                antiInSourceOf ctx leftSchema false info.Id
                |> Option.map (fun (on, right) -> true, on, right, "NOT-IN->ANTI")
        | _ -> None

    [<TailCall>]
    let rec private buildConjuncts (ctx: ExecContext) (childSchema: Schema) (tree: Logical) (acc: Expr list) =
        function
        | [] -> tree, acc
        | c :: rest ->
            match conjunctJoin ctx childSchema c with
            | Some(isAnti, on, right, origin) ->
                let joined =
                    if isAnti then
                        Logical.AntiJoin(on, tree, Logical.Derived right)
                    else
                        Logical.SemiJoin(on, tree, Logical.Derived right)

                ctx.Origins.[box joined] <- origin
                buildConjuncts ctx childSchema joined acc rest
            | None -> buildConjuncts ctx childSchema tree (c :: acc) rest

    /// 式 1 つを子の出力スキーマで書き換える（対象が無ければ元の式のまま）。
    let private rewriteExprAt (ctx: ExecContext) (childSchema: Schema) (tree: Logical) (expr: Expr) =
        match rewriteSubqueryExprs ctx childSchema tree [ expr ] with
        | Some(tree', [ e' ]) -> tree', e'
        | _ -> tree, expr

    /// 式リストを書き換えてノードを組み直す（対象が無ければ `unchanged`）。
    let private rewriteExprsAt
        (ctx: ExecContext)
        (childSchema: Schema)
        (tree: Logical)
        (exprs: Expr list)
        (unchanged: unit -> Logical)
        (rebuild: Logical -> Expr list -> Logical)
        (k: Logical -> Result<'r, DbError>)
        =
        match rewriteSubqueryExprs ctx childSchema tree exprs with
        | Some(tree', exprs') -> k (rebuild tree' exprs')
        | None -> k (unchanged ())

    /// 木を辿り、`Filter` の述語から相関 EXISTS をセミ/アンチ結合へ置き換える（CPS）。
    [<TailCall>]
    let rec private rewriteNode (ctx: ExecContext) (input: Schema) (k: Logical -> Result<Logical, DbError>) =
        function
        | Logical.Filter(pred, child) ->
            rewriteNode
                ctx
                input
                (fun child' ->
                    let childSchema = outputOfTree ctx input child'

                    let tree', leftover =
                        buildConjuncts ctx childSchema child' [] (Predicate.splitConjuncts pred)

                    match Predicate.joinConjuncts (List.rev leftover) with
                    | None -> k tree'
                    | Some p ->
                        let tree'', p' = rewriteExprAt ctx childSchema tree' p
                        k (Logical.Filter(p', tree'')))
                child
        | Logical.Join(kind, name, on, left, right) ->
            rewriteNode
                ctx
                input
                (fun l -> rewriteNode ctx input (fun r -> k (Logical.Join(kind, name, on, l, r))) right)
                left
        | Logical.SemiJoin(on, left, right) ->
            rewriteNode ctx input (fun l -> rewriteNode ctx input (fun r -> k (Logical.SemiJoin(on, l, r))) right) left
        | Logical.AntiJoin(on, left, right) ->
            rewriteNode ctx input (fun l -> rewriteNode ctx input (fun r -> k (Logical.AntiJoin(on, l, r))) right) left
        | Logical.MarkJoin(name, whereOn, keyOn, nullKey, left, right) ->
            rewriteNode
                ctx
                input
                (fun l ->
                    rewriteNode ctx input (fun r -> k (Logical.MarkJoin(name, whereOn, keyOn, nullKey, l, r))) right)
                left
        | Logical.Project(items, child) ->
            rewriteNode
                ctx
                input
                (fun c ->
                    let childSchema = outputOfTree ctx input c

                    rewriteExprsAt
                        ctx
                        childSchema
                        c
                        (items |> List.map _.Expression)
                        (fun () -> Logical.Project(items, c))
                        (fun tree' exprs ->
                            Logical.Project(
                                List.map2 (fun (i: SelectItem) e -> { i with Expression = e }) items exprs,
                                tree'
                            ))
                        k)
                child
        | Logical.Aggregate(groupBy, aggs, child) ->
            rewriteNode ctx input (fun c -> k (Logical.Aggregate(groupBy, aggs, c))) child
        | Logical.Having(h, aggs, groupBy, child) ->
            rewriteNode ctx input (fun c -> k (Logical.Having(h, aggs, groupBy, c))) child
        | Logical.Distinct child -> rewriteNode ctx input (fun c -> k (Logical.Distinct c)) child
        | Logical.Sort(keys, child) ->
            rewriteNode
                ctx
                input
                (fun c ->
                    let childSchema = outputOfTree ctx input c

                    rewriteExprsAt
                        ctx
                        childSchema
                        c
                        (keys |> List.map _.Expression)
                        (fun () -> Logical.Sort(keys, c))
                        (fun tree' exprs ->
                            Logical.Sort(
                                List.map2 (fun (key: SortKey) e -> { key with Expression = e }) keys exprs,
                                tree'
                            ))
                        k)
                child
        | Logical.Limit(offset, limit, child) ->
            rewriteNode ctx input (fun c -> k (Logical.Limit(offset, limit, c))) child
        | Logical.Scan _
        | Logical.Values _
        | Logical.Derived _
        | Logical.SetOp _ as node -> k node

    /// 論理木の相関 EXISTS をセミ/アンチ結合へ置き換える。
    let rewrite (ctx: ExecContext) (input: Schema) (tree: Logical) =
        if not ctx.Decorrelate then
            ret tree
        else
            rewriteNode ctx input ret tree

    /// 述語の連言のうち、相関 `EXISTS` / `IN` をセミ/アンチ結合へ置き換えられるものを取り出す。
    /// 返り値は「絞り込みに使わなかった連言（残りの `WHERE`）」と、
    /// 結合の素材（反転・ON・右の計画）のリスト。
    /// 取り出した連言は結合の結果と厳密に一致するので、再評価から外せる。
    let candidateSourcesFor (ctx: ExecContext) (leftSchema: Schema) (pred: Expr) =
        if not ctx.Decorrelate then
            Some pred, []
        else
            let sources, remaining =
                pred
                |> Predicate.splitConjuncts
                |> List.fold
                    (fun (sources, remaining) c ->
                        match conjunctJoin ctx leftSchema c with
                        | Some(isAnti, on, right, _) -> (isAnti, on, right) :: sources, remaining
                        | None -> sources, c :: remaining)
                    ([], [])

            Predicate.joinConjuncts (List.rev remaining), List.rev sources
