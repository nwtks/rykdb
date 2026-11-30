// ===========================================================================
// Plan — SELECT のサブクエリ解決・派生テーブル・実行の入口（`runSelect`）。
// ===========================================================================

namespace RykDb.Core

/// 相関サブクエリの種類（後段の decorrelation 用）。
[<RequireQualifiedAccess>]
type private CorrelatedKind =
    | Scalar
    | Exists
    | InSubquery of bool

/// 計画時の相関サブクエリのメタデータ。
/// `CorrelatedSubquery.Id` から `ExecContext.CorrelatedPlans` 経由で引く。
type private CorrelatedPlanInfo =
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
/// 置き換えられない形はそのまま残す（実行時に `CorrelatedSubquery` の Apply が動く）。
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

                match peelNode [] plan.Tree with
                | Some(Some on, child, wrappers) ->
                    let childSchema = Optimizer.outputOfTree plan.Context plan.Input child

                    if Expr.hasAnySubquery on then
                        None
                    elif not (treeResolvable childSchema child) then
                        None
                    elif not (wrappers |> List.forall (exprResolvable childSchema)) then
                        None
                    elif not (exprResolvable (Schema.concat leftSchema childSchema) on) then
                        None
                    else
                        let right =
                            { plan with
                                Tree = child
                                Output = childSchema
                                Header = childSchema
                            }

                        Some(on, right)
                | _ -> None
            | _ -> None
        | _ -> None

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

                match peelNode [] plan.Tree with
                | Some(whereOpt, child, [ innerKey ]) ->
                    let childSchema = Optimizer.outputOfTree plan.Context plan.Input child

                    let whereConjuncts =
                        match whereOpt with
                        | None -> []
                        | Some w -> Predicate.splitConjuncts w

                    let on =
                        Predicate.joinConjuncts (whereConjuncts @ [ Expr.Binary(BinaryOp.Eq, leftExpr, innerKey) ])

                    let whereHasSubquery = whereConjuncts |> List.exists Expr.hasAnySubquery

                    if Expr.hasAnySubquery innerKey then
                        None
                    elif whereHasSubquery then
                        None
                    elif not (treeResolvable childSchema child) then
                        None
                    elif not (exprResolvable childSchema innerKey) then
                        None
                    elif not (exprResolvable leftSchema leftExpr) then
                        None
                    else
                        match on with
                        | Some on when exprResolvable (Schema.concat leftSchema childSchema) on ->
                            let right =
                                { plan with
                                    Tree = child
                                    Output = childSchema
                                    Header = childSchema
                                }

                            Some(on, right)
                        | _ -> None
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

                match peelNode [] plan.Tree with
                | Some(whereOpt, child, [ innerExpr ]) ->
                    let childSchema = Optimizer.outputOfTree plan.Context plan.Input child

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
                    let whereHasSubquery = whereConjuncts |> List.exists Expr.hasAnySubquery

                    if Expr.hasAnySubquery innerExpr then
                        None
                    elif whereHasSubquery then
                        None
                    elif not (treeResolvable childSchema child) then
                        None
                    elif not (exprResolvable childSchema innerExpr) then
                        None
                    elif not (exprResolvable leftSchema leftExpr) then
                        None
                    else
                        match on with
                        | Some on when exprResolvable (Schema.concat leftSchema childSchema) on ->
                            let right =
                                { plan with
                                    Tree = child
                                    Output = childSchema
                                    Header = childSchema
                                }

                            Some(on, right)
                        | _ -> None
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
            | CorrelatedKind.Scalar, [ 1 ] ->
                let stmt = info.Statement
                let plan = info.Plan

                if
                    not stmt.GroupBy.IsEmpty
                    || stmt.Having.IsSome
                    || stmt.Limit.IsSome
                    || stmt.Offset.IsSome
                    || not stmt.SetOperations.IsEmpty
                    || stmt.Distinct
                then
                    None
                else
                    match peelToAggregate plan.Tree with
                    | Some([], [ f, star, distinct, arg ], aggChild) ->
                        match peelNode [] aggChild with
                        | Some(whereOpt, child, wrappers) when wrappers.IsEmpty ->
                            let childSchema = Optimizer.outputOfTree plan.Context plan.Input child

                            let conjuncts =
                                match whereOpt with
                                | None -> []
                                | Some w -> Predicate.splitConjuncts w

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
                            | [ ci, innerKey, outerKey ] ->
                                let others =
                                    conjuncts
                                    |> List.indexed
                                    |> List.choose (fun (j, c) -> if j = ci then None else Some c)

                                let othersInner =
                                    others
                                    |> List.forall (fun c -> sideOf childSchema leftSchema c = Some ExprInner)

                                let argSide =
                                    match arg with
                                    | Expr.Star -> Some ExprInner
                                    | _ -> sideOf childSchema leftSchema arg

                                if not othersInner then
                                    None
                                elif argSide <> Some ExprInner then
                                    None
                                elif not (treeResolvable childSchema child) then
                                    None
                                elif not (exprResolvable leftSchema outerKey) then
                                    None
                                else
                                    let keyName = sprintf "__corr%d_key" slot
                                    let valName = sprintf "__corr%d_val" slot

                                    let output: Schema =
                                        { Schema.Empty with
                                            Columns =
                                                [|
                                                    {
                                                        Name = keyName
                                                        Qualifier = None
                                                        DataType = columnTypeOf childSchema innerKey
                                                    }
                                                    {
                                                        Name = valName
                                                        Qualifier = None
                                                        DataType = aggregateResultType (columnTypeOf childSchema arg) f
                                                    }
                                                |]
                                        }

                                    let innerTree =
                                        match Predicate.joinConjuncts others with
                                        | None -> child
                                        | Some p -> Logical.Filter(p, child)

                                    let aggNode =
                                        Logical.Aggregate([ innerKey ], [ (f, star, distinct, arg) ], innerTree)

                                    let right =
                                        { plan with
                                            Tree = aggNode
                                            Output = output
                                            Header = output
                                        }

                                    let keyRef: Expr = Expr.Column { Qualifier = None; Name = keyName }
                                    let valueRef: Expr = Expr.Column { Qualifier = None; Name = valName }
                                    let on = Expr.Binary(BinaryOp.Eq, outerKey, keyRef)

                                    let value =
                                        match f with
                                        | AggFunc.Count ->
                                            Expr.FuncCall("COALESCE", [ valueRef; Expr.Literal(Literal.Int 0L) ])
                                        | _ -> valueRef

                                    Some(on, right, value)
                            | _ -> None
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

    /// マーク結合の素材 (マーカー名, WHERE, キー等値, NULL 条件, 右の計画)。
    /// `EXISTS` はキー等値と NULL 条件を持たない（2値）、`IN` は持つ（3値）。
    let private markSourceOf (ctx: ExecContext) (leftSchema: Schema) (slot: int) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths with
            | CorrelatedKind.Exists, [ 1 ] ->
                match peelNode [] info.Plan.Tree with
                | Some(whereOpt, child, wrappers) ->
                    let childSchema = Optimizer.outputOfTree info.Plan.Context info.Plan.Input child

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
                        let right =
                            { info.Plan with
                                Tree = child
                                Output = childSchema
                                Header = childSchema
                            }

                        Some(sprintf "__mark%d" slot, whereOn, None, None, right)
                | _ -> None
            | CorrelatedKind.InSubquery _, [ 1 ] ->
                match info.Left, peelNode [] info.Plan.Tree with
                | Some leftExpr, Some(whereOpt, child, [ innerKey ]) ->
                    let childSchema = Optimizer.outputOfTree info.Plan.Context info.Plan.Input child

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
                        let right =
                            { info.Plan with
                                Tree = child
                                Output = childSchema
                                Header = childSchema
                            }

                        Some(sprintf "__mark%d" slot, whereOn, Some keyOn, Some nullKey, right)
                    else
                        None
                | _ -> None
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

    /// 木を辿り、`Filter` の述語から相関 EXISTS をセミ/アンチ結合へ置き換える（CPS）。
    [<TailCall>]
    let rec private rewriteNode (ctx: ExecContext) (input: Schema) (k: Logical -> Result<Logical, DbError>) =
        function
        | Logical.Filter(pred, child) ->
            rewriteNode
                ctx
                input
                (fun child' ->
                    let childSchema = Optimizer.outputOfTree ctx input child'

                    let tree', leftover =
                        buildConjuncts ctx childSchema child' [] (Predicate.splitConjuncts pred)

                    let filterPred = Predicate.joinConjuncts (List.rev leftover)

                    match filterPred with
                    | None -> k tree'
                    | Some p ->
                        match rewriteSubqueryExprs ctx childSchema tree' [ p ] with
                        | Some(tree'', [ p' ]) -> k (Logical.Filter(p', tree''))
                        | _ -> k (Logical.Filter(p, tree')))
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
                    let childSchema = Optimizer.outputOfTree ctx input c

                    match rewriteSubqueryExprs ctx childSchema c (items |> List.map _.Expression) with
                    | Some(tree', exprs) ->
                        k (
                            Logical.Project(
                                List.map2 (fun (i: SelectItem) e -> { i with Expression = e }) items exprs,
                                tree'
                            )
                        )
                    | None -> k (Logical.Project(items, c)))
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
                    let childSchema = Optimizer.outputOfTree ctx input c

                    match rewriteSubqueryExprs ctx childSchema c (keys |> List.map _.Expression) with
                    | Some(tree', exprs) ->
                        k (
                            Logical.Sort(
                                List.map2 (fun (key: SortKey) e -> { key with Expression = e }) keys exprs,
                                tree'
                            )
                        )
                    | None -> k (Logical.Sort(keys, c)))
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

    /// 述語の連言のうち、相関 `EXISTS` / `IN` をセミ/アンチ結合へ置き換えられるものを返す。
    /// DML の候補走査を絞るのに使う（`WHERE` は呼び出し側が必ず再評価する）。
    let private candidateSources (ctx: ExecContext) (leftSchema: Schema) (pred: Expr) =
        if not ctx.Decorrelate then
            []
        else
            pred
            |> Predicate.splitConjuncts
            |> List.choose (fun c ->
                conjunctJoin ctx leftSchema c
                |> Option.map (fun (isAnti, on, right, _) -> isAnti, on, right))

    let private resolvesToTarget (target: string) (plan: PlannedQuery) (refName: string) =
        match ExecContext.schemaOf refName plan.Context with
        | Ok schema -> Catalog.eqName schema.Name target
        | Error _ -> true

    [<TailCall>]
    let rec private hasNested =
        function
        | [] -> false
        | node :: rest ->
            match node with
            | Logical.Derived _
            | Logical.SetOp _ -> true
            | Logical.Filter(_, child)
            | Logical.Project(_, child)
            | Logical.Aggregate(_, _, child)
            | Logical.Having(_, _, _, child)
            | Logical.Distinct child
            | Logical.Sort(_, child)
            | Logical.Limit(_, _, child) -> hasNested (child :: rest)
            | Logical.Join(_, _, _, left, right)
            | Logical.SemiJoin(_, left, right)
            | Logical.AntiJoin(_, left, right)
            | Logical.MarkJoin(_, _, _, _, left, right) -> hasNested (left :: right :: rest)
            | Logical.Scan _
            | Logical.Values _ -> hasNested rest

    /// 相関サブクエリの内側が対象テーブルを読むか。
    /// 自己参照は文内の先行行の更新が見えるので、候補走査を絞ると意味が変わる。
    /// 入れ子の派生テーブル・集合演算は名前の帰属が追いにくいので保守的に「読む」とみなす。
    let private innerReadsTarget (target: string) (plan: PlannedQuery) =
        hasNested [ plan.Tree ]
        || plan.Input.Tables |> List.exists (resolvesToTarget target plan)

    /// 絞り込みに使える素材だけを残す（対象テーブルを読む内側は除く）。
    let candidateSourcesFor (ctx: ExecContext) (target: string) (leftSchema: Schema) (pred: Expr) =
        candidateSources ctx leftSchema pred
        |> List.filter (fun (_, _, right) -> not (innerReadsTarget target right))

module internal Plan =
    /// 相関サブクエリの外側スコープ。
    /// 先頭が直近の外側（式を含むクエリの入力）で、後ろへ行くほど外側。
    type private OuterScope =
        {
            Schema: Schema
            /// 実行時に行が確定していないスコープ（計画中のクエリ自身）は None。
            Row: SqlValue array option
            /// 外側クエリが行ごとに DB を変更し得るか（DML の式は false）。
            /// false の間は EXISTS の ValueSet 書き換えと結果メモ化を行わない
            /// （同じ外側行でも、先行する行の更新でサブクエリの結果が変わり得る）。
            Stable: bool
        }

    /// 修飾子が内側スコープのテーブルを指しているか。
    /// 内側に同名のテーブルがあるなら、列が無くても外側へはフォールバックしない（SQL のスコープ規則）。
    let private shadowedByInner (inner: Schema) (r: ColumnRef) =
        match r.Qualifier with
        | None -> false
        | Some q -> inner.Tables |> List.exists (Catalog.eqName q)

    /// 内側で解決できず、外側スコープに一致する列参照の位置（0 = 直近）を返す。
    /// 外側スコープを先頭から走査して一致位置を返す。
    [<TailCall>]
    let rec private outerScopeIndexGo (r: ColumnRef) (i: int) =
        function
        | [] -> None
        | s :: rest ->
            match Schema.resolve r s.Schema with
            | Ok _ -> Some i
            | Error _ -> outerScopeIndexGo r (i + 1) rest

    /// 外側スコープの列参照を解決する。
    let private outerScopeIndex (inner: Schema) (scopes: OuterScope list) (r: ColumnRef) =
        if Schema.resolve r inner |> Result.isOk || shadowedByInner inner r then
            None
        else
            outerScopeIndexGo r 0 scopes

    /// 論理木が直接参照する式を列挙する。
    /// 派生テーブル・集合演算の枝は別スコープなので含めない。
    let private childrenOf =
        function
        | Logical.Filter(e, child) -> [ e ], [ child ]
        | Logical.Project(items, child) -> items |> List.map _.Expression, [ child ]
        | Logical.Join(_, _, on, left, right) -> [ on ], [ left; right ]
        | Logical.SemiJoin(on, left, right)
        | Logical.AntiJoin(on, left, right) -> [ on ], [ left; right ]
        | Logical.MarkJoin(_, whereOn, keyOn, nullKey, left, right) ->
            whereOn :: (Option.toList keyOn @ Option.toList nullKey), [ left; right ]
        | Logical.Aggregate(groupBy, aggs, child) -> groupBy @ (aggs |> List.map (fun (_, _, _, e) -> e)), [ child ]
        | Logical.Having(h, aggs, groupBy, child) ->
            h :: (aggs |> List.map (fun (_, _, _, e) -> e)) @ groupBy, [ child ]
        | Logical.Distinct child -> [], [ child ]
        | Logical.Sort(keys, child) -> keys |> List.map _.Expression, [ child ]
        | Logical.Limit(_, _, child) -> [], [ child ]
        | Logical.Scan _
        | Logical.Values _
        | Logical.Derived _
        | Logical.SetOp _ -> [], []

    /// 論理木が相関している外側スコープの位置（0 = 直近の外側）を集める。
    /// 入れ子の相関サブクエリは、その `Depths` のうち深さ 2 以上
    /// （このクエリより外側への依存）だけを引き継ぐ。
    /// 集合演算の枝は入力スキーマが枝ごとに違うので、
    /// 作業リストに「その木を評価する入力スキーマ」を一緒に積む。
    /// 式の中の外側参照位置を累積する畳み込み関数を作る。
    let private outerRefsAddExpr (scopes: OuterScope list) (scopeSchema: Schema) =
        Expr.fold (fun acc ->
            function
            | Expr.Column c ->
                match outerScopeIndex scopeSchema scopes c with
                | Some i -> i :: acc
                | None -> acc
            | Expr.Name n ->
                match outerScopeIndex scopeSchema scopes { Qualifier = None; Name = n } with
                | Some i -> i :: acc
                | None -> acc
            | Expr.CorrelatedSubquery c ->
                c.Depths
                |> List.filter (fun d -> d >= 2)
                |> List.fold (fun acc d -> d - 2 :: acc) acc
            | _ -> acc)

    /// 論理木を作業リストで辿って外側参照位置を集める。
    [<TailCall>]
    let rec private outerRefsCollect (addExpr: Schema -> 'a -> Expr -> 'a) (acc: 'a) (work: (Schema * Logical) list) =
        match work with
        | [] -> acc
        | (scopeSchema, t) :: rest ->
            match t with
            | Logical.SetOp(_, plans) ->
                let branches = plans |> List.map (fun p -> p.Input, p.Tree)
                outerRefsCollect addExpr acc (branches @ rest)
            | _ ->
                let exprs, kids = childrenOf t
                let children = kids |> List.map (fun k -> scopeSchema, k)
                outerRefsCollect addExpr (List.fold (addExpr scopeSchema) acc exprs) (children @ rest)

    /// 相関サブクエリが参照する外側の列を集める。
    let private outerRefs (inner: Schema) (scopes: OuterScope list) (tree: Logical) =
        outerRefsCollect (outerRefsAddExpr scopes) [] [ (inner, tree) ] |> List.distinct

    /// 外側参照を外側行の値へ置き換える（内側スコープが優先）。
    /// 解決できない参照はそのまま残し、評価時の `NameError` に委ねる。
    /// 外側スコープを走査して列参照を行の値へ置き換える。
    [<TailCall>]
    let rec private substituteOuterGo (r: ColumnRef) (scopes: OuterScope list) =
        function
        | [] -> None
        | s :: rest ->
            match Schema.resolve r s.Schema with
            | Ok i ->
                match s.Row with
                | Some row when i >= 0 && i < row.Length ->
                    match row.[i] with
                    | SqlValue.Unloaded -> None
                    | v -> Some(Expr.Value v)
                | _ -> None
            | Error _ -> substituteOuterGo r scopes rest

    /// 内側で解決できない列参照を外側行の値へ置き換える。
    let private substituteOuterRef (inner: Schema) (scopes: OuterScope list) (r: ColumnRef) =
        if Schema.resolve r inner |> Result.isOk || shadowedByInner inner r then
            None
        else
            substituteOuterGo r scopes scopes

    /// 外側の列参照を値に置き換える。
    let private substituteOuter (inner: Schema) (scopes: OuterScope list) =
        Expr.rewrite (fun x ->
            match x with
            | Expr.Column c -> defaultArg (substituteOuterRef inner scopes c) x
            | Expr.Name n -> defaultArg (substituteOuterRef inner scopes { Qualifier = None; Name = n }) x
            | _ -> x)

    /// 集合演算の枝を置換するときの作業フレーム。
    /// 枝は必ずコア（`SetOperations` を持たない）だが、
    /// 入れ子の相関も扱えるよう明示スタックで辿る。
    type private SubstituteFrame =
        {
            /// 枝以外を置換済みの文（`SetOperations` は空）。
            Base: SelectStatement
            /// 処理中の枝（`Kind` を保つため元のレコードを保持する）。
            Current: SetOperation
            /// まだ処理していない枝。
            Rest: SetOperation list
            /// `Rest` の各枝に対応する入力スキーマ（足りなければ `Fallback`）。
            RestSchemas: Schema list
            /// 枝のスキーマが分からないときの保守的な入力（その枝の入力）。
            Fallback: Schema
            /// 置換済みの枝（逆順）。
            Done: SetOperation list
        }

    /// 置換の作業状態。
    /// `Visit` は文とその入力スキーマ、および後続の枝（`UNION ALL`）の入力スキーマ。
    type private SubstituteStep =
        | Visit of SelectStatement * Schema * Schema list
        | Completed of SelectStatement

    /// 省略可能な式へ置換を適用する。
    let private substituteOpt (sub: 'a -> Result<'b, 'c>) =
        function
        | None -> ret None
        | Some e -> sub e |> Result.map Some

    /// SELECT 文の各フィールドへ置換を適用する（集合演算の枝は外す）。
    let private substituteStatementFields
        (sub: Expr -> Result<Expr, DbError>)
        (subOpt: Expr option -> Result<Expr option, DbError>)
        (s: SelectStatement)
        =
        result {
            let! items =
                s.Items
                |> List.map (fun i -> sub i.Expression |> Result.map (fun e -> { i with Expression = e }))
                |> all

            let! joins =
                s.Joins
                |> List.map (fun j -> sub j.On |> Result.map (fun e -> { j with On = e }))
                |> all

            let! whereE = subOpt s.Where
            let! groupBy = s.GroupBy |> List.map sub |> all
            let! having = subOpt s.Having

            let! orderBy =
                s.OrderBy
                |> List.map (fun k -> sub k.Expression |> Result.map (fun e -> { k with Expression = e }))
                |> all

            let! limit = subOpt s.Limit
            let! offset = subOpt s.Offset

            return
                { s with
                    Items = items
                    Joins = joins
                    Where = whereE
                    GroupBy = groupBy
                    Having = having
                    OrderBy = orderBy
                    Limit = limit
                    Offset = offset
                    SetOperations = []
                }
        }

    /// 集合演算の枝を明示スタックで降りて置換する。
    [<TailCall>]
    let rec private substituteStatementLoop
        (substituteFields: Schema -> SelectStatement -> Result<SelectStatement, DbError>)
        (frames: SubstituteFrame list)
        =
        function
        | Visit(s, inner, branchSchemas) ->
            match substituteFields inner s with
            | Ok baseStmt ->
                match s.SetOperations with
                | [] -> substituteStatementLoop substituteFields frames (Completed baseStmt)
                | first :: rest ->
                    let firstSchema, restSchemas =
                        match branchSchemas with
                        | schema :: tail -> schema, tail
                        | [] -> inner, []

                    substituteStatementLoop
                        substituteFields
                        ({
                            Base = baseStmt
                            Current = first
                            Rest = rest
                            RestSchemas = restSchemas
                            Fallback = inner
                            Done = []
                         }
                         :: frames)
                        (Visit(first.Statement, firstSchema, []))
            | Error e -> err e
        | Completed doneStmt ->
            match frames with
            | [] -> ret doneStmt
            | frame :: outerFrames ->
                let done' =
                    { frame.Current with
                        Statement = doneStmt
                    }
                    :: frame.Done

                match frame.Rest with
                | [] ->
                    substituteStatementLoop
                        substituteFields
                        outerFrames
                        (Completed
                            { frame.Base with
                                SetOperations = List.rev done'
                            })
                | next :: rest ->
                    let nextSchema, restSchemas =
                        match frame.RestSchemas with
                        | schema :: tail -> schema, tail
                        | [] -> frame.Fallback, []

                    substituteStatementLoop
                        substituteFields
                        ({ frame with
                            Current = next
                            Rest = rest
                            RestSchemas = restSchemas
                            Done = done'
                         }
                         :: outerFrames)
                        (Visit(next.Statement, nextSchema, []))

    let private substituteFields (scopes: OuterScope list) (inner: Schema) (s: SelectStatement) =
        let sub = substituteOuter inner scopes
        substituteStatementFields sub (substituteOpt sub) s

    /// 文の各式に外側参照の置換を適用する。
    /// 入れ子のサブクエリ（`Subquery` / `Exists`）の内部には入らない
    /// （そのスコープは実行時に別途解決する）。
    /// 集合演算の枝は自前の入力スキーマを持つので、`branchSchemas`
    /// （コア → `UNION ALL` の順）の枝ごとのスキーマで外側参照を判定する。
    /// 枝 2 に外側と同じ名前の表があるだけで、枝 1 の外側参照を内側と誤判定しない。
    /// 枝は明示スタックで降りて戻りながら組み直す（自己再帰は全経路で末尾）。
    let private substituteStatement (branchSchemas: Schema list) (scopes: OuterScope list) (stmt: SelectStatement) =
        let coreSchema, setOpSchemas =
            match branchSchemas with
            | schema :: rest -> schema, rest
            | [] -> Schema.Empty, []

        substituteStatementLoop (substituteFields scopes) [] (Visit(stmt, coreSchema, setOpSchemas))

    /// 複合計画の枝（PlannedQuery）を左から順に集める。
    /// 集合演算は優先順位で入れ子になるので、葉を平坦化する。
    /// `Sort` / `Limit` は複合文全体に掛かるラッパなので剥がす。
    [<TailCall>]
    let rec private branchLeaves (acc: PlannedQuery list) =
        function
        | [] -> List.rev acc
        | plan :: rest ->
            match plan.Tree with
            | Logical.SetOp(_, plans) -> branchLeaves acc (plans @ rest)
            | Logical.Sort(_, child) -> branchLeaves acc ({ plan with Tree = child } :: rest)
            | Logical.Limit(_, _, child) -> branchLeaves acc ({ plan with Tree = child } :: rest)
            | _ -> branchLeaves (plan :: acc) rest

    /// 相関サブクエリの枝ごとの入力スキーマ（コア → 集合演算の枝の順）。
    /// 複合文の枝は入力スキーマが違う。全体を連結したスキーマで外側参照を判定すると、
    /// 枝 2 に同名の表があるだけで枝 1 の外側参照を内側と誤判定する。
    /// 枝の数が文と合わないときは全体の入力（保守的）で埋める。
    let private branchSchemasOf (plan: PlannedQuery) (stmt: SelectStatement) =
        let branches = branchLeaves [] [ plan ]

        List.init (1 + stmt.SetOperations.Length) (fun i ->
            List.tryItem i branches
            |> Option.map (fun (p: PlannedQuery) -> p.Input)
            |> Option.defaultValue plan.Input)

    /// 現在のクエリの行を先頭に差し込んだスコープ列。
    let private withCurrentRow (row: SqlValue array) =
        function
        | s :: rest -> { s with Row = Some row } :: rest
        | [] -> []

    /// 相関サブクエリの依存深さ（1 = 直近の外側行）。
    let private depthsOf = List.map ((+) 1) >> List.sort

    /// 相関サブクエリの結果キャッシュ。
    /// 直近の外側行だけに依存するサブクエリで、同じ外側行が繰り返し現れる場合に再利用する。
    type private CorrelatedResultCache() =
        let table =
            System.Collections.Generic.Dictionary<byte array, Result<SqlValue, DbError>> HashIdentity.Structural

        member _.TryGet(key: byte array) =
            match table.TryGetValue key with
            | true, value -> Some value
            | false, _ -> None

        member _.Add(key: byte array, value: Result<SqlValue, DbError>) =
            if table.Count < 1024 then
                table.[key] <- value

    /// 直近の外側行だけに依存する相関サブクエリの結果キャッシュを作る。
    /// 深さ 2以上（外側の外側）に依存する場合は、外側行だけでは結果が決まらないので使わない。
    /// DML の式は、先行する行の更新で結果が変わり得るのでメモ化しない。
    let private correlatedCacheFor (ctx: ExecContext) (scopes: OuterScope list) (refs: int list) =
        if
            ctx.Decorrelate
            && scopes |> List.forall (fun s -> s.Stable)
            && not refs.IsEmpty
            && List.forall ((=) 0) refs
        then
            Some(CorrelatedResultCache())
        else
            None

    /// 外側行の全体をキーにして相関サブクエリの結果を再利用する。
    let private memoizeCorrelated
        (cache: CorrelatedResultCache option)
        (run: SqlValue array -> Result<SqlValue, DbError>)
        (row: SqlValue array)
        =
        match cache with
        | None -> run row
        | Some c ->
            match KeyBuilder.ofValues row with
            | Error _ -> run row
            | Ok key ->
                match c.TryGet key with
                | Some value -> value
                | None ->
                    let value = run row
                    c.Add(key, value)
                    value

    /// 式の列参照が内側スコープ・直近の外側スコープ・その他のどれを指すか。
    type private RefSide =
        | InnerSide
        | OuterSide
        | OtherSide

    /// 列参照のスコープを判定する。
    /// 内側に同名のテーブルがある場合は、列が無くても内側（SQL のスコープ規則）。
    let private refSideOf (inner: Schema) (scopes: OuterScope list) (r: ColumnRef) =
        if Schema.resolve r inner |> Result.isOk || shadowedByInner inner r then
            InnerSide
        else
            match outerScopeIndex inner scopes r with
            | Some 0 -> OuterSide
            | _ -> OtherSide

    /// 式が内側だけ / 直近の外側だけを参照するかを判定する。
    /// 列参照が無い式、サブクエリを含む式、両方が混ざる式は対象外。
    let private exprSideOf (inner: Schema) (scopes: OuterScope list) (e: Expr) =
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

            match refs |> List.map (refSideOf inner scopes) with
            | [] -> None
            | sides when List.forall ((=) InnerSide) sides -> Some InnerSide
            | sides when List.forall ((=) OuterSide) sides -> Some OuterSide
            | _ -> None

    /// 式に、内側にも直近の外側にも解決できない列参照が含まれるか。
    /// EXISTS の投影を置き換えるときに、未知の列のエラーを隠さないために使う。
    let private hasUnknownRef (inner: Schema) (scopes: OuterScope list) (e: Expr) =
        Expr.fold
            (fun found x ->
                found
                || match x with
                   | Expr.Column c ->
                       Schema.resolve c inner |> Result.isError && shadowedByInner inner c
                       || refSideOf inner scopes c = OtherSide
                   | Expr.Name n -> refSideOf inner scopes { Qualifier = None; Name = n } = OtherSide
                   | _ -> false)
            false
            e

    /// 式に直近の外側スコープへの参照が含まれるか。
    let private hasOuterRef (inner: Schema) (scopes: OuterScope list) (e: Expr) =
        Expr.fold
            (fun found x ->
                found
                || match x with
                   | Expr.Column c -> refSideOf inner scopes c = OuterSide
                   | Expr.Name n -> refSideOf inner scopes { Qualifier = None; Name = n } = OuterSide
                   | _ -> false)
            false
            e

    /// 直近の外側スコープの先頭テーブル（FROM の先頭）だけのスキーマ。
    let private firstTableSchema (s: Schema) =
        match s.Tables with
        | [] -> None
        | first :: _ ->
            let columns =
                s.Columns
                |> Array.filter (fun c ->
                    match c.Qualifier with
                    | Some q -> SqlName.equal q first
                    | None -> false)

            Some
                {
                    Columns = columns
                    Tables = [ first ]
                }

    /// 式が直近の外側スコープの先頭テーブルだけを参照するか。
    /// FROM の先頭テーブルは ON / WHERE のどの位置でも利用できるので、
    /// 後続 JOIN を参照する EXISTS を ON の先頭へ持ち上げてしまう事故を防ぐ。
    let private exprUsesOnlyFirstTable (scopes: OuterScope list) (e: Expr) =
        match scopes with
        | [] -> false
        | s :: _ ->
            match firstTableSchema s.Schema with
            | None -> false
            | Some first ->
                let refs =
                    Expr.fold
                        (fun acc x ->
                            match x with
                            | Expr.Column c -> c :: acc
                            | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                            | _ -> acc)
                        []
                        e

                not refs.IsEmpty
                && refs |> List.forall (fun r -> Schema.resolve r first |> Result.isOk)

    /// EXISTS の相関等値から (外側式, 内側キー式, 残りの WHERE) を取り出す。
    /// 対象は単一の `内側式 = 外側式` conjunct だけ。
    /// 残りの conjunct や JOIN の ON に外側参照が残る場合は None（呼び出し側は現行の Apply にフォールバックする）。
    let private tryExtractExistsCorrelation
        (decorrelate: bool)
        (inner: Schema)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        =
        if
            not decorrelate
            || not (scopes |> List.forall (fun s -> s.Stable))
            || not sel.SetOperations.IsEmpty
            || not sel.GroupBy.IsEmpty
            || sel.Having.IsSome
            || sel.Limit.IsSome
            || sel.Offset.IsSome
            || not sel.OrderBy.IsEmpty
            || sel.Items |> List.exists (fun i -> Expr.isAggregate i.Expression)
            || sel.Items |> List.exists (fun i -> hasUnknownRef inner scopes i.Expression)
        then
            None
        else
            match sel.Where with
            | None -> None
            | Some w ->
                let conjuncts = Predicate.splitConjuncts w

                let candidates =
                    conjuncts
                    |> List.indexed
                    |> List.choose (fun (i, c) ->
                        match c with
                        | Expr.Binary(BinaryOp.Eq, a, b) ->
                            match exprSideOf inner scopes a, exprSideOf inner scopes b with
                            | Some OuterSide, Some InnerSide -> Some(i, a, b)
                            | Some InnerSide, Some OuterSide -> Some(i, b, a)
                            | _ -> None
                        | _ -> None)

                match candidates with
                | [ i, outerExpr, innerExpr ] ->
                    let remaining =
                        conjuncts
                        |> List.indexed
                        |> List.choose (fun (j, c) -> if j = i then None else Some c)

                    if not (exprUsesOnlyFirstTable scopes outerExpr) then
                        None
                    elif remaining |> List.exists (hasOuterRef inner scopes) then
                        None
                    elif sel.Joins |> List.exists (fun j -> hasOuterRef inner scopes j.On) then
                        None
                    else
                        Some(outerExpr, innerExpr, Predicate.joinConjuncts remaining)
                | _ -> None

    /// CPS のリスト走査。
    /// 1件ずつ `f` に渡し、書き換え結果を積み直して最後に継続 `k` へ渡す。
    /// 継続呼び出しが末尾になるので、リスト長に依存せずスタックは積み上がらない。
    [<TailCall>]
    let rec private traverseC
        (f: 'a -> ('a -> Result<'r, DbError>) -> Result<'r, DbError>)
        (pending: 'a list)
        (acc: 'a list)
        (k: 'a list -> Result<'r, DbError>)
        =
        match pending with
        | [] -> k (List.rev acc)
        | x :: rest -> f x (fun x2 -> traverseC f rest (x2 :: acc) k)

    /// CPS のリスト走査（要素の型が変わる版）。
    /// `traverseC` は入出力が同じ型のときだけ使える。
    /// 自己再帰は `f` へ渡すラムダの中にあるので、
    /// 監査上は非末尾として扱われる（`traverseC` と同じ）。
    [<TailCall>]
    let rec private mapC
        (f: 'a -> ('b -> Result<'r, DbError>) -> Result<'r, DbError>)
        (pending: 'a list)
        (acc: 'b list)
        (k: 'b list -> Result<'r, DbError>)
        =
        match pending with
        | [] -> k (List.rev acc)
        | x :: rest -> f x (fun y -> mapC f rest (y :: acc) k)

    /// FROM / JOIN の入力を `TableRef` に読み替える。
    /// `resolveSourcesC` が派生テーブルを実テーブル参照（別名）へ書き換えるので、
    /// ここに来る `Derived` は解決漏れ。
    let private sourceRef =
        function
        | TableSource.Named r -> r
        | TableSource.Derived(_, alias) -> { Name = alias; Alias = None }

    /// 派生テーブルの出力スキーマへ別名の修飾を付ける。
    let private withQualifier (alias: string) (schema: Schema) =
        {
            Columns = schema.Columns |> Array.map (fun c -> { c with Qualifier = Some alias })
            Tables = [ alias ]
        }

    /// 集合演算の枝から ORDER BY / LIMIT / OFFSET / 集合演算を除く。
    let private clearSetOperations (s: SelectStatement) =
        { s with
            OrderBy = []
            Limit = None
            Offset = None
            SetOperations = []
        }

    /// 集合演算の項。
    /// `INTERSECT` は `UNION` / `EXCEPT` より強く結合するので、
    /// 連続する `INTERSECT` を 1つの項としてまとめる。
    type private SetTerm =
        {
            /// この項の直前の集合演算（先頭の項だけ None）。
            Kind: SetOperationKind option
            /// 項の先頭の SELECT。
            Head: SelectStatement
            /// 項に続く `INTERSECT` の SELECT（出現順）。
            Intersects: SelectStatement list
        }

    /// 集合演算の枝を `INTERSECT` > `UNION` / `EXCEPT` の優先順位で項にまとめる。
    /// 同じ優先順位の `UNION` / `EXCEPT` は左結合なので、出現順のまま項を並べる。
    [<TailCall>]
    let rec private groupSetTermsLoop (current: SetTerm) (done': SetTerm list) =
        function
        | [] ->
            List.rev (
                { current with
                    Intersects = List.rev current.Intersects
                }
                :: done'
            )
        | op: SetOperation :: rest ->
            match op.Kind with
            | SetOperationKind.Intersect ->
                groupSetTermsLoop
                    { current with
                        Intersects = op.Statement :: current.Intersects
                    }
                    done'
                    rest
            | kind ->
                let closed =
                    { current with
                        Intersects = List.rev current.Intersects
                    }

                groupSetTermsLoop
                    {
                        Kind = Some kind
                        Head = op.Statement
                        Intersects = []
                    }
                    (closed :: done')
                    rest

    /// 集合演算の枝を項にまとめる（先頭の項は `Kind = None`）。
    let private groupSetTerms (stmt: SelectStatement) =
        groupSetTermsLoop
            {
                Kind = None
                Head = stmt
                Intersects = []
            }
            []
            stmt.SetOperations

    /// 文の入力（FROM / JOIN）を実テーブルとして登録する。
    /// 派生テーブルはスキーマだけを連結する（カタログにも ctx.Schemas にも登録しない）。
    /// 派生の引き当ては**参照名**（別名があれば別名）で行う。
    /// 実表名で引くと、実表に別名を付けても他の派生の別名と衝突して別の計画を使う。
    let private registerSources (ctx: ExecContext) (derived: Map<string, PlannedQuery>) =
        foldOk
            (fun (c, acc) (r: TableRef) ->
                match derived |> Map.tryFind ((defaultArg r.Alias r.Name).ToLowerInvariant()) with
                | Some plan -> ret (c, Schema.concat acc plan.Output)
                | None ->
                    result {
                        let realName = r.Name
                        let! schema = ExecContext.schemaOf realName c
                        let c1 = ExecContext.withSchema realName schema c

                        let c2 =
                            match r.Alias with
                            | None -> c1
                            | Some a -> ExecContext.withSchema a schema c1

                        return c2, Schema.concat acc (Schema.ofTable realName r.Alias schema)
                    })
            (ctx, Schema.Empty)

    /// テーブル参照の重複判定に使う名前。
    let private sourceNameKey (r: TableRef) =
        (defaultArg r.Alias r.Name).ToLowerInvariant()

    /// サブクエリの列数が 1 でないときのエラー。
    let private singleColumnSubqueryMessage (count: int) =
        sprintf "サブクエリは 1列だけを返す必要があります（%d 列）" count |> DbError.typeError

    /// スカラー相関サブクエリの実行関数。
    let private runScalarCorrelatedSubquery
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (row: SqlValue array)
        =
        let withRow = withCurrentRow row scopes

        substituteStatement (branchSchemasOf plan sel) withRow sel
        >>= runner withRow ctx
        >>= fun (_, op) ->
            match Op.next op with
            | OpStep.OpError er -> err er
            | OpStep.OpDone -> ret SqlValue.Null
            | OpStep.OpRow(r, rest) ->
                match Op.next rest with
                | OpStep.OpError er -> err er
                | OpStep.OpDone -> ret r.[0]
                | OpStep.OpRow _ -> "スカラーサブクエリが 2行以上を返しました" |> DbError.constraintViolation |> err

    /// EXISTS 相関サブクエリの実行関数。
    let private runExistsCorrelatedSubquery
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (row: SqlValue array)
        =
        let withRow = withCurrentRow row scopes

        substituteStatement (branchSchemasOf plan sel) withRow sel
        >>= runner withRow ctx
        >>= fun (_, op) ->
            match Op.next op with
            | OpStep.OpError er -> err er
            | OpStep.OpDone -> ret (SqlValue.ofBool false)
            | OpStep.OpRow _ -> ret (SqlValue.ofBool true)

    /// IN 相関サブクエリの実行関数。
    let private runInCorrelatedSubquery
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (resolve: Expr -> SqlValue array -> Result<SqlValue, DbError>)
        (left: Expr)
        (negated: bool)
        (row: SqlValue array)
        =
        let withRow = withCurrentRow row scopes

        substituteStatement (branchSchemasOf plan sel) withRow sel
        >>= runner withRow ctx
        >>= fun (_, op) ->
            ValueSet.build ctx.Budget op
            >>= fun set ->
                let membership =
                    {
                        Id = System.Guid.NewGuid().ToString "N"
                        Contains = set.Contains
                        Release = fun () -> (set :> System.IDisposable).Dispose()
                    }

                let result = resolve (Expr.InSet(left, membership, negated)) row
                membership.Release()
                result

    /// 集合演算の枝を 1つの計画へまとめる。
    /// 列数は全枝で一致させる（列名・値の型は先頭の枝に従う）。
    let private combineSetOp (kind: SetOperationKind) (ctx: ExecContext) =
        function
        | [] -> DbError.internalError "集合演算の枝が計画されていません" |> err
        | first :: _ as plans ->
            let expected = first.Header.Columns.Length

            let mismatch =
                plans
                |> List.indexed
                |> List.tryFind (fun (_, plan) -> plan.Header.Columns.Length <> expected)

            match mismatch with
            | Some(index, plan) ->
                sprintf "%s の列数が一致しません（1番目: %d列、%d番目: %d列）" kind.Name expected (index + 1) plan.Header.Columns.Length
                |> DbError.create ErrorKind.SyntaxError
                |> err
            | None ->
                ret
                    {
                        Output = first.Output
                        Header = first.Header
                        Input = plans |> List.map _.Input |> Schema.concatAll
                        Context = ctx
                        Tree = Logical.SetOp(kind, plans)
                    }

    /// 集合演算の枝を 1つ追加する。
    /// 直前のノードが同じ種類なら枝を連結して木を浅くする
    /// （`(A UNION ALL B) UNION ALL C` は `A UNION ALL B UNION ALL C` と同じ）。
    let private appendSetBranch (kind: SetOperationKind) (ctx: ExecContext) (acc: PlannedQuery) (plan: PlannedQuery) =
        match acc.Tree with
        | Logical.SetOp(prev, plans) when prev = kind -> combineSetOp kind ctx (plans @ [ plan ])
        | _ -> combineSetOp kind ctx [ acc; plan ]

    /// FROM / JOIN の派生テーブルを計画する（CPS、実行はしない）。
    /// AST の `Derived` は実テーブル参照（別名）へ書き換え、
    /// 計画結果は別名の小文字をキーにした Map で返す。
    [<TailCall>]
    let rec private resolveSourcesC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (k: SelectStatement -> Map<string, PlannedQuery> -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        let hasDerived =
            (match stmt.From with
             | Some(TableSource.Derived _) -> true
             | _ -> false)
            || stmt.Joins
               |> List.exists (fun j ->
                   match j.Table with
                   | TableSource.Derived _ -> true
                   | _ -> false)

        if not hasDerived then
            k stmt Map.empty
        else
            let sources = (stmt.From |> Option.toList) @ (stmt.Joins |> List.map _.Table)
            resolveSourcesLoop runner k ctx stmt sources [] Map.empty

    /// 派生テーブルの計画ループ（`resolveSourcesC` の本体）。
    and [<TailCall>] private resolveSourcesLoop
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (k: SelectStatement -> Map<string, PlannedQuery> -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (pending: TableSource list)
        (done': TableSource list)
        (plans: Map<string, PlannedQuery>)
        =
        match pending with
        | [] ->
            let rewritten = List.rev done'

            let fromSource, joinSources =
                if Option.isSome stmt.From then
                    match rewritten with
                    | first :: rest -> Some first, rest
                    | [] -> None, []
                else
                    None, rewritten

            let joins =
                List.map2 (fun (j: JoinClause) t -> { j with Table = t }) stmt.Joins joinSources

            k
                { stmt with
                    From = fromSource
                    Joins = joins
                }
                plans
        | TableSource.Named r :: rest -> resolveSourcesLoop runner k ctx stmt rest (TableSource.Named r :: done') plans
        | TableSource.Derived(sel, alias) :: rest ->
            planCoreCWith
                runner
                []
                (fun plan ->
                    let plan =
                        { plan with
                            Output = withQualifier alias plan.Output
                        }

                    resolveSourcesLoop
                        runner
                        k
                        ctx
                        stmt
                        rest
                        (TableSource.Named { Name = alias; Alias = None } :: done')
                        (Map.add (alias.ToLowerInvariant()) plan plans))
                ctx
                sel

    /// 外側スコープ付きで SELECT を計画する（CPS）。実行はしない。
    /// 集合演算を含む複合文は `planCompoundCWith` へ、
    /// 通常の SELECT は `planSimpleCWith` へ振り分ける。
    and [<TailCall>] private planCoreCWith
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        if List.isEmpty stmt.SetOperations then
            planSimpleCWith runner outer k ctx stmt
        else
            planCompoundCWith runner outer k ctx stmt

    /// 集合演算の項を計画する（`INTERSECT` の連なりは 1つの `SetOp` へまとめる）。
    and private planSetTerm
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (term: SetTerm)
        =
        match term.Intersects with
        | [] -> planCoreCWith runner outer k ctx (clearSetOperations term.Head)
        | branches ->
            mapC
                (fun (b: SelectStatement) contn -> planCoreCWith runner outer contn ctx (clearSetOperations b))
                (term.Head :: branches)
                []
                (fun plans -> combineSetOp SetOperationKind.Intersect ctx plans >>= k)

    /// 集合演算を含む複合 SELECT を計画する（CPS）。
    /// 枝を `INTERSECT` > `UNION` / `EXCEPT` の優先順位で項にまとめ、
    /// 項ごとに計画してから左から順に `Logical.SetOp` で結合する。
    /// 列数は全枝で一致が必要（列名・値の型は先頭の SELECT に従う）。
    /// `ORDER BY` / `LIMIT` / `OFFSET` は結合後の結果全体へ掛ける
    /// （列名・別名・序数は先頭の SELECT の出力列で解決する）。
    and private planCompoundCWith
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        mapC
            (fun (term: SetTerm) contn -> planSetTerm runner outer (fun plan -> contn (term.Kind, plan)) ctx term)
            (groupSetTerms stmt)
            []
            (fun planned ->
                match planned with
                | [] -> DbError.internalError "集合演算の枝が計画されていません" |> err
                | (_, first) :: rest ->
                    foldOk
                        (fun acc (kind, plan) ->
                            match kind with
                            | Some kind -> appendSetBranch kind ctx acc plan
                            | None -> ret acc)
                        first
                        rest
                    >>= fun combined -> finishCompound runner outer k ctx stmt combined)

    /// 複合 SELECT の `ORDER BY` / `LIMIT` / `OFFSET` を解決し、結合済みの計画へ適用する。
    and [<TailCall>] private finishCompound
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (combined: PlannedQuery)
        =
        let tailStmt =
            { stmt with
                Items = []
                From = None
                Joins = []
                Where = None
                GroupBy = []
                Having = None
                SetOperations = []
            }

        let scopes =
            {
                Schema = combined.Output
                Row = None
                Stable = outer |> List.forall (fun s -> s.Stable)
            }
            :: outer

        resolveSelectC
            runner
            scopes
            (fun tail ->
                PlanBuilder.applySetOperationTail combined.Output tail combined.Tree
                >>= fun tree -> k { combined with Tree = tree })
            ctx
            tailStmt

    /// 外側スコープ付きで通常の SELECT を計画する（CPS）。実行はしない。
    /// `outer` は「この SELECT の外側」のスコープ列（先頭が直近）。
    /// `runner` は相関サブクエリを外側行ごとに再計画・実行する関数。
    and [<TailCall>] private planSimpleCWith
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (outer: OuterScope list)
        (k: PlannedQuery -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        let originalItems = stmt.Items

        resolveSourcesC
            runner
            (fun rewritten derived ->
                let sources =
                    (match rewritten.From with
                     | None -> []
                     | Some r -> [ sourceRef r ])
                    @ (rewritten.Joins |> List.map (fun j -> sourceRef j.Table))

                let duplicate =
                    sources
                    |> List.countBy sourceNameKey
                    |> List.tryFind (fun (_, c) -> c > 1)
                    |> Option.bind (fun (key, _) ->
                        sources
                        |> List.tryFind (fun r -> sourceNameKey r = key)
                        |> Option.map (fun r -> defaultArg r.Alias r.Name))

                match duplicate with
                | Some name -> sprintf "テーブル %s が重複しています（エイリアスを付けてください）" name |> DbError.name |> err
                | None ->
                    registerSources ctx derived sources
                    >>= fun (ctx2, inputSchema) ->
                        let scopes =
                            {
                                Schema = inputSchema
                                Row = None
                                Stable = outer |> List.forall (fun s -> s.Stable)
                            }
                            :: outer

                        resolveSelectC
                            runner
                            scopes
                            (fun resolved ->
                                PlanBuilder.buildLogicalWith ctx2 resolved derived
                                >>= fun tree -> Decorrelate.rewrite ctx2 inputSchema tree
                                >>= fun tree ->
                                    let projection = SelectProjection.create inputSchema originalItems

                                    k
                                        {
                                            Output =
                                                {
                                                    Columns = projection.ReferenceHeader
                                                    Tables = []
                                                }
                                            Header =
                                                {
                                                    Columns = projection.DisplayHeader
                                                    Tables = []
                                                }
                                            Input = inputSchema
                                            Context = ctx2
                                            Tree = tree
                                        })
                            ctx
                            rewritten)
            ctx
            stmt

    /// 省略可能な式をサブクエリ解決してから継続へ渡す。
    and [<TailCall>] private resolveOptionC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (v: Expr option)
        (cont: Expr option -> Result<'r, DbError>)
        =
        match v with
        | None -> cont None
        | Some e -> resolveExprC runner scopes (fun e2 -> cont (Some e2)) ctx e

    /// 解決済みの各フィールドを SELECT へ戻して継続へ渡す。
    and [<TailCall>] private finishResolvedSelect
        (stmt: SelectStatement)
        (k: SelectStatement -> Result<'r, DbError>)
        items
        joins
        whereE
        groupBy
        having
        orderBy
        limit
        offset
        =
        k
            { stmt with
                Items = items
                Joins = joins
                Where = whereE
                GroupBy = groupBy
                Having = having
                OrderBy = orderBy
                Limit = limit
                Offset = offset
            }

    /// サブクエリを解決してから論理木を組んで実行する（CPS）。
    /// 文の各フィールドを継続の連鎖で解決する。
    /// フィールドの数は固定なので、この関数自身は再帰しない。
    /// `scopes` の先頭はこのクエリの入力スキーマ（行は実行時に確定するので None）。
    /// <remarks>
    /// `planCoreCWith` / `resolveSourcesC` / `resolveSelectC` / `resolveExprC` / `resolveLeafC` は相互再帰する。
    /// どれも「残りの処理」を継続として受け取り、末尾で呼ぶので、
    /// サブクエリ・派生テーブルの入れ子段数に依存せずスタックは積み上がらない
    /// （Parser の式・SELECT と同じ方針）。
    /// </remarks>
    and private resolveSelectC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (k: SelectStatement -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        =
        let resolveItems =
            traverseC (fun (item: SelectItem) cont ->
                resolveExprC runner scopes (fun e -> cont { item with Expression = e }) ctx item.Expression)

        let resolveJoins =
            traverseC (fun j cont -> resolveExprC runner scopes (fun e -> cont { j with On = e }) ctx j.On)

        let resolveSorts =
            traverseC (fun (s: SortKey) cont ->
                resolveExprC runner scopes (fun e -> cont { s with Expression = e }) ctx s.Expression)

        let resolveExprs = traverseC (fun e cont -> resolveExprC runner scopes cont ctx e)

        let hasSubquery =
            stmt.Items |> List.exists (fun item -> Expr.hasSubquery item.Expression)
            || stmt.Joins |> List.exists (fun j -> Expr.hasSubquery j.On)
            || stmt.Where |> Option.exists Expr.hasSubquery
            || stmt.GroupBy |> List.exists Expr.hasSubquery
            || stmt.Having |> Option.exists Expr.hasSubquery
            || stmt.OrderBy |> List.exists (fun k -> Expr.hasSubquery k.Expression)
            || stmt.Limit |> Option.exists Expr.hasSubquery
            || stmt.Offset |> Option.exists Expr.hasSubquery

        if not hasSubquery then
            k stmt
        else
            resolveItems stmt.Items [] (fun items ->
                resolveJoins stmt.Joins [] (fun joins ->
                    resolveOptionC runner scopes ctx stmt.Where (fun whereE ->
                        resolveExprs stmt.GroupBy [] (fun groupBy ->
                            resolveOptionC runner scopes ctx stmt.Having (fun having ->
                                resolveSorts stmt.OrderBy [] (fun orderBy ->
                                    resolveOptionC runner scopes ctx stmt.Limit (fun limit ->
                                        resolveOptionC runner scopes ctx stmt.Offset (fun offset ->
                                            finishResolvedSelect
                                                stmt
                                                k
                                                items
                                                joins
                                                whereE
                                                groupBy
                                                having
                                                orderBy
                                                limit
                                                offset))))))))

    /// 式の中のサブクエリを解決する（CPS）。
    and [<TailCall>] private resolveExprC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (k: Expr -> Result<'r, DbError>)
        (ctx: ExecContext)
        (e: Expr)
        =
        if Expr.hasSubquery e then
            Expr.rewriteWithC (resolveLeafC runner scopes ctx) k e
        else
            k e

    /// 式の葉にあるサブクエリを解決して、値・リテラル・IN リストへ置き換える（CPS）。
    /// 外側の行を参照する（相関）サブクエリは、実行時に外側行を受け取る
    /// `CorrelatedSubquery` へ置き換える。
    /// `Expr.rewriteWithC` に渡すので、引数は `runner -> scopes -> ctx -> 式 -> 継続` の順。
    and [<TailCall>] private resolveLeafC
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (scopes: OuterScope list)
        (ctx: ExecContext)
        (e: Expr)
        (k: Expr -> Result<'r, DbError>)
        =
        match e with
        | Expr.Subquery sel ->
            planCoreCWith
                runner
                scopes
                (fun plan ->
                    if plan.Header.Columns.Length <> 1 then
                        err (singleColumnSubqueryMessage plan.Header.Columns.Length)
                    else
                        match outerRefs plan.Input scopes plan.Tree with
                        | [] ->
                            Optimizer.exec plan.Context plan.Tree plan.Input
                            >>= fun op ->
                                match Op.next op with
                                | OpStep.OpError er -> err er
                                | OpStep.OpDone -> k (Expr.Literal Literal.Null)
                                | OpStep.OpRow(row, rest) ->
                                    match Op.next rest with
                                    | OpStep.OpError er -> err er
                                    | OpStep.OpDone -> k (Expr.Value row.[0])
                                    | OpStep.OpRow _ -> DbError.constraintViolation "スカラーサブクエリが 2行以上を返しました" |> err
                        | refs ->
                            let cache = correlatedCacheFor ctx scopes refs

                            let run row =
                                memoizeCorrelated
                                    cache
                                    (fun row -> runScalarCorrelatedSubquery runner ctx scopes sel plan row)
                                    row

                            let id = System.Guid.NewGuid().ToString "N"
                            let depths = depthsOf refs

                            ctx.CorrelatedPlans.[id] <-
                                box
                                    {
                                        Statement = sel
                                        Plan = plan
                                        Kind = CorrelatedKind.Scalar
                                        Left = None
                                        OuterRefs = refs
                                        Depths = depths
                                    }

                            k (Expr.CorrelatedSubquery { Id = id; Run = run; Depths = depths }))
                ctx
                sel
        | Expr.Exists sel ->
            planCoreCWith
                runner
                scopes
                (fun plan ->
                    match outerRefs plan.Input scopes plan.Tree with
                    | [] ->
                        Optimizer.exec plan.Context plan.Tree plan.Input
                        >>= fun op ->
                            match Op.next op with
                            | OpStep.OpError er -> err er
                            | OpStep.OpDone -> k (Expr.Literal(Literal.Bool false))
                            | OpStep.OpRow _ -> k (Expr.Literal(Literal.Bool true))
                    | refs ->
                        let cache = correlatedCacheFor ctx scopes refs

                        let correlated () =
                            let run row =
                                memoizeCorrelated
                                    cache
                                    (fun row -> runExistsCorrelatedSubquery runner ctx scopes sel plan row)
                                    row

                            let id = System.Guid.NewGuid().ToString "N"
                            let depths = depthsOf refs

                            ctx.CorrelatedPlans.[id] <-
                                box
                                    {
                                        Statement = sel
                                        Plan = plan
                                        Kind = CorrelatedKind.Exists
                                        Left = None
                                        OuterRefs = refs
                                        Depths = depths
                                    }

                            k (Expr.CorrelatedSubquery { Id = id; Run = run; Depths = depths })

                        match tryExtractExistsCorrelation ctx.Decorrelate plan.Input scopes sel with
                        | None -> correlated ()
                        | Some(outerExpr, innerExpr, remainingWhere) ->
                            let innerSel =
                                { sel with
                                    Distinct = false
                                    Items = [ { Expression = innerExpr; Alias = None } ]
                                    Where = remainingWhere
                                    GroupBy = []
                                    Having = None
                                    OrderBy = []
                                    Limit = None
                                    Offset = None
                                    SetOperations = []
                                }

                            planCoreCWith
                                runner
                                scopes
                                (fun innerPlan ->
                                    match outerRefs innerPlan.Input scopes innerPlan.Tree with
                                    | [] when innerPlan.Header.Columns.Length = 1 ->
                                        Optimizer.exec innerPlan.Context innerPlan.Tree innerPlan.Input
                                        >>= fun op ->
                                            ValueSet.build innerPlan.Context.Budget op
                                            >>= fun set ->
                                                let membership =
                                                    {
                                                        Id = "exists:" + SubqueryKey.ofStatement sel
                                                        Contains = set.Contains
                                                        Release = fun () -> (set :> System.IDisposable).Dispose()
                                                    }

                                                let inSet = Expr.InSet(outerExpr, membership, false)

                                                k (
                                                    Expr.FuncCall(
                                                        "COALESCE",
                                                        [ inSet; Expr.Literal(Literal.Bool false) ]
                                                    )
                                                )
                                    | _ -> correlated ())
                                ctx
                                innerSel)
                ctx
                sel
        | Expr.InSubquery(left, sel, negated) ->
            planCoreCWith
                runner
                scopes
                (fun plan ->
                    if plan.Header.Columns.Length <> 1 then
                        err (singleColumnSubqueryMessage plan.Header.Columns.Length)
                    else
                        match outerRefs plan.Input scopes plan.Tree with
                        | [] ->
                            Optimizer.exec plan.Context plan.Tree plan.Input
                            >>= fun op ->
                                ValueSet.build plan.Context.Budget op
                                >>= fun set ->
                                    let membership =
                                        {
                                            Id = SubqueryKey.ofStatement sel
                                            Contains = set.Contains
                                            Release = fun () -> (set :> System.IDisposable).Dispose()
                                        }

                                    k (Expr.InSet(left, membership, negated))
                        | refs ->
                            let currentSchema =
                                match scopes with
                                | s :: _ -> s.Schema
                                | [] -> Schema.Empty

                            let resolve = Eval.prepare currentSchema [ left ]
                            let cache = correlatedCacheFor ctx scopes refs

                            let run row =
                                memoizeCorrelated
                                    cache
                                    (fun row ->
                                        runInCorrelatedSubquery
                                            runner
                                            ctx
                                            scopes
                                            sel
                                            plan
                                            (fun expr currentRow -> Eval.evalWith resolve currentRow expr)
                                            left
                                            negated
                                            row)
                                    row

                            match Eval.checkPrepared resolve with
                            | Error e -> err e
                            | Ok() ->
                                let id = System.Guid.NewGuid().ToString "N"
                                let depths = depthsOf refs

                                ctx.CorrelatedPlans.[id] <-
                                    box
                                        {
                                            Statement = sel
                                            Plan = plan
                                            Kind = CorrelatedKind.InSubquery negated
                                            Left = Some left
                                            OuterRefs = refs
                                            Depths = depths
                                        }

                                k (Expr.CorrelatedSubquery { Id = id; Run = run; Depths = depths }))
                ctx
                sel
        | other -> k other

    /// サブクエリを解決してから論理木を組んで実行する（CPS）。
    let private planSelectCWith
        (outer: OuterScope list)
        (k: (Schema * Op) -> Result<'r, DbError>)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        =
        planCoreCWith
            runner
            outer
            (fun plan ->
                Optimizer.exec plan.Context plan.Tree plan.Input
                >>= fun op -> k (plan.Header, op))
            ctx
            stmt

    /// 相関サブクエリを外側行ごとに再計画して実行する。
    /// 外側参照を値へ置換した文を渡すので、ここから先は通常のサブクエリ解決と同じ経路を通る。
    /// <remarks>
    /// 入れ子の相関サブクエリも同じ手順で実行するため、自分自身を runner として
    /// 計画関数 `planSelectCWith` に渡す必要があり `let rec` にしている。
    /// 実際の再帰呼び出しは `Run` の末尾位置で起きるので、外側行が増えてもフレームは積み上がらない。
    /// </remarks>
    let rec private runSubquery (outer: OuterScope list) (ctx: ExecContext) (stmt: SelectStatement) =
        runSubquery |> planSelectCWith outer ret ctx stmt

    /// DML（INSERT / UPDATE / DELETE）の式に含まれるサブクエリを解決する。
    /// `schema` は行ごとに評価するときの対象行のスキーマ
    /// （INSERT のように行がない文は `Schema.empty`）。
    let resolveDmlExprWith (schema: Schema) (ctx: ExecContext) =
        resolveExprC
            runSubquery
            [
                {
                    Schema = schema
                    Row = None
                    Stable = false
                }
            ]
            ret
            ctx

    /// DML の式に含まれるサブクエリを解決する（対象行のスキーマなし）。
    let resolveDmlExpr = resolveDmlExprWith Schema.Empty

    /// 外側スコープなしで SELECT を計画・実行する（CPS）。
    let private planSelectC (k: (Schema * Op) -> Result<'r, DbError>) (ctx: ExecContext) (stmt: SelectStatement) =
        runSubquery |> planSelectCWith [] k ctx stmt

    /// SELECT 文を計画・実行して、結果（列名 + 未消費の Op）を返す。
    /// 行の配列化は呼び出し側（Engine）で行う。
    let runSelect =
        planSelectC (fun (schema, op) -> ret (schema.Columns |> Array.map (fun c -> c.Name), op))

    /// EXPLAIN 用に SELECT の論理計画だけを組み立てる（実行はしない）。
    /// サブクエリは計画時に解決するため、実際に評価されるものがある
    /// （通常の SELECT と同じ計画経路を通る）。
    let explainSelect (ctx: ExecContext) (stmt: SelectStatement) =
        planCoreCWith runSubquery [] ret ctx stmt
