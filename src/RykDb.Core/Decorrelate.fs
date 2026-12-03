// ===========================================================================
// Decorrelate — 相関サブクエリのセミ/アンチ・マーク結合への書き換え。
// ===========================================================================

namespace RykDb.Core

/// 相関サブクエリの種類（後段のdecorrelation用）。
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
        /// 相関INは左辺の式をメタデータへ移す（`CorrelatedSubquery` は左辺を持たない）。
        Left: Expr option
        /// 外側参照のスコープ位置（0 = 直近の外側）。
        OuterRefs: int list
        /// 1始まりの依存深さ。
        Depths: int list
    }

/// 論理木の後段decorrelationパス。
/// `Filter` の述語に現れる相関 `EXISTS` / `NOT EXISTS` を
/// セミ結合 / アンチ結合（右は派生テーブル）へ置き換える。

module internal Decorrelate =
    /// 式の葉1つがスキーマで解決できるか。
    let private exprResolvableLeaf (schema: Schema) =
        function
        | Expr.Column c -> Schema.resolve c schema |> Result.isOk
        | Expr.Name n -> Schema.resolve { Qualifier = None; Name = n } schema |> Result.isOk
        | _ -> true

    /// 式の列参照がスキーマで解決できるか。
    let private exprResolvable (schema: Schema) (e: Expr) =
        Expr.fold (fun ok x -> ok && exprResolvableLeaf schema x) true e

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
    /// 集約の(GROUP BY, 集約呼び出し)と、集約へ入る木を返す。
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
        OutputSchema.outputOf ctx inSchema tree

    /// プランから `Project` / `Sort` / `Distinct` を剥がし、子とその出力スキーマを返す。
    let private peeledPlanOf (plan: PlannedQuery) =
        match peelNode [] plan.Tree with
        | Some(whereOpt, child, wrappers) -> Some(whereOpt, child, wrappers, outputOfTree plan.Context plan.Input child)
        | None -> None

    /// 式の列参照のスコープ（decorrelation用）。
    type private ExprSide =
        | ExprInner
        | ExprOuter

    /// 式の列参照を集める。
    let private columnRefsOf (e: Expr) =
        Expr.fold
            (fun acc x ->
                match x with
                | Expr.Column c -> c :: acc
                | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                | _ -> acc)
            []
            e

    /// 列参照が内側スキーマで解決できるか。
    let private innerHitOf (inner: Schema) (r: ColumnRef) = Schema.resolve r inner |> Result.isOk

    /// 列参照が外側スキーマだけで解決できるか。
    let private outerHitOf (inner: Schema) (outer: Schema) (r: ColumnRef) =
        not (innerHitOf inner r) && Schema.resolve r outer |> Result.isOk

    /// 列参照の集合から内側 / 外側を判定する。
    let private sideOfRefs (inner: Schema) (outer: Schema) (refs: ColumnRef list) =
        match refs with
        | [] -> Some ExprInner
        | _ when refs |> List.forall (innerHitOf inner) -> Some ExprInner
        | _ when refs |> List.forall (outerHitOf inner outer) -> Some ExprOuter
        | _ -> None

    /// 式が内側だけ / 外側だけを参照するかを判定する。
    /// 定数式は内側（内側のFilterに残してよい）。
    /// サブクエリを含む式と混在する式は対象外。
    let private sideOf (inner: Schema) (outer: Schema) (e: Expr) =
        if Expr.hasAnySubquery e then
            None
        else
            sideOfRefs inner outer (columnRefsOf e)

    /// EXISTSの結合述語が安全か。
    let private existsOnValid
        (leftSchema: Schema)
        (childSchema: Schema)
        (child: Logical)
        (wrappers: Expr list)
        (on: Expr)
        =
        not (Expr.hasAnySubquery on)
        && treeResolvable childSchema child
        && wrappers |> List.forall (exprResolvable childSchema)
        && exprResolvable (Schema.concat leftSchema childSchema) on

    /// EXISTS のメタデータから結合素材を作る。
    let private existsSourceFromInfo (leftSchema: Schema) (info: CorrelatedPlanInfo) =
        match info.Kind, info.Depths with
        | CorrelatedKind.Exists, [ 1 ] ->
            let plan = info.Plan

            match peeledPlanOf plan with
            | Some(Some on, child, wrappers, childSchema) ->
                if existsOnValid leftSchema childSchema child wrappers on then
                    Some(on, derivedRightOf plan child childSchema)
                else
                    None
            | _ -> None
        | _ -> None

    /// 相関EXISTSのメタデータから、セミ/アンチ結合の(述語, 右の計画)を作る。
    /// 内側の木から最上位のFilterを剥がし、その述語を結合述語にする。
    let private semiExistsSourceOf (ctx: ExecContext) (leftSchema: Schema) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) -> existsSourceFromInfo leftSchema info
        | _ -> None

    /// 相関INのONが解決できるか。
    let private inOnResolvable (leftSchema: Schema) (childSchema: Schema) (on: Expr option) =
        match on with
        | Some on -> exprResolvable (Schema.concat leftSchema childSchema) on
        | None -> false

    /// 相関INの結合述語が安全か（サブクエリ残り・木・列解決）。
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
        && inOnResolvable leftSchema childSchema on

    /// 相関INの結合述語（内側 WHERE + 左辺 = 内側キー）。
    let private inOnOf (leftExpr: Expr) (innerKey: Expr) (whereConjuncts: Expr list) =
        Predicate.joinConjuncts (whereConjuncts @ [ Expr.Binary(BinaryOp.Eq, leftExpr, innerKey) ])

    /// 剥がした計画から正の相関INの結合素材を作る。
    let private inSourceFromPeeled
        (leftSchema: Schema)
        (leftExpr: Expr)
        (plan: PlannedQuery)
        (whereOpt: Expr option)
        (child: Logical)
        (innerKey: Expr)
        (childSchema: Schema)
        =
        let whereConjuncts =
            match whereOpt with
            | None -> []
            | Some w -> Predicate.splitConjuncts w

        let on = inOnOf leftExpr innerKey whereConjuncts

        if inCorrelationValid childSchema leftSchema child innerKey leftExpr whereConjuncts on then
            on |> Option.map (fun on -> on, derivedRightOf plan child childSchema)
        else
            None

    /// 正の相関INのメタデータから結合素材を作る。
    let private inSourceFromInfo (leftSchema: Schema) (info: CorrelatedPlanInfo) =
        match info.Kind, info.Depths, info.Left with
        | CorrelatedKind.InSubquery false, [ 1 ], Some leftExpr ->
            let plan = info.Plan

            match peeledPlanOf plan with
            | Some(whereOpt, child, [ innerKey ], childSchema) ->
                inSourceFromPeeled leftSchema leftExpr plan whereOpt child innerKey childSchema
            | _ -> None
        | _ -> None

    /// 正の相関INのメタデータから、セミ結合の(述語, 右の計画)を作る。
    /// 内側の投影1列と左辺の等値、内側のWHEREを結合述語にする。
    /// `NOT IN` はNULLの三値論理が変わるので対象外（Applyに残す）。
    let private semiInSourceOf (ctx: ExecContext) (leftSchema: Schema) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) -> inSourceFromInfo leftSchema info
        | _ -> None

    /// NOT INのNULL-aware結合述語（v IS NULL OR u.x IS NULL OR v = u.x）。
    let private nullAwareOnOf (leftExpr: Expr) (innerExpr: Expr) =
        Expr.Binary(
            BinaryOp.Or,
            Expr.Binary(BinaryOp.Or, Expr.IsNull(leftExpr, false), Expr.IsNull(innerExpr, false)),
            Expr.Binary(BinaryOp.Eq, leftExpr, innerExpr)
        )

    /// 相関NOT INのメタデータから、NULL-awareアンチ結合の(述語, 右の計画)を作る。
    /// <remarks>
    /// 外側行 t・左辺 v・内側の集合 S = { u.x : 内側 WHERE(t) } に対して、
    /// `v NOT IN S` がTRUE（行を残す）になるのは
    /// 「tはNULLではなく、Sが空」または「tはNULLではなく、SにNULLが無く、vがSに無い」とき。
    /// アンチ結合は「ONがTRUEになる内側行が1つも無い」ときに行を残すので、
    /// ONを `内側 WHERE AND (v IS NULL OR u.x IS NULL OR v = u.x)` にすると意味が一致する。
    ///   * vがNULLでSが空でない → 先頭の内側行でONがTRUEになり落ちる（UNKNOWN）。
    ///   * SにNULLがある → その行でONがTRUEになり落ちる（UNKNOWNまたはFALSE）。
    ///   * vがSにある → 一致で落ちる（FALSE）。
    /// 内側の相関がNULLのときは内側WHEREがUNKNOWNになりSが空になるので、
    /// ハッシュ結合がNULLキーを一致させない性質とそのまま揃う。
    /// </remarks>
    /// 剥がした計画から相関NOT INの結合素材を作る。
    let private antiInSourceFromPeeled
        (leftSchema: Schema)
        (leftExpr: Expr)
        (plan: PlannedQuery)
        (whereOpt: Expr option)
        (child: Logical)
        (innerExpr: Expr)
        (childSchema: Schema)
        =
        let whereConjuncts =
            match whereOpt with
            | None -> []
            | Some w -> Predicate.splitConjuncts w

        let nullAware = nullAwareOnOf leftExpr innerExpr

        let on = Predicate.joinConjuncts (whereConjuncts @ [ nullAware ])

        if inCorrelationValid childSchema leftSchema child innerExpr leftExpr whereConjuncts on then
            on |> Option.map (fun on -> on, derivedRightOf plan child childSchema)
        else
            None

    /// 相関NOT INのメタデータから結合素材を作る。
    let private antiInSourceFromInfo (leftSchema: Schema) (negated: bool) (info: CorrelatedPlanInfo) =
        match info.Kind, info.Depths, info.Left with
        | CorrelatedKind.InSubquery n, [ 1 ], Some leftExpr when n = negated ->
            let plan = info.Plan

            match peeledPlanOf plan with
            | Some(whereOpt, child, [ innerExpr ], childSchema) ->
                antiInSourceFromPeeled leftSchema leftExpr plan whereOpt child innerExpr childSchema
            | _ -> None
        | _ -> None

    let private antiInSourceOf (ctx: ExecContext) (leftSchema: Schema) (negated: bool) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) -> antiInSourceFromInfo leftSchema negated info
        | _ -> None

    /// SUMの結果型。
    let private sumResultType (argType: DataType option) =
        match argType with
        | Some DataType.Real -> Some DataType.Real
        | Some DataType.Integer
        | Some DataType.Decimal -> Some DataType.Decimal
        | _ -> None

    /// 集約結果の型（分かる範囲で）。
    /// 結合キーの型判定に使う。
    let private aggregateResultType (argType: DataType option) =
        function
        | AggFunc.Count -> Some DataType.Integer
        | AggFunc.Avg -> Some DataType.Real
        | AggFunc.Sum -> sumResultType argType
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

    /// スカラー相関集約として扱える文か
    /// （GROUP BY / HAVING / LIMIT / OFFSET / 集合演算 / DISTINCT を持たない）。
    let private isPlainScalarAggregate (stmt: SelectStatement) =
        stmt.GroupBy.IsEmpty
        && stmt.Having.IsNone
        && stmt.Limit.IsNone
        && stmt.Offset.IsNone
        && stmt.SetOperations.IsEmpty
        && not stmt.Distinct

    /// 連言1つから「内側キー = 外側式」の等値対を取り出す。
    let private correlationPairOf (childSchema: Schema) (leftSchema: Schema) (c: Expr) =
        match c with
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match sideOf childSchema leftSchema a, sideOf childSchema leftSchema b with
            | Some ExprInner, Some ExprOuter -> Some(a, b)
            | Some ExprOuter, Some ExprInner -> Some(b, a)
            | _ -> None
        | _ -> None

    /// 連言から「内側キー = 外側式」の等値対を集める。
    let private correlationPairsOf (childSchema: Schema) (leftSchema: Schema) (conjuncts: Expr list) =
        conjuncts
        |> List.indexed
        |> List.choose (fun (i, c) -> correlationPairOf childSchema leftSchema c |> Option.map (fun (a, b) -> i, a, b))

    /// 指定位置を除いた連言。
    let private othersOf (skip: int) (conjuncts: Expr list) =
        conjuncts
        |> List.indexed
        |> List.choose (fun (j, c) -> if j = skip then None else Some c)

    /// 連言から「内側キー = 外側式」の等値1つと、残りの連言を取り出す。
    let private scalarCorrelationOf (childSchema: Schema) (leftSchema: Schema) (conjuncts: Expr list) =
        let correlations = correlationPairsOf childSchema leftSchema conjuncts

        match correlations with
        | [ i, innerKey, outerKey ] -> Some(innerKey, outerKey, othersOf i conjuncts)
        | _ -> None

    /// スカラー相関集約の相関キー列。
    let private corrKeyColumn (slot: int) (childSchema: Schema) (innerKey: Expr) =
        {
            Name = sprintf "__corr%d_key" slot
            Qualifier = None
            DataType = columnTypeOf childSchema innerKey
        }

    /// スカラー相関集約の集約値列。
    let private corrValColumn (slot: int) (childSchema: Schema) (arg: Expr) (f: AggFunc) =
        {
            Name = sprintf "__corr%d_val" slot
            Qualifier = None
            DataType = aggregateResultType (columnTypeOf childSchema arg) f
        }

    /// スカラー相関集約の右側（相関キー列 + 集約値列）のスキーマ。
    let private scalarAggregateSchema (slot: int) (childSchema: Schema) (innerKey: Expr) (arg: Expr) (f: AggFunc) =
        { Schema.Empty with
            Columns =
                [|
                    corrKeyColumn slot childSchema innerKey
                    corrValColumn slot childSchema arg f
                |]
        }

    /// スカラー相関集約の置換式。
    /// COUNTは一致する行が無いときに0へ揃える。
    let private scalarReplacement (f: AggFunc) (valueRef: Expr) =
        match f with
        | AggFunc.Count -> Expr.FuncCall("COALESCE", [ valueRef; Expr.Literal(Literal.Int 0L) ])
        | _ -> valueRef

    /// 残り述語を内側の木へFilterとして足す。
    let private innerTreeOf (others: Expr list) (child: Logical) =
        match Predicate.joinConjuncts others with
        | None -> child
        | Some p -> Logical.Filter(p, child)

    /// スカラー相関集約の右の計画（GROUP BY相関キー + 集約値列）を作る。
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
        let innerTree = innerTreeOf others child
        let aggNode = Logical.Aggregate([ innerKey ], [ aggSpec ], innerTree)
        derivedRightOf plan aggNode output

    /// 残り述語がすべて内側か。
    let private othersInnerOf (childSchema: Schema) (leftSchema: Schema) (others: Expr list) =
        others
        |> List.forall (fun c -> sideOf childSchema leftSchema c = Some ExprInner)

    /// 集約引数の側（STARは内側）。
    let private argSideOf (childSchema: Schema) (leftSchema: Schema) (arg: Expr) =
        match arg with
        | Expr.Star -> Some ExprInner
        | _ -> sideOf childSchema leftSchema arg

    /// スカラー相関集約の置換が安全か
    /// （残り述語・集約引数・木・外側キーが解決できるか）。
    let private scalarCorrelationValid
        (childSchema: Schema)
        (leftSchema: Schema)
        (child: Logical)
        (arg: Expr)
        (outerKey: Expr)
        (others: Expr list)
        =
        othersInnerOf childSchema leftSchema others
        && argSideOf childSchema leftSchema arg = Some ExprInner
        && treeResolvable childSchema child
        && exprResolvable leftSchema outerKey

    /// スカラー相関集約の ON と値列参照を作る。
    let private scalarRefsOf (slot: int) (outerKey: Expr) =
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

        Expr.Binary(BinaryOp.Eq, outerKey, keyRef), valueRef

    /// 剥がした計画からスカラー相関集約の置換素材を作る。
    let private scalarSourceFromPeeled
        (leftSchema: Schema)
        (slot: int)
        (plan: PlannedQuery)
        (whereOpt: Expr option)
        (child: Logical)
        (f: AggFunc)
        (star: bool)
        (distinct: bool)
        (arg: Expr)
        =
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
                    scalarAggregateRight plan slot childSchema child innerKey others (f, star, distinct, arg)

                let on, valueRef = scalarRefsOf slot outerKey

                Some(on, right, scalarReplacement f valueRef)

    /// スカラー相関集約の計画から置換素材を作る。
    let private scalarSourceFromPlan (leftSchema: Schema) (slot: int) (plan: PlannedQuery) =
        match peelToAggregate plan.Tree with
        | Some([], [ f, star, distinct, arg ], aggChild) ->
            match peelNode [] aggChild with
            | Some(whereOpt, child, wrappers) when wrappers.IsEmpty ->
                scalarSourceFromPeeled leftSchema slot plan whereOpt child f star distinct arg
            | _ -> None
        | _ -> None

    /// スカラー相関集約から、(結合述語, 右の計画, 集約値の置換式)を作る。
    /// 対象は `GROUP BY` / `HAVING` / `LIMIT` / `OFFSET` / 集合演算 / `DISTINCT` を持たず、
    /// 投影が単一の集約呼び出しで、相関が1つの等値だけの形。
    /// 集約のGROUP BYは相関キーなので、合致するグループは高々1つ
    /// （スカラーサブクエリの「2行以上でエラー」は起こらない）。
    let private scalarSourceOf (ctx: ExecContext) (leftSchema: Schema) (id: string) (slot: int) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths with
            | CorrelatedKind.Scalar, [ 1 ] when isPlainScalarAggregate info.Statement ->
                scalarSourceFromPlan leftSchema slot info.Plan
            | _ -> None
        | _ -> None

    /// 式の葉にある相関サブクエリのIdを出現順に集める。
    let private leafIdsOf (e: Expr) =
        Expr.fold
            (fun acc x ->
                match x with
                | Expr.CorrelatedSubquery info -> info.Id :: acc
                | _ -> acc)
            []
            e
        |> List.rev

    /// 式の葉にある相関サブクエリのIdを出現順に集める（重複は除く）。
    let private correlatedLeafIds = List.collect leafIdsOf >> List.distinct

    /// 式の中の相関サブクエリ1つを、木へ足すノードと置換式の組にする。
    type private SubquerySource =
        {
            /// 積み上げ中の木の上へノードを1つ足す。
            Apply: Logical -> Logical
            /// サブクエリの式を置き換える式。
            Replacement: Expr
        }

    /// マーク結合の右側（内側の計画）を子ノードから組み立てる。
    let private markRightOf (info: CorrelatedPlanInfo) (child: Logical) (childSchema: Schema) =
        derivedRightOf info.Plan child childSchema

    /// マーク結合のWHERE述語（Filterが無ければTRUE）。
    let private markWhereOnOf (whereOpt: Expr option) =
        match whereOpt with
        | None -> Expr.Literal(Literal.Bool true)
        | Some w -> w

    /// `EXISTS` のマーク結合素材。
    /// EXISTS のマーク結合素材が安全か。
    let private markExistsValid
        (leftSchema: Schema)
        (childSchema: Schema)
        (child: Logical)
        (wrappers: Expr list)
        (whereOn: Expr)
        =
        not (Expr.hasAnySubquery whereOn)
        && treeResolvable childSchema child
        && wrappers |> List.forall (exprResolvable childSchema)
        && exprResolvable (Schema.concat leftSchema childSchema) whereOn

    /// `EXISTS` のマーク結合素材。キー等値とNULL条件は持たない（2値）。
    let private markExistsSourceOf (leftSchema: Schema) (slot: int) (info: CorrelatedPlanInfo) =
        match peeledPlanOf info.Plan with
        | Some(whereOpt, child, wrappers, childSchema) ->
            let whereOn = markWhereOnOf whereOpt

            if markExistsValid leftSchema childSchema child wrappers whereOn then
                Some(sprintf "__mark%d" slot, whereOn, None, None, markRightOf info child childSchema)
            else
                None
        | _ -> None

    /// `IN` のマーク結合述語（キー等値とNULL条件）。
    let private markInPredicatesOf (leftExpr: Expr) (innerKey: Expr) =
        Expr.Binary(BinaryOp.Eq, leftExpr, innerKey),
        Expr.Binary(BinaryOp.Or, Expr.IsNull(innerKey, false), Expr.IsNull(leftExpr, false))

    /// IN のマーク結合素材が安全か。
    let private markInValid
        (leftSchema: Schema)
        (childSchema: Schema)
        (child: Logical)
        (innerKey: Expr)
        (leftExpr: Expr)
        (whereConjuncts: Expr list)
        (whereOn: Expr)
        (keyOn: Expr)
        (nullKey: Expr)
        =
        let joined = Schema.concat leftSchema childSchema

        not (Expr.hasAnySubquery innerKey)
        && not (whereConjuncts |> List.exists Expr.hasAnySubquery)
        && treeResolvable childSchema child
        && exprResolvable childSchema innerKey
        && exprResolvable leftSchema leftExpr
        && exprResolvable joined whereOn
        && exprResolvable joined keyOn
        && exprResolvable joined nullKey

    /// 剥がした計画から IN のマーク結合素材を作る。
    let private markInSourceFromPeeled
        (leftSchema: Schema)
        (slot: int)
        (info: CorrelatedPlanInfo)
        (leftExpr: Expr)
        (whereOpt: Expr option)
        (child: Logical)
        (innerKey: Expr)
        (childSchema: Schema)
        =
        let whereOn = markWhereOnOf whereOpt

        let whereConjuncts =
            match whereOpt with
            | None -> []
            | Some w -> Predicate.splitConjuncts w

        let keyOn, nullKey = markInPredicatesOf leftExpr innerKey

        if markInValid leftSchema childSchema child innerKey leftExpr whereConjuncts whereOn keyOn nullKey then
            Some(sprintf "__mark%d" slot, whereOn, keyOn |> Some, nullKey |> Some, markRightOf info child childSchema)
        else
            None

    /// `IN` のマーク結合素材。
    /// キー等値とNULL条件を持つ（3値）。
    let private markInSourceOf (leftSchema: Schema) (slot: int) (info: CorrelatedPlanInfo) =
        match info.Left, peeledPlanOf info.Plan with
        | Some leftExpr, Some(whereOpt, child, [ innerKey ], childSchema) ->
            markInSourceFromPeeled leftSchema slot info leftExpr whereOpt child innerKey childSchema
        | _ -> None

    /// マーク結合の素材(マーカー名, WHERE, キー等値, NULL条件, 右の計画)。
    /// `EXISTS` はキー等値とNULL条件を持たない（2値）、`IN` は持つ（3値）。
    let private markSourceOf (ctx: ExecContext) (leftSchema: Schema) (slot: int) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths with
            | CorrelatedKind.Exists, [ 1 ] -> markExistsSourceOf leftSchema slot info
            | CorrelatedKind.InSubquery _, [ 1 ] -> markInSourceOf leftSchema slot info
            | _ -> None
        | _ -> None

    /// LeftJoin を木へ足す関数。
    let private scalarApply (ctx: ExecContext) (on: Expr) (right: PlannedQuery) =
        fun tree ->
            let joined = Logical.Join(JoinKind.Left, "__corr", on, tree, Logical.Derived right)
            ctx.Origins.[box joined] <- "SCALAR->LEFT"
            joined

    /// スカラー集約の置換素材をSubquerySourceへ変換する。
    let private scalarSubquerySource (ctx: ExecContext) (on: Expr) (right: PlannedQuery) (value: Expr) =
        {
            Apply = scalarApply ctx on right
            Replacement = value
        }

    /// 相関INが否定されているか。
    let private isNegatedIn (ctx: ExecContext) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind with
            | CorrelatedKind.InSubquery n -> n
            | _ -> false
        | _ -> false

    /// マーカー列の置換式（否定なら NOT）。
    let private markReplacement (markerColumn: Expr) (negated: bool) =
        if negated then
            Expr.Unary(UnaryOp.Not, markerColumn)
        else
            markerColumn

    /// マーク結合を木へ足す関数。
    let private markApply
        (ctx: ExecContext)
        (markerName: string)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (right: PlannedQuery)
        =
        fun tree ->
            let joined =
                Logical.MarkJoin(markerName, whereOn, keyOn, nullKey, tree, Logical.Derived right)

            ctx.Origins.[box joined] <- "EXISTS/IN->MARK"
            joined

    /// マーク結合の置換素材をSubquerySourceへ変換する。
    let private markSubquerySource
        (ctx: ExecContext)
        (id: string)
        (markerName: string)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (right: PlannedQuery)
        =
        let markerColumn: Expr = Expr.Column { Qualifier = None; Name = markerName }
        let replacement = markReplacement markerColumn (isNegatedIn ctx id)

        {
            Apply = markApply ctx markerName whereOn keyOn nullKey right
            Replacement = replacement
        }

    /// 相関サブクエリ1つを、木へ足すノードと置換式の組にする。
    /// スカラー集約はLeftJoin + 値列、`EXISTS` / `IN` はマーク結合 + マーカー列。
    let private subquerySourceOf (ctx: ExecContext) (leftSchema: Schema) (slot: int) (id: string) =
        match scalarSourceOf ctx leftSchema id slot with
        | Some(on, right, value) -> Some(scalarSubquerySource ctx on right value)
        | None ->
            markSourceOf ctx leftSchema slot id
            |> Option.map (fun (markerName, whereOn, keyOn, nullKey, right) ->
                markSubquerySource ctx id markerName whereOn keyOn nullKey right)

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
    /// 戻り値は(ノードを積んだ木, 置換後の式)。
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

    /// 正の相関サブクエリからセミ結合素材を作る。
    let private semiJoinCandidate (ctx: ExecContext) (leftSchema: Schema) (id: string) =
        match semiExistsSourceOf ctx leftSchema id with
        | Some(on, right) -> Some(false, on, right, "EXISTS->SEMI")
        | None ->
            semiInSourceOf ctx leftSchema id
            |> Option.map (fun (on, right) -> false, on, right, "IN->SEMI")

    /// 反転した相関サブクエリからアンチ結合素材を作る。
    let private antiJoinCandidate (ctx: ExecContext) (leftSchema: Schema) (id: string) =
        match semiExistsSourceOf ctx leftSchema id with
        | Some(on, right) -> Some(true, on, right, "NOT-EXISTS->ANTI")
        | None ->
            antiInSourceOf ctx leftSchema false id
            |> Option.map (fun (on, right) -> true, on, right, "NOT-IN->ANTI")

    /// 述語のconjunct1つをセミ/アンチ結合へ置き換える候補に変換する。
    /// 相関サブクエリは種類をメタデータで見分ける（式の形だけでは区別できない）。
    let private conjunctJoin (ctx: ExecContext) (leftSchema: Schema) =
        function
        | Expr.CorrelatedSubquery info ->
            match semiJoinCandidate ctx leftSchema info.Id with
            | Some _ as candidate -> candidate
            | None ->
                antiInSourceOf ctx leftSchema true info.Id
                |> Option.map (fun (on, right) -> true, on, right, "NOT-IN->ANTI")
        | Expr.Unary(UnaryOp.Not, Expr.CorrelatedSubquery info) -> antiJoinCandidate ctx leftSchema info.Id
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

    /// 式1つを子の出力スキーマで書き換える（対象が無ければ元の式のまま）。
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

    /// 木を辿り、`Filter` の述語から相関EXISTSをセミ/アンチ結合へ置き換える（CPS）。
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

    /// 論理木の相関EXISTSをセミ/アンチ結合へ置き換える。
    let rewrite (ctx: ExecContext) (input: Schema) (tree: Logical) =
        if not ctx.Decorrelate then
            ret tree
        else
            rewriteNode ctx input ret tree

    /// 連言1つから結合素材を取り出す。
    let private collectOne (ctx: ExecContext) (leftSchema: Schema) (c: Expr) =
        match conjunctJoin ctx leftSchema c with
        | Some(isAnti, on, right, _) -> Some(isAnti, on, right)
        | None -> None

    /// 連言から結合素材を取り出し、残りの連言を返す。
    let private collectSources (ctx: ExecContext) (leftSchema: Schema) (pred: Expr) =
        let sources, remaining =
            pred
            |> Predicate.splitConjuncts
            |> List.fold
                (fun (sources, remaining) c ->
                    match collectOne ctx leftSchema c with
                    | Some source -> source :: sources, remaining
                    | None -> sources, c :: remaining)
                ([], [])

        Predicate.joinConjuncts (List.rev remaining), List.rev sources

    /// 述語の連言のうち、相関 `EXISTS` / `IN` をセミ/アンチ結合へ置き換えられるものを取り出す。
    /// 返り値は「絞り込みに使わなかった連言（残りの `WHERE`）」と、結合の素材（反転・ON・右の計画）のリスト。
    /// 取り出した連言は結合の結果と厳密に一致するので、再評価から外せる。
    let candidateSourcesFor (ctx: ExecContext) (leftSchema: Schema) (pred: Expr) =
        if not ctx.Decorrelate then
            Some pred, []
        else
            collectSources ctx leftSchema pred
