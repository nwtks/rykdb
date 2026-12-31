// ===========================================================================
// DecorrelateScalar — スカラー相関集約をLeftJoin + Aggregateの素材へ変換する。
// 依存: AggFunc / DataType / DecorrelateTypes / Expr / Logical / OutputSchema / Predicate / Schema
// ===========================================================================

namespace RykDb.Core

module internal DecorrelateScalar =
    /// 式の列参照のスコープ（decorrelation用）。
    type private ExprSide =
        | ExprInner
        | ExprOuter

    /// 列参照が内側スキーマで解決できるか。
    let private innerHitOf (inner: Schema) (r: ColumnRef) = Schema.resolve r inner |> Result.isOk

    /// 列参照が外側スキーマだけで解決できるか。
    let private outerHitOf (inner: Schema) (outer: Schema) (r: ColumnRef) =
        not (innerHitOf inner r) && Schema.resolve r outer |> Result.isOk

    /// 列参照の集合から内側 / 外側を判定する。
    let private sideOfRefs (inner: Schema) (outer: Schema) =
        function
        | [] -> Some ExprInner
        | refs when refs |> List.forall (innerHitOf inner) -> Some ExprInner
        | refs when refs |> List.forall (outerHitOf inner outer) -> Some ExprOuter
        | _ -> None

    /// 式が内側だけ / 外側だけを参照するかを判定する。
    /// 定数式は内側（内側のFilterに残してよい）。
    /// サブクエリを含む式と混在する式は対象外。
    let private sideOf (inner: Schema) (outer: Schema) (e: Expr) =
        if Expr.hasAnySubquery e then
            None
        else
            sideOfRefs inner outer (Expr.columnRefsWithNames e)

    /// SUMの結果型。
    let private sumResultType =
        function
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
    /// （GROUP BY / HAVING / LIMIT / OFFSET / 集合演算 / DISTINCTを持たない）。
    let private isPlainScalarAggregate (stmt: SelectStatement) =
        stmt.GroupBy.IsEmpty
        && stmt.Having.IsNone
        && stmt.Limit.IsNone
        && stmt.Offset.IsNone
        && stmt.SetOperations.IsEmpty
        && not stmt.Distinct

    /// 連言1つから「内側キー = 外側式」の等値対を取り出す。
    let private correlationPairOf (childSchema: Schema) (leftSchema: Schema) =
        function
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
    /// 修飾子を付けて、結合の選択性見積りが「未修飾の列」として
    /// 直積に落とさないようにする（外側のキー側の NDV は使える）。
    let private corrKeyColumn (slot: int) (childSchema: Schema) (innerKey: Expr) =
        {
            Name = DecorrelateTypes.scalarKeyColumnName slot
            Qualifier = Some DecorrelateTypes.ScalarPrefix
            DataType = columnTypeOf childSchema innerKey
        }

    /// スカラー相関集約の集約値列。
    let private corrValColumn (slot: int) (childSchema: Schema) (arg: Expr) (f: AggFunc) =
        {
            Name = DecorrelateTypes.scalarValueColumnName slot
            Qualifier = Some DecorrelateTypes.ScalarPrefix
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
        DecorrelateTypes.derivedRightOf plan aggNode output

    /// 残り述語がすべて内側か。
    let private othersInnerOf (childSchema: Schema) (leftSchema: Schema) (others: Expr list) =
        others
        |> List.forall (fun c -> sideOf childSchema leftSchema c = Some ExprInner)

    /// 集約引数の側（STARは内側）。
    let private argSideOf (childSchema: Schema) (leftSchema: Schema) =
        function
        | Expr.Star -> Some ExprInner
        | arg -> sideOf childSchema leftSchema arg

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
        && DecorrelateTypes.treeResolvable childSchema child
        && DecorrelateTypes.exprResolvable leftSchema outerKey

    /// スカラー相関集約のONと値列参照を作る。
    let private scalarRefsOf (slot: int) (outerKey: Expr) =
        let keyRef =
            Expr.Column
                {
                    Qualifier = Some DecorrelateTypes.ScalarPrefix
                    Name = DecorrelateTypes.scalarKeyColumnName slot
                }

        let valueRef =
            Expr.Column
                {
                    Qualifier = Some DecorrelateTypes.ScalarPrefix
                    Name = DecorrelateTypes.scalarValueColumnName slot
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
        let childSchema = OutputSchema.outputOf plan.Context plan.Input child

        let conjuncts =
            match whereOpt with
            | Some w -> Predicate.splitConjuncts w
            | None -> []

        scalarCorrelationOf childSchema leftSchema conjuncts
        |> Option.bind (fun (innerKey, outerKey, others) ->
            if not (scalarCorrelationValid childSchema leftSchema child arg outerKey others) then
                None
            else
                let right =
                    scalarAggregateRight plan slot childSchema child innerKey others (f, star, distinct, arg)

                let on, valueRef = scalarRefsOf slot outerKey
                Some(on, right, scalarReplacement f valueRef))

    /// スカラー相関集約の計画から置換素材を作る。
    let private scalarSourceFromPlan (leftSchema: Schema) (slot: int) (plan: PlannedQuery) =
        match DecorrelateTypes.peelToAggregate plan.Tree with
        | Some([], [ f, star, distinct, arg ], aggChild) ->
            match DecorrelateTypes.peelNode [] aggChild with
            | Some(whereOpt, child, wrappers) when wrappers.IsEmpty ->
                scalarSourceFromPeeled leftSchema slot plan whereOpt child f star distinct arg
            | _ -> None
        | _ -> None

    /// スカラー相関集約から、(結合述語, 右の計画, 集約値の置換式)を作る。
    /// 対象は `GROUP BY` / `HAVING` / `LIMIT` / `OFFSET` / 集合演算 / `DISTINCT` を持たず、
    /// 投影が単一の集約呼び出しで、相関が1つの等値だけの形。
    /// 集約のGROUP BYは相関キーなので、合致するグループは高々1つ
    /// （スカラーサブクエリの「2行以上でエラー」は起こらない）。
    let scalarSourceOf (ctx: ExecContext) (leftSchema: Schema) (id: string) (slot: int) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths with
            | CorrelatedKind.Scalar, [ 1 ] when isPlainScalarAggregate info.Statement ->
                scalarSourceFromPlan leftSchema slot info.Plan
            | _ -> None
        | false, _ -> None
        | _ -> None
