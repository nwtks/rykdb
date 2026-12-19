// ===========================================================================
// DecorrelateShared — 相関サブクエリのメタデータと、書き換えで共有する式・木の解析。
// 依存: Expr / Logical / OutputSchema / Schema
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

/// 式の列参照のスコープ（decorrelation用）。
[<RequireQualifiedAccess>]
type internal ExprSide =
    | ExprInner
    | ExprOuter

module internal DecorrelateTypes =
    /// スカラー相関のLEFT JOIN別名と生成列名の接頭辞。
    [<Literal>]
    let ScalarPrefix = "__corr"

    /// スカラー相関集約の相関キー列名。
    let scalarKeyColumnName (slot: int) = sprintf "%s%d_key" ScalarPrefix slot

    /// スカラー相関集約の値列名。
    let scalarValueColumnName (slot: int) = sprintf "%s%d_val" ScalarPrefix slot

    /// 式の葉1つがスキーマで解決できるか。
    let private exprResolvableLeaf (schema: Schema) =
        function
        | Expr.Column c -> Schema.resolve c schema |> Result.isOk
        | Expr.Name n -> Schema.resolve { Qualifier = None; Name = n } schema |> Result.isOk
        | _ -> true

    /// 式の列参照がスキーマで解決できるか。
    let exprResolvable (schema: Schema) (e: Expr) =
        Expr.fold (fun ok x -> ok && exprResolvableLeaf schema x) true e

    /// 論理木の式が外側参照を持たないかを末尾再帰で検査する。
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
    let treeResolvable (schema: Schema) (tree: Logical) = treeResolvableLoop schema [ tree ]

    /// 集約サブクエリの木から `Project` / `Sort` / `Distinct` を剥がして集約ノードを取り出す。
    /// 集約の(GROUP BY, 集約呼び出し)と、集約へ入る木を返す。
    [<TailCall>]
    let rec peelToAggregate =
        function
        | Logical.Project(_, c)
        | Logical.Sort(_, c)
        | Logical.Distinct c -> peelToAggregate c
        | Logical.Aggregate(groupBy, aggs, child) -> Some(groupBy, aggs, child)
        | _ -> None

    /// 内側の木から `Project` / `Sort` / `Distinct` を剥がし、
    /// 先頭の `Filter`（無ければ `None`）と残りの木、剥がした式を返す。
    [<TailCall>]
    let rec peelNode (wrappers: Expr list) =
        function
        | Logical.Project(items, c) -> peelNode ((items |> List.map _.Expression) @ wrappers) c
        | Logical.Sort(keys, c) -> peelNode ((keys |> List.map _.Expression) @ wrappers) c
        | Logical.Distinct c -> peelNode wrappers c
        | Logical.Filter(pred, child) -> Some(Some pred, child, wrappers)
        | tree -> Some(None, tree, wrappers)

    /// 相関サブクエリの右側（内側の計画）を子ノードから組み立てる。
    let derivedRightOf (plan: PlannedQuery) (child: Logical) (childSchema: Schema) =
        { plan with
            Tree = child
            Output = childSchema
            Header = childSchema
        }

    /// プランから `Project` / `Sort` / `Distinct` を剥がし、子とその出力スキーマを返す。
    let peeledPlanOf (plan: PlannedQuery) =
        match peelNode [] plan.Tree with
        | Some(whereOpt, child, wrappers) ->
            Some(whereOpt, child, wrappers, OutputSchema.outputOf plan.Context plan.Input child)
        | None -> None

    /// 式の列参照を集める。
    let private columnRefsOf =
        Expr.fold
            (fun acc x ->
                match x with
                | Expr.Column c -> c :: acc
                | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                | _ -> acc)
            []

    /// 列参照が内側スキーマで解決できるか。
    let private innerHitOf (inner: Schema) (r: ColumnRef) = Schema.resolve r inner |> Result.isOk

    /// 列参照が外側スキーマだけで解決できるか。
    let private outerHitOf (inner: Schema) (outer: Schema) (r: ColumnRef) =
        not (innerHitOf inner r) && Schema.resolve r outer |> Result.isOk

    /// 列参照の集合から内側 / 外側を判定する。
    let private sideOfRefs (inner: Schema) (outer: Schema) =
        function
        | [] -> Some ExprSide.ExprInner
        | refs when refs |> List.forall (innerHitOf inner) -> Some ExprSide.ExprInner
        | refs when refs |> List.forall (outerHitOf inner outer) -> Some ExprSide.ExprOuter
        | _ -> None

    /// 式が内側だけ / 外側だけを参照するかを判定する。
    /// 定数式は内側（内側のFilterに残してよい）。
    /// サブクエリを含む式と混在する式は対象外。
    let sideOf (inner: Schema) (outer: Schema) (e: Expr) =
        if Expr.hasAnySubquery e then
            None
        else
            sideOfRefs inner outer (columnRefsOf e)
