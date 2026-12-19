// ===========================================================================
// DecorrelateMark — 相関EXISTS / INをマーク結合の素材へ変換する。
// 依存: DecorrelateTypes / Expr / Predicate / Schema
// ===========================================================================

namespace RykDb.Core

module internal DecorrelateMark =
    /// マーク結合のマーカー列名の接頭辞。
    [<Literal>]
    let private MarkPrefix = "__mark"

    /// マーク結合のマーカー列名。
    let private markColumnName (slot: int) = sprintf "%s%d" MarkPrefix slot

    /// マーク結合の右側（内側の計画）を子ノードから組み立てる。
    let private markRightOf (info: CorrelatedPlanInfo) (child: Logical) (childSchema: Schema) =
        DecorrelateTypes.derivedRightOf info.Plan child childSchema

    /// マーク結合のWHERE述語（Filterが無ければTRUE）。
    let private markWhereOnOf =
        function
        | None -> Expr.Literal(Literal.Bool true)
        | Some w -> w

    /// `EXISTS` のマーク結合素材。
    /// EXISTSのマーク結合素材が安全か。
    let private markExistsValid
        (leftSchema: Schema)
        (childSchema: Schema)
        (child: Logical)
        (wrappers: Expr list)
        (whereOn: Expr)
        =
        not (Expr.hasAnySubquery whereOn)
        && DecorrelateTypes.treeResolvable childSchema child
        && wrappers |> List.forall (DecorrelateTypes.exprResolvable childSchema)
        && DecorrelateTypes.exprResolvable (Schema.concat leftSchema childSchema) whereOn

    /// `EXISTS` のマーク結合素材。キー等値とNULL条件は持たない（2値）。
    let private markExistsSourceOf (leftSchema: Schema) (slot: int) (info: CorrelatedPlanInfo) =
        match DecorrelateTypes.peeledPlanOf info.Plan with
        | Some(whereOpt, child, wrappers, childSchema) ->
            let whereOn = markWhereOnOf whereOpt

            if markExistsValid leftSchema childSchema child wrappers whereOn then
                Some(markColumnName slot, whereOn, None, None, markRightOf info child childSchema)
            else
                None
        | _ -> None

    /// `IN` のマーク結合述語（キー等値とNULL条件）。
    let private markInPredicatesOf (leftExpr: Expr) (innerKey: Expr) =
        Expr.Binary(BinaryOp.Eq, leftExpr, innerKey),
        Expr.Binary(BinaryOp.Or, Expr.IsNull(innerKey, false), Expr.IsNull(leftExpr, false))

    /// INのマーク結合素材が安全か。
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
        && DecorrelateTypes.treeResolvable childSchema child
        && DecorrelateTypes.exprResolvable childSchema innerKey
        && DecorrelateTypes.exprResolvable leftSchema leftExpr
        && DecorrelateTypes.exprResolvable joined whereOn
        && DecorrelateTypes.exprResolvable joined keyOn
        && DecorrelateTypes.exprResolvable joined nullKey

    /// 剥がした計画からINのマーク結合素材を作る。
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
            Some(markColumnName slot, whereOn, keyOn |> Some, nullKey |> Some, markRightOf info child childSchema)
        else
            None

    /// `IN` のマーク結合素材。
    /// キー等値とNULL条件を持つ（3値）。
    let private markInSourceOf (leftSchema: Schema) (slot: int) (info: CorrelatedPlanInfo) =
        match info.Left, DecorrelateTypes.peeledPlanOf info.Plan with
        | Some leftExpr, Some(whereOpt, child, [ innerKey ], childSchema) ->
            markInSourceFromPeeled leftSchema slot info leftExpr whereOpt child innerKey childSchema
        | _ -> None

    /// マーク結合の素材(マーカー名, WHERE, キー等値, NULL条件, 右の計画)。
    /// `EXISTS` はキー等値とNULL条件を持たない（2値）、`IN` は持つ（3値）。
    let markSourceOf (ctx: ExecContext) (leftSchema: Schema) (slot: int) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) ->
            match info.Kind, info.Depths with
            | CorrelatedKind.Exists, [ 1 ] -> markExistsSourceOf leftSchema slot info
            | CorrelatedKind.InSubquery _, [ 1 ] -> markInSourceOf leftSchema slot info
            | _ -> None
        | _ -> None
