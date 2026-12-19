// ===========================================================================
// DecorrelateSemi — 相関EXISTS / IN / NOT INをセミ・アンチ結合の素材へ変換する。
// 依存: DecorrelateTypes / Expr / Predicate / Schema
// ===========================================================================

namespace RykDb.Core

module internal DecorrelateSemi =
    /// EXISTSの結合述語が安全か。
    let private existsOnValid
        (leftSchema: Schema)
        (childSchema: Schema)
        (child: Logical)
        (wrappers: Expr list)
        (on: Expr)
        =
        not (Expr.hasAnySubquery on)
        && DecorrelateTypes.treeResolvable childSchema child
        && wrappers |> List.forall (DecorrelateTypes.exprResolvable childSchema)
        && DecorrelateTypes.exprResolvable (Schema.concat leftSchema childSchema) on

    /// EXISTSのメタデータから結合素材を作る。
    let private existsSourceFromInfo (leftSchema: Schema) (info: CorrelatedPlanInfo) =
        match info.Kind, info.Depths with
        | CorrelatedKind.Exists, [ 1 ] ->
            let plan = info.Plan

            match DecorrelateTypes.peeledPlanOf plan with
            | Some(Some on, child, wrappers, childSchema) ->
                if existsOnValid leftSchema childSchema child wrappers on then
                    Some(on, DecorrelateTypes.derivedRightOf plan child childSchema)
                else
                    None
            | _ -> None
        | _ -> None

    /// 相関EXISTSのメタデータから、セミ/アンチ結合の(述語, 右の計画)を作る。
    /// 内側の木から最上位のFilterを剥がし、その述語を結合述語にする。
    let semiExistsSourceOf (ctx: ExecContext) (leftSchema: Schema) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) -> existsSourceFromInfo leftSchema info
        | _ -> None

    /// 相関INのONが解決できるか。
    let private inOnResolvable (leftSchema: Schema) (childSchema: Schema) =
        function
        | Some on -> DecorrelateTypes.exprResolvable (Schema.concat leftSchema childSchema) on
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
        && DecorrelateTypes.treeResolvable childSchema child
        && DecorrelateTypes.exprResolvable childSchema innerKey
        && DecorrelateTypes.exprResolvable leftSchema leftExpr
        && inOnResolvable leftSchema childSchema on

    /// 相関INの結合述語（内側WHERE + 左辺 = 内側キー）。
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
            on
            |> Option.map (fun on -> on, DecorrelateTypes.derivedRightOf plan child childSchema)
        else
            None

    /// 正の相関INのメタデータから結合素材を作る。
    let private inSourceFromInfo (leftSchema: Schema) (info: CorrelatedPlanInfo) =
        match info.Kind, info.Depths, info.Left with
        | CorrelatedKind.InSubquery false, [ 1 ], Some leftExpr ->
            let plan = info.Plan

            match DecorrelateTypes.peeledPlanOf plan with
            | Some(whereOpt, child, [ innerKey ], childSchema) ->
                inSourceFromPeeled leftSchema leftExpr plan whereOpt child innerKey childSchema
            | _ -> None
        | _ -> None

    /// 正の相関INのメタデータから、セミ結合の(述語, 右の計画)を作る。
    /// 内側の投影1列と左辺の等値、内側のWHEREを結合述語にする。
    /// `NOT IN` はNULLの三値論理が変わるので対象外（Applyに残す）。
    let semiInSourceOf (ctx: ExecContext) (leftSchema: Schema) (id: string) =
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
    /// 外側行t・左辺v・内側の集合S = { u.x : 内側WHERE(t) } に対して、
    /// `v NOT IN S` がTRUE（行を残す）になるのは
    /// 「tはNULLではなく、Sが空」または「tはNULLではなく、SにNULLが無く、vがSに無い」とき。
    /// アンチ結合は「ONがTRUEになる内側行が1つも無い」ときに行を残すので、
    /// ONを `内側WHERE AND (v IS NULL OR u.x IS NULL OR v = u.x)` にすると意味が一致する。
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
            on
            |> Option.map (fun on -> on, DecorrelateTypes.derivedRightOf plan child childSchema)
        else
            None

    /// 相関NOT INのメタデータから結合素材を作る。
    let private antiInSourceFromInfo (leftSchema: Schema) (negated: bool) (info: CorrelatedPlanInfo) =
        match info.Kind, info.Depths, info.Left with
        | CorrelatedKind.InSubquery n, [ 1 ], Some leftExpr when n = negated ->
            let plan = info.Plan

            match DecorrelateTypes.peeledPlanOf plan with
            | Some(whereOpt, child, [ innerExpr ], childSchema) ->
                antiInSourceFromPeeled leftSchema leftExpr plan whereOpt child innerExpr childSchema
            | _ -> None
        | _ -> None

    /// 相関NOT INのアンチ結合材料をidから取り出す（否定形はnegatedで指定）。
    let antiInSourceOf (ctx: ExecContext) (leftSchema: Schema) (negated: bool) (id: string) =
        match ctx.CorrelatedPlans.TryGetValue id with
        | false, _ -> None
        | true, (:? CorrelatedPlanInfo as info) -> antiInSourceFromInfo leftSchema negated info
        | _ -> None
