// ===========================================================================
// Decorrelate — 論理木を辿り、相関サブクエリを結合へ置き換える。
// 依存: DecorrelateMark / DecorrelateScalar / DecorrelateSemi / DecorrelateTypes / Expr / Logical / OutputSchema / Predicate
// ===========================================================================

namespace RykDb.Core

module internal Decorrelate =
    /// 書き換えで作ったノードへ記録するorigin。
    [<Literal>]
    let ScalarLeftOrigin = "SCALAR->LEFT"

    /// EXISTS/INをマーク結合へ置き換えたorigin。
    [<Literal>]
    let MarkJoinOrigin = "EXISTS/IN->MARK"

    /// EXISTSをセミ結合へ置き換えたorigin。
    [<Literal>]
    let ExistsSemiOrigin = "EXISTS->SEMI"

    /// INをセミ結合へ置き換えたorigin。
    [<Literal>]
    let InSemiOrigin = "IN->SEMI"

    /// NOT EXISTSをアンチ結合へ置き換えたorigin。
    [<Literal>]
    let NotExistsAntiOrigin = "NOT-EXISTS->ANTI"

    /// NOT INをアンチ結合へ置き換えたorigin。
    [<Literal>]
    let NotInAntiOrigin = "NOT-IN->ANTI"

    /// 式の葉にある相関サブクエリのIdを出現順に集める。
    let private leafIdsOf =
        Expr.fold
            (fun acc x ->
                match x with
                | Expr.CorrelatedSubquery info -> info.Id :: acc
                | _ -> acc)
            []
        >> List.rev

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

    /// LeftJoinを木へ足す関数。
    let private scalarApply (ctx: ExecContext) (on: Expr) (right: PlannedQuery) =
        fun tree ->
            let joined =
                Logical.Join(JoinKind.Left, DecorrelateTypes.ScalarPrefix, on, tree, Logical.Derived right)

            ctx.Origins.[box joined] <- ScalarLeftOrigin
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

    /// マーカー列の置換式（否定ならNOT）。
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
        (tree: Logical)
        =
        let joined =
            Logical.MarkJoin(markerName, whereOn, keyOn, nullKey, tree, Logical.Derived right)

        ctx.Origins.[box joined] <- MarkJoinOrigin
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
        match DecorrelateScalar.scalarSourceOf ctx leftSchema id slot with
        | Some(on, right, value) -> Some(scalarSubquerySource ctx on right value)
        | None ->
            DecorrelateMark.markSourceOf ctx leftSchema slot id
            |> Option.map (fun (markerName, whereOn, keyOn, nullKey, right) ->
                markSubquerySource ctx id markerName whereOn keyOn nullKey right)

    /// 相関サブクエリのIdに対応する置換式を引く（見つからなければ元の式）。
    let private replacementOf (ids: string list) (replacements: Expr list) (info: CorrelatedSubquery) =
        match ids |> List.tryFindIndex (fun rid -> rid = info.Id) with
        | Some i -> replacements.[i]
        | None -> Expr.CorrelatedSubquery info

    /// 置換表（Id -> 置換式）。
    let private replaceSubqueryExprs (ids: string list) (replacements: Expr list) (e: Expr) =
        let rewritten =
            Expr.rewrite
                (fun x ->
                    match x with
                    | Expr.CorrelatedSubquery info -> replacementOf ids replacements info
                    | _ -> x)
                e

        match rewritten with
        | Ok e' -> e'
        | Error _ -> e

    /// 置換素材を木へ順に積む。
    let private applySubquerySources = List.fold (fun t s -> s.Apply t)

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
            let tree' = applySubquerySources tree sources'
            let replacements = sources' |> List.map _.Replacement
            Some(tree', List.map (replaceSubqueryExprs ids replacements) exprs)

    /// 正の相関サブクエリからセミ結合素材を作る。
    let private semiJoinCandidate (ctx: ExecContext) (leftSchema: Schema) (id: string) =
        match DecorrelateSemi.semiExistsSourceOf ctx leftSchema id with
        | Some(on, right) -> Some(false, on, right, ExistsSemiOrigin)
        | None ->
            DecorrelateSemi.semiInSourceOf ctx leftSchema id
            |> Option.map (fun (on, right) -> false, on, right, InSemiOrigin)

    /// 反転した相関サブクエリからアンチ結合素材を作る。
    let private antiJoinCandidate (ctx: ExecContext) (leftSchema: Schema) (id: string) =
        match DecorrelateSemi.semiExistsSourceOf ctx leftSchema id with
        | Some(on, right) -> Some(true, on, right, NotExistsAntiOrigin)
        | None ->
            DecorrelateSemi.antiInSourceOf ctx leftSchema false id
            |> Option.map (fun (on, right) -> true, on, right, NotInAntiOrigin)

    /// 述語のconjunct1つをセミ/アンチ結合へ置き換える候補に変換する。
    /// 相関サブクエリは種類をメタデータで見分ける（式の形だけでは区別できない）。
    let private conjunctJoin (ctx: ExecContext) (leftSchema: Schema) =
        function
        | Expr.CorrelatedSubquery info ->
            match semiJoinCandidate ctx leftSchema info.Id with
            | Some _ as candidate -> candidate
            | None ->
                DecorrelateSemi.antiInSourceOf ctx leftSchema true info.Id
                |> Option.map (fun (on, right) -> true, on, right, NotInAntiOrigin)
        | Expr.Unary(UnaryOp.Not, Expr.CorrelatedSubquery info) -> antiJoinCandidate ctx leftSchema info.Id
        | _ -> None

    /// セミ/アンチ結合のノードを作り、originを記録する。
    let private joinNodeOf
        (ctx: ExecContext)
        (isAnti: bool)
        (on: Expr)
        (tree: Logical)
        (right: PlannedQuery)
        (origin: string)
        =
        let joined =
            if isAnti then
                Logical.AntiJoin(on, tree, Logical.Derived right)
            else
                Logical.SemiJoin(on, tree, Logical.Derived right)

        ctx.Origins.[box joined] <- origin
        joined

    /// 連言を1つずつセミ/アンチ結合へ書き換え、残りをアキュムレータへ積む。
    [<TailCall>]
    let rec private buildConjuncts (ctx: ExecContext) (childSchema: Schema) (tree: Logical) (acc: Expr list) =
        function
        | [] -> tree, acc
        | c :: rest ->
            match conjunctJoin ctx childSchema c with
            | Some(isAnti, on, right, origin) ->
                let joined = joinNodeOf ctx isAnti on tree right origin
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

    /// Filterの述語から相関EXISTSを外し、残りを式として組み直す。
    let private rewriteFilterPred
        (ctx: ExecContext)
        (input: Schema)
        (k: Logical -> Result<Logical, DbError>)
        (pred: Expr)
        (child': Logical)
        =
        let childSchema = OutputSchema.outputOf ctx input child'

        let tree', leftover =
            buildConjuncts ctx childSchema child' [] (Predicate.splitConjuncts pred)

        match Predicate.joinConjuncts (List.rev leftover) with
        | None -> k tree'
        | Some p ->
            let tree'', p' = rewriteExprAt ctx childSchema tree' p
            k (Logical.Filter(p', tree''))

    /// 置換後の式でProjectノードを組み直す。
    let private rebuildProject (items: SelectItem list) (tree': Logical) (exprs: Expr list) =
        Logical.Project(List.map2 (fun (i: SelectItem) e -> { i with Expression = e }) items exprs, tree')

    /// 置換後の式でSortノードを組み直す。
    let private rebuildSort (keys: SortKey list) (tree': Logical) (exprs: Expr list) =
        Logical.Sort(List.map2 (fun (key: SortKey) e -> { key with Expression = e }) keys exprs, tree')

    /// 木を辿り、`Filter` の述語から相関EXISTSをセミ/アンチ結合へ置き換える（CPS）。
    [<TailCall>]
    let rec private rewriteNode (ctx: ExecContext) (input: Schema) (k: Logical -> Result<Logical, DbError>) =
        function
        | Logical.Filter(pred, child) -> rewriteNode ctx input (rewriteFilterPred ctx input k pred) child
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
                    let childSchema = OutputSchema.outputOf ctx input c

                    rewriteExprsAt
                        ctx
                        childSchema
                        c
                        (items |> List.map _.Expression)
                        (fun () -> Logical.Project(items, c))
                        (rebuildProject items)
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
                    let childSchema = OutputSchema.outputOf ctx input c

                    rewriteExprsAt
                        ctx
                        childSchema
                        c
                        (keys |> List.map _.Expression)
                        (fun () -> Logical.Sort(keys, c))
                        (rebuildSort keys)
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

    /// 連言1つを結合素材へ振り分ける。
    let private collectOneStep (ctx: ExecContext) (leftSchema: Schema) (sources, remaining) (c: Expr) =
        match collectOne ctx leftSchema c with
        | Some source -> source :: sources, remaining
        | None -> sources, c :: remaining

    /// 連言から結合素材を取り出し、残りの連言を返す。
    let private collectSources (ctx: ExecContext) (leftSchema: Schema) (pred: Expr) =
        let sources, remaining =
            pred
            |> Predicate.splitConjuncts
            |> List.fold (collectOneStep ctx leftSchema) ([], [])

        Predicate.joinConjuncts (List.rev remaining), List.rev sources

    /// 述語の連言のうち、相関 `EXISTS` / `IN` をセミ/アンチ結合へ置き換えられるものを取り出す。
    /// 返り値は「絞り込みに使わなかった連言（残りの `WHERE`）」と、結合の素材（反転・ON・右の計画）のリスト。
    /// 取り出した連言は結合の結果と厳密に一致するので、再評価から外せる。
    let candidateSourcesFor (ctx: ExecContext) (leftSchema: Schema) (pred: Expr) =
        if not ctx.Decorrelate then
            Some pred, []
        else
            collectSources ctx leftSchema pred
