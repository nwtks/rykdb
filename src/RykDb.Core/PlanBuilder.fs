// ===========================================================================
// PlanBuilder — 論理代数の組み立て。
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilder =
    /// 結合順に従って結合を積むときの静的な入力。
    type private JoinOrderInput =
        {
            Bindings: SourceBinding list
            Scans: Logical array
            JoinPredicates: (Set<string> * Expr) array
            OnPredicates: (int * Set<string> * Expr) list
            UnmovableOns: (int * Expr) list
            ByName: Map<string, int>
        }

    /// 結合順に従って 1 つずつ結合を積む（末尾再帰）。
    /// `order` はテーブル名（小文字）の列。残った ON 述語は最後に Filter にまとめる。
    [<TailCall>]
    let rec private applyJoinOrder
        (env: JoinOrderInput)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (usedOns: Set<int>)
        =
        function
        | [] ->
            let leftovers =
                env.OnPredicates
                |> List.choose (fun (i, _, e) -> if Set.contains i usedOns then None else Some e)

            match Predicate.joinConjuncts leftovers with
            | None -> ret (acc, accSchema, used)
            | Some p -> ret (Logical.Filter(p, acc), accSchema, used)
        | next :: tail ->
            match env.ByName |> Map.tryFind next with
            | None -> err (DbError.internalError "結合順の候補が FROM / JOIN の別名に対応しません")
            | Some index ->
                let promotedWhere, used' =
                    PlanBuilderJoin.promoteAt env.JoinPredicates joined used next

                let promotedOns, usedOns' =
                    env.OnPredicates
                    |> List.fold
                        (fun (take, used) (i, refs, e) ->
                            if not (Set.contains i used) && Set.isSubset refs (Set.add next joined) then
                                e :: take, Set.add i used
                            else
                                take, used)
                        ([], usedOns)

                let ownOn =
                    env.UnmovableOns
                    |> List.tryFind (fun (i, _) -> i = index)
                    |> Option.map snd
                    |> Option.toList

                let on =
                    Predicate.joinConjuncts (List.rev promotedOns @ promotedWhere @ ownOn)
                    |> Option.defaultValue (Expr.Literal(Literal.Bool true))

                match PlanBuilderJoin.buildJoin env.Bindings env.Scans acc accSchema JoinKind.Inner index [] on with
                | Ok(node, schema) -> applyJoinOrder env node schema (Set.add next joined) used' usedOns' tail
                | Error e -> err e

    /// 述語の依存が満たされた結合を繰り返し取り込む（LEFT JOIN 越しの前倒し用）。
    [<TailCall>]
    let rec private growAccepted
        (nameOf: 'a -> 'b)
        (ready: Set<'b>)
        (accepted: ('a * 'c) list)
        (pending: (('a * 'c) * Set<'b>) list)
        =
        let fits, waiting =
            pending
            |> List.partition (fun ((i, _), refs) ->
                Set.isSubset refs (Set.add (nameOf i) ready)
                && not (Set.isEmpty (Set.intersect refs ready)))

        match fits with
        | [] -> accepted
        | _ ->
            let ready' = fits |> List.fold (fun s ((i, _), _) -> Set.add (nameOf i) s) ready
            growAccepted nameOf ready' (accepted @ (fits |> List.map fst)) waiting

    /// 束縛の参照名（小文字）。
    let private nameOfBinding (bindings: SourceBinding list) (i: int) = PlanBuilderJoin.lowerName bindings.[i]

    /// 結合順を並べ替えてよい Join か。
    /// `CROSS JOIN` は `ON TRUE` の INNER と同じなので INNER と一緒に扱う。
    let private isReorderableJoin =
        function
        | JoinKind.Inner
        | JoinKind.Cross -> true
        | JoinKind.Left -> false

    /// LEFT JOIN より前の INNER JOIN に、後続の INNER JOIN の ON から移せる述語を前倒しする。
    let private hoistAcrossLeft (bindings: SourceBinding list) (steps: (int * JoinClause) list) =
        let leading = steps |> List.takeWhile (fun (_, j) -> isReorderableJoin j.Kind)
        let rest = steps |> List.skipWhile (fun (_, j) -> isReorderableJoin j.Kind)

        if List.isEmpty rest || List.isEmpty bindings then
            steps
        else
            let accepted =
                rest
                |> List.choose (fun (i, j) ->
                    match PlanBuilderJoin.referencedTables j.On with
                    | Some refs when isReorderableJoin j.Kind -> Some((i, j), refs)
                    | _ -> None)
                |> growAccepted
                    (nameOfBinding bindings)
                    (Set.ofList (
                        nameOfBinding bindings 0
                        :: (leading |> List.map (fun (i, _) -> nameOfBinding bindings i))
                    ))
                    []

            if List.isEmpty accepted then
                steps
            else
                let hoisted = accepted |> List.map fst |> Set.ofList

                leading
                @ accepted
                @ (rest |> List.filter (fun (i, _) -> not (Set.contains i hoisted)))

    /// INNER JOIN 区間の結合順解析に必要な入力（`buildSteps` の再帰で不変）。
    type private SegmentInput =
        {
            Ctx: ExecContext
            Bindings: SourceBinding list
            Scans: Logical array
            Estimates: float array
            Estimate: Logical -> float
            StatsOf: string -> TableStats option
            EdgeSelectivity: Expr -> float option
            JoinPredicates: (Set<string> * Expr) array
        }

    /// INNER JOIN 区間の ON を区間スキーマで修飾する（失敗したら元の式のまま使う）。
    let private qualifyOns (segmentSchema: Schema) =
        List.map (fun (i, j) ->
            match Binder.qualify segmentSchema j.On with
            | Ok e -> i, j, Some e
            | Error _ -> i, j, Some j.On)

    /// 区間の結合辺。ON の等値述語と、2 つ以上のテーブルを参照する WHERE 述語。
    let private segmentEdges
        (segmentSchema: Schema)
        (keySchema: Schema)
        (qualifiedOns: (int * JoinClause * Expr option) list)
        (joinPredicates: (Set<string> * Expr) array)
        (edgeSelectivity: Expr -> float option)
        =
        (qualifiedOns
         |> List.collect (fun (_, _, q) ->
             match q with
             | Some e ->
                 PlanBuilderJoin.equiLinks segmentSchema e
                 |> List.map (fun (refs, conjunct, columns) ->
                     {
                         Refs = refs
                         Selectivity = edgeSelectivity conjunct
                         KeyColumns = columns
                     })
             | None -> []))
        @ (joinPredicates
           |> Array.toList
           |> List.map (fun (refs, p) ->
               {
                   Refs = refs
                   Selectivity = edgeSelectivity p
                   KeyColumns =
                       if AnalyzerStats.isJoinKeyEquality keySchema p then
                           PlanBuilderJoin.equalityColumns p
                       else
                           Map.empty
               }))

    /// 結合に昇格できる ON 述語（参照テーブルが全て判明しているもの）。
    let private movableOns =
        List.choose (fun (i, _, q) ->
            q
            |> Option.bind (fun e -> PlanBuilderJoin.referencedTables e |> Option.map (fun refs -> i, refs, e)))

    /// どの結合にも昇格できない ON 述語（実行時に結合の上の Filter で評価する）。
    let private unmovableOnsOf =
        List.choose (fun (i, _, q) ->
            match q with
            | Some e when (PlanBuilderJoin.referencedTables e).IsNone -> Some(i, e)
            | _ -> None)

    /// ON の参照先が全て判明しているか（未修飾列・相関・曖昧列が無いか）。
    /// 判明していれば ON を昇格できるので結合順を並べ替えても意味が変わらない。
    /// 判明しなければ ON は結合の上の Filter に残るため FROM 順に固定する。
    let private canReorderOns =
        List.forall (fun (_, _, q) -> q |> Option.forall (PlanBuilderJoin.referencedTables >> Option.isSome))

    /// 既定の結合順。
    /// ON を昇格できるときは JoinOrder 戦略に従い、それ以外は FROM 順。
    let private normalOrderOf
        (inner: (int * JoinClause) list)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (canReorder: bool)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (input: SegmentInput)
        =
        if canReorder then
            let initialOrder =
                match input.Bindings with
                | first :: _ ->
                    PlanBuilderJoin.bindingTableSchema first
                    |> Option.bind (fun schema -> Analyzer.scanOrder (fun _ -> Some schema) acc)
                | [] -> None

            let initialRowBytes =
                AnalyzerStats.rowBytesOfTypes (accSchema.Columns |> Seq.map _.DataType)

            let items =
                inner
                |> List.map (fun (i, _) ->
                    PlanBuilderJoin.joinItem input.StatsOf i input.Scans.[i] input.Estimates.[i] input.Bindings.[i])

            match input.Ctx.JoinOrder with
            | JoinOrderStrategy.Dp ->
                JoinOrder.choose (input.Estimate acc) initialRowBytes joined initialOrder workMemBytes edges items
            | JoinOrderStrategy.Greedy -> JoinOrder.greedy (input.Estimate acc) joined edges items
            | JoinOrderStrategy.Bushy ->
                JoinOrder.choose (input.Estimate acc) initialRowBytes joined initialOrder workMemBytes edges items
        else
            inner |> List.map (fun (i, _) -> PlanBuilderJoin.lowerName input.Bindings.[i])

    /// DP の先頭テーブル固定を外した緩和計画（全て INNER のときだけ試す）。
    /// 返すのは (先頭の FROM 位置, 順序, 名前 -> FROM 位置)。
    let private relaxedOrderOf
        (inner: (int * JoinClause) list)
        (canReorder: bool)
        (edges: JoinOrderEdge list)
        (workMemBytes: float)
        (allowFirstRelax: bool)
        (input: SegmentInput)
        =
        if allowFirstRelax && input.Ctx.JoinOrder = JoinOrderStrategy.Dp && canReorder then
            let allTables = 0 :: (inner |> List.map fst)

            let allByName =
                allTables
                |> List.map (fun i -> PlanBuilderJoin.lowerName input.Bindings.[i], i)
                |> Map.ofList

            let allItems =
                allTables
                |> List.map (fun i ->
                    PlanBuilderJoin.joinItem input.StatsOf i input.Scans.[i] input.Estimates.[i] input.Bindings.[i])

            let candidates =
                allItems
                |> List.choose (fun firstItem ->
                    let rest = allItems |> List.filter (fun item -> item.Name <> firstItem.Name)

                    JoinOrder.selingerPlan
                        firstItem.Rows
                        firstItem.RowBytes
                        (Set.singleton firstItem.Name)
                        firstItem.NaturalOrder
                        workMemBytes
                        edges
                        rest
                    |> Option.map (fun plan -> plan.Cost, firstItem.Name :: plan.Order))

            match candidates with
            | [] -> None
            | _ ->
                let order = candidates |> List.minBy fst |> snd

                order
                |> List.tryHead
                |> Option.bind (fun first -> allByName |> Map.tryFind first)
                |> Option.map (fun firstIndex -> firstIndex, order, allByName)
        else
            None

    /// bushy 計画を使う条件を満たすか。
    let private bushyApplies
        (input: SegmentInput)
        (inner: (int * JoinClause) list)
        (joined: Set<string>)
        (unmovableOns: (int * Expr) list)
        (canReorder: bool)
        =
        input.Ctx.JoinOrder = JoinOrderStrategy.Bushy
        && joined = Set.singleton (PlanBuilderJoin.lowerName input.Bindings.[0])
        && not (List.isEmpty inner)
        && List.isEmpty unmovableOns
        && canReorder

    /// bushy 木に取り込まれなかった ON / WHERE 述語のうち、区間内のテーブルだけを参照するもの。
    let private bushyLeftoverPredicates
        (onPredicates: (int * Set<string> * Expr) array)
        (joinPredicates: (Set<string> * Expr) array)
        (node: BushyNode)
        (segmentNames: Set<string>)
        =
        let leftoverOn =
            onPredicates
            |> Array.indexed
            |> Array.choose (fun (k, (_, refs, e)) ->
                if Set.contains k node.UsedOn then None
                elif Set.isSubset refs segmentNames then Some e
                else None)
            |> Array.toList

        let leftoverWhere =
            joinPredicates
            |> Array.indexed
            |> Array.choose (fun (k, (refs, p)) ->
                if Set.contains k node.UsedWhere then None
                elif Set.isSubset refs segmentNames then Some p
                else None)
            |> Array.toList

        leftoverOn @ leftoverWhere

    /// 取りこぼした述語を木の上の `Filter` にまとめる。
    let private withLeftoverFilter (leftover: Expr list) (tree: Logical) =
        match Predicate.joinConjuncts leftover with
        | None -> tree
        | Some p -> Logical.Filter(p, tree)

    /// bushy 計画の試行。適用条件を満たすときだけ結果を返す。
    /// 戻り値は (木, スキーマ, 取り込んだ WHERE 述語の番号集合)。
    let private bushyResultOf
        (inner: (int * JoinClause) list)
        (joined: Set<string>)
        (unmovableOns: (int * Expr) list)
        (canReorder: bool)
        (edges: JoinOrderEdge list)
        (onPredicates: (int * Set<string> * Expr) list)
        (workMemBytes: float)
        (input: SegmentInput)
        =
        if bushyApplies input inner joined unmovableOns canReorder then
            let allTables = 0 :: (inner |> List.map fst)

            let allByName =
                allTables
                |> List.map (fun i -> PlanBuilderJoin.lowerName input.Bindings.[i], i)
                |> Map.ofList

            let allItems =
                allTables
                |> List.map (fun i ->
                    PlanBuilderJoin.joinItem input.StatsOf i input.Scans.[i] input.Estimates.[i] input.Bindings.[i])

            match JoinOrder.bushyPlan workMemBytes edges allItems with
            | None -> None
            | Some tree ->
                let onPredicatesArr = onPredicates |> Array.ofList

                let env =
                    {
                        Bindings = input.Bindings
                        Scans = input.Scans
                        ByName = allByName
                        OnPredicates = onPredicatesArr
                        JoinPredicates = input.JoinPredicates
                    }

                match PlanBuilderJoin.foldBushy env tree Set.empty Set.empty ret with
                | Error e -> Some(Error e)
                | Ok node ->
                    let segmentNames = allByName |> Map.toList |> List.map fst |> Set.ofList

                    let leftover =
                        bushyLeftoverPredicates onPredicatesArr input.JoinPredicates node segmentNames

                    Some(Ok(withLeftoverFilter leftover node.Tree, node.Schema, node.UsedWhere))
        else
            None

    /// INNER JOIN 区間の結合順を決める材料（区間全体で 1回だけ計算する）。
    type private SegmentPlan =
        {
            Edges: JoinOrderEdge list
            OnPredicates: (int * Set<string> * Expr) list
            UnmovableOns: (int * Expr) list
            CanReorder: bool
            WorkMemBytes: float
        }

    /// 区間の述語・依存関係・作業メモリをまとめる。
    let private segmentPlanOf (accSchema: Schema) (inner: (int * JoinClause) list) (input: SegmentInput) =
        let schema =
            inner
            |> List.fold (fun s (i, _) -> Schema.concat s (PlanBuilderJoin.bindingSchema input.Bindings.[i])) accSchema

        let qualifiedOns = qualifyOns schema inner

        {
            Edges =
                segmentEdges
                    schema
                    (PlanBuilderJoin.concatSchemas input.Bindings)
                    qualifiedOns
                    input.JoinPredicates
                    input.EdgeSelectivity
            OnPredicates = movableOns qualifiedOns
            UnmovableOns = unmovableOnsOf qualifiedOns
            CanReorder = canReorderOns qualifiedOns
            WorkMemBytes =
                if input.Ctx.Budget.Work >= 0L then
                    float input.Ctx.Budget.Work
                else
                    -1.0
        }

    /// `applyJoinOrder` に渡す入力を作る。
    let private orderInput (plan: SegmentPlan) (input: SegmentInput) (byName: Map<string, int>) =
        {
            Bindings = input.Bindings
            Scans = input.Scans
            JoinPredicates = input.JoinPredicates
            OnPredicates = plan.OnPredicates
            UnmovableOns = plan.UnmovableOns
            ByName = byName
        }

    /// 先頭テーブルを緩めた順で区間を積む。
    let private applyRelaxedOrder
        (plan: SegmentPlan)
        (input: SegmentInput)
        (firstIndex: int)
        (order: string list)
        (byName: Map<string, int>)
        (used: Set<int>)
        =
        applyJoinOrder
            (orderInput plan input byName)
            input.Scans.[firstIndex]
            (PlanBuilderJoin.bindingSchema input.Bindings.[firstIndex])
            (Set.singleton (PlanBuilderJoin.lowerName input.Bindings.[firstIndex]))
            used
            Set.empty
            (List.tail order)

    /// FROM 順（貪欲）で区間を積む。
    let private applyNormalOrder
        (plan: SegmentPlan)
        (input: SegmentInput)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (normalByName: Map<string, int>)
        (normalOrder: string list)
        =
        applyJoinOrder (orderInput plan input normalByName) acc accSchema joined used Set.empty normalOrder

    /// INNER JOIN 区間 1つ分の計画を組み立てる。
    /// 戻り値は (木, スキーマ, 取り込んだ WHERE 述語の番号集合)。
    let private planInnerSegment
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (inner: (int * JoinClause) list)
        (allowFirstRelax: bool)
        (input: SegmentInput)
        =
        let plan = segmentPlanOf accSchema inner input

        let normalOrder =
            normalOrderOf inner acc accSchema joined plan.CanReorder plan.Edges plan.WorkMemBytes input

        let normalByName =
            inner
            |> List.map (fun (i, _) -> PlanBuilderJoin.lowerName input.Bindings.[i], i)
            |> Map.ofList

        let relaxedOrder =
            relaxedOrderOf inner plan.CanReorder plan.Edges plan.WorkMemBytes allowFirstRelax input

        let bushyApplied =
            bushyResultOf
                inner
                joined
                plan.UnmovableOns
                plan.CanReorder
                plan.Edges
                plan.OnPredicates
                plan.WorkMemBytes
                input

        match bushyApplied with
        | Some result -> result
        | None ->
            match relaxedOrder with
            | Some(firstIndex, order, byName) -> applyRelaxedOrder plan input firstIndex order byName used
            | None -> applyNormalOrder plan input acc accSchema joined used normalByName normalOrder

    /// FROM と JOIN を左から順に積む（末尾再帰）。
    /// LEFT JOIN は 1 つずつ、INNER JOIN は区間ごとに結合順を解析して積む。
    [<TailCall>]
    let rec private buildSteps
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (steps: (int * JoinClause) list)
        (allowFirstRelax: bool)
        (input: SegmentInput)
        =
        match steps with
        | [] -> ret (acc, accSchema, used)
        | (index, clause: JoinClause) :: rest when clause.Kind = JoinKind.Left ->
            match
                PlanBuilderJoin.buildJoin input.Bindings input.Scans acc accSchema JoinKind.Left index [] clause.On
            with
            | Ok(node, schema) ->
                buildSteps
                    node
                    schema
                    (Set.add (PlanBuilderJoin.lowerName input.Bindings.[index]) joined)
                    used
                    rest
                    false
                    input
            | Error e -> err e
        | _ ->
            let inner = steps |> List.takeWhile (fun (_, j) -> isReorderableJoin j.Kind)
            let restSteps = steps |> List.skipWhile (fun (_, j) -> isReorderableJoin j.Kind)

            match planInnerSegment acc accSchema joined used inner allowFirstRelax input with
            | Ok(node, schema, used') ->
                buildSteps
                    node
                    schema
                    (Set.union
                        joined
                        (Set.ofList (inner |> List.map (fun (i, _) -> PlanBuilderJoin.lowerName input.Bindings.[i]))))
                    used'
                    restSteps
                    false
                    input
            | Error e -> err e

    /// 集約クエリの部品（修飾済みの SELECT / ORDER BY / HAVING / GROUP BY と集約呼び出し）。
    type private AggParts =
        {
            SelectExprs: Expr list
            OrderExprs: Expr list
            Having: Expr option
            GroupBy: Expr list
            AllAggs: (AggFunc * bool * bool * Expr) list
        }

    /// HAVING を別名・修飾し、集約呼び出しも集める。
    let private qualifyHaving (schema: Schema) (aliases: Map<string, Expr>) (having: Expr option) =
        match having with
        | None -> ret (None, [])
        | Some h ->
            result {
                let! h' = Alias.substitute schema aliases h
                let! hs = Binder.qualifyMany schema [ h' ]

                match hs with
                | [ hv ] -> return Some hv, OpsShared.aggCalls [ hv ]
                | _ -> return! err (DbError.internalError "HAVING の修飾に失敗")
            }

    /// GROUP BY を別名（集約を除く）・修飾する。
    let private qualifyGroupBy (schema: Schema) (aliases: Map<string, Expr>) (groups: Expr list) =
        let groupAliases = Alias.withoutAggregates aliases

        groups
        |> List.map (Alias.substitute schema groupAliases)
        |> all
        >>= Binder.qualifyMany schema

    /// SELECT / ORDER BY / HAVING / GROUP BY を修飾し、集約呼び出しを集める。
    let private collectAggParts (schema: Schema) (stmt: SelectStatement) =
        let aliases = Alias.dropCyclic (Alias.ofItems stmt.Items)

        let selectExprs =
            stmt.Items
            |> List.map (fun item -> item.Expression)
            |> List.filter (function
                | Expr.Star -> false
                | Expr.QualifiedStar _ -> false
                | _ -> true)

        result {
            let! orderExprs =
                stmt.OrderBy
                |> List.map (fun k -> Alias.substitute schema aliases k.Expression)
                |> all

            let! qs = Binder.qualifyMany schema (selectExprs @ orderExprs)
            let selectAggs = OpsShared.aggCalls (qs |> List.take (List.length selectExprs))
            let orderAggs = qs |> List.skip (List.length selectExprs) |> OpsShared.aggCalls

            let! having, havingAggs = qualifyHaving schema aliases stmt.Having
            let! groupBy = qualifyGroupBy schema aliases stmt.GroupBy

            return
                {
                    SelectExprs = selectExprs
                    OrderExprs = orderExprs
                    Having = having
                    GroupBy = groupBy
                    AllAggs = selectAggs @ orderAggs @ havingAggs
                }
        }

    /// 集約クエリの静的な検査（相関サブクエリ・SELECT *・HAVING 単独）。
    let private checkAggQuery (stmt: SelectStatement) (parts: AggParts) =
        let hasAgg = not (List.isEmpty parts.AllAggs)
        let hasGroupBy = not (List.isEmpty parts.GroupBy)

        let hasStar =
            stmt.Items.IsEmpty
            || stmt.Items
               |> List.exists (fun item ->
                   match item.Expression with
                   | Expr.Star
                   | Expr.QualifiedStar _ -> true
                   | _ -> false)

        let correlatedInOutput =
            parts.SelectExprs |> List.exists Expr.hasCorrelated
            || parts.OrderExprs |> List.exists Expr.hasCorrelated
            || parts.GroupBy |> List.exists Expr.hasCorrelated
            || match parts.Having with
               | Some h -> Expr.hasCorrelated h
               | None -> false

        if (hasAgg || hasGroupBy) && correlatedInOutput then
            "GROUP BY / 集約関数を使うクエリの SELECT / HAVING / ORDER BY では相関サブクエリを使えません"
            |> DbError.create ErrorKind.SyntaxError
            |> err
        elif (hasAgg || hasGroupBy) && hasStar then
            "GROUP BY / 集約関数を使うときは SELECT * を書けません（列を明示してください）"
            |> DbError.create ErrorKind.SyntaxError
            |> err
        elif not (hasAgg || hasGroupBy) then
            match parts.Having with
            | Some _ -> "HAVING には GROUP BY か集約関数が必要です" |> DbError.create ErrorKind.SyntaxError |> err
            | None -> ret ()
        else
            ret ()

    /// 集約ノード（と HAVING）を張る。
    let private aggregateTree (schema: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! parts = collectAggParts schema stmt
            let! () = checkAggQuery stmt parts

            if List.isEmpty parts.AllAggs && List.isEmpty parts.GroupBy then
                return tree
            else
                let aggNode = Logical.Aggregate(parts.GroupBy, parts.AllAggs, tree)

                match parts.Having with
                | None -> return aggNode
                | Some hv -> return Logical.Having(hv, parts.AllAggs, parts.GroupBy, aggNode)
        }

    /// 集約・GROUP BY・HAVING があれば集約ノードを張る。
    let private applyAggregate (schema: Schema) (stmt: SelectStatement) (tree: Logical) =
        let hasAggregateOrGroup =
            not (List.isEmpty stmt.GroupBy)
            || stmt.Having.IsSome
            || stmt.Items |> List.exists (fun item -> Expr.isAggregate item.Expression)
            || stmt.OrderBy |> List.exists (fun k -> Expr.isAggregate k.Expression)

        if not hasAggregateOrGroup then
            ret tree
        else
            aggregateTree schema stmt tree

    /// SELECT 項を展開する（`*` / `t.*` はスキーマの列並びへ）。
    let private expandItem (schema: Schema) (item: SelectItem) =
        match item.Expression with
        | Expr.Star
        | Expr.QualifiedStar _ ->
            match Schema.expandStar item.Expression schema with
            | Some(_, cols) ->
                cols
                |> List.map (fun c ->
                    Expr.Column
                        {
                            Qualifier = c.Qualifier
                            Name = c.Name
                        })
            | None -> [ item.Expression ]
        | e -> [ e ]

    /// ORDER BY の序数（`ORDER BY 2`）を出力式へ解決する。
    let private ordinalExpr (outputExprs: Expr list) (itemCount: int) =
        function
        | Expr.Literal(Literal.Int n) ->
            if n < 1L || n > int64 itemCount then
                sprintf "ORDER BY の列番号 %d は範囲外です" n
                |> DbError.create ErrorKind.SyntaxError
                |> err
            else
                match List.tryItem (int n - 1) outputExprs with
                | None -> err (DbError.internalError "ORDER BY の列番号が解決できません")
                | Some item -> ret item
        | e -> ret e

    /// ORDER BY を張る。走査順で間に合うなら省略する。
    let private applySort (ctx: ExecContext) (stmt: SelectStatement) (schema: Schema) (tree: Logical) =
        if List.isEmpty stmt.OrderBy then
            ret tree
        else
            let aliases = Alias.dropCyclic (Alias.ofItems stmt.Items)
            let outputExprs = stmt.Items |> List.collect (expandItem schema)
            let itemCount = List.length outputExprs

            result {
                let! exprs =
                    stmt.OrderBy
                    |> List.map (fun k ->
                        ordinalExpr outputExprs itemCount k.Expression
                        >>= Alias.substitute schema aliases)
                    |> all

                let! qualified = Binder.qualifyMany schema exprs

                let keys =
                    List.map2 (fun e (k: SortKey) -> { k with Expression = e }) qualified stmt.OrderBy

                if PlanBuilderJoin.sortIsRedundant ctx stmt schema keys tree then
                    return tree
                else
                    return Logical.Sort(keys, tree)
            }

    /// SELECT 項の式を修飾する。
    let private qualifyItems (schema: Schema) =
        List.map (fun item ->
            Binder.qualify schema item.Expression
            |> Result.map (fun e -> { item with Expression = e }))
        >> all

    /// LIMIT / OFFSET を張る。
    let private applyLimit (stmt: SelectStatement) (tree: Logical) =
        match stmt.Limit, stmt.Offset with
        | None, None -> ret tree
        | _ ->
            result {
                let! limit =
                    match stmt.Limit with
                    | None -> ret -1
                    | Some e -> PlanBuilderJoin.evalCount "LIMIT" e

                let! offset =
                    match stmt.Offset with
                    | None -> ret 0
                    | Some e -> PlanBuilderJoin.evalCount "OFFSET" e

                return Logical.Limit(offset, limit, tree)
            }

    /// WHERE 述語を参照テーブルの数で分類したもの。
    type private ClassifiedPredicates =
        {
            /// 述語と参照テーブル集合（判定できないときは None）の対。
            All: (Expr * Set<string> option) list
            /// 2 つ以上のテーブルを参照する述語（結合順の解析で取り込む）。
            JoinPredicates: (Set<string> * Expr) list
            /// 参照テーブルが空の述語（FROM なしのときだけ先頭に張る）。
            ConstantPreds: Expr list
            /// 参照集合を判定できなかった述語（最後に Filter で張る）。
            UnmovablePreds: Expr list
        }

    /// WHERE を述語ごとに分類する。
    let private classifyPredicates (bindingNames: Set<string>) (predicates: Expr list) =
        let classified =
            predicates
            |> List.map (fun p ->
                let refs =
                    PlanBuilderJoin.referencedTables p
                    |> Option.filter (fun s -> Set.isSubset s bindingNames)

                p, refs)

        let joinPredicates =
            classified
            |> List.choose (fun (p, refs) ->
                match refs with
                | Some s when Set.count s >= 2 -> Some(s, p)
                | _ -> None)

        let constantPreds =
            classified
            |> List.choose (fun (p, refs) ->
                match refs with
                | Some s when Set.isEmpty s -> Some p
                | _ -> None)

        let unmovablePreds =
            classified
            |> List.choose (fun (p, refs) ->
                match refs with
                | None -> Some p
                | _ -> None)

        {
            All = classified
            JoinPredicates = joinPredicates
            ConstantPreds = constantPreds
            UnmovablePreds = unmovablePreds
        }

    /// LEFT JOIN の右側になるテーブル名（小文字）の集合。
    let private leftRightTableNames (bindings: SourceBinding list) (stmt: SelectStatement) =
        stmt.Joins
        |> List.indexed
        |> List.choose (fun (i, j) ->
            if j.Kind = JoinKind.Left then
                Some(PlanBuilderJoin.lowerName bindings.[i + 1])
            else
                None)
        |> Set.ofList

    /// LEFT JOIN の右側テーブルに割り当てる述語
    /// （LEFT JOIN の右に WHERE を置くと NULL 拡張行の扱いが変わるので置けない）。
    let private leftRightPredicates (classified: ClassifiedPredicates) (leftRightTables: Set<string>) =
        List.filter (fun b -> Set.contains (PlanBuilderJoin.lowerName b) leftRightTables)
        >> List.collect (fun b -> PlanBuilderJoin.localPreds (PlanBuilderJoin.bindingName b) classified.All)

    /// 各束縛の走査に割り当てる述語。
    /// 先頭の束縛には定数述語も割り当てる（それ以外の置き場が無いため）。
    let private scanPredicates
        (classified: ClassifiedPredicates)
        (leftRightTables: Set<string>)
        (i: int)
        (b: SourceBinding)
        =
        if Set.contains (PlanBuilderJoin.lowerName b) leftRightTables then
            []
        elif i = 0 then
            PlanBuilderJoin.localPreds (PlanBuilderJoin.bindingName b) classified.All
            @ classified.ConstantPreds
        else
            PlanBuilderJoin.localPreds (PlanBuilderJoin.bindingName b) classified.All

    /// 統計の参照（実テーブルだけ。派生テーブルは None）。
    let private statsLookup (ctx: ExecContext) (name: string) =
        List.tryFind (fun b -> Catalog.eqName (PlanBuilderJoin.bindingName b) name)
        >> Option.bind (function
            | Base tb -> Catalog.findStats tb.RealName ctx.Catalog
            | DerivedSource _ -> None)

    /// FROM と JOIN を結合して初期の木を作る。
    /// 戻り値は (木, 取り込んだ WHERE 述語の番号集合)。
    let private joinTree
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (scans: Logical array)
        (estimates: float array)
        (statsOf: string -> TableStats option)
        (joinPredicates: (Set<string> * Expr) array)
        =
        function
        | [] -> ret (Logical.Values [||], Set.empty)
        | first :: _ as bindings ->
            let input =
                {
                    Ctx = ctx
                    Bindings = bindings
                    Scans = scans
                    Estimates = estimates
                    Estimate = AnalyzerStats.estimateRowsWith statsOf
                    StatsOf = statsOf
                    EdgeSelectivity = AnalyzerStats.equalitySelectivity statsOf
                    JoinPredicates = joinPredicates
                }

            let steps =
                stmt.Joins
                |> List.indexed
                |> List.map (fun (i, j) -> i + 1, j)
                |> hoistAcrossLeft bindings

            let allowFirstRelax = stmt.Joins |> List.forall (fun j -> isReorderableJoin j.Kind)

            buildSteps
                scans.[0]
                (PlanBuilderJoin.bindingSchema first)
                (Set.singleton (PlanBuilderJoin.lowerName first))
                Set.empty
                steps
                allowFirstRelax
                input
            |> Result.map (fun (tree, _, used) -> tree, used)

    /// 結合で取り込めなかった述語を集める（最後に 1 つの Filter にまとめる）。
    let private leftoverPredicates
        (classified: ClassifiedPredicates)
        (leftRightPreds: Expr list)
        (joinPredicates: (Set<string> * Expr) array)
        (usedJoinPredicates: Set<int>)
        =
        classified.UnmovablePreds
        @ leftRightPreds
        @ (joinPredicates
           |> Array.indexed
           |> Array.choose (fun (k, (_, p)) -> if Set.contains k usedJoinPredicates then None else Some p)
           |> Array.toList)

    /// 束縛名から統計を引く（ctx と bindings を明示的に受け取る）。
    let private statsLookupFor (ctx: ExecContext) (bindings: SourceBinding list) (name: string) =
        statsLookup ctx name bindings

    /// SELECT 文を論理代数に変換する。
    /// `derived` は計画済みの派生テーブル（別名の小文字 -> 計画）。
    let buildLogicalWith (ctx: ExecContext) (stmt: SelectStatement) (derived: Map<string, PlannedQuery>) =
        result {
            let! bindings = PlanBuilderJoin.bindTables ctx derived stmt

            if stmt.From.IsNone && not (List.isEmpty stmt.Joins) then
                return! DbError.create ErrorKind.SyntaxError "JOIN には FROM が必要です" |> err
            else
                let allSchema = PlanBuilderJoin.concatSchemas bindings
                let! () = PlanBuilderJoin.validateStars stmt allSchema

                let! predicates =
                    match stmt.Where with
                    | None -> ret []
                    | Some w -> Binder.qualify allSchema w |> Result.map Predicate.splitConjuncts

                let bindingNames = bindings |> List.map PlanBuilderJoin.lowerName |> Set.ofList
                let classified = classifyPredicates bindingNames predicates
                let statsOf = statsLookupFor ctx bindings
                let leftRightTables = leftRightTableNames bindings stmt
                let leftRightPreds = leftRightPredicates classified leftRightTables bindings
                let joinPredicates' = List.toArray classified.JoinPredicates

                let! scans =
                    bindings
                    |> List.mapi (fun i b ->
                        PlanBuilderJoin.buildScan ctx.Catalog (scanPredicates classified leftRightTables i b) b)
                    |> all

                let scans' = List.toArray scans
                let estimates = scans' |> Array.map (AnalyzerStats.estimateRowsWith statsOf)

                let! joined, usedJoinPredicates =
                    joinTree ctx stmt scans' estimates statsOf joinPredicates' bindings

                let remaining =
                    leftoverPredicates classified leftRightPreds joinPredicates' usedJoinPredicates

                let remaining =
                    if List.isEmpty bindings then
                        remaining @ classified.ConstantPreds
                    else
                        remaining

                let! filtered = PlanBuilderJoin.withPredicates remaining joined
                let! withAgg = applyAggregate allSchema stmt filtered
                let! withSorted = applySort ctx stmt allSchema withAgg
                let! items = qualifyItems allSchema stmt.Items
                let projected = Logical.Project(items, withSorted)

                let deduped =
                    if stmt.Distinct then
                        Logical.Distinct projected
                    else
                        projected

                return! applyLimit stmt deduped
        }

    /// ORDER BY の序数を出力スキーマの列名へ解決する。
    let private sortKeyOfOutput (output: Schema) (k: SortKey) =
        match k.Expression with
        | Expr.Literal(Literal.Int n) ->
            if n < 1L || n > int64 output.Columns.Length then
                sprintf "ORDER BY の列番号 %d は範囲外です" n
                |> DbError.create ErrorKind.SyntaxError
                |> err
            else
                ret
                    { k with
                        Expression =
                            Expr.Column
                                {
                                    Qualifier = None
                                    Name = output.Columns.[int n - 1].Name
                                }
                    }
        | e -> ret { k with Expression = e }

    /// 集合演算全体に掛かる ORDER BY / LIMIT / OFFSET を論理木へ適用する。
    /// ORDER BY は先頭の SELECT の出力列（列名・別名・序数）で解決する。
    /// 枝単位の ORDER BY / LIMIT は持てない（構文上も全体に掛かる）。
    let applySetOperationTail (output: Schema) (stmt: SelectStatement) (tree: Logical) =
        result {
            let! keys = stmt.OrderBy |> List.map (sortKeyOfOutput output) |> all
            let sorted = if List.isEmpty keys then tree else Logical.Sort(keys, tree)

            let! limit =
                match stmt.Limit with
                | None -> ret -1
                | Some e -> PlanBuilderJoin.evalCount "LIMIT" e

            let! offset =
                match stmt.Offset with
                | None -> ret 0
                | Some e -> PlanBuilderJoin.evalCount "OFFSET" e

            if stmt.Limit.IsNone && stmt.Offset.IsNone then
                return sorted
            else
                return Logical.Limit(offset, limit, sorted)
        }
