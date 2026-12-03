// ===========================================================================
// ScanNeeds — Scan が必要とする列の後方伝播と列マスク。
// ===========================================================================

namespace RykDb.Core

module internal ScanNeeds =
    /// スキーマの全列位置を返す。
    let private scanAllColumns (schema: Schema) =
        if schema.Columns.Length = 0 then
            Set.empty
        else
            Set.ofSeq [ 0 .. schema.Columns.Length - 1 ]

    /// 列参照を位置へ解決する（修飾子なしも試す）。
    let private scanResolveRef (schema: Schema) (r: ColumnRef) =
        match Schema.resolve r schema with
        | Ok i -> Some i
        | Error _ ->
            match Schema.resolve { Qualifier = None; Name = r.Name } schema with
            | Ok i -> Some i
            | Error _ -> None

    /// 式が参照する列位置の集合を返す。
    let scanRefsOf (schema: Schema) (e: Expr) =
        if Expr.hasAnySubquery e then
            scanAllColumns schema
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

            let resolved = refs |> List.map (scanResolveRef schema)

            if List.exists Option.isNone resolved then
                scanAllColumns schema
            else
                resolved |> List.choose id |> Set.ofList

    /// 複数の式が参照する列位置を合わせる。
    let private scanRefsOfAll (schema: Schema) (exprs: Expr list) =
        exprs |> List.fold (fun acc e -> Set.union acc (scanRefsOf schema e)) Set.empty

    /// 必要列の後方伝播の作業項目。
    /// ノードと、そのノードを実行するときの文脈・入力スキーマ・必要な列位置を持つ。
    type private ScanNeedsJob =
        {
            Context: ExecContext
            Input: Schema
            Needed: Set<int>
            Tree: Logical
        }

    /// 子ノードの作業項目を作る（文脈と入力スキーマを引き継ぐ）。
    let private scanNeedsChild (item: ScanNeedsJob) (needed: Set<int>) (child: Logical) =
        {
            Context = item.Context
            Input = item.Input
            Needed = needed
            Tree = child
        }

    /// JOIN の左右へ必要列を分割し、子の作業項目を作る。
    let private scanNeedsJoinJobs
        (memo: OutputSchemaMemo)
        (item: ScanNeedsJob)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = OutputSchema.outputOfMemo item.Context item.Input memo left
        let rightSchema = OutputSchema.outputOfMemo item.Context item.Input memo right
        let joined = Schema.concat leftSchema rightSchema
        let withOn = Set.union item.Needed (scanRefsOf joined on)
        let leftWidth = leftSchema.Columns.Length
        let leftNeeded = withOn |> Set.filter (fun i -> i < leftWidth)

        let rightNeeded =
            withOn
            |> Set.filter (fun i -> i >= leftWidth)
            |> Set.map (fun i -> i - leftWidth)

        let leftJob =
            { item with
                Input = leftSchema
                Needed = leftNeeded
                Tree = left
            }

        let rightJob =
            { item with
                Input = rightSchema
                Needed = rightNeeded
                Tree = right
            }

        [ leftJob; rightJob ]

    /// セミ/アンチ結合の左右へ必要列を分割し、子の作業項目を作る。
    /// 出力は左のみなので、`Needed` はすべて左に渡す。ON の右側は右部分木へ渡す。
    /// マーク結合は同じ形で、述語が 2 つ（一致・NULL）になる。
    let private scanNeedsSemiJobs
        (memo: OutputSchemaMemo)
        (item: ScanNeedsJob)
        (on: Expr list)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = OutputSchema.outputOfMemo item.Context item.Input memo left
        let rightSchema = OutputSchema.outputOfMemo item.Context item.Input memo right
        let joined = Schema.concat leftSchema rightSchema
        let onRefs = scanRefsOfAll joined on
        let leftWidth = leftSchema.Columns.Length

        let leftNeeded =
            Set.union item.Needed (onRefs |> Set.filter (fun i -> i < leftWidth))

        let rightNeeded =
            onRefs
            |> Set.filter (fun i -> i >= leftWidth)
            |> Set.map (fun i -> i - leftWidth)

        [
            { item with
                Input = leftSchema
                Needed = leftNeeded
                Tree = left
            }
            { item with
                Input = rightSchema
                Needed = rightNeeded
                Tree = right
            }
        ]

    /// 派生テーブルの内側の作業項目を作る。
    let private scanNeedsDerivedJob (memo: OutputSchemaMemo) (item: ScanNeedsJob) (plan: PlannedQuery) =
        let innerOutput = OutputSchema.outputOfMemo plan.Context plan.Input memo plan.Tree

        let innerNeeded =
            item.Needed |> Set.filter (fun i -> i < innerOutput.Columns.Length)

        {
            Context = plan.Context
            Input = plan.Input
            Needed = innerNeeded
            Tree = plan.Tree
        }

    /// 集合演算の各枝の作業項目を作る（各枝は全列を必要とする）。
    let private scanNeedsSetOpJobs (memo: OutputSchemaMemo) (plans: PlannedQuery list) =
        plans
        |> List.map (fun plan ->
            {
                Context = plan.Context
                Input = plan.Input
                Needed = scanAllColumns (OutputSchema.outputOfMemo plan.Context plan.Input memo plan.Tree)
                Tree = plan.Tree
            })

    /// 作業項目 1つを処理し、確定した Scan のマスクと残りの作業リストを返す。
    let private processScanNeedsJob
        (memo: OutputSchemaMemo)
        (masks: (obj * bool array) list)
        (item: ScanNeedsJob)
        (rest: ScanNeedsJob list)
        =
        match item.Tree with
        | Logical.Scan _ as node ->
            let mask =
                Array.init item.Input.Columns.Length (fun i -> Set.contains i item.Needed)

            (box node, mask) :: masks, rest
        | Logical.Filter(p, child) ->
            let childSchema = OutputSchema.outputOfMemo item.Context item.Input memo child

            masks,
            scanNeedsChild item (Set.union item.Needed (scanRefsOf childSchema p)) child
            :: rest
        | Logical.Project(items, child) ->
            let childSchema = OutputSchema.outputOfMemo item.Context item.Input memo child
            let projection = SelectProjection.create childSchema items

            masks,
            scanNeedsChild item (scanRefsOfAll childSchema projection.Expressions) child
            :: rest
        | Logical.Sort(keys, child) ->
            let childSchema = OutputSchema.outputOfMemo item.Context item.Input memo child
            let keyExprs = keys |> List.map _.Expression

            masks,
            scanNeedsChild item (Set.union item.Needed (scanRefsOfAll childSchema keyExprs)) child
            :: rest
        | Logical.Aggregate(groupBy, aggs, child) ->
            let childSchema = OutputSchema.outputOfMemo item.Context item.Input memo child

            let exprs =
                groupBy
                @ (aggs
                   |> List.filter (fun (_, star, _, _) -> not star)
                   |> List.map (fun (_, _, _, arg) -> arg))

            masks, scanNeedsChild item (scanRefsOfAll childSchema exprs) child :: rest
        | Logical.Having(h, aggs, groupBy, child) ->
            let aggSchema = OutputSchema.aggregateSchema groupBy aggs

            masks,
            scanNeedsChild item (Set.union item.Needed (scanRefsOf aggSchema h)) child
            :: rest
        | Logical.Distinct child ->
            let childSchema = OutputSchema.outputOfMemo item.Context item.Input memo child
            masks, scanNeedsChild item (scanAllColumns childSchema) child :: rest
        | Logical.Limit(_, _, child) -> masks, scanNeedsChild item item.Needed child :: rest
        | Logical.Join(_, _, on, left, right) -> masks, scanNeedsJoinJobs memo item on left right @ rest
        | Logical.SemiJoin(on, left, right)
        | Logical.AntiJoin(on, left, right) -> masks, scanNeedsSemiJobs memo item [ on ] left right @ rest
        | Logical.MarkJoin(_, whereOn, keyOn, nullKey, left, right) ->
            masks,
            scanNeedsSemiJobs memo item (whereOn :: (Option.toList keyOn @ Option.toList nullKey)) left right
            @ rest
        | Logical.Derived plan -> masks, scanNeedsDerivedJob memo item plan :: rest
        | Logical.SetOp(_, plans) -> masks, scanNeedsSetOpJobs memo plans @ rest
        | Logical.Values _ -> masks, rest

    /// 必要列を後方伝播する作業を末尾再帰で処理する。
    /// 明示スタックなので木の形に依存せずスタックは一定。
    [<TailCall>]
    let rec private scanNeedsLoop (memo: OutputSchemaMemo) (masks: (obj * bool array) list) =
        function
        | [] -> masks
        | item :: rest ->
            let masks, next = processScanNeedsJob memo masks item rest
            scanNeedsLoop memo masks next

    /// 出力列の必要集合を後方伝播し、各 Scan の列マスクを求める。
    /// `Logical` は参照等価の `obj` キーで覚える（構造比較はできない）。
    let scanNeedsMasks (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) (tree: Logical) =
        let root =
            {
                Context = ctx
                Input = inSchema
                Needed = scanAllColumns (OutputSchema.outputOfMemo ctx inSchema memo tree)
                Tree = tree
            }

        let entries = scanNeedsLoop memo [] [ root ]

        let pairs =
            (System.Collections.Generic.Dictionary<obj, bool array> HashIdentity.Reference, entries)
            ||> List.fold (fun dict (key, mask) ->
                match dict.TryGetValue key with
                | true, existing -> dict.[key] <- Array.map2 (||) existing mask
                | false, _ -> dict.[key] <- mask

                dict)
            |> Seq.map (fun kv -> System.Collections.Generic.KeyValuePair<obj, bool array>(kv.Key, kv.Value))

        System.Collections.Immutable.ImmutableDictionary.CreateRange<obj, bool array>(HashIdentity.Reference, pairs)
