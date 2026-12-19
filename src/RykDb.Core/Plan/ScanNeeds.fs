// ===========================================================================
// ScanNeeds — Scanが必要とする列の後方伝播と列マスク。
// 依存: Expr / Logical / OutputSchema / Schema / SelectProjection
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

    /// 式が直接参照する列参照を集める。
    let private exprRefsOf =
        Expr.fold
            (fun acc x ->
                match x with
                | Expr.Column c -> c :: acc
                | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                | _ -> acc)
            []

    /// 列参照の位置を求める（解決不能はNone）。
    let private resolvedRefsOf (schema: Schema) (refs: ColumnRef list) =
        refs |> List.map (scanResolveRef schema)

    /// 解決結果を列位置の集合へまとめる（解決不能なら全列）。
    let private resolvedSetOf (schema: Schema) (resolved: int option list) =
        if List.exists Option.isNone resolved then
            scanAllColumns schema
        else
            resolved |> List.choose id |> Set.ofList

    /// 式が参照する列位置の集合を返す。
    let scanRefsOf (schema: Schema) (e: Expr) =
        if Expr.hasAnySubquery e then
            scanAllColumns schema
        else
            resolvedSetOf schema (resolvedRefsOf schema (exprRefsOf e))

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

    /// 左右のスキーマと連結スキーマを求める。
    let private joinSchemasOf (memo: OutputSchemaMemo) (item: ScanNeedsJob) (left: Logical) (right: Logical) =
        let leftSchema = OutputSchema.outputOfMemo item.Context item.Input memo left
        let rightSchema = OutputSchema.outputOfMemo item.Context item.Input memo right
        leftSchema, rightSchema, Schema.concat leftSchema rightSchema

    /// 必要列を左右へ分割する（右は左幅だけずらす）。
    let private splitNeededByWidth (needed: Set<int>) (leftWidth: int) =
        let leftNeeded = needed |> Set.filter (fun i -> i < leftWidth)

        let rightNeeded =
            needed
            |> Set.filter (fun i -> i >= leftWidth)
            |> Set.map (fun i -> i - leftWidth)

        leftNeeded, rightNeeded

    /// 左右の子作業項目を作る。
    let private joinChildJobs
        (item: ScanNeedsJob)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (leftNeeded: Set<int>)
        (rightNeeded: Set<int>)
        (left: Logical)
        (right: Logical)
        =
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

    /// JOINの左右へ必要列を分割し、子の作業項目を作る。
    let private scanNeedsJoinJobs
        (memo: OutputSchemaMemo)
        (item: ScanNeedsJob)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema, rightSchema, joined = joinSchemasOf memo item left right
        let withOn = Set.union item.Needed (scanRefsOf joined on)
        let leftNeeded, rightNeeded = splitNeededByWidth withOn leftSchema.Columns.Length
        joinChildJobs item leftSchema rightSchema leftNeeded rightNeeded left right

    /// セミ/アンチ結合の左右へ必要列を分割し、子の作業項目を作る。
    /// 出力は左のみなので、`Needed` はすべて左に渡す。ONの右側は右部分木へ渡す。
    /// マーク結合は同じ形で、述語が2つ（一致・NULL）になる。
    let private scanNeedsSemiJobs
        (memo: OutputSchemaMemo)
        (item: ScanNeedsJob)
        (on: Expr list)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema, rightSchema, joined = joinSchemasOf memo item left right
        let onRefs = scanRefsOfAll joined on
        let leftNeeded, rightNeeded = splitNeededByWidth onRefs leftSchema.Columns.Length
        joinChildJobs item leftSchema rightSchema (Set.union item.Needed leftNeeded) rightNeeded left right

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

    /// Scanの列マスクを作る。
    let private scanMaskOf (item: ScanNeedsJob) =
        Array.init item.Input.Columns.Length (fun i -> Set.contains i item.Needed)

    /// 子の入力スキーマを求める。
    let private childSchemaOf (memo: OutputSchemaMemo) (item: ScanNeedsJob) (child: Logical) =
        OutputSchema.outputOfMemo item.Context item.Input memo child

    /// Filterが子へ要求する列。
    let private filterNeededOf (item: ScanNeedsJob) (childSchema: Schema) (p: Expr) =
        Set.union item.Needed (scanRefsOf childSchema p)

    /// Projectが子へ要求する列。
    let private projectNeededOf (childSchema: Schema) (items: SelectItem list) =
        let projection = SelectProjection.create childSchema items
        scanRefsOfAll childSchema projection.Expressions

    /// Sortが子へ要求する列。
    let private sortNeededOf (item: ScanNeedsJob) (childSchema: Schema) (keys: SortKey list) =
        Set.union item.Needed (scanRefsOfAll childSchema (keys |> List.map _.Expression))

    /// Aggregateが子へ要求する列（star集約は引数を参照しない）。
    let private aggregateExprsOf (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) =
        groupBy
        @ (aggs
           |> List.filter (fun (_, star, _, _) -> not star)
           |> List.map (fun (_, _, _, arg) -> arg))

    /// Havingが子へ要求する列。
    let private havingNeededOf
        (item: ScanNeedsJob)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (h: Expr)
        =
        Set.union item.Needed (scanRefsOf (OutputSchema.aggregateSchema groupBy aggs) h)

    /// 作業項目1つを処理し、確定したScanのマスクと残りの作業リストを返す。
    let private processScanNeedsJob
        (memo: OutputSchemaMemo)
        (masks: (obj * bool array) list)
        (item: ScanNeedsJob)
        (rest: ScanNeedsJob list)
        =
        match item.Tree with
        | Logical.Scan _ as node -> (box node, scanMaskOf item) :: masks, rest
        | Logical.Filter(p, child) ->
            let childSchema = childSchemaOf memo item child
            masks, scanNeedsChild item (filterNeededOf item childSchema p) child :: rest
        | Logical.Project(items, child) ->
            let childSchema = childSchemaOf memo item child
            masks, scanNeedsChild item (projectNeededOf childSchema items) child :: rest
        | Logical.Sort(keys, child) ->
            let childSchema = childSchemaOf memo item child
            masks, scanNeedsChild item (sortNeededOf item childSchema keys) child :: rest
        | Logical.Aggregate(groupBy, aggs, child) ->
            let childSchema = childSchemaOf memo item child

            masks,
            scanNeedsChild item (scanRefsOfAll childSchema (aggregateExprsOf groupBy aggs)) child
            :: rest
        | Logical.Having(h, aggs, groupBy, child) ->
            masks, scanNeedsChild item (havingNeededOf item groupBy aggs h) child :: rest
        | Logical.Distinct child ->
            let childSchema = childSchemaOf memo item child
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

    /// ルート作業項目を作る（全列が必要）。
    let private rootJobOf (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) (tree: Logical) =
        {
            Context = ctx
            Input = inSchema
            Needed = scanAllColumns (OutputSchema.outputOfMemo ctx inSchema memo tree)
            Tree = tree
        }

    /// 同じScanのマスクをORで統合して参照等価の辞書を作る。
    let private maskDictionaryOf (entries: (obj * bool array) list) =
        let pairs =
            (System.Collections.Generic.Dictionary<obj, bool array> HashIdentity.Reference, entries)
            ||> List.fold (fun dict (key, mask) ->
                match dict.TryGetValue key with
                | true, existing -> dict.[key] <- Array.map2 (||) existing mask
                | false, _ -> dict.[key] <- mask

                dict)
            |> Seq.map (fun kv -> System.Collections.Generic.KeyValuePair<obj, bool array>(kv.Key, kv.Value))

        System.Collections.Immutable.ImmutableDictionary.CreateRange<obj, bool array>(HashIdentity.Reference, pairs)

    /// 出力列の必要集合を後方伝播し、各Scanの列マスクを求める。
    /// `Logical` は参照等価の `obj` キーで覚える（構造比較はできない）。
    let scanNeedsMasks (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) (tree: Logical) =
        rootJobOf ctx inSchema memo tree
        |> List.singleton
        |> scanNeedsLoop memo []
        |> maskDictionaryOf
