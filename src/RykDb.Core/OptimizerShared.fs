// ===========================================================================
// OptimizerShared — スキーマ・列マスク・結合プランの共通計算。
// ===========================================================================

namespace RykDb.Core

/// ハッシュ結合の build 側。
/// 左が小さいときは左を build して右を 1回だけ流す。
type internal HashBuildSide =
    | HashBuildRight
    | HashBuildLeft

/// Join の結合待ち情報。
/// 右部分木の Op は左部分木を評価した後に作る
/// （評価順を left → right → join に保つため）。
type internal JoinFrame =
    {
        /// この結合の `Logical` ノード（EXPLAIN ANALYZE の実測行数のキー）。
        Node: Logical
        Kind: JoinKind
        Right: Logical
        On: Expr
        /// 右テーブルを除いたスキーマ（左部分木へ下ろすもの）
        LeftSchema: Schema
        RightSchema: Schema
        /// 右テーブルの参照名（別名含む）
        RightName: string
        Algorithm: JoinAlgorithm
        Keys: JoinKeys option
        /// インデックス列順の左キー位置
        LeftKeyIndices: int array
        /// ハッシュ結合の build 側
        BuildSide: HashBuildSide
    }

/// セミ/アンチ結合の実行方法（アルゴリズム・キー・索引引きの素材）。
type internal SemiAntiPlan =
    {
        Algorithm: JoinAlgorithm
        Keys: JoinKeys option
        LeftKeyIndices: int array
        RightName: string option
        RightScan: Logical option
        /// 右の内側の文脈（索引と別名の解決に使う）。
        RightContext: ExecContext option
    }

/// セミ / アンチ結合の実行プラン。
/// 出力スキーマは左のみ（右の行は出力しない）。
type internal SemiAntiFrame =
    {
        /// このノード（EXPLAIN ANALYZE の実測行数のキー）。
        Node: Logical
        /// アンチ結合なら true。
        IsAnti: bool
        On: Expr
        Right: Logical
        LeftSchema: Schema
        RightSchema: Schema
        Algorithm: JoinAlgorithm
        Keys: JoinKeys option
        /// インデックス列順の左キー位置
        LeftKeyIndices: int array
        /// 索引引きの対象（右の内側のテーブル名）。
        RightName: string option
        /// 索引引きで列マスクを引くための、右の内側の `Scan`。
        RightScan: Logical option
        /// 右の内側の文脈（索引と別名の解決に使う）。
        RightContext: ExecContext option
    }

/// マーク結合の実行プラン。
/// 出力は「左 + マーカー列」。
type internal MarkJoinFrame =
    {
        /// このノード（EXPLAIN ANALYZE の実測行数のキー）。
        Node: Logical
        MarkerName: string
        /// 内側 WHERE（相関を含む）。
        WhereOn: Expr
        /// `IN` のキー等値（`EXISTS` では None）。
        KeyOn: Expr option
        /// NULL になる条件（`EXISTS` では None）。
        NullKey: Expr option
        Right: Logical
        LeftSchema: Schema
        RightSchema: Schema
        Algorithm: JoinAlgorithm
        Keys: JoinKeys option
        /// `IN` のキー（`keyOn`）から取ったハッシュキー。
        /// 相関（`whereOn`）に等値キーが無いときだけ入り、`IN` のキーで内側を引く。
        InKeys: JoinKeys option
        /// インデックス列順の左キー位置
        LeftKeyIndices: int array
    }

/// 評価待ちの処理。
/// Result を消費してから次へ進む処理をクロージャではなく値として積む。
type internal ExecFrame =
    | FilterFrame of Expr * Schema
    /// 集約。`Logical` は EXPLAIN ANALYZE の実測行数（グループ数）のキー。
    | AggregateFrame of Logical * Expr list * (AggFunc * bool * bool * Expr) list * Schema
    | HavingFrame of Expr * (AggFunc * bool * bool * Expr) list * Expr list
    | DistinctFrame
    | SortFrame of SortKey list * Schema * Expr list * (AggFunc * bool * bool * Expr) list
    | LimitFrame of int * int
    /// 射影。第2・3要素は `*` の展開用（論理 = FROM 順）と評価用（実際の行レイアウト）のスキーマ。
    | ProjectFrame of SelectItem list * Schema * Schema * Expr list
    /// 派生テーブルの内側を評価し終えた。外側の実行文脈へ戻す。
    | DerivedFrame of ExecContext * Schema
    /// 左部分木を評価し終えた Join。次に右部分木を評価する。
    | JoinRightFrame of JoinFrame
    /// 左部分木を評価し終えた Index Nested Loop。右部分木は評価しない。
    | JoinIndexLeftFrame of JoinFrame
    /// 右部分木も評価し終えた Join。左 Op を保持している。
    | JoinApplyFrame of JoinFrame * Op
    /// セミ/アンチ結合の左部分木を評価し終えた（右を評価する）。
    | SemiJoinRightFrame of SemiAntiFrame
    /// セミ/アンチ結合の右部分木も評価し終えた。左 Op を保持している。
    | SemiJoinApplyFrame of SemiAntiFrame * Op
    /// マーク結合の左部分木を評価し終えた（右を評価する）。
    | MarkJoinRightFrame of MarkJoinFrame
    /// マーク結合の右部分木も評価し終えた。左 Op を保持している。
    | MarkJoinApplyFrame of MarkJoinFrame * Op
    /// 集合演算の枝を評価中（演算の種類・外側の文脈・外側の入力スキーマ・完了した枝の Op（逆順）・残りの枝）。
    | SetOpFrame of SetOperationKind * ExecContext * Schema * Op list * PlannedQuery list

/// 評価機の状態。
/// 木を 1つ降りるか、Op が上がってきたか。
type internal ExecStep =
    /// 第 3要素はストレージへ降ろせる件数ヒント（Some 0 は「0行」）。
    /// 第 4要素は索引 fetch の前に評価する述語（被覆列だけを参照）。
    | EvalNode of Logical * Schema * int option * Expr option
    | ApplyOp of Op

/// 出力スキーマのメモ。実行・EXPLAIN の 1回分だけ使う。
/// `Logical` は参照等価で、ノード参照は木の中で一意なので文脈はキーに含めない
/// （同じノードは常に同じ実行文脈からだけ問い合わされる）。
type internal OutputSchemaMemo() =
    let cache =
        System.Collections.Generic.Dictionary<obj, Schema> HashIdentity.Reference

    member _.TryFind(tree: Logical) =
        match cache.TryGetValue(box tree) with
        | true, schema -> Some schema
        | false, _ -> None

    member _.Add(tree: Logical, schema: Schema) = cache.[box tree] <- schema

module internal OptimizerShared =
    /// ハッシュ結合の build 側を推定行数で決める。
    /// LEFT JOIN は左行を保存する必要があるため常に右を build する。
    let hashBuildSide
        (statsOf: string -> TableStats option)
        (algorithm: JoinAlgorithm)
        (kind: JoinKind)
        (left: Logical)
        (right: Logical)
        =
        match algorithm, kind with
        | JoinAlgorithm.HashJoin, (JoinKind.Inner | JoinKind.Cross) ->
            if AnalyzerStats.estimateRowsWith statsOf left < AnalyzerStats.estimateRowsWith statsOf right then
                HashBuildLeft
            else
                HashBuildRight
        | _ -> HashBuildRight

    /// テーブルスキーマの既定値（未登録なら空）。
    let defaultSchema (ctx: ExecContext) (name: string) =
        match ExecContext.schemaOf name ctx with
        | Ok s -> s
        | Error _ ->
            {
                Name = name
                Storage = Keyspace.table name
                Columns = []
                PrimaryKey = []
                Indexes = []
            }

    /// 文脈からテーブル統計を引く。
    let statsOfContext (ctx: ExecContext) (name: string) = ExecContext.statsOf name ctx

    /// テーブル名から schema を引く。
    let tableOf (ctx: ExecContext) (name: string) =
        match ExecContext.schemaOf name ctx with
        | Ok s -> Some s
        | Error _ -> None

    /// 実行に影響しないラッパを剥がす。
    [<TailCall>]
    let rec stripWrappers =
        function
        | Logical.Sort(_, child) -> stripWrappers child
        | Logical.Limit(_, _, child) -> stripWrappers child
        | Logical.Distinct child -> stripWrappers child
        | Logical.Having(_, _, _, child) -> stripWrappers child
        | Logical.Filter(_, child) -> stripWrappers child
        | Logical.Project(_, child) -> stripWrappers child
        | other -> other

    /// 集約結果の出力列を作る。
    let private aggregateColumn name =
        {
            Name = name
            Qualifier = None
            DataType = None
        }

    /// 集約の出力スキーマを作る。
    let private aggregateSchema (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) =
        let groupColumns = groupBy |> List.map (Expr.toDisplayString >> aggregateColumn)

        let aggColumns =
            aggs
            |> List.map (fun (f, star, _, arg) ->
                let suffix = if star then "*" else Expr.toDisplayString arg
                aggregateColumn (sprintf "%s(%s)" f.Name suffix))

        { Schema.Empty with
            Columns = Array.append (List.toArray groupColumns) (List.toArray aggColumns)
        }

    /// マーク結合が足すマーカー列（TRUE / FALSE / NULL）。
    let private markerSchema (name: string) =
        { Schema.Empty with
            Columns =
                [|
                    {
                        Name = name
                        Qualifier = None
                        DataType = Some DataType.Boolean
                    }
                |]
        }

    /// 結合を含まないノードの出力スキーマ。
    let private baseSchemaOf (ctx: ExecContext) (inSchema: Schema) =
        function
        | Logical.Aggregate(groupBy, aggs, _) -> aggregateSchema groupBy aggs
        | Logical.Derived plan
        | Logical.SetOp(_, plan :: _) -> plan.Output
        | Logical.Scan(name, _) -> Schema.ofTable name None (defaultSchema ctx name)
        | Logical.Values _ -> Schema.Empty
        | _ -> inSchema

    /// 出力スキーマを求める作業項目。
    /// 右部分木のスキーマは後順でしか決まらないが、
    /// 作業リストへ積んでおけば木の形に依存せず左から順に連結できる。
    type private SchemaWork =
        /// 木の出力スキーマを求めて連結する。
        | SchemaOf of Logical
        /// 右部分木のスキーマを求めて連結する（結合の部分木なら中を左からたどり直す）。
        | RightSchemaOf of string * Logical
        /// 直前に連結したスキーマへマーカー列を足す（MarkJoin 用）。
        | AppendMarker of string

    /// 結合木を左から深さ優先でたどり、各ノードのスキーマを連結する。
    /// 右部分木（bushy）は作業リストに積むので、木の深さに依存せずスタックは一定。
    [<TailCall>]
    let rec private outputSchema (ctx: ExecContext) (inSchema: Schema) (acc: Schema) (work: SchemaWork list) =
        match work with
        | [] -> acc
        | SchemaOf tree :: rest ->
            match stripWrappers tree with
            | Logical.Join(_, name, _, left, right) ->
                outputSchema ctx inSchema acc (SchemaOf left :: RightSchemaOf(name, right) :: rest)
            | Logical.SemiJoin(_, left, _)
            | Logical.AntiJoin(_, left, _) -> outputSchema ctx inSchema acc (SchemaOf left :: rest)
            | Logical.MarkJoin(name, _, _, _, left, _) ->
                outputSchema ctx inSchema acc (SchemaOf left :: AppendMarker name :: rest)
            | leaf -> outputSchema ctx inSchema (Schema.concat acc (baseSchemaOf ctx inSchema leaf)) rest
        | RightSchemaOf(name, right) :: rest ->
            match stripWrappers right with
            | Logical.Derived plan -> outputSchema ctx inSchema (Schema.concat acc plan.Output) rest
            | Logical.Join _ as subtree -> outputSchema ctx inSchema acc (SchemaOf subtree :: rest)
            | Logical.SemiJoin _
            | Logical.AntiJoin _ as subtree -> outputSchema ctx inSchema acc (SchemaOf subtree :: rest)
            | _ ->
                outputSchema ctx inSchema (Schema.concat acc (Schema.ofTable name None (defaultSchema ctx name))) rest
        | AppendMarker name :: rest -> outputSchema ctx inSchema (Schema.concat acc (markerSchema name)) rest

    /// 論理木の出力スキーマを求める。
    let outputOf (ctx: ExecContext) (inSchema: Schema) (tree: Logical) =
        outputSchema ctx inSchema Schema.Empty [ SchemaOf tree ]

    /// 出力スキーマを求める作業項目。
    type private OutputJob =
        | NeedNode of Logical
        | PutWrapper of Logical * Logical
        | PutJoin of Logical * Logical * Logical
        /// セミ/アンチ結合の出力スキーマは左部分木と同じ。
        | PutLeftSchemaOf of Logical * Logical
        /// マーク結合の出力スキーマは「左 + マーカー列」。
        | PutMarkSchema of Logical * Logical * string

    /// NeedNode 作業項目を処理する（子ノードを積むか、スキーマを確定する）。
    let private processNeedNode
        (ctx: ExecContext)
        (inSchema: Schema)
        (memo: OutputSchemaMemo)
        (node: Logical)
        (rest: OutputJob list)
        =
        match memo.TryFind node with
        | Some _ -> rest
        | None ->
            match node with
            | Logical.Scan _
            | Logical.Values _
            | Logical.Aggregate _
            | Logical.Derived _
            | Logical.SetOp _ ->
                memo.Add(node, baseSchemaOf ctx inSchema node)
                rest
            | Logical.Filter(_, child)
            | Logical.Sort(_, child)
            | Logical.Limit(_, _, child)
            | Logical.Distinct child
            | Logical.Having(_, _, _, child)
            | Logical.Project(_, child) -> NeedNode child :: PutWrapper(node, child) :: rest
            | Logical.Join(_, _, _, left, right) ->
                NeedNode left :: NeedNode right :: PutJoin(node, left, right) :: rest
            | Logical.SemiJoin(_, left, right)
            | Logical.AntiJoin(_, left, right) -> NeedNode left :: NeedNode right :: PutLeftSchemaOf(node, left) :: rest
            | Logical.MarkJoin(name, _, _, _, left, right) ->
                NeedNode left :: NeedNode right :: PutMarkSchema(node, left, name) :: rest

    /// 作業項目 1つを処理し、残りの作業リストを返す。
    let private processOutputJob (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) (rest: OutputJob list) =
        function
        | NeedNode node -> processNeedNode ctx inSchema memo node rest
        | PutWrapper(parent, child) ->
            match memo.TryFind child with
            | Some schema -> memo.Add(parent, schema)
            | None -> ()

            rest
        | PutJoin(parent, left, right) ->
            match memo.TryFind left, memo.TryFind right with
            | Some leftSchema, Some rightSchema -> memo.Add(parent, Schema.concat leftSchema rightSchema)
            | _ -> ()

            rest
        | PutLeftSchemaOf(parent, left) ->
            match memo.TryFind left with
            | Some leftSchema -> memo.Add(parent, leftSchema)
            | None -> ()

            rest
        | PutMarkSchema(parent, left, name) ->
            match memo.TryFind left with
            | Some leftSchema -> memo.Add(parent, Schema.concat leftSchema (markerSchema name))
            | None -> ()

            rest

    /// 出力スキーマの作業項目を末尾再帰で処理する。
    [<TailCall>]
    let rec private fillOutputSchemasLoop (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) =
        function
        | [] -> ()
        | job :: rest -> fillOutputSchemasLoop ctx inSchema memo (processOutputJob ctx inSchema memo rest job)

    /// 部分木の全ノードの出力スキーマを後順で求め、メモに入れる。
    /// 明示スタックなので木の形に依存せずスタックは一定。
    let private fillOutputSchemas (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) (root: Logical) =
        fillOutputSchemasLoop ctx inSchema memo [ NeedNode root ]

    /// 出力スキーマをメモから引く（未計算なら部分木を 1パスで計算してから引く）。
    let outputOfMemo (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) (tree: Logical) =
        match memo.TryFind tree with
        | Some schema -> schema
        | None ->
            fillOutputSchemas ctx inSchema memo tree

            match memo.TryFind tree with
            | Some schema -> schema
            | None -> outputOf ctx inSchema tree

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
        let leftSchema = outputOfMemo item.Context item.Input memo left
        let rightSchema = outputOfMemo item.Context item.Input memo right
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
        let leftSchema = outputOfMemo item.Context item.Input memo left
        let rightSchema = outputOfMemo item.Context item.Input memo right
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
        let innerOutput = outputOfMemo plan.Context plan.Input memo plan.Tree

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
                Needed = scanAllColumns (outputOfMemo plan.Context plan.Input memo plan.Tree)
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
            let childSchema = outputOfMemo item.Context item.Input memo child

            masks,
            scanNeedsChild item (Set.union item.Needed (scanRefsOf childSchema p)) child
            :: rest
        | Logical.Project(items, child) ->
            let childSchema = outputOfMemo item.Context item.Input memo child
            let projection = SelectProjection.create childSchema items

            masks,
            scanNeedsChild item (scanRefsOfAll childSchema projection.Expressions) child
            :: rest
        | Logical.Sort(keys, child) ->
            let childSchema = outputOfMemo item.Context item.Input memo child
            let keyExprs = keys |> List.map _.Expression

            masks,
            scanNeedsChild item (Set.union item.Needed (scanRefsOfAll childSchema keyExprs)) child
            :: rest
        | Logical.Aggregate(groupBy, aggs, child) ->
            let childSchema = outputOfMemo item.Context item.Input memo child

            let exprs =
                groupBy
                @ (aggs
                   |> List.filter (fun (_, star, _, _) -> not star)
                   |> List.map (fun (_, _, _, arg) -> arg))

            masks, scanNeedsChild item (scanRefsOfAll childSchema exprs) child :: rest
        | Logical.Having(h, aggs, groupBy, child) ->
            let aggSchema = aggregateSchema groupBy aggs

            masks,
            scanNeedsChild item (Set.union item.Needed (scanRefsOf aggSchema h)) child
            :: rest
        | Logical.Distinct child ->
            let childSchema = outputOfMemo item.Context item.Input memo child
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
                Needed = scanAllColumns (outputOfMemo ctx inSchema memo tree)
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

    /// セミ/アンチ結合の右（派生テーブル）の内側の `Scan`。
    /// 索引引きの列マスクは、内側の走査が要求するマスクから作る。
    [<TailCall>]
    let rec private innerScanOf =
        function
        | Logical.Scan _ as scan -> Some scan
        | Logical.Filter(_, child) -> innerScanOf child
        | Logical.Derived plan -> innerScanOf plan.Tree
        | _ -> None

    /// セミ/アンチ結合の索引引き候補（右が派生テーブルで、外側が小さいときだけ）。
    let private semiAntiIndexedPlan
        (ctx: ExecContext)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Logical)
        (right: Logical)
        (on: Expr)
        (keys: JoinKeys option)
        =
        match right, keys with
        | Logical.Derived plan, Some _ ->
            match Analyzer.joinKeyPairs leftSchema rightSchema on with
            | Some strict ->
                let stats = statsOfContext ctx
                let leftRows = AnalyzerStats.estimateRowsWith stats left

                if leftRows > 32.0 then
                    None
                else
                    let innerStats = statsOfContext plan.Context
                    let innerTable = tableOf plan.Context

                    match Analyzer.joinRightLookupFor innerStats innerTable rightSchema plan.Tree strict with
                    | Some(rightName, lookup, lefts, extra) ->
                        let residual = Option.toList strict.Residual @ extra |> Predicate.joinConjuncts
                        Some(plan.Context, rightName, lookup, lefts, strict, residual)
                    | None -> None
            | None -> None
        | _ -> None

    /// セミ/アンチ結合の実行方法（アルゴリズム・キー・索引引きの素材）。
    let semiAntiPlan
        (ctx: ExecContext)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Logical)
        (right: Logical)
        (on: Expr)
        =
        let stats = statsOfContext ctx
        let tables = tableOf ctx

        let algorithm, keys, leftKeyIndices =
            Analyzer.chooseSemiAntiAlgorithmWith stats tables leftSchema rightSchema None left right on

        let indexed = semiAntiIndexedPlan ctx leftSchema rightSchema left right on keys

        match indexed with
        | Some(rightContext, rightName, lookup, lefts, strict, residual) ->
            {
                Algorithm = JoinAlgorithm.IndexNestedLoop lookup
                Keys = Some { strict with Residual = residual }
                LeftKeyIndices = lefts
                RightName = Some rightName
                RightScan = innerScanOf right
                RightContext = Some rightContext
            }
        | None ->
            let algorithm =
                match algorithm with
                | JoinAlgorithm.MergeJoin -> JoinAlgorithm.HashJoin
                | other -> other

            {
                Algorithm = algorithm
                Keys = keys
                LeftKeyIndices = defaultArg leftKeyIndices [||]
                RightName = None
                RightScan = None
                RightContext = None
            }
