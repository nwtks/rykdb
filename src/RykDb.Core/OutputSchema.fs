// ===========================================================================
// OutputSchema — 出力スキーマの推論とメモ。
// ===========================================================================

namespace RykDb.Core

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

module internal OutputSchema =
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
    let aggregateSchema (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) =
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
