// ===========================================================================
// OptimizerExec — 論理代数を pull 演算子へ変換して実行する。
// ===========================================================================

namespace RykDb.Core

open OptimizerShared

module internal OptimizerExec =
    /// 集約ノードの GROUP BY 式を拾う。
    let internal groupByOf (tree: Logical) =
        match stripWrappers tree with
        | Logical.Aggregate(groupBy, _, _) -> groupBy
        | _ -> []

    /// 子（ラッパ越し）が集約なら GROUP BY と集約の一覧を返す。
    /// 集約後の ORDER BY を、グループ値・集約値のスロット参照へ置き換えるために使う。
    let internal aggregateOf (tree: Logical) =
        match stripWrappers tree with
        | Logical.Aggregate(groupBy, aggs, _) -> Some(groupBy, aggs)
        | _ -> None

    /// 評価行を論理スキーマ（FROM 順）の行へ写す関数。
    /// 評価スキーマの列がすべて論理スキーマに属するときだけ作る
    /// （集約後など行の形が違うスキーマでは `None`）。
    /// 評価行に無い論理列は `SqlValue.Unloaded` で埋め、外側参照として解決させない
    /// （結合途中の行から後続テーブルを参照した場合は評価時の NameError になる）。
    let internal rowRemap (logical: Schema) (evaluated: Schema) =
        let positions =
            evaluated.Columns
            |> Array.map (fun c ->
                match
                    Schema.resolve
                        {
                            Qualifier = c.Qualifier
                            Name = c.Name
                        }
                        logical
                with
                | Ok i -> i
                | Error _ -> -1)

        if positions |> Array.exists (fun i -> i < 0) then
            None
        else
            let source = Array.create logical.Columns.Length -1
            positions |> Array.iteri (fun fromIdx toIdx -> source.[toIdx] <- fromIdx)

            if source |> Array.mapi (fun i p -> i = p) |> Array.forall id then
                None
            else
                Some(fun (row: SqlValue array) ->
                    Array.init source.Length (fun i ->
                        let j = source.[i]

                        if j >= 0 && j < row.Length then
                            row.[j]
                        else
                            SqlValue.Unloaded))

    /// 式に含まれる相関サブクエリへ、評価行を論理スキーマ（FROM 順）へ写す処理を挟む。
    /// 結合順を並べ替えても、相関サブクエリの外側参照が正しい列を読むようにする。
    /// 相関サブクエリを含まない式には何もしない（行ごとの割当を増やさない）。
    let internal adaptCorrelated (logical: Schema) (evaluated: Schema) (e: Expr) =
        if not (Expr.hasCorrelated e) then
            e
        else
            match rowRemap logical evaluated with
            | None -> e
            | Some remap ->
                Expr.rewrite
                    (fun x ->
                        match x with
                        | Expr.CorrelatedSubquery c ->
                            Expr.CorrelatedSubquery
                                { c with
                                    Run = fun row -> c.Run(remap row)
                                }
                        | _ -> x)
                    e
                |> function
                    | Ok rewritten -> rewritten
                    | Error _ -> e

    /// 入れ子ループ結合を実行する。
    let internal execNestedLoopJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> OpsJoin.innerJoin ctx.Budget frame.LeftSchema left frame.RightSchema right frame.On
        | JoinKind.Left -> OpsJoin.leftJoin ctx.Budget frame.LeftSchema left frame.RightSchema right frame.On

    /// ハッシュ結合を実行する（build 側と INNER/LEFT の組み合わせを振り分ける）。
    let internal execHashJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Keys with
        | None -> err (DbError.internalError "ハッシュ結合に結合キーがありません")
        | Some keys ->
            match frame.Kind with
            | JoinKind.Inner
            | JoinKind.Cross ->
                match frame.BuildSide with
                | HashBuildLeft ->
                    OpsJoinHash.innerJoinHashBuildLeft
                        ctx.Budget
                        frame.LeftSchema
                        left
                        keys.LeftIndices
                        frame.RightSchema
                        right
                        keys.RightIndices
                        keys.Residual
                | HashBuildRight ->
                    OpsJoinHash.innerJoinHash
                        ctx.Budget
                        frame.LeftSchema
                        left
                        keys.LeftIndices
                        frame.RightSchema
                        right
                        keys.RightIndices
                        keys.Residual
            | JoinKind.Left ->
                OpsJoinHash.leftJoinHash
                    ctx.Budget
                    frame.LeftSchema
                    left
                    keys.LeftIndices
                    frame.RightSchema
                    right
                    keys.RightIndices
                    keys.Residual

    /// マージ結合を実行する。
    let internal execMergeJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Keys with
        | None -> err (DbError.internalError "マージ結合に結合キーがありません")
        | Some keys ->
            match frame.Kind with
            | JoinKind.Inner
            | JoinKind.Cross ->
                OpsJoinMerge.innerJoinMerge
                    ctx.Budget
                    frame.LeftSchema
                    left
                    keys.LeftIndices
                    frame.RightSchema
                    right
                    keys.RightIndices
                    keys.Residual
            | JoinKind.Left ->
                OpsJoinMerge.leftJoinMerge
                    ctx.Budget
                    frame.LeftSchema
                    left
                    keys.LeftIndices
                    frame.RightSchema
                    right
                    keys.RightIndices
                    keys.Residual

    /// 結合アルゴリズムを選んで実行する。
    let internal execJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Algorithm with
        | JoinAlgorithm.NestedLoop -> execNestedLoopJoin ctx frame left right
        | JoinAlgorithm.HashJoin -> execHashJoin ctx frame left right
        | JoinAlgorithm.IndexNestedLoop _ ->
            DbError.internalError "index nested loop は JoinIndexLeftFrame で実行します" |> err
        | JoinAlgorithm.MergeJoin -> execMergeJoin ctx frame left right

    /// 文脈からテーブル統計を引く。
    let internal statsOfContext (ctx: ExecContext) (name: string) = ExecContext.statsOf name ctx

    /// 索引スキャンで追加の主キー lookup なしに読める列位置。
    /// `Dml.indexAccessMasks` と同じ「索引列 + 主キー」の規則を使う。
    let internal coveredColumns (ctx: ExecContext) (name: string) (indexName: string) =
        match ExecContext.schemaOf name ctx with
        | Error _ -> Set.empty
        | Ok schema ->
            match schema.Indexes |> List.tryFind (fun i -> i.Name = indexName) with
            | None -> Set.empty
            | Some idx ->
                (idx.Columns |> List.choose (TableSchema.indexOf schema)) @ schema.PrimaryKey
                |> Set.ofList

    /// 索引走査と必要なら非被覆列の fetch を結ぶ。
    /// `preFilter` は被覆列（索引列 + 主キー）だけで評価できる述語で、
    /// 主キー lookup の前に適用して捨てられる行を減らす。
    let internal execIndexScan
        (ctx: ExecContext)
        (name: string)
        (indexName: string)
        (mask: bool array)
        (preFilter: Expr option)
        (build: bool array -> Result<Op, DbError>)
        =
        result {
            let! scanMask, fetchMask = ExecContext.indexAccessMasks ctx name indexName mask
            let! op = build scanMask

            let! op =
                match preFilter with
                | None -> ret op
                | Some p -> Ops.filter (Schema.ofTable name None (defaultSchema ctx name)) p op

            if fetchMask |> Array.exists id then
                return! ExecContext.fetchMissing ctx name fetchMask op
            else
                return op
        }

    /// 走査ノードを Op に変換する（件数ヒントと列マスクを適用）。
    let internal execScan (node: 'a) (ctx: ExecContext) (name: string) (method: ScanMethod) (preFilter: Expr option) =
        let mask =
            match ctx.ScanNeeds.TryGetValue(box node) with
            | true, mask -> mask
            | _ -> Array.create (defaultSchema ctx name).Columns.Length true

        function
        | Some 0 -> ret Op.Empty
        | hint ->
            let limit = defaultArg hint 0

            match method with
            | ScanMethod.SeqScan -> ExecContext.tableMasked ctx name limit mask
            | ScanMethod.PkLookup values -> ExecContext.byPrimaryKeyMasked ctx name values mask
            | ScanMethod.IndexLookup(indexName, values) ->
                execIndexScan ctx name indexName mask preFilter (fun scanMask ->
                    ExecContext.byIndexMasked ctx name indexName values limit scanMask)
            | ScanMethod.RangeScan(_, startKey, endKey) ->
                ExecContext.rangeScanMasked ctx name startKey endKey limit mask
            | ScanMethod.IndexRangeScan(indexName, lower, upper) ->
                execIndexScan ctx name indexName mask preFilter (fun scanMask ->
                    ExecContext.byIndexRangeMasked ctx name indexName lower upper limit scanMask)

    /// オフセットと件数を Int32 の範囲へクランプして足す。
    let internal addClamp (a: int) (b: int) =
        if a > System.Int32.MaxValue - b then
            System.Int32.MaxValue
        else
            a + b

    /// 子へ渡す件数ヒントを求める。
    let internal childLimitHint (offset: int) (count: int) (hint: int option) =
        if count = 0 then
            Some 0
        else
            match count with
            | c when c >= 0 ->
                let inner = addClamp offset c

                Some(
                    match hint with
                    | Some h -> min h inner
                    | None -> inner
                )
            | _ -> hint |> Option.map (fun h -> addClamp offset h)

    /// 索引で右行を引き、必要なら非被覆列を fetch する。
    let internal lookupIndexRows
        (ctx: ExecContext)
        (rightName: string)
        (indexName: string)
        (scanMask: bool array)
        (fetchMask: bool array)
        (keyValues: SqlValue array)
        =
        result {
            let! op = ExecContext.byIndexMasked ctx rightName indexName keyValues 0 scanMask

            if fetchMask |> Array.exists id then
                return! ExecContext.fetchMissing ctx rightName fetchMask op
            else
                return op
        }

    /// Filter を剥がして右部分木の Scan を探す。
    [<TailCall>]
    let rec internal rightScanOf =
        function
        | Logical.Scan _ as scan -> Some scan
        | Logical.Filter(_, child) -> rightScanOf child
        | _ -> None

    /// セミ/アンチ結合の右（派生テーブル）の内側の `Scan`。
    /// 索引引きの列マスクは、内側の走査が要求するマスクから作る。
    [<TailCall>]
    let rec internal innerScanOf =
        function
        | Logical.Scan _ as scan -> Some scan
        | Logical.Filter(_, child) -> innerScanOf child
        | Logical.Derived plan -> innerScanOf plan.Tree
        | _ -> None

    /// 索引検索の結果を左行と結合する。
    let internal joinWithLookup
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross ->
            OpsJoin.innerJoinIndexed
                frame.LeftSchema
                left
                frame.LeftKeyIndices
                frame.RightSchema
                keys.Residual
                lookupRows
        | JoinKind.Left ->
            OpsJoin.leftJoinIndexed
                frame.LeftSchema
                left
                frame.LeftKeyIndices
                frame.RightSchema
                keys.Residual
                lookupRows

    /// インデックス入れ子ループを実行する。
    let internal execIndexJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) =
        match frame.Keys with
        | None -> err (DbError.internalError "index nested loop に結合キーがありません")
        | Some keys ->
            let baseMask =
                match rightScanOf frame.Right with
                | Some scan ->
                    match ctx.ScanNeeds.TryGetValue(box scan) with
                    | true, mask -> mask
                    | _ -> Array.create frame.RightSchema.Columns.Length true
                | None -> Array.create frame.RightSchema.Columns.Length true

            let residualColumns =
                match keys.Residual with
                | None -> Set.empty
                | Some p ->
                    Expr.columnRefs p
                    |> List.choose (fun c ->
                        match Schema.resolve c frame.RightSchema with
                        | Ok i -> Some i
                        | Error _ -> None)
                    |> Set.ofList

            let rightMask =
                Array.init frame.RightSchema.Columns.Length (fun i ->
                    i < baseMask.Length && baseMask.[i] || Set.contains i residualColumns)

            match frame.Algorithm with
            | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey ->
                joinWithLookup frame left keys (fun keyValues ->
                    ExecContext.byPrimaryKeyMasked ctx frame.RightName keyValues rightMask)
            | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index indexName) ->
                result {
                    let! scanMask, fetchMask =
                        ExecContext.indexAccessMasks ctx frame.RightName indexName rightMask

                    return!
                        joinWithLookup
                            frame
                            left
                            keys
                            (lookupIndexRows ctx frame.RightName indexName scanMask fetchMask)
                }
            | _ -> err (DbError.internalError "index nested loop ではありません")

    /// セミ/アンチ結合を実行する。
    /// 索引引きで右へ要求する列マスク（走査のマスク + residual の参照列）。
    let internal semiRightMask (ctx: ExecContext) (frame: SemiAntiFrame) (keys: JoinKeys) =
        let baseMask =
            match frame.RightScan with
            | Some scan ->
                match ctx.ScanNeeds.TryGetValue(box scan) with
                | true, mask -> mask
                | _ -> Array.create frame.RightSchema.Columns.Length true
            | None -> Array.create frame.RightSchema.Columns.Length true

        let residualColumns =
            match keys.Residual with
            | None -> Set.empty
            | Some p ->
                Expr.columnRefs p
                |> List.choose (fun c ->
                    match Schema.resolve c frame.RightSchema with
                    | Ok i -> Some i
                    | Error _ -> None)
                |> Set.ofList

        Array.init frame.RightSchema.Columns.Length (fun i ->
            (i < baseMask.Length && baseMask.[i]) || Set.contains i residualColumns)

    let internal execSemiAntiJoin (ctx: ExecContext) (frame: SemiAntiFrame) (left: Op) (right: Op) =
        let rightCtx = defaultArg frame.RightContext ctx

        match frame.Algorithm, frame.Keys, frame.RightName with
        | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey, Some keys, Some rightName ->
            let mask = semiRightMask ctx frame keys

            let lookup keyValues =
                ExecContext.byPrimaryKeyMasked rightCtx rightName keyValues mask

            OpsJoin.semiJoinIndexed
                frame.IsAnti
                frame.LeftSchema
                left
                frame.LeftKeyIndices
                frame.RightSchema
                keys.Residual
                lookup
        | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index indexName), Some keys, Some rightName ->
            let mask = semiRightMask ctx frame keys

            match ExecContext.indexAccessMasks rightCtx rightName indexName mask with
            | Error e -> err e
            | Ok(scanMask, fetchMask) ->
                OpsJoin.semiJoinIndexed
                    frame.IsAnti
                    frame.LeftSchema
                    left
                    frame.LeftKeyIndices
                    frame.RightSchema
                    keys.Residual
                    (lookupIndexRows rightCtx rightName indexName scanMask fetchMask)
        | JoinAlgorithm.HashJoin, Some keys, _ ->
            OpsJoin.semiJoinHash
                ctx.Budget
                frame.IsAnti
                frame.LeftSchema
                left
                keys.LeftIndices
                frame.RightSchema
                right
                keys.RightIndices
                frame.On
                keys.Residual
        | _ -> OpsJoin.semiJoin ctx.Budget frame.IsAnti frame.LeftSchema left frame.RightSchema right frame.On

    /// マーク結合を実行する。
    let internal execMarkJoin (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        match frame.Algorithm, frame.Keys, frame.InKeys, frame.KeyOn, frame.NullKey with
        | JoinAlgorithm.HashJoin, Some keys, _, _, _ ->
            OpsJoin.markJoinHash
                ctx.Budget
                frame.LeftSchema
                left
                keys.LeftIndices
                frame.RightSchema
                right
                keys.RightIndices
                frame.WhereOn
                keys.Residual
                frame.KeyOn
                frame.NullKey
        | _, None, Some inKeys, Some keyOn, Some nullKey ->
            OpsJoin.markJoinKeyed
                ctx.Budget
                frame.LeftSchema
                left
                inKeys.LeftIndices
                frame.RightSchema
                right
                inKeys.RightIndices
                frame.WhereOn
                keyOn
                nullKey
        | _ ->
            OpsJoin.markJoin
                ctx.Budget
                frame.LeftSchema
                left
                frame.RightSchema
                right
                frame.WhereOn
                frame.KeyOn
                frame.NullKey

    /// セミ/アンチ結合の索引引き候補（右が派生テーブルで、外側が小さいときだけ）。
    let internal semiAntiIndexedPlan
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
                let leftRows = Analyzer.estimateRowsWith stats left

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
    let internal semiAntiPlan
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

    /// セミ/アンチ結合の実行フレームを組み立てる。
    /// 右は派生テーブル（decorrelation が作る）を想定し、マージ結合はハッシュ結合へ落とす。
    let internal buildSemiAntiFrame
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (node: Logical)
        (isAnti: bool)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = outputOfMemo ctx inSchema memo left
        let rightSchema = outputOfMemo ctx inSchema memo right
        let plan = semiAntiPlan ctx leftSchema rightSchema left right on
        let on = adaptCorrelated root (Schema.concat leftSchema rightSchema) on

        {
            Node = node
            IsAnti = isAnti
            On = on
            Right = right
            LeftSchema = leftSchema
            RightSchema = rightSchema
            Algorithm = plan.Algorithm
            Keys = plan.Keys
            LeftKeyIndices = plan.LeftKeyIndices
            RightName = plan.RightName
            RightScan = plan.RightScan
            RightContext = plan.RightContext
        },
        leftSchema

    /// マーク結合の式とキー残差を、実行時の列並びへ詰め替える。
    let internal adaptMarkInputs
        (root: Schema)
        (joined: Schema)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (keys: JoinKeys option)
        =
        let whereOn = adaptCorrelated root joined whereOn
        let keyOn = keyOn |> Option.map (adaptCorrelated root joined)
        let nullKey = nullKey |> Option.map (adaptCorrelated root joined)

        let keys =
            keys
            |> Option.map (fun k ->
                { k with
                    Residual = k.Residual |> Option.map (adaptCorrelated root joined)
                })

        whereOn, keyOn, nullKey, keys

    /// マーク結合の実行フレームを組み立てる。
    /// ハッシュキーは内側 WHERE の相関等値だけにする（`IN` キーの等値は残差で評価する）。
    let internal buildMarkFrame
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (node: Logical)
        (markerName: string)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = outputOfMemo ctx inSchema memo left
        let rightSchema = outputOfMemo ctx inSchema memo right
        let statsOf = statsOfContext ctx

        let algorithm, keys, _ =
            Analyzer.chooseJoinAlgorithmWith statsOf (tableOf ctx) leftSchema rightSchema None left right whereOn

        let algorithm, keys =
            match algorithm with
            | JoinAlgorithm.MergeJoin -> JoinAlgorithm.HashJoin, keys
            | JoinAlgorithm.IndexNestedLoop _ -> JoinAlgorithm.NestedLoop, None
            | other -> other, keys

        let joined = Schema.concat leftSchema rightSchema

        let whereOn, keyOn, nullKey, keys =
            adaptMarkInputs root joined whereOn keyOn nullKey keys

        let inKeys =
            match keys, keyOn with
            | None, Some k -> Analyzer.joinKeyPairsComparable leftSchema rightSchema k
            | _ -> None

        {
            Node = node
            MarkerName = markerName
            WhereOn = whereOn
            KeyOn = keyOn
            NullKey = nullKey
            Right = right
            LeftSchema = leftSchema
            RightSchema = rightSchema
            Algorithm = algorithm
            Keys = keys
            InKeys = inKeys
            LeftKeyIndices = [||]
        },
        leftSchema

    /// 結合右側の出力スキーマと実テーブル（派生・結合部分木なら None）。
    let internal joinRightSchemaOf
        (ctx: ExecContext)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (name: string)
        (right: Logical)
        =
        match stripWrappers right with
        | Logical.Derived plan -> plan.Output, None
        | Logical.Join _ -> outputOfMemo ctx inSchema memo right, None
        | _ ->
            let table = defaultSchema ctx name
            Schema.ofTable name None table, Some table

    /// 結合の ON とキー残差を、実行時の列並びへ詰め替える。
    let internal adaptJoinInputs (root: Schema) (evalSchema: Schema) (on: Expr) (keys: JoinKeys option) =
        let on = adaptCorrelated root evalSchema on

        let keys =
            keys
            |> Option.map (fun k ->
                { k with
                    Residual = k.Residual |> Option.map (adaptCorrelated root evalSchema)
                })

        on, keys

    /// 結合ノードの実行フレームを組み立てる。
    /// `root` は実行するクエリの入力スキーマ（FROM 順）で、
    /// ON の相関サブクエリが外側行を読むときの並び。
    let internal buildJoinFrame
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (node: Logical)
        (kind: JoinKind)
        (name: string)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        match ctx.JoinPlans.TryGetValue(box node) with
        | true, (:? JoinFrame as cached) -> cached, cached.LeftSchema
        | _ ->
            let leftSchema = outputOfMemo ctx inSchema memo left
            let rightSchema, rightTable = joinRightSchemaOf ctx memo inSchema name right

            let statsOf = statsOfContext ctx

            let algorithm, keys, leftKeyIndices =
                Analyzer.chooseJoinAlgorithmWith statsOf (tableOf ctx) leftSchema rightSchema rightTable left right on

            let evalSchema = Schema.concat leftSchema rightSchema
            let on, keys = adaptJoinInputs root evalSchema on keys

            let frame =
                {
                    Node = node
                    Kind = kind
                    Right = right
                    On = on
                    LeftSchema = leftSchema
                    RightSchema = rightSchema
                    RightName = name
                    Algorithm = algorithm
                    Keys = keys
                    LeftKeyIndices = defaultArg leftKeyIndices [||]
                    BuildSide = hashBuildSide statsOf algorithm kind left right
                }

            frame, leftSchema

    /// 論理木を 1ノードずつ処理する。
    /// `root` は実行するクエリの入力スキーマ（FROM 順）で、
    /// 相関サブクエリの外側行を詰め替えるときに使う。
    /// 継続は ExecFrame list に積むので、ラッパの深さに依存せずスタックは一定。
    [<TailCall>]
    let rec internal run (ctx: ExecContext) (root: Schema) (memo: OutputSchemaMemo) (frames: ExecFrame list) =
        function
        | EvalNode(node, inSchema, hint, preFilter) ->
            match node with
            | Logical.Join(kind, name, on, lTree, rTree) ->
                let frame, leftSchema =
                    buildJoinFrame ctx root memo inSchema node kind name on lTree rTree

                match frame.Algorithm with
                | JoinAlgorithm.IndexNestedLoop _ ->
                    run ctx root memo (JoinIndexLeftFrame frame :: frames) (EvalNode(lTree, leftSchema, None, None))
                | _ -> run ctx root memo (JoinRightFrame frame :: frames) (EvalNode(lTree, leftSchema, None, None))
            | Logical.SemiJoin(on, lTree, rTree)
            | Logical.AntiJoin(on, lTree, rTree) ->
                let isAnti =
                    match node with
                    | Logical.AntiJoin _ -> true
                    | _ -> false

                let frame, leftSchema =
                    buildSemiAntiFrame ctx root memo inSchema node isAnti on lTree rTree

                run ctx root memo (SemiJoinRightFrame frame :: frames) (EvalNode(lTree, leftSchema, None, None))
            | Logical.MarkJoin(markerName, whereOn, keyOn, nullKey, lTree, rTree) ->
                let frame, leftSchema =
                    buildMarkFrame ctx root memo inSchema node markerName whereOn keyOn nullKey lTree rTree

                run ctx root memo (MarkJoinRightFrame frame :: frames) (EvalNode(lTree, leftSchema, None, None))
            | Logical.Values values -> run ctx root memo frames (ApplyOp(Op.ofRow values))
            | Logical.Derived plan ->
                let innerCtx =
                    { plan.Context with
                        ScanNeeds = ctx.ScanNeeds
                        RowCounts = ctx.RowCounts
                    }

                run
                    innerCtx
                    plan.Input
                    memo
                    (DerivedFrame(ctx, root) :: frames)
                    (EvalNode(plan.Tree, plan.Input, None, None))
            | Logical.SetOp(_, []) -> run ctx root memo frames (ApplyOp Op.Empty)
            | Logical.SetOp(kind, plan :: rest) ->
                let innerCtx =
                    { plan.Context with
                        ScanNeeds = ctx.ScanNeeds
                        RowCounts = ctx.RowCounts
                    }

                run
                    innerCtx
                    plan.Input
                    memo
                    (SetOpFrame(kind, ctx, root, [], rest) :: frames)
                    (EvalNode(plan.Tree, plan.Input, None, None))
            | Logical.Scan(name, method) ->
                match execScan node ctx name method preFilter hint with
                | Ok op -> run ctx root memo frames (ApplyOp(countOutput ctx node op))
                | Error e -> err e
            | Logical.Filter(p, child) ->
                let childSchema = outputOfMemo ctx inSchema memo child

                let preConjuncts, remaining =
                    match child with
                    | Logical.Scan(name, ScanMethod.IndexLookup(indexName, _))
                    | Logical.Scan(name, ScanMethod.IndexRangeScan(indexName, _, _)) ->
                        let covered = coveredColumns ctx name indexName

                        Predicate.splitConjuncts p
                        |> List.partition (fun conjunct ->
                            scanRefsOf childSchema conjunct |> Set.forall (fun i -> Set.contains i covered))
                    | _ -> [], Predicate.splitConjuncts p

                let preFilter = Predicate.joinConjuncts preConjuncts
                let remainingExpr = Predicate.joinConjuncts remaining

                match remainingExpr with
                | Some rest ->
                    let rest = adaptCorrelated root childSchema rest

                    run
                        ctx
                        root
                        memo
                        (FilterFrame(rest, childSchema) :: frames)
                        (EvalNode(child, inSchema, None, preFilter))
                | None -> run ctx root memo frames (EvalNode(child, inSchema, None, preFilter))
            | Logical.Aggregate(groupBy, aggs, child) ->
                let childSchema = outputOfMemo ctx inSchema memo child

                run
                    ctx
                    root
                    memo
                    (AggregateFrame(node, groupBy, aggs, childSchema) :: frames)
                    (EvalNode(child, inSchema, None, None))
            | Logical.Having(h, aggs, groupBy, child) ->
                run ctx root memo (HavingFrame(h, aggs, groupBy) :: frames) (EvalNode(child, inSchema, None, None))
            | Logical.Distinct child ->
                run ctx root memo (DistinctFrame :: frames) (EvalNode(child, inSchema, None, None))
            | Logical.Sort(keys, child) ->
                let childSchema = outputOfMemo ctx inSchema memo child

                let groupBy, aggs =
                    match aggregateOf child with
                    | Some(groupBy, aggs) -> groupBy, aggs
                    | None -> [], []

                let keys =
                    keys
                    |> List.map (fun k ->
                        { k with
                            Expression = adaptCorrelated root childSchema k.Expression
                        })

                run
                    ctx
                    root
                    memo
                    (SortFrame(keys, childSchema, groupBy, aggs) :: frames)
                    (EvalNode(child, inSchema, None, None))
            | Logical.Limit(offset, limit, child) ->
                let childHint = childLimitHint offset limit hint

                run ctx root memo (LimitFrame(offset, limit) :: frames) (EvalNode(child, inSchema, childHint, None))
            | Logical.Project(items, child) ->
                let childSchema = outputOfMemo ctx inSchema memo child
                let groupBy = groupByOf child

                let items =
                    items
                    |> List.map (fun i ->
                        { i with
                            Expression = adaptCorrelated root childSchema i.Expression
                        })

                run
                    ctx
                    root
                    memo
                    (ProjectFrame(items, inSchema, childSchema, groupBy) :: frames)
                    (EvalNode(child, inSchema, hint, None))
        | ApplyOp op ->
            match frames with
            | [] -> ret op
            | frame :: rest ->
                match frame with
                | DerivedFrame(outerCtx, outerRoot) -> run outerCtx outerRoot memo rest (ApplyOp op)
                | FilterFrame(p, childSchema) ->
                    match Ops.filter childSchema p op with
                    | Ok filtered -> run ctx root memo rest (ApplyOp filtered)
                    | Error e -> err e
                | AggregateFrame(node, groupBy, aggs, inSchema) ->
                    match OpsAggregate.aggregate ctx.Budget inSchema groupBy aggs op with
                    | Ok aggregated -> run ctx root memo rest (ApplyOp(countOutput ctx node aggregated))
                    | Error e -> err e
                | HavingFrame(h, aggs, groupBy) ->
                    match OpsAggregate.havingFilter groupBy aggs h with
                    | Error e -> err e
                    | Ok p -> run ctx root memo rest (ApplyOp(Op.filter p op))
                | DistinctFrame -> run ctx root memo rest (ApplyOp(OpsDistinct.distinct ctx.Budget op))
                | SortFrame(keys, childSchema, groupBy, aggs) ->
                    match OpsSort.sortBy ctx.Budget childSchema groupBy aggs keys op with
                    | Ok sorted -> run ctx root memo rest (ApplyOp sorted)
                    | Error e -> err e
                | LimitFrame(offset, limit) ->
                    let skipped = if offset > 0 then Op.skip offset op else op
                    let limited = if limit >= 0 then Op.take limit skipped else skipped
                    run ctx root memo rest (ApplyOp limited)
                | ProjectFrame(items, expandSchema, evalSchema, groupBy) ->
                    match Ops.project expandSchema evalSchema groupBy items op with
                    | Ok projected -> run ctx root memo rest (ApplyOp projected)
                    | Error e -> err e
                | JoinIndexLeftFrame frame ->
                    match execIndexJoin ctx frame op with
                    | Ok joined -> run ctx root memo rest (ApplyOp(countOutput ctx frame.Node joined))
                    | Error e -> err e
                | JoinRightFrame frame ->
                    run
                        ctx
                        root
                        memo
                        (JoinApplyFrame(frame, op) :: rest)
                        (EvalNode(frame.Right, frame.RightSchema, None, None))
                | JoinApplyFrame(frame, leftOp) ->
                    match execJoin ctx frame leftOp op with
                    | Ok joined -> run ctx root memo rest (ApplyOp(countOutput ctx frame.Node joined))
                    | Error e -> err e
                | SemiJoinRightFrame frame ->
                    run
                        ctx
                        root
                        memo
                        (SemiJoinApplyFrame(frame, op) :: rest)
                        (EvalNode(frame.Right, frame.RightSchema, None, None))
                | SemiJoinApplyFrame(frame, leftOp) ->
                    match execSemiAntiJoin ctx frame leftOp op with
                    | Ok filtered -> run ctx root memo rest (ApplyOp(countOutput ctx frame.Node filtered))
                    | Error e -> err e
                | MarkJoinRightFrame frame ->
                    run
                        ctx
                        root
                        memo
                        (MarkJoinApplyFrame(frame, op) :: rest)
                        (EvalNode(frame.Right, frame.RightSchema, None, None))
                | MarkJoinApplyFrame(frame, leftOp) ->
                    match execMarkJoin ctx frame leftOp op with
                    | Ok marked -> run ctx root memo rest (ApplyOp(countOutput ctx frame.Node marked))
                    | Error e -> err e
                | SetOpFrame(kind, outerCtx, outerRoot, doneOps, []) ->
                    let branches = List.rev (op :: doneOps)

                    match OpsSetOp.combine outerCtx.Budget kind branches with
                    | Ok combined -> run outerCtx outerRoot memo rest (ApplyOp combined)
                    | Error e -> err e
                | SetOpFrame(kind, outer, outerRoot, doneOps, plan :: plans) ->
                    let innerCtx =
                        { plan.Context with
                            ScanNeeds = outer.ScanNeeds
                            RowCounts = outer.RowCounts
                        }

                    run
                        innerCtx
                        plan.Input
                        memo
                        (SetOpFrame(kind, outer, outerRoot, op :: doneOps, plans) :: rest)
                        (EvalNode(plan.Tree, plan.Input, None, None))

    /// 論理代数を Op に変換する。
    /// 結合ノードを後順で集める作業項目。
    /// <remarks>
    /// 下へ渡すスキーマは常に「入力スキーマ」schema のまま。
    /// outputOf child schema は「child の出力スキーマ」であって、
    /// child を実行するときの入力スキーマではない。
    /// ここを間違えると、`SELECT SUM(age) FROM t` で
    /// 集約ノードが「集約後のヘッダ（`SUM(t.age)`）」を入力として受け取るため、
    /// 引数の `t.age` を評価できず `SUM` が Null になり、
    /// `GROUP BY` も別の列でグループ化してしまう。
    /// childSchema は「そのノードが結果を読む側」だけが使う。
    /// </remarks>
    type internal JoinPlanJob =
        | VisitNode of Logical * Schema
        | PutJoinPlan of Logical * Schema

    /// 結合ノード 1つ分の実行プランを求めて辞書へ積む。
    /// `root` は実行するクエリの入力スキーマ（FROM 順）。
    let internal processJoinPlanJob
        (baseCtx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (acc: (obj * obj) list)
        (frames: JoinPlanJob list)
        =
        function
        | VisitNode(Logical.Join(_, _, _, left, right) as node, inSchema) ->
            let leftSchema = outputOfMemo baseCtx inSchema memo left
            let rightSchema = outputOfMemo baseCtx inSchema memo right

            acc,
            VisitNode(left, leftSchema)
            :: VisitNode(right, rightSchema)
            :: PutJoinPlan(node, inSchema)
            :: frames
        | VisitNode((Logical.Filter(_, child) | Logical.Sort(_, child) | Logical.Limit(_, _, child) | Logical.Distinct child | Logical.Having(_,
                                                                                                                                              _,
                                                                                                                                              _,
                                                                                                                                              child) | Logical.Project(_,
                                                                                                                                                                       child) | Logical.Aggregate(_,
                                                                                                                                                                                                  _,
                                                                                                                                                                                                  child)),
                    inSchema) -> acc, VisitNode(child, inSchema) :: frames
        | VisitNode((Logical.SemiJoin(_, left, _) | Logical.AntiJoin(_, left, _)), inSchema) ->
            acc, VisitNode(left, outputOfMemo baseCtx inSchema memo left) :: frames
        | VisitNode(Logical.MarkJoin(_, _, _, _, left, _), inSchema) ->
            acc, VisitNode(left, outputOfMemo baseCtx inSchema memo left) :: frames
        | VisitNode(_, _) -> acc, frames
        | PutJoinPlan(Logical.Join(kind, name, on, left, right) as node, inSchema) ->
            let frame, _ =
                buildJoinFrame baseCtx root memo inSchema node kind name on left right

            (box node, box frame) :: acc, frames
        | PutJoinPlan(_, _) -> acc, frames

    [<TailCall>]
    let rec internal collectJoinPlan
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (acc: (obj * obj) list)
        =
        function
        | [] ->
            acc
            |> List.map (fun (k, v) -> System.Collections.Generic.KeyValuePair<obj, obj>(k, v))
            |> fun entries ->
                System.Collections.Immutable.ImmutableDictionary.CreateRange<obj, obj>(HashIdentity.Reference, entries)
        | job :: rest ->
            let acc, next = processJoinPlanJob ctx root memo acc rest job
            collectJoinPlan ctx root memo acc next

    /// 結合ノードの実行プランを 1パスで求める。
    let internal collectJoinPlans (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) (tree: Logical) =
        collectJoinPlan ctx inSchema memo [] [ VisitNode(tree, inSchema) ]

    /// 実行に必要なプラン情報（列マスクと結合プラン）を文脈へ埋める。
    /// 既に埋まっていれば再計算しない（計画時の 1回分を再利用する）。
    let prepareContext (ctx: ExecContext) (inSchema: Schema) (tree: Logical) =
        if not ctx.ScanNeeds.IsEmpty && not ctx.JoinPlans.IsEmpty then
            ctx
        else
            let memo = OutputSchemaMemo()

            let baseCtx =
                { ctx with
                    JoinPlans = System.Collections.Immutable.ImmutableDictionary.Create()
                }

            { ctx with
                ScanNeeds = scanNeedsMasks ctx inSchema memo tree
                JoinPlans = collectJoinPlans baseCtx inSchema memo tree
            }

    let exec (ctx: ExecContext) (tree: Logical) (schema: Schema) =
        let memo = OutputSchemaMemo()
        let ctx = prepareContext ctx schema tree
        run ctx schema memo [] (EvalNode(tree, schema, None, None))

    /// 実行しながら、走査と結合の出力行数を `counts` に数える。
    /// `EXPLAIN ANALYZE` 用で、通常の `exec` は計測しない。
    let execWithCounts
        (ctx: ExecContext)
        (counts: System.Collections.Generic.Dictionary<obj, int64>)
        (tree: Logical)
        (schema: Schema)
        =
        exec { ctx with RowCounts = Some counts } tree schema
