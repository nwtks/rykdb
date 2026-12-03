// ===========================================================================
// OptimizerExec — 論理代数を pull 演算子へ変換して実行する。
// ===========================================================================

namespace RykDb.Core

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

module internal OptimizerExec =
    /// EXPLAIN ANALYZE 用に、ノードの出力行数を数える。
    /// 計測しない設定（`RowCounts = None`）では Op をそのまま返す。
    let private countOutput (ctx: ExecContext) (node: Logical) (op: Op) =
        match ctx.RowCounts with
        | None -> op
        | Some counts ->
            let key = box node

            Op.map
                (fun row ->
                    let current =
                        match counts.TryGetValue key with
                        | true, n -> n
                        | false, _ -> 0L

                    counts.[key] <- current + 1L
                    DbOk row)
                op

    /// 集約ノードの GROUP BY 式を拾う。
    let private groupByOf (tree: Logical) =
        match OutputSchema.stripWrappers tree with
        | Logical.Aggregate(groupBy, _, _) -> groupBy
        | _ -> []

    /// 子（ラッパ越し）が集約なら GROUP BY と集約の一覧を返す。
    /// 集約後の ORDER BY を、グループ値・集約値のスロット参照へ置き換えるために使う。
    let private aggregateOf (tree: Logical) =
        match OutputSchema.stripWrappers tree with
        | Logical.Aggregate(groupBy, aggs, _) -> Some(groupBy, aggs)
        | _ -> None

    /// 評価行を論理スキーマ（FROM 順）の行へ写す関数。
    /// 評価スキーマの列がすべて論理スキーマに属するときだけ作る
    /// （集約後など行の形が違うスキーマでは `None`）。
    /// 評価行に無い論理列は `SqlValue.Unloaded` で埋め、外側参照として解決させない
    /// （結合途中の行から後続テーブルを参照した場合は評価時の NameError になる）。
    let private rowRemap (logical: Schema) (evaluated: Schema) =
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
    let private adaptCorrelated (logical: Schema) (evaluated: Schema) (e: Expr) =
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
    let private execNestedLoopJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> OpsJoinNested.innerJoin ctx.Budget frame.LeftSchema left frame.RightSchema right frame.On
        | JoinKind.Left -> OpsJoinNested.leftJoin ctx.Budget frame.LeftSchema left frame.RightSchema right frame.On

    /// ハッシュ結合を実行する（build 側と INNER/LEFT の組み合わせを振り分ける）。
    let private execHashJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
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
    let private execMergeJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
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
    let private execJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Algorithm with
        | JoinAlgorithm.NestedLoop -> execNestedLoopJoin ctx frame left right
        | JoinAlgorithm.HashJoin -> execHashJoin ctx frame left right
        | JoinAlgorithm.IndexNestedLoop _ ->
            DbError.internalError "index nested loop は JoinIndexLeftFrame で実行します" |> err
        | JoinAlgorithm.MergeJoin -> execMergeJoin ctx frame left right

    /// 索引スキャンで追加の主キー lookup なしに読める列位置。
    /// `Dml.indexAccessMasks` と同じ「索引列 + 主キー」の規則を使う。
    let private coveredColumns (ctx: ExecContext) (name: string) (indexName: string) =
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
    let private execIndexScan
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
                | Some p -> OpsFilter.filter (Schema.ofTable name None (OutputSchema.defaultSchema ctx name)) p op

            if fetchMask |> Array.exists id then
                return! ExecContext.fetchMissing ctx name fetchMask op
            else
                return op
        }

    /// 走査ノードを Op に変換する（件数ヒントと列マスクを適用）。
    let private execScan (node: 'a) (ctx: ExecContext) (name: string) (method: ScanMethod) (preFilter: Expr option) =
        let mask =
            match ctx.ScanNeeds.TryGetValue(box node) with
            | true, mask -> mask
            | _ -> Array.create (OutputSchema.defaultSchema ctx name).Columns.Length true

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
    let private addClamp (a: int) (b: int) =
        if a > System.Int32.MaxValue - b then
            System.Int32.MaxValue
        else
            a + b

    /// 子へ渡す件数ヒントを求める。
    let private childLimitHint (offset: int) (count: int) (hint: int option) =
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
    let private lookupIndexRows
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
    let rec private rightScanOf =
        function
        | Logical.Scan _ as scan -> Some scan
        | Logical.Filter(_, child) -> rightScanOf child
        | _ -> None

    /// 索引検索の結果を左行と結合する。
    let private joinWithLookup
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross ->
            OpsJoinNested.innerJoinIndexed
                frame.LeftSchema
                left
                frame.LeftKeyIndices
                frame.RightSchema
                keys.Residual
                lookupRows
        | JoinKind.Left ->
            OpsJoinNested.leftJoinIndexed
                frame.LeftSchema
                left
                frame.LeftKeyIndices
                frame.RightSchema
                keys.Residual
                lookupRows

    /// インデックス入れ子ループを実行する。
    let private execIndexJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) =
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
    let private semiRightMask (ctx: ExecContext) (frame: SemiAntiFrame) (keys: JoinKeys) =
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
            i < baseMask.Length && baseMask.[i] || Set.contains i residualColumns)

    let private execSemiAntiJoin (ctx: ExecContext) (frame: SemiAntiFrame) (left: Op) (right: Op) =
        let rightCtx = defaultArg frame.RightContext ctx

        match frame.Algorithm, frame.Keys, frame.RightName with
        | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey, Some keys, Some rightName ->
            let mask = semiRightMask ctx frame keys

            let lookup keyValues =
                ExecContext.byPrimaryKeyMasked rightCtx rightName keyValues mask

            OpsJoinSemiAnti.semiJoinIndexed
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
                OpsJoinSemiAnti.semiJoinIndexed
                    frame.IsAnti
                    frame.LeftSchema
                    left
                    frame.LeftKeyIndices
                    frame.RightSchema
                    keys.Residual
                    (lookupIndexRows rightCtx rightName indexName scanMask fetchMask)
        | JoinAlgorithm.HashJoin, Some keys, _ ->
            OpsJoinSemiAnti.semiJoinHash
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
        | _ -> OpsJoinSemiAnti.semiJoin ctx.Budget frame.IsAnti frame.LeftSchema left frame.RightSchema right frame.On

    /// マーク結合を実行する。
    let private execMarkJoin (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        match frame.Algorithm, frame.Keys, frame.InKeys, frame.KeyOn, frame.NullKey with
        | JoinAlgorithm.HashJoin, Some keys, _, _, _ ->
            OpsJoinMark.markJoinHash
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
            OpsJoinMark.markJoinKeyed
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
            OpsJoinMark.markJoin
                ctx.Budget
                frame.LeftSchema
                left
                frame.RightSchema
                right
                frame.WhereOn
                frame.KeyOn
                frame.NullKey

    /// セミ/アンチ結合の実行フレームを組み立てる。
    /// 右は派生テーブル（decorrelation が作る）を想定し、マージ結合はハッシュ結合へ落とす。
    let private buildSemiAntiFrame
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
        let leftSchema = OutputSchema.outputOfMemo ctx inSchema memo left
        let rightSchema = OutputSchema.outputOfMemo ctx inSchema memo right
        let plan = JoinPlan.semiAntiPlan ctx leftSchema rightSchema left right on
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
    let private adaptMarkInputs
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

    /// マーク結合で使えるアルゴリズムへ変換する。
    /// マージはハッシュへ、索引入れ子ループは通常の入れ子ループへ落とす。
    let private markAlgorithmOf
        (statsOf: string -> TableStats option)
        (tableOf: string -> TableSchema option)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Logical)
        (right: Logical)
        (whereOn: Expr)
        =
        let algorithm, keys, _ =
            Analyzer.chooseJoinAlgorithmWith statsOf tableOf leftSchema rightSchema None left right whereOn

        match algorithm with
        | JoinAlgorithm.MergeJoin -> JoinAlgorithm.HashJoin, keys
        | JoinAlgorithm.IndexNestedLoop _ -> JoinAlgorithm.NestedLoop, None
        | other -> other, keys

    /// IN キーからハッシュ引き用のキー対を作る（キー残差が無いときだけ）。
    let private markInKeysOf (leftSchema: Schema) (rightSchema: Schema) (keys: JoinKeys option) (keyOn: Expr option) =
        match keys, keyOn with
        | None, Some k -> Analyzer.joinKeyPairsComparable leftSchema rightSchema k
        | _ -> None

    /// マーク結合の実行フレームを組み立てる。
    /// ハッシュキーは内側 WHERE の相関等値だけにする（`IN` キーの等値は残差で評価する）。
    let private buildMarkFrame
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
        let leftSchema = OutputSchema.outputOfMemo ctx inSchema memo left
        let rightSchema = OutputSchema.outputOfMemo ctx inSchema memo right
        let statsOf = JoinPlan.statsOfContext ctx

        let algorithm, keys =
            markAlgorithmOf statsOf (OutputSchema.tableOf ctx) leftSchema rightSchema left right whereOn

        let joined = Schema.concat leftSchema rightSchema

        let whereOn, keyOn, nullKey, keys =
            adaptMarkInputs root joined whereOn keyOn nullKey keys

        let inKeys = markInKeysOf leftSchema rightSchema keys keyOn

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
    let private joinRightSchemaOf
        (ctx: ExecContext)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (name: string)
        (right: Logical)
        =
        match OutputSchema.stripWrappers right with
        | Logical.Derived plan -> plan.Output, None
        | Logical.Join _ -> OutputSchema.outputOfMemo ctx inSchema memo right, None
        | _ ->
            let table = OutputSchema.defaultSchema ctx name
            Schema.ofTable name None table, Some table

    /// 結合の ON とキー残差を、実行時の列並びへ詰め替える。
    let private adaptJoinInputs (root: Schema) (evalSchema: Schema) (on: Expr) (keys: JoinKeys option) =
        let on = adaptCorrelated root evalSchema on

        let keys =
            keys
            |> Option.map (fun k ->
                { k with
                    Residual = k.Residual |> Option.map (adaptCorrelated root evalSchema)
                })

        on, keys

    /// 通常結合のアルゴリズム・キー・左キー位置を選ぶ。
    let private joinAlgorithmOf
        (statsOf: string -> TableStats option)
        (tableOf: string -> TableSchema option)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (rightTable: TableSchema option)
        (left: Logical)
        (right: Logical)
        (on: Expr)
        =
        Analyzer.chooseJoinAlgorithmWith statsOf tableOf leftSchema rightSchema rightTable left right on

    /// 結合ノードの実行フレームを組み立てる。
    /// `root` は実行するクエリの入力スキーマ（FROM 順）で、
    /// ON の相関サブクエリが外側行を読むときの並び。
    let private buildJoinFrame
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
            let leftSchema = OutputSchema.outputOfMemo ctx inSchema memo left
            let rightSchema, rightTable = joinRightSchemaOf ctx memo inSchema name right

            let statsOf = JoinPlan.statsOfContext ctx

            let algorithm, keys, leftKeyIndices =
                joinAlgorithmOf statsOf (OutputSchema.tableOf ctx) leftSchema rightSchema rightTable left right on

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
                    BuildSide = JoinPlan.hashBuildSide statsOf algorithm kind left right
                }

            frame, leftSchema

    /// 論理木を 1ノードずつ処理する。
    /// `root` は実行するクエリの入力スキーマ（FROM 順）で、
    /// 相関サブクエリの外側行を詰め替えるときに使う。
    /// 継続は ExecFrame list に積むので、ラッパの深さに依存せずスタックは一定。
    [<TailCall>]
    let rec private run (ctx: ExecContext) (root: Schema) (memo: OutputSchemaMemo) (frames: ExecFrame list) =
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
                let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child

                let preConjuncts, remaining =
                    match child with
                    | Logical.Scan(name, ScanMethod.IndexLookup(indexName, _))
                    | Logical.Scan(name, ScanMethod.IndexRangeScan(indexName, _, _)) ->
                        let covered = coveredColumns ctx name indexName

                        Predicate.splitConjuncts p
                        |> List.partition (fun conjunct ->
                            ScanNeeds.scanRefsOf childSchema conjunct
                            |> Set.forall (fun i -> Set.contains i covered))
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
                let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child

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
                let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child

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
                let childSchema = OutputSchema.outputOfMemo ctx inSchema memo child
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
                    match OpsFilter.filter childSchema p op with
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
                    match OpsProject.project expandSchema evalSchema groupBy items op with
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
    type private JoinPlanJob =
        | VisitNode of Logical * Schema
        | PutJoinPlan of Logical * Schema

    /// 結合ノード 1つ分の実行プランを求めて辞書へ積む。
    /// `root` は実行するクエリの入力スキーマ（FROM 順）。
    let private processJoinPlanJob
        (baseCtx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (acc: (obj * obj) list)
        (frames: JoinPlanJob list)
        =
        function
        | VisitNode(Logical.Join(_, _, _, left, right) as node, inSchema) ->
            let leftSchema = OutputSchema.outputOfMemo baseCtx inSchema memo left
            let rightSchema = OutputSchema.outputOfMemo baseCtx inSchema memo right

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
            acc, VisitNode(left, OutputSchema.outputOfMemo baseCtx inSchema memo left) :: frames
        | VisitNode(Logical.MarkJoin(_, _, _, _, left, _), inSchema) ->
            acc, VisitNode(left, OutputSchema.outputOfMemo baseCtx inSchema memo left) :: frames
        | VisitNode(_, _) -> acc, frames
        | PutJoinPlan(Logical.Join(kind, name, on, left, right) as node, inSchema) ->
            let frame, _ =
                buildJoinFrame baseCtx root memo inSchema node kind name on left right

            (box node, box frame) :: acc, frames
        | PutJoinPlan(_, _) -> acc, frames

    [<TailCall>]
    let rec private collectJoinPlan (ctx: ExecContext) (root: Schema) (memo: OutputSchemaMemo) (acc: (obj * obj) list) =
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
    let private collectJoinPlans (ctx: ExecContext) (inSchema: Schema) (memo: OutputSchemaMemo) (tree: Logical) =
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
                ScanNeeds = ScanNeeds.scanNeedsMasks ctx inSchema memo tree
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
