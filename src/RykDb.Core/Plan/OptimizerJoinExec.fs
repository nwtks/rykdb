// ===========================================================================
// OptimizerJoinExec — 結合と索引走査の実行（Opの組み立て）。
// ===========================================================================

namespace RykDb.Core

module internal OptimizerJoinExec =
    /// 1バッチでまとめて引く左行数。
    [<Literal>]
    let private LookupBatchSize = 64

    /// 評価行を論理スキーマ（FROM順）の行へ写す関数。
    /// 評価スキーマの列がすべて論理スキーマに属するときだけ作る
    /// （集約後など行の形が違うスキーマでは `None`）。
    /// 評価行に無い論理列は `SqlValue.Unloaded` で埋め、外側参照として解決させない
    /// （結合途中の行から後続テーブルを参照した場合は評価時のNameErrorになる）。
    /// 評価列の位置から、論理列を読むための逆写像を作る。
    let private remapSource (width: int) (positions: int array) =
        let source = Array.create width -1
        positions |> Array.iteri (fun fromIdx toIdx -> source.[toIdx] <- fromIdx)
        source

    /// 逆写像が恒等なら写像は不要。
    let private isIdentityRemap = Array.mapi (fun i p -> i = p) >> Array.forall id

    /// 逆写像から行を写す関数を作る（範囲外はUnloaded）。
    let private remapRow (source: int array) (row: Row) =
        Array.init source.Length (fun i ->
            let j = source.[i]

            if j >= 0 && j < row.Length then
                row.[j]
            else
                SqlValue.Unloaded)

    /// 評価列を論理スキーマで解決した位置（解決不能は -1）。
    let private resolvedPositions (logical: Schema) (evaluated: Schema) =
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

    /// 評価列→論理列の逆写像から行の写しを作る（恒等ならNone）。
    let private remapOfPositions (width: int) (positions: int array) =
        let source = remapSource width positions

        if isIdentityRemap source then
            None
        else
            Some(remapRow source)

    /// 評価用スキーマから論理スキーマへ行を写す関数を作る（恒等ならNone）。
    let private rowRemap (logical: Schema) (evaluated: Schema) =
        let positions = resolvedPositions logical evaluated

        if positions |> Array.exists (fun i -> i < 0) then
            None
        else
            remapOfPositions logical.Columns.Length positions

    /// 相関サブクエリの実行へ行の写しを挟む。
    let private rewriteCorrelatedRun (remap: Row -> Row) (e: Expr) =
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

    /// 行の写しが有るときだけ相関サブクエリへ挟む。
    let private adaptCorrelatedWith (remap: (Row -> Row) option) (e: Expr) =
        match remap with
        | None -> e
        | Some remap -> rewriteCorrelatedRun remap e

    /// 式に含まれる相関サブクエリへ、評価行を論理スキーマ（FROM順）へ写す処理を挟む。
    /// 結合順を並べ替えても、相関サブクエリの外側参照が正しい列を読むようにする。
    /// 相関サブクエリを含まない式には何もしない（行ごとの割当を増やさない）。
    let adaptCorrelated (logical: Schema) (evaluated: Schema) (e: Expr) =
        if Expr.hasCorrelated e then
            adaptCorrelatedWith (rowRemap logical evaluated) e
        else
            e

    /// 入れ子ループ結合を実行する。
    let private execNestedLoopJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        let args =
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                RightSchema = frame.RightSchema
                Right = right
                On = frame.On
            }

        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> OpsJoinNested.innerJoin args
        | JoinKind.Left -> OpsJoinNested.leftJoin args

    /// 左をbuildするINNERハッシュ結合。
    let private innerHashBuildLeft (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinHash.innerJoinHashBuildLeft
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                FloatKeys = keys.FloatKeys
                Residual = keys.Residual
            }

    /// 右をbuildするINNERハッシュ結合。
    let private innerHashBuildRight (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinHash.innerJoinHash
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                FloatKeys = keys.FloatKeys
                Residual = keys.Residual
            }

    /// INNERハッシュ結合をbuild側で振り分ける。
    let private execInnerHashJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        match frame.BuildSide with
        | HashBuildLeft -> innerHashBuildLeft ctx frame keys left right
        | HashBuildRight -> innerHashBuildRight ctx frame keys left right

    /// LEFTハッシュ結合を実行する（常に右をbuildする）。
    let private execLeftHashJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinHash.leftJoinHash
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                FloatKeys = keys.FloatKeys
                Residual = keys.Residual
            }

    /// 結合キーが確定したハッシュ結合をINNER/LEFT別に実行する。
    let private hashJoinOfKeys (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> execInnerHashJoin ctx frame keys left right
        | JoinKind.Left -> execLeftHashJoin ctx frame keys left right

    /// ハッシュ結合を実行する（結合キーの確認と種類別の振り分け）。
    let private execHashJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Keys with
        | None -> err (DbError.internalError "ハッシュ結合に結合キーがありません")
        | Some keys -> hashJoinOfKeys ctx frame keys left right

    /// INNERマージ結合を実行する。
    let private execInnerMergeJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinMerge.innerJoinMerge
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                Residual = keys.Residual
            }

    /// LEFTマージ結合を実行する。
    let private execLeftMergeJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinMerge.leftJoinMerge
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                Residual = keys.Residual
            }

    /// 結合キーが確定したマージ結合をINNER/LEFT別に実行する。
    let private mergeJoinOfKeys (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> execInnerMergeJoin ctx frame keys left right
        | JoinKind.Left -> execLeftMergeJoin ctx frame keys left right

    /// マージ結合を実行する（結合キーの確認と種類別の振り分け）。
    let private execMergeJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Keys with
        | None -> err (DbError.internalError "マージ結合に結合キーがありません")
        | Some keys -> mergeJoinOfKeys ctx frame keys left right

    /// 結合アルゴリズムを選んで実行する。
    let execJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Algorithm with
        | JoinAlgorithm.NestedLoop -> execNestedLoopJoin ctx frame left right
        | JoinAlgorithm.HashJoin -> execHashJoin ctx frame left right
        | JoinAlgorithm.IndexNestedLoop _ -> DbError.internalError "index nested loopはJoinIndexLeftFrameで実行します" |> err
        | JoinAlgorithm.MergeJoin -> execMergeJoin ctx frame left right

    /// 被覆列だけで評価できる述語を主キーfetchの前に適用する。
    let private applyIndexPreFilter (ctx: ExecContext) (name: string) (preFilter: Expr option) (op: Op) =
        match preFilter with
        | None -> ret op
        | Some p -> OpsFilter.filter (Schema.ofTable name None (OutputSchema.defaultSchema ctx name)) p op

    /// 必要なら非被覆列をfetchする。
    let private fetchIndexMissing (ctx: ExecContext) (name: string) (fetchMask: bool array) (op: Op) =
        if fetchMask |> Array.exists id then
            ExecContext.fetchMissing ctx name fetchMask op
        else
            ret op

    /// 索引走査と必要なら非被覆列のfetchを結ぶ。
    /// `preFilter` は被覆列（索引列 + 主キー）だけで評価できる述語で、
    /// 主キーlookupの前に適用して捨てられる行を減らす。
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
            let! op = applyIndexPreFilter ctx name preFilter op
            return! fetchIndexMissing ctx name fetchMask op
        }

    /// 索引値引きのOpを組み立てる。
    let private indexLookupOp
        (ctx: ExecContext)
        (name: string)
        (indexName: string)
        (values: SqlValue array)
        (limit: int)
        (mask: bool array)
        (preFilter: Expr option)
        =
        execIndexScan ctx name indexName mask preFilter (fun scanMask ->
            ExecContext.byIndexMasked ctx name indexName values limit scanMask)

    /// 索引範囲引きのOpを組み立てる。
    let private indexRangeOp
        (ctx: ExecContext)
        (name: string)
        (indexName: string)
        (lower: SqlValue array)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (preFilter: Expr option)
        =
        execIndexScan ctx name indexName mask preFilter (fun scanMask ->
            ExecContext.byIndexRangeMasked ctx name indexName lower upper limit scanMask)

    /// 索引のキー降順全走査。
    let private indexRangeDescOp
        (ctx: ExecContext)
        (name: string)
        (indexName: string)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (preFilter: Expr option)
        =
        execIndexScan ctx name indexName mask preFilter (fun scanMask ->
            ExecContext.byIndexDescMasked ctx name indexName lower upper limit scanMask)

    /// 複数の走査Opを連結し、件数ヒントがあれば全体へ適用する。
    /// 右結合で連結する（左結合だとINリストの個数だけ `next` の入れ子が深くなる）。
    let private appendOpsLimited (limit: int) (ops: Op list) =
        let combined = List.foldBack Op.append ops Op.Empty
        if limit > 0 then Op.take limit combined else combined

    /// 主キーINリストを1回のsnapshot leaseでまとめて引いて連結する。
    let private pkInOp (ctx: ExecContext) (name: string) (keys: SqlValue array array) (mask: bool array) (limit: int) =
        ExecContext.byPrimaryKeyManyMasked ctx name keys mask
        |> Result.map (Array.toList >> appendOpsLimited limit)

    /// 主キー前置INリストを1つずつ引いて連結する。
    let private pkPrefixInOp
        (ctx: ExecContext)
        (name: string)
        (keys: SqlValue array array)
        (mask: bool array)
        (limit: int)
        =
        keys
        |> Seq.map (fun values -> ExecContext.pkPrefixMasked ctx name values 0 mask)
        |> all
        |> Result.map (appendOpsLimited limit)

    /// 索引INリストを1つずつ引いて連結する。
    let private indexInOp
        (ctx: ExecContext)
        (name: string)
        (indexName: string)
        (keys: SqlValue array array)
        (mask: bool array)
        (limit: int)
        (preFilter: Expr option)
        =
        keys
        |> Seq.map (fun values -> indexLookupOp ctx name indexName values 0 mask preFilter)
        |> all
        |> Result.map (appendOpsLimited limit)

    /// 走査方法ごとのOpを組み立てる。
    let private opOfScanMethod
        (ctx: ExecContext)
        (name: string)
        (mask: bool array)
        (limit: int)
        (preFilter: Expr option)
        =
        function
        | ScanMethod.SeqScan -> ExecContext.tableMasked ctx name limit mask
        | ScanMethod.PkLookup values -> ExecContext.byPrimaryKeyMasked ctx name values mask
        | ScanMethod.PkPrefixScan(_, prefix) -> ExecContext.pkPrefixMasked ctx name prefix limit mask
        | ScanMethod.PkPrefixRangeScan(_, lower, upper) ->
            ExecContext.pkPrefixRangeMasked ctx name lower upper limit mask
        | ScanMethod.PkPrefixInLookup(_, keys) -> pkPrefixInOp ctx name keys mask limit
        | ScanMethod.PkInLookup keys -> pkInOp ctx name keys mask limit
        | ScanMethod.IndexInLookup(indexName, keys) -> indexInOp ctx name indexName keys mask limit preFilter
        | ScanMethod.IndexLookup(indexName, values) -> indexLookupOp ctx name indexName values limit mask preFilter
        | ScanMethod.RangeScan(_, startKey, endKey) -> ExecContext.rangeScanMasked ctx name startKey endKey limit mask
        | ScanMethod.RangeScanDesc(_, lower, upper) -> ExecContext.pkDescMasked ctx name lower upper limit mask
        | ScanMethod.IndexRangeScanDesc(indexName, lower, upper) ->
            indexRangeDescOp ctx name indexName lower upper limit mask preFilter
        | ScanMethod.IndexRangeScan(indexName, lower, upper) ->
            indexRangeOp ctx name indexName lower upper limit mask preFilter

    /// 走査ノードに紐づく列マスク（無ければ全列）。
    let private scanMaskFor (node: 'a) (ctx: ExecContext) (name: string) =
        match ctx.ScanNeeds.TryGetValue(box node) with
        | true, mask -> mask
        | _ -> Array.create (OutputSchema.defaultSchema ctx name).Columns.Length true

    /// 件数ヒントを走査Opへ変換する（0は空走査）。
    let private opOfScanHint
        (ctx: ExecContext)
        (name: string)
        (mask: bool array)
        (method: ScanMethod)
        (preFilter: Expr option)
        =
        function
        | Some 0 -> ret Op.Empty
        | hint -> opOfScanMethod ctx name mask (defaultArg hint 0) preFilter method

    /// 走査ノードをOpに変換する（件数ヒントと列マスクを適用）。
    /// キャンセルが指定されていれば、行を返す境界で確認する。
    let execScan
        (node: 'a)
        (ctx: ExecContext)
        (name: string)
        (method: ScanMethod)
        (preFilter: Expr option)
        (hint: int option)
        =
        let mask = scanMaskFor node ctx name

        opOfScanHint ctx name mask method preFilter hint
        |> Result.map (ExecContext.cancellable ctx)

    /// 索引で右行を引き、必要なら非被覆列をfetchする。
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
            return! fetchIndexMissing ctx rightName fetchMask op
        }

    /// Filterを剥がして右部分木のScanを探す。
    [<TailCall>]
    let rec private rightScanOf =
        function
        | Logical.Scan _ as scan -> Some scan
        | Logical.Filter(_, child) -> rightScanOf child
        | _ -> None

    /// INNERのインデックス結合。
    let private innerJoinWithLookup
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookupRows: Row -> Result<Op, DbError>)
        (lookupBatch: (SqlValue array array -> Result<Op array, DbError>) option)
        (batchSize: int)
        =
        OpsJoinNested.innerJoinIndexed
            {
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = frame.LeftKeyIndices
                RightSchema = frame.RightSchema
                Residual = keys.Residual
                LookupRows = lookupRows
                LookupBatch = lookupBatch
                BatchSize = batchSize
            }

    /// LEFTのインデックス結合。
    let private leftJoinWithLookup
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookupRows: Row -> Result<Op, DbError>)
        (lookupBatch: (SqlValue array array -> Result<Op array, DbError>) option)
        (batchSize: int)
        =
        OpsJoinNested.leftJoinIndexed
            {
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = frame.LeftKeyIndices
                RightSchema = frame.RightSchema
                Residual = keys.Residual
                LookupRows = lookupRows
                LookupBatch = lookupBatch
                BatchSize = batchSize
            }

    /// 索引検索の結果を左行と結合する。
    let private joinWithLookup
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookupRows: Row -> Result<Op, DbError>)
        (lookupBatch: (SqlValue array array -> Result<Op array, DbError>) option)
        (batchSize: int)
        =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> innerJoinWithLookup frame left keys lookupRows lookupBatch batchSize
        | JoinKind.Left -> leftJoinWithLookup frame left keys lookupRows lookupBatch batchSize

    /// 走査の列マスクを取得する（無ければ全列）。
    let private scanMaskOf (ctx: ExecContext) (schema: Schema) =
        function
        | Some scan ->
            match ctx.ScanNeeds.TryGetValue(box scan) with
            | true, mask -> mask
            | _ -> Array.create schema.Columns.Length true
        | None -> Array.create schema.Columns.Length true

    /// 残差述語が参照する右側の列位置。
    let private residualColumnsOf (schema: Schema) =
        function
        | None -> Set.empty
        | Some p ->
            Expr.columnRefs p
            |> List.choose (fun c ->
                match Schema.resolve c schema with
                | Ok i -> Some i
                | Error _ -> None)
            |> Set.ofList

    /// 走査マスクと残差の参照列を合わせた右側の列マスク。
    let private lookupRightMask (ctx: ExecContext) (schema: Schema) (scan: Logical option) (residual: Expr option) =
        let baseMask = scanMaskOf ctx schema scan
        let residualColumns = residualColumnsOf schema residual

        Array.init schema.Columns.Length (fun i ->
            i < baseMask.Length && baseMask.[i] || Set.contains i residualColumns)

    /// 主キー引きのインデックス入れ子ループ。
    let private execIndexJoinByPrimaryKey
        (ctx: ExecContext)
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (rightMask: bool array)
        =
        let lookupBatch keys =
            ExecContext.byPrimaryKeyManyMasked ctx frame.RightName keys rightMask

        joinWithLookup
            frame
            left
            keys
            (fun keyValues -> ExecContext.byPrimaryKeyMasked ctx frame.RightName keyValues rightMask)
            (Some lookupBatch)
            LookupBatchSize

    /// 索引引きのインデックス入れ子ループ。
    let private execIndexJoinByIndex
        (ctx: ExecContext)
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (rightMask: bool array)
        (indexName: string)
        =
        result {
            let! scanMask, fetchMask =
                ExecContext.indexAccessMasks ctx frame.RightName indexName rightMask

            return!
                joinWithLookup frame left keys (lookupIndexRows ctx frame.RightName indexName scanMask fetchMask) None 0
        }

    /// 結合キーが確定したインデックス入れ子ループをアルゴリズム別に実行する。
    let private indexJoinOfKeys (ctx: ExecContext) (frame: JoinFrame) (left: Op) (keys: JoinKeys) =
        let rightMask =
            lookupRightMask ctx frame.RightSchema (rightScanOf frame.Right) keys.Residual

        match frame.Algorithm with
        | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey -> execIndexJoinByPrimaryKey ctx frame left keys rightMask
        | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index indexName) ->
            execIndexJoinByIndex ctx frame left keys rightMask indexName
        | _ -> err (DbError.internalError "index nested loopではありません")

    /// インデックス入れ子ループを実行する（結合キーの確認とアルゴリズム別の振り分け）。
    let execIndexJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) =
        match frame.Keys with
        | None -> err (DbError.internalError "index nested loopに結合キーがありません")
        | Some keys -> indexJoinOfKeys ctx frame left keys

    /// 索引引きで右へ要求する列マスク（走査のマスク + residualの参照列）。
    let private semiRightMask (ctx: ExecContext) (frame: SemiAntiFrame) (keys: JoinKeys) =
        lookupRightMask ctx frame.RightSchema frame.RightScan keys.Residual

    /// 索引引きの結果をセミ/アンチ結合へ渡す。
    let private semiJoinWithLookup
        (frame: SemiAntiFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookup: Row -> Result<Op, DbError>)
        =
        OpsJoinSemiAnti.semiJoinIndexed
            {
                IsAnti = frame.IsAnti
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = frame.LeftKeyIndices
                RightSchema = frame.RightSchema
                Residual = keys.Residual
                LookupRows = lookup
            }

    /// 主キー引きのセミ/アンチ結合。
    let private execSemiAntiByPrimaryKey
        (ctx: ExecContext)
        (frame: SemiAntiFrame)
        (left: Op)
        (keys: JoinKeys)
        (rightCtx: ExecContext)
        (rightName: string)
        =
        let mask = semiRightMask ctx frame keys

        semiJoinWithLookup frame left keys (fun keyValues ->
            ExecContext.byPrimaryKeyMasked rightCtx rightName keyValues mask)

    /// 索引引きのセミ/アンチ結合。
    let private execSemiAntiByIndex
        (ctx: ExecContext)
        (frame: SemiAntiFrame)
        (left: Op)
        (keys: JoinKeys)
        (rightCtx: ExecContext)
        (rightName: string)
        (indexName: string)
        =
        let mask = semiRightMask ctx frame keys

        match ExecContext.indexAccessMasks rightCtx rightName indexName mask with
        | Error e -> err e
        | Ok(scanMask, fetchMask) ->
            semiJoinWithLookup frame left keys (lookupIndexRows rightCtx rightName indexName scanMask fetchMask)

    /// ハッシュセミ/アンチ結合。
    let private execSemiAntiHash (ctx: ExecContext) (frame: SemiAntiFrame) (left: Op) (right: Op) (keys: JoinKeys) =
        OpsJoinSemiAnti.semiJoinHash
            {
                Budget = ctx.Budget
                IsAnti = frame.IsAnti
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                On = frame.On
                Residual = keys.Residual
            }

    /// 結合キーが確定したセミ/アンチ結合をアルゴリズム別に実行する。
    let private semiAntiJoinOfKeys
        (ctx: ExecContext)
        (frame: SemiAntiFrame)
        (left: Op)
        (right: Op)
        (rightCtx: ExecContext)
        (keys: JoinKeys)
        =
        match frame.Algorithm, frame.RightName with
        | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey, Some rightName ->
            execSemiAntiByPrimaryKey ctx frame left keys rightCtx rightName
        | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index indexName), Some rightName ->
            execSemiAntiByIndex ctx frame left keys rightCtx rightName indexName
        | JoinAlgorithm.HashJoin, _ -> execSemiAntiHash ctx frame left right keys
        | _ ->
            OpsJoinSemiAnti.semiJoin
                {
                    Budget = ctx.Budget
                    IsAnti = frame.IsAnti
                    LeftSchema = frame.LeftSchema
                    Left = left
                    RightSchema = frame.RightSchema
                    Right = right
                    On = frame.On
                }

    /// セミ/アンチ結合を実行する（結合キーの確認とアルゴリズム別の振り分け）。
    let execSemiAntiJoin (ctx: ExecContext) (frame: SemiAntiFrame) (left: Op) (right: Op) =
        let rightCtx = defaultArg frame.RightContext ctx

        match frame.Keys with
        | Some keys -> semiAntiJoinOfKeys ctx frame left right rightCtx keys
        | None ->
            OpsJoinSemiAnti.semiJoin
                {
                    Budget = ctx.Budget
                    IsAnti = frame.IsAnti
                    LeftSchema = frame.LeftSchema
                    Left = left
                    RightSchema = frame.RightSchema
                    Right = right
                    On = frame.On
                }

    /// ハッシュマーク結合を実行する。
    let private execMarkHash (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) (keys: JoinKeys) =
        OpsJoinMark.markJoinHash
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = keys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                WhereOn = frame.WhereOn
                Residual = keys.Residual
                KeyOn = frame.KeyOn
                NullKey = frame.NullKey
            }

    /// INキー引きのマーク結合を実行する。
    let private execMarkKeyed
        (ctx: ExecContext)
        (frame: MarkJoinFrame)
        (left: Op)
        (right: Op)
        (inKeys: JoinKeys)
        (keyOn: Expr)
        (nullKey: Expr)
        =
        OpsJoinMark.markJoinKeyed
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                LeftKeys = inKeys.LeftIndices
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = inKeys.RightIndices
                WhereOn = frame.WhereOn
                KeyOn = keyOn
                NullKey = nullKey
            }

    /// 入れ子ループのマーク結合を実行する。
    let private execMarkNested (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        OpsJoinMark.markJoin
            {
                Budget = ctx.Budget
                LeftSchema = frame.LeftSchema
                Left = left
                RightSchema = frame.RightSchema
                Right = right
                WhereOn = frame.WhereOn
                KeyOn = frame.KeyOn
                NullKey = frame.NullKey
            }

    /// 結合キーが無い場合のマーク結合をINキー引き／入れ子ループへ振り分ける。
    let private markJoinKeyedOrNested (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        match frame.InKeys, frame.KeyOn, frame.NullKey with
        | Some inKeys, Some keyOn, Some nullKey -> execMarkKeyed ctx frame left right inKeys keyOn nullKey
        | _ -> execMarkNested ctx frame left right

    /// 結合キーが確定したマーク結合をアルゴリズム別に実行する。
    let private markJoinOfKeys (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) (keys: JoinKeys) =
        match frame.Algorithm with
        | JoinAlgorithm.HashJoin -> execMarkHash ctx frame left right keys
        | _ -> execMarkNested ctx frame left right

    /// マーク結合を実行する（結合キーの確認とアルゴリズム別の振り分け）。
    let execMarkJoin (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        match frame.Keys with
        | Some keys -> markJoinOfKeys ctx frame left right keys
        | None -> markJoinKeyedOrNested ctx frame left right
