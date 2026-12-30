// ===========================================================================
// PlanExecJoin — 結合と索引走査の実行（Opの組み立て）。
// 依存: DbError / ExecAccess / ExecContext / Expr / Logical / OpsJoinHash / OpsJoinMerge / OpsJoinNested / OpsJoinSemiAnti / PlanExecScan / ScanNeeds / Schema / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal PlanExecJoin =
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
                LeftExprs = keys.LeftExprs
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                RightExprs = keys.RightExprs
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
                LeftExprs = keys.LeftExprs
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                RightExprs = keys.RightExprs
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
                LeftExprs = keys.LeftExprs
                RightSchema = frame.RightSchema
                Right = right
                RightKeys = keys.RightIndices
                RightExprs = keys.RightExprs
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
        | Some keys -> hashJoinOfKeys ctx frame keys left right
        | None -> DbError.internalError "ハッシュ結合に結合キーがありません" |> err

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
        | Some keys -> mergeJoinOfKeys ctx frame keys left right
        | None -> DbError.internalError "マージ結合に結合キーがありません" |> err

    /// 結合アルゴリズムを選んで実行する。
    let execJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Algorithm with
        | JoinAlgorithm.NestedLoop -> execNestedLoopJoin ctx frame left right
        | JoinAlgorithm.HashJoin -> execHashJoin ctx frame left right
        | JoinAlgorithm.IndexNestedLoop _ -> DbError.internalError "index nested loopはJoinIndexLeftFrameで実行します" |> err
        | JoinAlgorithm.MergeJoin -> execMergeJoin ctx frame left right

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
        (rightMask: Mask)
        =
        let lookupBatch keys =
            ExecAccess.byPrimaryKeyManyMasked ctx frame.RightName keys rightMask

        joinWithLookup
            frame
            left
            keys
            (fun keyValues -> ExecAccess.byPrimaryKeyMasked ctx frame.RightName keyValues rightMask)
            (Some lookupBatch)
            LookupBatchSize

    /// 索引引きのインデックス入れ子ループ。
    let private execIndexJoinByIndex
        (ctx: ExecContext)
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (rightMask: Mask)
        (indexName: string)
        =
        result {
            let! scanMask, fetchMask =
                ExecAccess.indexAccessMasks ctx frame.RightName indexName rightMask

            return!
                joinWithLookup
                    frame
                    left
                    keys
                    (PlanExecScan.lookupIndexRows ctx frame.RightName indexName scanMask fetchMask)
                    None
                    0
        }

    /// 結合キーが確定したインデックス入れ子ループをアルゴリズム別に実行する。
    let private indexJoinOfKeys (ctx: ExecContext) (frame: JoinFrame) (left: Op) (keys: JoinKeys) =
        let rightMask =
            lookupRightMask ctx frame.RightSchema (rightScanOf frame.Right) keys.Residual

        match frame.Algorithm with
        | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey -> execIndexJoinByPrimaryKey ctx frame left keys rightMask
        | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index indexName) ->
            execIndexJoinByIndex ctx frame left keys rightMask indexName
        | _ -> DbError.internalError "index nested loopではありません" |> err

    /// インデックス入れ子ループを実行する（結合キーの確認とアルゴリズム別の振り分け）。
    let execIndexJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) =
        match frame.Keys with
        | Some keys -> indexJoinOfKeys ctx frame left keys
        | None -> DbError.internalError "index nested loopに結合キーがありません" |> err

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
            ExecAccess.byPrimaryKeyMasked rightCtx rightName keyValues mask)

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

        ExecAccess.indexAccessMasks rightCtx rightName indexName mask
        >>= fun (scanMask, fetchMask) ->
            semiJoinWithLookup
                frame
                left
                keys
                (PlanExecScan.lookupIndexRows rightCtx rightName indexName scanMask fetchMask)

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
        OpsJoinMarkHash.markJoinHash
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
        OpsJoinMarkKeyed.markJoinKeyed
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
        OpsJoinMarkNested.markJoin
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
