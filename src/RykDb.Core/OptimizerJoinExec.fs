// ===========================================================================
// OptimizerJoinExec — 結合と索引走査の実行（Opの組み立て）。
// ===========================================================================

namespace RykDb.Core

module internal OptimizerJoinExec =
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
    let private isIdentityRemap (source: int array) =
        source |> Array.mapi (fun i p -> i = p) |> Array.forall id

    /// 逆写像から行を写す関数を作る（範囲外はUnloaded）。
    let private remapRow (source: int array) (row: SqlValue array) =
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

    /// 評価用スキーマから論理スキーマへ行を写す関数を作る（恒等ならNone）。
    let private rowRemap (logical: Schema) (evaluated: Schema) =
        let positions = resolvedPositions logical evaluated

        if positions |> Array.exists (fun i -> i < 0) then
            None
        else
            let source = remapSource logical.Columns.Length positions

            if isIdentityRemap source then
                None
            else
                Some(remapRow source)

    /// 相関サブクエリの実行へ行の写しを挟む。
    let private rewriteCorrelatedRun (remap: SqlValue array -> SqlValue array) (e: Expr) =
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

    /// 式に含まれる相関サブクエリへ、評価行を論理スキーマ（FROM順）へ写す処理を挟む。
    /// 結合順を並べ替えても、相関サブクエリの外側参照が正しい列を読むようにする。
    /// 相関サブクエリを含まない式には何もしない（行ごとの割当を増やさない）。
    let adaptCorrelated (logical: Schema) (evaluated: Schema) (e: Expr) =
        if not (Expr.hasCorrelated e) then
            e
        else
            match rowRemap logical evaluated with
            | None -> e
            | Some remap -> rewriteCorrelatedRun remap e

    /// 入れ子ループ結合を実行する。
    let private execNestedLoopJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> OpsJoinNested.innerJoin ctx.Budget frame.LeftSchema left frame.RightSchema right frame.On
        | JoinKind.Left -> OpsJoinNested.leftJoin ctx.Budget frame.LeftSchema left frame.RightSchema right frame.On

    /// 左をbuildするINNERハッシュ結合。
    let private innerHashBuildLeft (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinHash.innerJoinHashBuildLeft
            ctx.Budget
            frame.LeftSchema
            left
            keys.LeftIndices
            frame.RightSchema
            right
            keys.RightIndices
            keys.Residual

    /// 右をbuildするINNERハッシュ結合。
    let private innerHashBuildRight (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinHash.innerJoinHash
            ctx.Budget
            frame.LeftSchema
            left
            keys.LeftIndices
            frame.RightSchema
            right
            keys.RightIndices
            keys.Residual

    /// INNERハッシュ結合をbuild側で振り分ける。
    let private execInnerHashJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        match frame.BuildSide with
        | HashBuildLeft -> innerHashBuildLeft ctx frame keys left right
        | HashBuildRight -> innerHashBuildRight ctx frame keys left right

    /// LEFTハッシュ結合を実行する（常に右をbuildする）。
    let private execLeftHashJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinHash.leftJoinHash
            ctx.Budget
            frame.LeftSchema
            left
            keys.LeftIndices
            frame.RightSchema
            right
            keys.RightIndices
            keys.Residual

    /// ハッシュ結合を実行する（build側とINNER/LEFTの組み合わせを振り分ける）。
    let private execHashJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Keys with
        | None -> err (DbError.internalError "ハッシュ結合に結合キーがありません")
        | Some keys ->
            match frame.Kind with
            | JoinKind.Inner
            | JoinKind.Cross -> execInnerHashJoin ctx frame keys left right
            | JoinKind.Left -> execLeftHashJoin ctx frame keys left right

    /// INNERマージ結合を実行する。
    let private execInnerMergeJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinMerge.innerJoinMerge
            ctx.Budget
            frame.LeftSchema
            left
            keys.LeftIndices
            frame.RightSchema
            right
            keys.RightIndices
            keys.Residual

    /// LEFTマージ結合を実行する。
    let private execLeftMergeJoin (ctx: ExecContext) (frame: JoinFrame) (keys: JoinKeys) (left: Op) (right: Op) =
        OpsJoinMerge.leftJoinMerge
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
            | JoinKind.Cross -> execInnerMergeJoin ctx frame keys left right
            | JoinKind.Left -> execLeftMergeJoin ctx frame keys left right

    /// 結合アルゴリズムを選んで実行する。
    let execJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) (right: Op) =
        match frame.Algorithm with
        | JoinAlgorithm.NestedLoop -> execNestedLoopJoin ctx frame left right
        | JoinAlgorithm.HashJoin -> execHashJoin ctx frame left right
        | JoinAlgorithm.IndexNestedLoop _ ->
            DbError.internalError "index nested loop は JoinIndexLeftFrame で実行します" |> err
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

    /// 走査方法ごとのOpを組み立てる。
    let private opOfScanMethod
        (ctx: ExecContext)
        (name: string)
        (mask: bool array)
        (limit: int)
        (preFilter: Expr option)
        (method: ScanMethod)
        =
        match method with
        | ScanMethod.SeqScan -> ExecContext.tableMasked ctx name limit mask
        | ScanMethod.PkLookup values -> ExecContext.byPrimaryKeyMasked ctx name values mask
        | ScanMethod.IndexLookup(indexName, values) ->
            execIndexScan ctx name indexName mask preFilter (fun scanMask ->
                ExecContext.byIndexMasked ctx name indexName values limit scanMask)
        | ScanMethod.RangeScan(_, startKey, endKey) -> ExecContext.rangeScanMasked ctx name startKey endKey limit mask
        | ScanMethod.IndexRangeScan(indexName, lower, upper) ->
            execIndexScan ctx name indexName mask preFilter (fun scanMask ->
                ExecContext.byIndexRangeMasked ctx name indexName lower upper limit scanMask)

    /// 走査ノードをOpに変換する（件数ヒントと列マスクを適用）。
    let execScan (node: 'a) (ctx: ExecContext) (name: string) (method: ScanMethod) (preFilter: Expr option) =
        let mask =
            match ctx.ScanNeeds.TryGetValue(box node) with
            | true, mask -> mask
            | _ -> Array.create (OutputSchema.defaultSchema ctx name).Columns.Length true

        function
        | Some 0 -> ret Op.Empty
        | hint ->
            let limit = defaultArg hint 0
            opOfScanMethod ctx name mask limit preFilter method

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

            if fetchMask |> Array.exists id then
                return! ExecContext.fetchMissing ctx rightName fetchMask op
            else
                return op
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
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        =
        OpsJoinNested.innerJoinIndexed
            frame.LeftSchema
            left
            frame.LeftKeyIndices
            frame.RightSchema
            keys.Residual
            lookupRows

    /// LEFTのインデックス結合。
    let private leftJoinWithLookup
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        =
        OpsJoinNested.leftJoinIndexed
            frame.LeftSchema
            left
            frame.LeftKeyIndices
            frame.RightSchema
            keys.Residual
            lookupRows

    /// 索引検索の結果を左行と結合する。
    let private joinWithLookup
        (frame: JoinFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookupRows: SqlValue array -> Result<Op, DbError>)
        =
        match frame.Kind with
        | JoinKind.Inner
        | JoinKind.Cross -> innerJoinWithLookup frame left keys lookupRows
        | JoinKind.Left -> leftJoinWithLookup frame left keys lookupRows

    /// 走査の列マスクを取得する（無ければ全列）。
    let private scanMaskOf (ctx: ExecContext) (schema: Schema) (scan: Logical option) =
        match scan with
        | Some scan ->
            match ctx.ScanNeeds.TryGetValue(box scan) with
            | true, mask -> mask
            | _ -> Array.create schema.Columns.Length true
        | None -> Array.create schema.Columns.Length true

    /// 残差述語が参照する右側の列位置。
    let private residualColumnsOf (schema: Schema) (residual: Expr option) =
        match residual with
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
        joinWithLookup frame left keys (fun keyValues ->
            ExecContext.byPrimaryKeyMasked ctx frame.RightName keyValues rightMask)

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

            return! joinWithLookup frame left keys (lookupIndexRows ctx frame.RightName indexName scanMask fetchMask)
        }

    /// インデックス入れ子ループを実行する。
    let execIndexJoin (ctx: ExecContext) (frame: JoinFrame) (left: Op) =
        match frame.Keys with
        | None -> err (DbError.internalError "index nested loop に結合キーがありません")
        | Some keys ->
            let rightMask =
                lookupRightMask ctx frame.RightSchema (rightScanOf frame.Right) keys.Residual

            match frame.Algorithm with
            | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey ->
                execIndexJoinByPrimaryKey ctx frame left keys rightMask
            | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index indexName) ->
                execIndexJoinByIndex ctx frame left keys rightMask indexName
            | _ -> err (DbError.internalError "index nested loop ではありません")

    /// 索引引きで右へ要求する列マスク（走査のマスク + residualの参照列）。
    let private semiRightMask (ctx: ExecContext) (frame: SemiAntiFrame) (keys: JoinKeys) =
        lookupRightMask ctx frame.RightSchema frame.RightScan keys.Residual

    /// 索引引きの結果をセミ/アンチ結合へ渡す。
    let private semiJoinWithLookup
        (frame: SemiAntiFrame)
        (left: Op)
        (keys: JoinKeys)
        (lookup: SqlValue array -> Result<Op, DbError>)
        =
        OpsJoinSemiAnti.semiJoinIndexed
            frame.IsAnti
            frame.LeftSchema
            left
            frame.LeftKeyIndices
            frame.RightSchema
            keys.Residual
            lookup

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

    /// セミ/アンチ結合をアルゴリズムに応じて実行する。
    let execSemiAntiJoin (ctx: ExecContext) (frame: SemiAntiFrame) (left: Op) (right: Op) =
        let rightCtx = defaultArg frame.RightContext ctx

        match frame.Algorithm, frame.Keys, frame.RightName with
        | JoinAlgorithm.IndexNestedLoop JoinLookup.PrimaryKey, Some keys, Some rightName ->
            execSemiAntiByPrimaryKey ctx frame left keys rightCtx rightName
        | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index indexName), Some keys, Some rightName ->
            execSemiAntiByIndex ctx frame left keys rightCtx rightName indexName
        | JoinAlgorithm.HashJoin, Some keys, _ -> execSemiAntiHash ctx frame left right keys
        | _ -> OpsJoinSemiAnti.semiJoin ctx.Budget frame.IsAnti frame.LeftSchema left frame.RightSchema right frame.On

    /// ハッシュマーク結合を実行する。
    let private execMarkHash (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) (keys: JoinKeys) =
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

    /// 入れ子ループのマーク結合を実行する。
    let private execMarkNested (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        OpsJoinMark.markJoin
            ctx.Budget
            frame.LeftSchema
            left
            frame.RightSchema
            right
            frame.WhereOn
            frame.KeyOn
            frame.NullKey

    /// マーク結合を実行する。
    let execMarkJoin (ctx: ExecContext) (frame: MarkJoinFrame) (left: Op) (right: Op) =
        match frame.Algorithm, frame.Keys, frame.InKeys, frame.KeyOn, frame.NullKey with
        | JoinAlgorithm.HashJoin, Some keys, _, _, _ -> execMarkHash ctx frame left right keys
        | _, None, Some inKeys, Some keyOn, Some nullKey -> execMarkKeyed ctx frame left right inKeys keyOn nullKey
        | _ -> execMarkNested ctx frame left right
