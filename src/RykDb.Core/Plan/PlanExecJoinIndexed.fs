// ===========================================================================
// PlanExecJoinIndexed — インデックス入れ子ループと右側列マスクの実行。
// 依存: DbError / ExecAccess / ExecContext / Expr / JoinPlan / Logical / OpsJoinNested / PlanExecScan / Schema / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal PlanExecJoinIndexed =
    /// 1バッチでまとめて引く左行数。
    [<Literal>]
    let private LookupBatchSize = 64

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
    let lookupRightMask (ctx: ExecContext) (schema: Schema) (scan: Logical option) (residual: Expr option) =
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
