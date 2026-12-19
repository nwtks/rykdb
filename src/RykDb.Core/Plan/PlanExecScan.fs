// ===========================================================================
// PlanExecScan — 走査ノードのOp組み立て（索引アクセス・INリスト・件数ヒント・列マスク）。
// 依存: ExecContext / Op / OpsFilter / OutputSchema / ScanMethod / ScanNeeds / Schema
// ===========================================================================

namespace RykDb.Core

module internal PlanExecScan =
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
    let lookupIndexRows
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
