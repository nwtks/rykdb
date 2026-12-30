// ===========================================================================
// PlanExecScan — 走査ノードのOp組み立て（索引アクセス・INリスト・件数ヒント・列マスク）。
// 依存: ExecAccess / ExecContext / ExecFetch / Logical / Op / OpsFilter / OutputSchema / Predicate / ScanMethod / ScanNeeds / Schema / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal PlanExecScan =
    /// 索引スキャンで追加の主キーlookupなしに読める列位置。
    /// `RowAccess.indexAccessMasks` と同じ「索引列 + 主キー」の規則を使う。
    let private coveredColumns (ctx: ExecContext) (name: string) (indexName: string) =
        match ExecContext.schemaOf name ctx with
        | Ok schema ->
            match schema.Indexes |> List.tryFind (fun i -> i.Name = indexName) with
            | Some idx ->
                (idx.Columns |> List.choose (TableSchema.indexOf schema)) @ schema.PrimaryKey
                |> Set.ofList
            | None -> Set.empty
        | Error _ -> Set.empty

    /// 子が索引走査なら、被覆列を求めるための表名と索引名を返す。
    let private coveredIndexNameOf =
        function
        | Logical.Scan(name, ScanMethod.IndexLookup(indexName, _))
        | Logical.Scan(name, ScanMethod.IndexInLookup(indexName, _))
        | Logical.Scan(name, ScanMethod.IndexRangeScan(indexName, _, _)) -> Some(name, indexName)
        | _ -> None

    /// 被覆列だけで評価できる述語と残りへ分割する。
    let private preFilterSplitOf (ctx: ExecContext) (childSchema: Schema) (child: Logical) (p: Expr) =
        match coveredIndexNameOf child with
        | Some(name, indexName) ->
            let covered = coveredColumns ctx name indexName

            Predicate.splitConjuncts p
            |> List.partition (fun conjunct ->
                ScanNeeds.scanRefsOf childSchema conjunct
                |> Set.forall (fun i -> Set.contains i covered))
        | None -> [], Predicate.splitConjuncts p

    /// 子へ渡す事前フィルタと、親で残す述語を求める。
    let filterInputsOf (ctx: ExecContext) (childSchema: Schema) (child: Logical) (p: Expr) =
        let preConjuncts, remaining = preFilterSplitOf ctx childSchema child p
        Predicate.joinConjuncts preConjuncts, Predicate.joinConjuncts remaining

    /// 被覆列だけで評価できる述語を主キーfetchの前に適用する。
    let private applyIndexPreFilter (ctx: ExecContext) (name: string) (preFilter: Expr option) (op: Op) =
        match preFilter with
        | None -> ret op
        | Some p -> OpsFilter.filter (Schema.ofTable name None (OutputSchema.defaultSchema ctx name)) p op

    /// 必要なら非被覆列をfetchする。
    let private fetchIndexMissing (ctx: ExecContext) (name: string) (fetchMask: Mask) (op: Op) =
        if fetchMask |> Array.exists id then
            ExecFetch.fetchMissing ctx name fetchMask op
        else
            ret op

    /// 索引走査と必要なら非被覆列のfetchを結ぶ。
    /// `preFilter` は被覆列（索引列 + 主キー）だけで評価できる述語で、
    /// 主キーlookupの前に適用して捨てられる行を減らす。
    let private execIndexScan
        (ctx: ExecContext)
        (name: string)
        (indexName: string)
        (mask: Mask)
        (preFilter: Expr option)
        (build: Mask -> Result<Op, DbError>)
        =
        result {
            let! scanMask, fetchMask = ExecAccess.indexAccessMasks ctx name indexName mask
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
        (mask: Mask)
        (preFilter: Expr option)
        =
        execIndexScan ctx name indexName mask preFilter (fun scanMask ->
            ExecAccess.byIndexMasked ctx name indexName values limit scanMask)

    /// 索引範囲引きのOpを組み立てる。
    let private indexRangeOp
        (ctx: ExecContext)
        (name: string)
        (indexName: string)
        (lower: SqlValue array)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (preFilter: Expr option)
        =
        execIndexScan ctx name indexName mask preFilter (fun scanMask ->
            ExecAccess.byIndexRangeMasked ctx name indexName lower upper limit scanMask)

    /// 索引のキー降順全走査。
    let private indexRangeDescOp
        (ctx: ExecContext)
        (name: string)
        (indexName: string)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        (preFilter: Expr option)
        =
        execIndexScan ctx name indexName mask preFilter (fun scanMask ->
            ExecAccess.byIndexDescMasked ctx name indexName lower upper limit scanMask)

    /// 複数の走査Opを連結し、件数ヒントがあれば全体へ適用する。
    /// 右結合で連結する（左結合だとINリストの個数だけ `next` の入れ子が深くなる）。
    let private appendOpsLimited (limit: int) (ops: Op list) =
        let combined = List.foldBack Op.append ops Op.Empty
        if limit > 0 then Op.take limit combined else combined

    /// 主キーINリストを1回のsnapshot leaseでまとめて引いて連結する。
    let private pkInOp (ctx: ExecContext) (name: string) (keys: SqlValue array array) (mask: Mask) (limit: int) =
        ExecAccess.byPrimaryKeyManyMasked ctx name keys mask
        |> Result.map (Array.toList >> appendOpsLimited limit)

    /// 主キー前置INリストを1つずつ引いて連結する。
    let private pkPrefixInOp (ctx: ExecContext) (name: string) (keys: SqlValue array array) (mask: Mask) (limit: int) =
        keys
        |> Seq.map (fun values -> ExecAccess.pkPrefixMasked ctx name values 0 mask)
        |> all
        |> Result.map (appendOpsLimited limit)

    /// 索引INリストを1つずつ引いて連結する。
    let private indexInOp
        (ctx: ExecContext)
        (name: string)
        (indexName: string)
        (keys: SqlValue array array)
        (mask: Mask)
        (limit: int)
        (preFilter: Expr option)
        =
        keys
        |> Seq.map (fun values -> indexLookupOp ctx name indexName values 0 mask preFilter)
        |> all
        |> Result.map (appendOpsLimited limit)

    /// 走査方法ごとのOpを組み立てる。
    let private opOfScanMethod (ctx: ExecContext) (name: string) (mask: Mask) (limit: int) (preFilter: Expr option) =
        function
        | ScanMethod.SeqScan -> ExecAccess.tableMasked ctx name limit mask
        | ScanMethod.PkLookup values -> ExecAccess.byPrimaryKeyMasked ctx name values mask
        | ScanMethod.PkPrefixScan(_, prefix) -> ExecAccess.pkPrefixMasked ctx name prefix limit mask
        | ScanMethod.PkPrefixRangeScan(_, lower, upper) ->
            ExecAccess.pkPrefixRangeMasked ctx name lower upper limit mask
        | ScanMethod.PkPrefixInLookup(_, keys) -> pkPrefixInOp ctx name keys mask limit
        | ScanMethod.PkInLookup keys -> pkInOp ctx name keys mask limit
        | ScanMethod.IndexInLookup(indexName, keys) -> indexInOp ctx name indexName keys mask limit preFilter
        | ScanMethod.IndexLookup(indexName, values) -> indexLookupOp ctx name indexName values limit mask preFilter
        | ScanMethod.RangeScan(_, startKey, endKey) -> ExecAccess.rangeScanMasked ctx name startKey endKey limit mask
        | ScanMethod.RangeScanDesc(_, lower, upper) -> ExecAccess.pkDescMasked ctx name lower upper limit mask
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
        (mask: Mask)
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
        (scanMask: Mask)
        (fetchMask: Mask)
        (keyValues: SqlValue array)
        =
        result {
            let! op = ExecAccess.byIndexMasked ctx rightName indexName keyValues 0 scanMask
            return! fetchIndexMissing ctx rightName fetchMask op
        }
