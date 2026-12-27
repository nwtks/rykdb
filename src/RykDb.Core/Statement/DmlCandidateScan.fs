// ===========================================================================
// DmlCandidateScan — UPDATE / DELETEの候補行選択（走査と相関絞り込み）。
// 依存: Binder / DbError / Decorrelate / ExecAccess / ExecContext / ExecFetch / Expr / JoinStrategy / Op / OpsFilter / OpsJoinSemiAnti / Plan / PlanExec / Predicate / RowIndex / RowPrimary / ScanMethod / ScanPlanner / Schema / SqlName / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal DmlCandidateScan =
    /// WHEREの式を対象schemaで解決する。
    let private resolveWhere (target: Schema) (ctx: ExecContext) =
        function
        | None -> ret None
        | Some e -> Plan.resolveDmlExprWith target ctx e |> Result.map Some

    /// `WHERE` から絞り込みに使う連言を取り出し、残りの `WHERE` と対にする。
    /// 絞り込みに使った連言は再評価しない（セミ/アンチ結合と同じ判定になるため）。
    let private dmlDecorrelate (schema: TableSchema) (ctx: ExecContext) =
        function
        | None -> None, []
        | Some w -> Decorrelate.candidateSourcesFor ctx (Schema.ofTable schema.Name None schema) w

    /// WHEREを修飾し、走査方法と修飾済みWHEREを選ぶ。
    let private chooseDmlScanMethod (schema: TableSchema) (ctx: ExecContext) =
        function
        | None -> ScanMethod.SeqScan, None
        | Some w ->
            let binding: TableBinding =
                {
                    Ref = { Name = schema.Name; Alias = None }
                    RealName = schema.Name
                    Schema = schema
                }

            match Binder.qualify (Schema.ofTable schema.Name None schema) w with
            | Error _ -> ScanMethod.SeqScan, None
            | Ok qualified ->
                let statsOf name = ExecContext.statsOf name ctx

                match ScanPlanner.chooseScanMethod statsOf binding ctx.Catalog [ qualified ] with
                | Ok method -> method, Some qualified
                | Error _ -> ScanMethod.SeqScan, None

    /// conjunctが参照する列位置を求める（解決不能は無視）。
    let private conjunctColumns (target: Schema) (conjunct: Expr) =
        conjunct
        |> Expr.fold
            (fun acc node ->
                match node with
                | Expr.Column c ->
                    match Schema.resolve c target with
                    | Ok i -> Set.add i acc
                    | Error _ -> acc
                | _ -> acc)
            Set.empty

    /// 索引走査で被覆列だけを参照するconjunctを求める。
    /// 修飾済みWHEREを分割し、索引列 + 主キーだけを見る述語をfetchの前に回す。
    let private coveredPreFilter (schema: TableSchema) (indexName: string) (where: Expr) =
        match schema.Indexes |> List.tryFind (fun i -> i.Name = indexName) with
        | None -> None
        | Some idx ->
            let covered =
                (idx.Columns |> List.choose (TableSchema.indexOf schema)) @ schema.PrimaryKey
                |> Set.ofList

            let target = Schema.ofTable schema.Name None schema

            Predicate.splitConjuncts where
            |> List.filter (fun conjunct ->
                conjunctColumns target conjunct |> Set.forall (fun i -> Set.contains i covered))
            |> Predicate.joinConjuncts

    /// 被覆列だけを見る述語をfetchの前に適用する。
    let private applyIndexPreFilter (table: TableSchema) (preFilter: Expr option) (op: Op) =
        match preFilter with
        | None -> ret op
        | Some p -> OpsFilter.filter (Schema.ofTable table.Name None table) p op

    /// 必要なら主キーから足りない列を取り補う。
    let private fetchMissingIfNeeded (schemaName: string) (fetchMask: Mask) (op: Op) (ctx: ExecContext) =
        if fetchMask |> Array.exists id then
            ExecFetch.fetchMissing ctx schemaName fetchMask op
        else
            ret op

    /// 索引走査を開き、足りない列を主キーから取り補う。
    let private indexCandidateScan
        (schemaName: string)
        (mask: Mask)
        (indexName: string)
        (preFilter: Expr option)
        (ctx: ExecContext)
        (build: Mask -> Result<Op, DbError>)
        =
        result {
            let! table = ExecContext.schemaOf schemaName ctx
            let! scanMask, fetchMask = ExecAccess.indexAccessMasks ctx schemaName indexName mask
            let! op = build scanMask
            let! op = applyIndexPreFilter table preFilter op
            return! fetchMissingIfNeeded schemaName fetchMask op ctx
        }

    /// DMLの候補走査を列マスク付きで組み立てる（走査方法ごとの分岐を共有）。
    let private dmlCandidateScanMasked
        (schema: TableSchema)
        (method: ScanMethod)
        (ctx: ExecContext)
        (preFilterOf: string -> Expr option)
        (mask: Mask)
        =
        match method with
        | ScanMethod.SeqScan ->
            RowPrimary.scanByPrimaryKeyWithTxnMask ctx.Store schema 0 mask ctx.Visible (Some ctx.Scope) ctx.Txn
        | ScanMethod.PkLookup values ->
            result {
                let! row =
                    RowPrimary.getByPrimaryKeyWithTxnMask ctx.Store schema values mask ctx.Visible ctx.Txn

                match row with
                | Some r -> return Op.ofRow r
                | None -> return Op.Empty
            }
        | ScanMethod.PkPrefixScan(_, prefix) ->
            RowPrimary.scanByPrimaryKeyPrefixWithTxnMask
                ctx.Store
                schema
                prefix
                0
                mask
                ctx.Visible
                (Some ctx.Scope)
                ctx.Txn
        | ScanMethod.PkPrefixRangeScan(_, lower, upper) ->
            RowPrimary.scanByPrimaryKeyPrefixRangeWithTxnMask
                ctx.Store
                schema
                lower
                upper
                0
                mask
                ctx.Visible
                (Some ctx.Scope)
                ctx.Txn
        | ScanMethod.PkPrefixInLookup(_, keys) ->
            keys
            |> Seq.map (fun values ->
                RowPrimary.scanByPrimaryKeyPrefixWithTxnMask
                    ctx.Store
                    schema
                    values
                    0
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn)
            |> all
            |> Result.map (fun ops -> List.foldBack Op.append ops Op.Empty)
        | ScanMethod.PkInLookup keys ->
            keys
            |> Seq.map (fun values ->
                RowPrimary.getByPrimaryKeyWithTxnMask ctx.Store schema values mask ctx.Visible ctx.Txn)
            |> all
            |> Result.map (fun rows ->
                rows
                |> List.map (fun row ->
                    match row with
                    | Some r -> Op.ofRow r
                    | None -> Op.Empty)
                |> fun ops -> List.foldBack Op.append ops Op.Empty)
        | ScanMethod.RangeScanDesc(_, lower, upper) ->
            RowPrimary.scanByPrimaryKeyDescWithTxnMask
                ctx.Store
                schema
                lower
                upper
                0
                mask
                ctx.Visible
                (Some ctx.Scope)
                ctx.Txn
        | ScanMethod.IndexRangeScanDesc(indexName, lower, upper) ->
            match schema.Indexes |> List.tryFind (fun i -> SqlName.equal i.Name indexName) with
            | Some index ->
                RowIndex.scanByIndexDescWithTxnMask
                    ctx.Store
                    schema
                    index
                    lower
                    upper
                    0
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
            | None -> sprintf "索引 '%s' が存在しません" indexName |> DbError.name |> err
        | ScanMethod.RangeScan(_, startKey, endKey) ->
            RowPrimary.scanByPrimaryKeyRangeWithTxnMask
                ctx.Store
                schema
                startKey
                endKey
                0
                mask
                ctx.Visible
                (Some ctx.Scope)
                ctx.Txn
        | ScanMethod.IndexLookup(indexName, values) ->
            indexCandidateScan schema.Name mask indexName (preFilterOf indexName) ctx (fun scanMask ->
                ExecAccess.byIndexMasked ctx schema.Name indexName values 0 scanMask)
        | ScanMethod.IndexInLookup(indexName, keys) ->
            keys
            |> Seq.map (fun values ->
                indexCandidateScan schema.Name mask indexName (preFilterOf indexName) ctx (fun scanMask ->
                    ExecAccess.byIndexMasked ctx schema.Name indexName values 0 scanMask))
            |> all
            |> Result.map (fun ops -> List.foldBack Op.append ops Op.Empty)
        | ScanMethod.IndexRangeScan(indexName, lower, upper) ->
            indexCandidateScan schema.Name mask indexName (preFilterOf indexName) ctx (fun scanMask ->
                ExecAccess.byIndexRangeMasked ctx schema.Name indexName lower upper 0 scanMask)

    /// 1つの相関ソースで候補行を絞る。
    let private narrowOneCandidate
        (leftSchema: Schema)
        (left: Op)
        (isAnti: bool)
        (on: Expr)
        (right: PlannedQuery)
        (ctx: ExecContext)
        =
        PlanExec.exec right.Context right.Tree right.Input
        >>= fun rightOp ->
            let rightSchema = right.Output

            match JoinStrategy.joinKeyPairsComparable leftSchema rightSchema on with
            | Some keys ->
                OpsJoinSemiAnti.semiJoinHash
                    {
                        Budget = ctx.Budget
                        IsAnti = isAnti
                        LeftSchema = leftSchema
                        Left = left
                        LeftKeys = keys.LeftIndices
                        RightSchema = rightSchema
                        Right = rightOp
                        RightKeys = keys.RightIndices
                        On = on
                        Residual = keys.Residual
                    }
            | None ->
                OpsJoinSemiAnti.semiJoin
                    {
                        Budget = ctx.Budget
                        IsAnti = isAnti
                        LeftSchema = leftSchema
                        Left = left
                        RightSchema = rightSchema
                        Right = rightOp
                        On = on
                    }

    /// 相関EXISTS / INをセミ/アンチ結合で評価し、DMLの候補行を絞る。
    /// 結合の結果は元の連言と厳密に一致するので、呼び出し側はその連言を
    /// `WHERE` の再評価から外せる。
    let private narrowDmlCandidates
        (schema: TableSchema)
        (sources: (bool * Expr * PlannedQuery) list)
        (ctx: ExecContext)
        (scan: Op)
        =
        let leftSchema = Schema.ofTable schema.Name None schema

        sources
        |> List.fold
            (fun acc (isAnti, on, right) -> acc >>= fun left -> narrowOneCandidate leftSchema left isAnti on right ctx)
            (ret scan)

    /// UPDATE / DELETEの候補行を、WHEREから選んだ走査方法で開く。
    /// WHEREは呼び出し側が行ごとに再評価するので、走査は候補の十分条件にだけ使う
    /// （範囲の閉区間など、走査が広めに返しても結果は変わらない）。
    let private dmlCandidateScan
        (schema: TableSchema)
        (where: Expr option)
        (sources: (bool * Expr * PlannedQuery) list)
        (ctx: ExecContext)
        =
        let method, qualifiedWhere = chooseDmlScanMethod schema ctx where

        let preFilterOf indexName =
            qualifiedWhere |> Option.bind (coveredPreFilter schema indexName)

        let scan = dmlCandidateScanMasked schema method ctx preFilterOf

        (fun mask ->
            scan mask
            >>= narrowDmlCandidates schema sources ctx
            |> Result.map (ExecContext.cancellable ctx)),
        qualifiedWhere

    /// WHEREを解決し、絞り込み用の走査と残りのWHEREを作る。
    let prepare (schema: TableSchema) (target: Schema) (where: Expr option) (ctx: ExecContext) =
        result {
            let! whereE = resolveWhere target ctx where
            let evalWhere, sources = dmlDecorrelate schema ctx whereE
            let scan, qualifiedWhere = dmlCandidateScan schema evalWhere sources ctx
            return whereE, evalWhere, qualifiedWhere, scan
        }
