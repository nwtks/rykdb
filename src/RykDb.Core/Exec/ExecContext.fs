// ===========================================================================
// ExecContext — 実行時の文脈（Catalog・Store・Transaction・統計など）。
// 依存: Catalog / DbError / KeyBuilder / MemoryBudget / Op / RowAccess / RowIndex / RowPrimary / SqlName / SqlValue / Transaction
// ===========================================================================

namespace RykDb.Core

/// INNER結合区間の並べ替え戦略。
/// `Greedy` は診断・A/B用で、既定は `Dp`。
/// `Bushy` は1段の分割計画も試す。
[<RequireQualifiedAccess>]
type internal JoinOrderStrategy =
    | Dp
    | Greedy
    | Bushy

/// 実行時文脈。
/// 演算子はこれを「作る時点」に確定させる。
type internal ExecContext =
    {
        Store: RowStore
        /// 読み取りの可視性境界。
        /// Op生成時に1回だけ決まる。
        Visible: uint64 option
        /// テーブル名（別名含む） -> スキーマ
        Schemas: Map<string, TableSchema>
        /// カタログ。
        /// 索引の定義を引くのに使う。
        Catalog: Catalog
        /// 読み取りに重ねるtransactionのバッファ。
        /// read-your-writesを実現する。
        Txn: Transaction
        /// このクエリで開いた走査の台帳。
        /// 早期終了・エラーでもEngineがDisposeAllする。
        Scope: ScanScope
        /// 各 `Logical.Scan` が必要とする列（true = 復号する）。
        /// `Logical` はこのファイルより後に定義されるため、参照等価の `obj` キーで持つ。
        /// `PlanExec.exec` がクエリ開始時に構築する（クエリ中は不変）。
        ScanNeeds: System.Collections.Immutable.ImmutableDictionary<obj, Mask>
        /// 結合ノード（`Logical.Join`）の実行プラン（`JoinPlan.JoinFrame`）。
        /// 型をこのファイルより前には置けないので `obj` で包む。
        /// `PlanExec.prepareContext` が計画時に埋め、`buildJoinFrame` が再利用する。
        JoinPlans: System.Collections.Immutable.ImmutableDictionary<obj, obj>
        /// 演算子が使ってよいメモリ作業領域とスピル先。
        /// クエリ開始時に1回だけ決まる。
        Budget: MemoryBudget
        /// 呼び出し側のキャンセル要求。
        /// 走査が行を返すたびに一定間隔で確認する（`Op.cancellable`）。
        /// `CancellationToken.None` なら確認しない。
        Cancel: System.Threading.CancellationToken
        /// 結合順の戦略（A/B・診断用。既定はDP）。
        JoinOrder: JoinOrderStrategy
        /// 相関サブクエリのdecorrelationを有効にする（診断・A/B用。既定はtrue）。
        Decorrelate: bool
        /// 計画時の相関サブクエリのメタデータ（Id -> `Plan.CorrelatedPlanInfo` をbox）。
        /// `Ast` は `PlannedQuery` を参照できないため、`Plan` が計画時に登録する。
        /// 後段のdecorrelationパスと診断が読む。
        CorrelatedPlans: System.Collections.Generic.Dictionary<string, obj>
        /// decorrelationが作ったノードの書き換え元（`Logical` のノード参照 -> 表示ラベル）。
        /// `EXPLAIN` が「何を何へ置き換えたか」を出すのに使う。
        Origins: System.Collections.Generic.Dictionary<obj, string>
        /// EXPLAIN ANALYZEの実測行数（`Logical` のノード参照 -> 出力行数）。
        /// Noneのときは計測しない（通常の実行経路）。
        /// クエリごとに作る可変の台帳で、`PlanExec.execWithCounts` だけが入れる。
        RowCounts: System.Collections.Generic.Dictionary<obj, int64> option
        /// EXPLAIN ANALYZEの実測時間（`Logical` のノード参照 -> `Stopwatch.GetTimestamp` の差）。
        /// 親ノードの値は子の時間を含む（包括時間）。Noneなら計測しない。
        RowTimes: System.Collections.Generic.Dictionary<obj, int64> option
    }

module internal ExecContext =
    /// 走査Opにキャンセル確認を付ける間隔（行数）。
    [<Literal>]
    let private CancelCheckRows = 1024

    /// バッチfetchの1回で引く行数。
    [<Literal>]
    let private FetchBatchSize = 64

    /// クエリ開始時の空のtxnを作る。
    let private initialTxn () =
        Transaction.create 0UL<txnId> { SeqNo = 0UL }

    /// 参照等価の空のScanNeedsを作る。
    let private emptyScanNeeds () =
        System.Collections.Immutable.ImmutableDictionary.Create<obj, Mask> HashIdentity.Reference

    /// 参照等価の空のJoinPlansを作る。
    let private emptyJoinPlans () =
        System.Collections.Immutable.ImmutableDictionary.Create<obj, obj> HashIdentity.Reference

    /// 参照等価の空のOriginsを作る。
    let private emptyOrigins () =
        System.Collections.Generic.Dictionary<obj, string> HashIdentity.Reference

    /// ストアと可視SeqNoから実行文脈を作る。
    let create (store: RowStore) (visible: uint64 option) =
        {
            Store = store
            Visible = visible
            Schemas = Map.empty
            Catalog = Catalog.Empty
            Txn = initialTxn ()
            Scope = ScanScope()
            ScanNeeds = emptyScanNeeds ()
            JoinPlans = emptyJoinPlans ()
            Budget = MemoryBudget.Default
            Cancel = System.Threading.CancellationToken.None
            JoinOrder = JoinOrderStrategy.Dp
            Decorrelate = true
            CorrelatedPlans = System.Collections.Generic.Dictionary<string, obj>()
            Origins = emptyOrigins ()
            RowCounts = None
            RowTimes = None
        }

    /// 計画キャッシュのテンプレートから、現在のsnapshot・transaction・予算で実行する文脈を作る。
    /// スキーマ・列マスク・結合プランはカタログ参照が同じ間だけテンプレートを再利用する。
    let forPlanTemplate
        (store: RowStore)
        (visible: uint64 option)
        (catalog: Catalog)
        (txn: Transaction)
        (budget: MemoryBudget)
        (cancel: System.Threading.CancellationToken)
        (template: ExecContext)
        =
        let scope = ScanScope()

        {
            Store = store
            Visible = visible
            Schemas = template.Schemas
            Catalog = catalog
            Txn = txn
            Scope = scope
            ScanNeeds = template.ScanNeeds
            JoinPlans = template.JoinPlans
            Budget = { budget with Scope = Some scope }
            Cancel = cancel
            JoinOrder = template.JoinOrder
            Decorrelate = template.Decorrelate
            CorrelatedPlans = template.CorrelatedPlans
            Origins = emptyOrigins ()
            RowCounts = None
            RowTimes = None
        }

    /// 結合順の戦略を差し替える（A/B・診断用）。
    let withJoinOrder (strategy: JoinOrderStrategy) (ctx: ExecContext) = { ctx with JoinOrder = strategy }

    /// decorrelationの有無を差し替える（診断・A/B用）。
    let withDecorrelate (enabled: bool) (ctx: ExecContext) = { ctx with Decorrelate = enabled }

    /// メモリ作業領域の上限を差し替える。
    let withBudget (budget: MemoryBudget) (ctx: ExecContext) = { ctx with Budget = budget }

    /// クエリのキャンセル要求を差し替える。
    let withCancel (cancel: System.Threading.CancellationToken) (ctx: ExecContext) = { ctx with Cancel = cancel }

    /// クエリのキャンセルを走査Opへ付ける。
    /// トークンが無効なら同じOpを返す（通常経路の割当を増やさない）。
    let cancellable (ctx: ExecContext) (op: Op) =
        Op.cancellable ctx.Cancel CancelCheckRows op

    /// スキーマを登録する（別名つきで）。
    let withSchema (alias: string) (schema: TableSchema) (ctx: ExecContext) =
        { ctx with
            Schemas = Map.add alias schema ctx.Schemas
        }

    /// カタログを差し替える（Planの実行時に索引定義を引くため）。
    let withCatalog (catalog: Catalog) (ctx: ExecContext) = { ctx with Catalog = catalog }

    /// 読み取りへ重ねるtransactionを設定する。
    let withTransaction (txn: Transaction) (ctx: ExecContext) = { ctx with Txn = txn }

    /// 大文字小文字を無視して別名を引く。
    let private aliasKeyOf (name: string) (ctx: ExecContext) =
        ctx.Schemas
        |> Map.toList
        |> List.tryPick (fun (alias, _) -> if SqlName.equal alias name then Some alias else None)

    /// テーブルのスキーマを引く。
    /// 別名で登録されていればそれを、無ければ実テーブル名で探す。
    let schemaOf (name: string) (ctx: ExecContext) =
        match ctx.Schemas |> Map.tryFind name with
        | Some s -> ret s
        | None ->
            match aliasKeyOf name ctx with
            | Some key -> ret ctx.Schemas.[key]
            | None ->
                match Catalog.findTable name ctx.Catalog with
                | Some t -> Catalog.toTableSchema t
                | None -> err (sprintf "テーブル '%s' が存在しません" name |> DbError.name)

    /// テーブルの統計を引く（別名はスキーマ経由で実テーブル名へ解決する）。
    let statsOf (name: string) (ctx: ExecContext) =
        match schemaOf name ctx with
        | Ok schema -> Catalog.findStats schema.Name ctx.Catalog
        | Error _ -> None

    /// テーブルを全走査する（列マスク付き）。
    let tableMasked (ctx: ExecContext) (table: string) (limit: int) (mask: Mask) =
        result {
            let! schema = schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyWithTxnMask ctx.Store schema limit mask ctx.Visible (Some ctx.Scope) ctx.Txn
        }


    /// 主キーの前置一致（複合主キーの先頭からの等値）を走査する（列マスク付き）。
    let pkPrefixMasked (ctx: ExecContext) (table: string) (prefix: SqlValue array) (limit: int) (mask: Mask) =
        result {
            let! schema = schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyPrefixWithTxnMask
                    ctx.Store
                    schema
                    prefix
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 主キーをキー降順で走査する（列マスク付き）。
    let pkDescMasked
        (ctx: ExecContext)
        (table: string)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyDescWithTxnMask
                    ctx.Store
                    schema
                    lower
                    upper
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 主キーの範囲走査（列マスク付き）。
    let rangeScanMasked
        (ctx: ExecContext)
        (table: string)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyRangeWithTxnMask
                    ctx.Store
                    schema
                    startKey
                    endKey
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 主キーの前置範囲走査（列マスク付き）。
    /// 等値前置の後ろの1列に対する包含範囲。厳密な比較は Filter が行う。
    let pkPrefixRangeMasked
        (ctx: ExecContext)
        (table: string)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = schemaOf table ctx

            return!
                RowPrimary.scanByPrimaryKeyPrefixRangeWithTxnMask
                    ctx.Store
                    schema
                    startKey
                    endKey
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 索引名から索引定義を引く（無ければNameError）。
    let private indexByNameOf (table: string) (schema: TableSchema) (indexName: string) =
        match schema.Indexes |> List.tryFind (fun i -> i.Name = indexName) with
        | Some idx -> ret idx
        | None -> err (sprintf "テーブル%sに索引%sがありません" table indexName |> DbError.name)

    /// 索引で一致する全行を引く（列マスク付き）。
    let byIndexMasked
        (ctx: ExecContext)
        (table: string)
        (indexName: string)
        (keyValues: SqlValue array)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = schemaOf table ctx
            let! idx = indexByNameOf table schema indexName

            return!
                RowIndex.scanByIndexPrefixWithTxnMask
                    ctx.Store
                    schema
                    idx
                    keyValues
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 索引の値が範囲 [lower, upper] に入る行を引く（列マスク付き）。
    /// 索引をキー降順で全件走査する（列マスク付き）。
    let byIndexDescMasked
        (ctx: ExecContext)
        (table: string)
        (indexName: string)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = schemaOf table ctx
            let! idx = indexByNameOf table schema indexName

            return!
                RowIndex.scanByIndexDescWithTxnMask
                    ctx.Store
                    schema
                    idx
                    lower
                    upper
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 索引の範囲走査を列マスク付きで開く。
    let byIndexRangeMasked
        (ctx: ExecContext)
        (table: string)
        (indexName: string)
        (lower: SqlValue array)
        (upper: SqlValue array option)
        (limit: int)
        (mask: Mask)
        =
        result {
            let! schema = schemaOf table ctx
            let! idx = indexByNameOf table schema indexName

            return!
                RowIndex.scanByIndexRangeWithTxnMask
                    ctx.Store
                    schema
                    idx
                    lower
                    upper
                    limit
                    mask
                    ctx.Visible
                    (Some ctx.Scope)
                    ctx.Txn
        }

    /// 索引スキャン用のmaskを計算する。
    /// 返り値は (スキャンmask, 本体からfetchする列のmask)。
    let indexAccessMasks (ctx: ExecContext) (table: string) (indexName: string) (mask: Mask) =
        result {
            let! schema = schemaOf table ctx
            let! idx = indexByNameOf table schema indexName
            return! RowAccess.indexAccessMasks schema idx mask
        }

    /// 索引行から主キー値を取り出す。
    let private primaryKeyValuesOf (pkPositions: int array) (row: Row) =
        pkPositions |> Array.map (fun i -> row.[i])

    /// 復号されていない主キーがあるか。
    let private hasUnloadedPk =
        Array.exists (function
            | SqlValue.Unloaded -> true
            | _ -> false)

    /// fetchした列だけを差し替えて行を統合する。
    let private mergeFetchedRowOf (width: int) (fetchMask: Mask) (row: Row) (fetched: Row) =
        Array.init width (fun i ->
            if i < fetchMask.Length && fetchMask.[i] then
                fetched.[i]
            else
                row.[i])

    /// 索引行から主キーの符号化バイト列を作る。
    let private keyOfRow (pkPositions: int array) (row: Row) =
        let pk = primaryKeyValuesOf pkPositions row

        if hasUnloadedPk pk then
            err (DbError.internalError "索引fetch: 主キーが復号されていません")
        else
            KeyBuilder.ofValues pk

    /// 索引fetchで1行の主キーを組み立てて本体を引く。
    let private fetchOneRow
        (ctx: ExecContext)
        (fetchMask: Mask)
        (schema: TableSchema)
        (pkPositions: int array)
        (row: Row)
        =
        keyOfRow pkPositions row
        >>= fun keyBytes ->
            RowPrimary.getByPrimaryKeyBytesWithTxnMask ctx.Store schema keyBytes fetchMask ctx.Visible ctx.Txn
            |> Result.map (Option.map (mergeFetchedRowOf schema.Columns.Length fetchMask row))

    /// 索引fetchの1ステップ結果。
    type private FetchAction =
        | FetchSkip of Op
        | FetchEmit of Row * Op

    /// fetch結果から次の動作を決める（再帰は呼び出し側へ残す）。
    let private fetchActionOf
        (ctx: ExecContext)
        (fetchMask: Mask)
        (schema: TableSchema)
        (pkPositions: int array)
        (row: Row)
        (next: Op)
        =
        match fetchOneRow ctx fetchMask schema pkPositions row with
        | Error e -> Error e
        | Ok None -> Ok(FetchSkip next)
        | Ok(Some merged) -> Ok(FetchEmit(merged, next))

    /// 索引fetchの後続Opを遅延して作る。
    [<TailCall>]
    let rec private fetchGo
        (ctx: ExecContext)
        (fetchMask: Mask)
        (schema: TableSchema)
        (pkPositions: int array)
        (op: Op)
        =
        Op.compute (fun () -> fetchAdvance ctx fetchMask schema pkPositions op)

    /// 索引fetchの1ステップを進める。
    and private fetchAdvance
        (ctx: ExecContext)
        (fetchMask: Mask)
        (schema: TableSchema)
        (pkPositions: int array)
        (current: Op)
        =
        match Op.next current with
        | OpStep.OpRow(row, next) ->
            match fetchActionOf ctx fetchMask schema pkPositions row next with
            | Error e -> OpStep.OpError e
            | Ok(FetchSkip next') -> fetchAdvance ctx fetchMask schema pkPositions next'
            | Ok(FetchEmit(merged, next')) -> OpStep.OpRow(merged, fetchGo ctx fetchMask schema pkPositions next')
        | x -> x

    /// 主キー列の位置を配列にする。
    let private pkPositionsOf (schema: TableSchema) = schema.PrimaryKey |> Array.ofList

    /// 入力Opから取り出したフェッチ対象の塊。
    type private FetchChunk =
        | FetchChunk of Row array * byte array array * Op option * DbError option
        | FetchChunkDone
        | FetchChunkError of DbError

    /// 入力Opから最大FetchBatchSize行を先読みし、主キーを符号化する再帰本体。
    /// 更新後の次Opと保留エラーを返す。
    [<TailCall>]
    let rec private collectFetchChunkLoop
        (pkPositions: int array)
        (rows: Row list)
        (keys: byte array list)
        (nextOp: Op option)
        (error: DbError option)
        =
        if rows.Length >= FetchBatchSize then
            rows, keys, nextOp, error
        else
            match nextOp with
            | None -> rows, keys, nextOp, error
            | Some current ->
                match Op.next current with
                | OpStep.OpDone -> rows, keys, None, error
                | OpStep.OpError e -> rows, keys, None, Some e
                | OpStep.OpRow(row, next) ->
                    match keyOfRow pkPositions row with
                    | Error e -> rows, keys, None, Some e
                    | Ok key -> collectFetchChunkLoop pkPositions (row :: rows) (key :: keys) (Some next) error

    /// 入力Opから最大FetchBatchSize行を先読みし、主キーを符号化する。
    let private collectFetchChunk (pkPositions: int array) (op: Op) =
        let rows, keys, nextOp, error =
            collectFetchChunkLoop pkPositions [] [] (Some op) None

        match error with
        | Some e when rows.Length = 0 -> FetchChunkError e
        | Some e -> FetchChunk(rows |> List.rev |> List.toArray, keys |> List.rev |> List.toArray, None, Some e)
        | None when rows.Length = 0 -> FetchChunkDone
        | None -> FetchChunk(rows |> List.rev |> List.toArray, keys |> List.rev |> List.toArray, nextOp, None)

    /// 索引fetchのバッチ版Op。
    /// 一部の呼び出しは `Op.compute` の thunk と `Op.append` の子Op構築内で行うため、
    /// 遅延評価の構造上そのまま直接の末尾呼び出しにはできない。
    [<TailCall>]
    let rec private fetchBatchGo
        (ctx: ExecContext)
        (fetchMask: Mask)
        (schema: TableSchema)
        (pkPositions: int array)
        (op: Op)
        =
        Op.compute (fun () -> fetchBatchAdvance ctx fetchMask schema pkPositions op)

    /// 索引fetchのバッチ版1ステップ。
    and private fetchBatchAdvance
        (ctx: ExecContext)
        (fetchMask: Mask)
        (schema: TableSchema)
        (pkPositions: int array)
        (op: Op)
        =
        match collectFetchChunk pkPositions op with
        | FetchChunkDone -> OpStep.OpDone
        | FetchChunkError e -> OpStep.OpError e
        | FetchChunk(rows, keys, nextOp, pendingError) ->
            match
                RowPrimary.getManyByPrimaryKeyBytesWithTxnMask ctx.Store schema keys fetchMask ctx.Visible ctx.Txn
            with
            | Error _ ->
                let fallback =
                    match pendingError with
                    | Some e -> Op.append (Op.ofArray rows) (Op.compute (fun () -> OpStep.OpError e))
                    | None ->
                        match nextOp with
                        | Some next -> Op.append (Op.ofArray rows) (fetchBatchGo ctx fetchMask schema pkPositions next)
                        | None -> Op.ofArray rows

                Op.next (fetchGo ctx fetchMask schema pkPositions fallback)
            | Ok fetchedRows ->
                let merged =
                    rows
                    |> Array.mapi (fun i row ->
                        fetchedRows.[i]
                        |> Option.map (mergeFetchedRowOf schema.Columns.Length fetchMask row))
                    |> Array.choose id

                let rest =
                    match pendingError with
                    | Some e -> Op.compute (fun () -> OpStep.OpError e)
                    | None ->
                        match nextOp with
                        | Some next -> fetchBatchGo ctx fetchMask schema pkPositions next
                        | None -> Op.Empty

                let mergedOp = Op.append (Op.ofArray merged) rest

                match Op.next mergedOp with
                | OpStep.OpRow(row, next) -> OpStep.OpRow(row, next)
                | OpStep.OpDone -> OpStep.OpDone
                | OpStep.OpError e -> OpStep.OpError e

    /// 索引スキャンで被覆できなかった列を、同じスナップショットの主キーlookupで埋める。
    /// 表行が見つからない索引エントリ（防御）は行ごと捨てる。
    let fetchMissing (ctx: ExecContext) (table: string) (fetchMask: Mask) (op: Op) =
        result {
            let! schema = schemaOf table ctx
            return fetchBatchGo ctx fetchMask schema (pkPositionsOf schema) op
        }

    /// 1行をOpにする。
    let private rowOpOf =
        function
        | None -> Op.Empty
        | Some row -> Op.ofRow row

    /// 主キーで1行を列マスク付きで引く。
    let byPrimaryKeyMasked (ctx: ExecContext) (table: string) (key: SqlValue array) (mask: Mask) =
        result {
            let! schema = schemaOf table ctx

            let! row =
                RowPrimary.getByPrimaryKeyWithTxnMask ctx.Store schema key mask ctx.Visible ctx.Txn

            return rowOpOf row
        }

    /// 複数の主キーを1回のsnapshot leaseでまとめて引き、Opの配列を返す。
    /// 順序は入力のキー順（見つからないキーは空Op）。
    let byPrimaryKeyManyMasked (ctx: ExecContext) (table: string) (keys: SqlValue array array) (mask: Mask) =
        result {
            let! schema = schemaOf table ctx
            let! encoded = keys |> Array.map KeyBuilder.ofValues |> all

            let! rows =
                RowPrimary.getManyByPrimaryKeyBytesWithTxnMask
                    ctx.Store
                    schema
                    (encoded |> List.toArray)
                    mask
                    ctx.Visible
                    ctx.Txn

            return rows |> Array.map rowOpOf
        }
