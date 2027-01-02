// ===========================================================================
// ExecContext — 実行時の文脈（Catalog・Store・Transaction・統計など）。
// 依存: Catalog / DbError / MemoryBudget / Op / SqlName / Transaction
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
        /// `PlanExecPrepare.prepareContext` が計画時に埋め、`buildJoinFrame` が再利用する。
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
        ctx.Schemas |> Map.tryFindKey (fun alias _ -> SqlName.equal alias name)

    /// テーブルのスキーマを引く。
    /// 別名で登録されていればそれを、無ければ実テーブル名で探す。
    /// 事前登録の無いテーブルはカタログから索引付きで組み立てる。
    let schemaOf (name: string) (ctx: ExecContext) =
        match ctx.Schemas |> Map.tryFind name with
        | Some s -> ret s
        | None ->
            match aliasKeyOf name ctx with
            | Some key -> ret ctx.Schemas.[key]
            | None ->
                match Catalog.findTable name ctx.Catalog with
                | Some t ->
                    Catalog.toTableSchema t
                    |> Result.map (fun s ->
                        { s with
                            Indexes = Catalog.indexSchemasOf s.Name ctx.Catalog
                        })
                | None -> sprintf "テーブル '%s' が存在しません" name |> DbError.name |> err

    /// テーブルの統計を引く（別名はスキーマ経由で実テーブル名へ解決する）。
    let statsOf (name: string) (ctx: ExecContext) =
        match schemaOf name ctx with
        | Ok schema -> Catalog.findStats schema.Name ctx.Catalog
        | Error _ -> None
