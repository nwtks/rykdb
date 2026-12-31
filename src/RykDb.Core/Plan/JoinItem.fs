// ===========================================================================
// JoinItem — 結合順候補の材料・交差述語の収集・bushy木の畳み込み。
// 依存: CostModel / DbError / Expr / JoinOrder / JoinStrategy / Logical / Predicate / ScanPlanner / Schema / SqlName / TableSchema
// ===========================================================================

namespace RykDb.Core

/// FROM / JOINの束縛。実テーブルと派生テーブル（FROMのサブクエリ）を区別する。
type internal SourceBinding =
    | Base of TableBinding
    | DerivedSource of TableRef * PlannedQuery

/// bushy木の畳み込みに使う入力（束縛・走査・述語）。
type internal BushyEnv =
    {
        Bindings: SourceBinding list
        Scans: Logical array
        ByName: Map<string, int>
        OnPredicates: (int * Set<string> * Expr) array
        JoinPredicates: (Set<string> * Expr) array
    }

/// bushy木の畳み込み結果（部分木・出力スキーマ・名前集合・取り込み済み述語）。
type internal BushyNode =
    {
        Tree: Logical
        Schema: Schema
        Names: Set<string>
        UsedOn: Set<int>
        UsedWhere: Set<int>
    }

module internal JoinItem =
    /// 束縛の参照名（別名があれば別名）。
    let bindingName =
        function
        | Base b -> ScanPlanner.refName b
        | DerivedSource(r, _) -> r.Name

    /// 束縛の出力スキーマ。
    let bindingSchema =
        function
        | Base b -> ScanPlanner.schemaOf b
        | DerivedSource(_, plan) -> plan.Output

    /// 主キーを疑似索引として作る。
    let private primaryKeyIndexOf (tb: TableBinding) =
        let pkColumns = TableSchema.primaryKeyColumns tb.Schema |> List.ofArray

        if List.isEmpty pkColumns then
            []
        else
            [
                {
                    IndexName = JoinOrderCost.PrimaryKeyIndexName
                    IndexColumns = pkColumns
                    PrefixNDV = []
                    Unique = true
                }
            ]

    /// 索引名に対応するPrefixNDVを取り出す（統計が無ければ空）。
    let private indexStatsOf (stats: TableStats option) (name: string) =
        stats
        |> Option.bind (fun s -> s.Indexes |> List.tryFind (fun (i: IndexStats) -> SqlName.equal i.Name name))
        |> Option.map _.PrefixNDV
        |> Option.defaultValue []

    /// スキーマの索引を結合順の候補へ変換する。
    let private schemaIndexesOf (stats: TableStats option) (tb: TableBinding) =
        tb.Schema.Indexes
        |> List.map (fun index ->
            {
                IndexName = index.Name
                IndexColumns = index.Columns
                PrefixNDV = indexStatsOf stats index.Name
                Unique = index.Unique
            })

    /// 結合順の候補に載せる索引（主キー + スキーマの索引）。
    let private joinItemIndexes (stats: TableStats option) (tb: TableBinding) : JoinOrderIndex list =
        primaryKeyIndexOf tb @ schemaIndexesOf stats tb

    /// 結合順の候補に載せる行幅（統計が無ければ型から見積る）。
    let private joinItemRowBytes (stats: TableStats option) (tb: TableBinding) =
        stats
        |> Option.filter (fun s -> s.RowBytes > 0.0)
        |> Option.map _.RowBytes
        |> Option.defaultValue (CostModel.rowBytesOfTypes (tb.Schema.Columns |> Seq.map (fun c -> Some c.DataType)))

    /// 実テーブルの結合順候補を作る。
    let private baseJoinItem
        (statsOf: string -> TableStats option)
        (position: int)
        (scan: Logical)
        (rows: float)
        (binding: SourceBinding)
        (tb: TableBinding)
        =
        let stats = statsOf (bindingName binding)

        {
            Name = (bindingName binding).ToLowerInvariant()
            Rows = rows
            Position = position
            Indexes = joinItemIndexes stats tb
            RowBytes = joinItemRowBytes stats tb
            NaturalOrder = ScanPlanner.scanOrder (fun _ -> Some tb.Schema) scan
            Lookupable = JoinStrategyInl.canScanJoinRight scan
        }

    /// 派生テーブルの結合順候補を作る。
    let private derivedJoinItem (position: int) (rows: float) (binding: SourceBinding) (plan: PlannedQuery) =
        {
            Name = (bindingName binding).ToLowerInvariant()
            Rows = rows
            Position = position
            Indexes = []
            RowBytes = CostModel.rowBytesOfTypes (plan.Output.Columns |> Seq.map _.DataType)
            NaturalOrder = None
            Lookupable = false
        }

    /// 結合順の候補を作る。
    let joinItem (statsOf: string -> TableStats option) (position: int) (scan: Logical) (rows: float) =
        function
        | Base tb as binding -> baseJoinItem statsOf position scan rows binding tb
        | DerivedSource(_, plan) as binding -> derivedJoinItem position rows binding plan

    /// 述語が左右の部分木の両方を参照するか。
    let private crossesNames
        (both: Set<string>)
        (leftNames: Set<string>)
        (rightNames: Set<string>)
        (refs: Set<string>)
        =
        Set.isSubset refs both
        && not (Set.isEmpty (Set.intersect refs leftNames))
        && not (Set.isEmpty (Set.intersect refs rightNames))

    /// 両方の部分木を参照する述語を集める（ON / WHEREで共有）。
    let private collectCrossPredicatesOf
        (predicates: (int * Set<string> * Expr) array)
        (both: Set<string>)
        (leftNames: Set<string>)
        (rightNames: Set<string>)
        (initialUsed: Set<int>)
        =
        predicates
        |> Array.fold
            (fun (take, used) (k, refs, e) ->
                if not (Set.contains k used) && crossesNames both leftNames rightNames refs then
                    e :: take, Set.add k used
                else
                    take, used)
            ([], initialUsed)

    /// 両方を参照するON述語を集める。
    let private collectOns (env: BushyEnv) (both: Set<string>) (left: BushyNode) (right: BushyNode) =
        collectCrossPredicatesOf env.OnPredicates both left.Names right.Names right.UsedOn

    /// 両方を参照するWHERE述語を集める。
    let private collectWheres (env: BushyEnv) (both: Set<string>) (left: BushyNode) (right: BushyNode) =
        let predicates = env.JoinPredicates |> Array.mapi (fun k (refs, p) -> k, refs, p)
        collectCrossPredicatesOf predicates both left.Names right.Names right.UsedWhere

    /// 集めた述語からON式を作る。
    let private joinOnOf (wheres: Expr list) (ons: Expr list) =
        Predicate.joinConjuncts (List.rev wheres @ List.rev ons)
        |> Option.defaultValue (Expr.Literal(Literal.Bool true))

    /// 左右の部分木を結合し、両方を参照する述語をONに取り込む。
    let private joinBushy (env: BushyEnv) (left: BushyNode) (right: BushyNode) (rightName: string) =
        let both = Set.union left.Names right.Names
        let ons, usedOn = collectOns env both left right
        let wheres, usedWhere = collectWheres env both left right

        {
            Tree = Logical.Join(JoinKind.Inner, rightName, joinOnOf wheres ons, left.Tree, right.Tree)
            Schema = Schema.concat left.Schema right.Schema
            Names = both
            UsedOn = usedOn
            UsedWhere = usedWhere
        }

    /// bushy木の葉から部分木ノードを作る。
    let private leafNodeOf (env: BushyEnv) (name: string) (usedOn: Set<int>) (usedWhere: Set<int>) =
        match env.ByName |> Map.tryFind name with
        | Some index ->
            ret
                {
                    Tree = env.Scans.[index]
                    Schema = bindingSchema env.Bindings.[index]
                    Names = Set.singleton name
                    UsedOn = usedOn
                    UsedWhere = usedWhere
                }
        | None -> DbError.internalError "bushy計画の葉がFROM / JOINの別名に対応しません" |> err

    /// 右部分木の参照名（葉なら別名、節なら空）。
    let private rightNameOf =
        function
        | JoinOrderTree.Leaf n -> n
        | JoinOrderTree.Branch _ -> ""

    /// bushy木を後行順に畳む（CPS）。
    /// 自己再帰は継続の末尾呼び出しだけなので、木の深さにスタックは依存しない。
    /// 右部分木への再帰は継続ラムダの中で、監査上は非末尾として扱われる。
    [<TailCall>]
    let rec foldBushy (k: BushyNode -> Result<'r, DbError>) (usedOn: Set<int>) (usedWhere: Set<int>) (env: BushyEnv) =
        function
        | JoinOrderTree.Leaf name -> leafNodeOf env name usedOn usedWhere >>= k
        | JoinOrderTree.Branch(l, r) ->
            foldBushy
                (fun left ->
                    foldBushy
                        (fun right -> joinBushy env left right (rightNameOf r) |> k)
                        left.UsedOn
                        left.UsedWhere
                        env
                        r)
                usedOn
                usedWhere
                env
                l
