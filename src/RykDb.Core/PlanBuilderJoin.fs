// ===========================================================================
// PlanBuilderJoin — 結合順・bushy 木・走査順の判定。
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilderJoin =
    /// 木が主キー順の単一走査かを調べる（Filter は透過的にたどる）。
    [<TailCall>]
    let rec internal scanOfPrimaryKeyOrder (tree: Logical) =
        match tree with
        | Logical.Filter(_, child) -> scanOfPrimaryKeyOrder child
        | Logical.Scan(_, ScanMethod.SeqScan) -> true
        | Logical.Scan(_, ScanMethod.PkLookup _) -> true
        | Logical.Scan(_, ScanMethod.RangeScan _) -> true
        | _ -> false

    /// 走査が主キー順（キー昇順）に結果を返すか。
    /// `SeqScan` / 主キー等値 / 主キー範囲は主キー順に返る。
    /// 索引経由の走査は索引順なので対象外（`WHERE` の索引選択で順序が変わる）。
    let internal scansInPrimaryKeyOrder (tree: Logical) = scanOfPrimaryKeyOrder tree

    /// ORDER BY を省略できるか。
    /// <remarks>
    /// 単一テーブルを主キー順に走査し、集約・DISTINCT・JOIN がない場合に判定する。
    /// `ORDER BY` の先頭が主キー全列を定義順・昇順で含むなら、走査結果はすでに必要な順序である。
    /// 主キーは一意なので、その後ろにある `ORDER BY` 項目は順序を変えない。
    /// 複合主キーの一部だけでは全行の順序が決まらず、索引走査も主キー順を保証しないため対象外。
    /// </remarks>
    let internal sortIsRedundant
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        =
        let primaryKey =
            match stmt.From with
            | Some(TableSource.Named r) when List.isEmpty stmt.Joins && not stmt.Distinct ->
                Catalog.findTable r.Name ctx.Catalog
                |> Option.bind (fun defn ->
                    match Catalog.toSchema defn with
                    | Ok table -> Some table.PrimaryKey
                    | Error _ -> None)
            | _ -> None

        let resolved =
            keys
            |> List.map (fun k ->
                match Schema.tryAsColumnRef k.Expression with
                | Some c ->
                    match Schema.resolve c schema with
                    | Ok i -> Some(i, k.Direction)
                    | Error _ -> None
                | None -> None)

        match primaryKey with
        | Some pk when
            not (List.isEmpty pk)
            && scansInPrimaryKeyOrder tree
            && List.length keys >= pk.Length
            && not (resolved |> List.exists Option.isNone)
            ->
            let prefix = resolved |> List.choose id |> List.truncate pk.Length

            prefix |> List.map fst = pk
            && prefix
               |> List.forall (fun (_, direction) -> direction = SortDirection.Ascending)
        | _ -> false

    /// FROM / JOIN の束縛。実テーブルと派生テーブル（FROM のサブクエリ）を区別する。
    type internal SourceBinding =
        | Base of TableBinding
        | DerivedSource of TableRef * PlannedQuery

    /// 束縛の参照名（別名があれば別名）。
    let internal bindingName =
        function
        | Base b -> Analyzer.refName b
        | DerivedSource(r, _) -> r.Name

    /// 束縛の出力スキーマ。
    let internal bindingSchema =
        function
        | Base b -> Analyzer.schemaOf b
        | DerivedSource(_, plan) -> plan.Output

    /// 実テーブル束縛のスキーマ（派生テーブルは None）。
    let internal bindingTableSchema =
        function
        | Base b -> Some b.Schema
        | DerivedSource _ -> None

    /// 等値述語の両側のテーブル名 -> 列名。
    let internal equalityColumns =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match Schema.tryAsColumnRef a, Schema.tryAsColumnRef b with
            | Some ca, Some cb ->
                match ca.Qualifier, cb.Qualifier with
                | Some qa, Some qb when not (Catalog.eqName qa qb) ->
                    Map.ofList [ qa.ToLowerInvariant(), ca.Name; qb.ToLowerInvariant(), cb.Name ]
                | _ -> Map.empty
            | _ -> Map.empty
        | _ -> Map.empty

    /// 索引名に対応する PrefixNDV を取り出す（統計が無ければ空）。
    let internal indexStatsOf (stats: TableStats option) (name: string) =
        stats
        |> Option.bind (fun s -> s.Indexes |> List.tryFind (fun (i: IndexStats) -> Catalog.eqName i.Name name))
        |> Option.map _.PrefixNDV
        |> Option.defaultValue []

    /// 結合順の候補に載せる索引（主キー + スキーマの索引）。
    let internal joinItemIndexes (stats: TableStats option) (tb: TableBinding) : JoinOrderIndex list =
        let pkColumns = TableSchema.primaryKeyColumns tb.Schema |> List.ofArray

        let pkIndex =
            if List.isEmpty pkColumns then
                []
            else
                [
                    {
                        IndexName = "__pk"
                        IndexColumns = pkColumns
                        PrefixNDV = []
                        Unique = true
                    }
                ]

        pkIndex
        @ (tb.Schema.Indexes
           |> List.map (fun index ->
               {
                   IndexName = index.Name
                   IndexColumns = index.Columns
                   PrefixNDV = indexStatsOf stats index.Name
                   Unique = index.Unique
               }))

    /// 結合順の候補に載せる行幅（統計が無ければ型から見積る）。
    let internal joinItemRowBytes (stats: TableStats option) (tb: TableBinding) =
        stats
        |> Option.filter (fun s -> s.RowBytes > 0.0)
        |> Option.map _.RowBytes
        |> Option.defaultValue (Analyzer.rowBytesOfTypes (tb.Schema.Columns |> Seq.map (fun c -> Some c.DataType)))

    /// 結合順の候補を作る。
    let internal joinItem (statsOf: string -> TableStats option) (position: int) (scan: Logical) (rows: float) =
        function
        | Base tb as binding ->
            let stats = statsOf (bindingName binding)

            {
                Name = (bindingName binding).ToLowerInvariant()
                Rows = rows
                Position = position
                Indexes = joinItemIndexes stats tb
                RowBytes = joinItemRowBytes stats tb
                NaturalOrder = Analyzer.scanOrder (fun _ -> Some tb.Schema) scan
                Lookupable = Analyzer.canScanJoinRight scan
            }
        | DerivedSource(_, plan) as binding ->
            {
                Name = (bindingName binding).ToLowerInvariant()
                Rows = rows
                Position = position
                Indexes = []
                RowBytes = Analyzer.rowBytesOfTypes (plan.Output.Columns |> Seq.map _.DataType)
                NaturalOrder = None
                Lookupable = false
            }

    /// LIMIT / OFFSET の定数式を評価する（0 以上の int）。
    let internal evalCount (what: string) =
        function
        | Expr.Literal(Literal.Int i) when i >= 0L && i <= int64 System.Int32.MaxValue -> ret (int i)
        | e when Expr.hasCorrelated e -> sprintf "%s に相関サブクエリは使えません" what |> DbError.create ErrorKind.SyntaxError |> err
        | e ->
            Eval.eval Schema.Empty [||] e
            >>= function
                | SqlValue.Int i when i >= 0L && i <= int64 System.Int32.MaxValue -> ret (int i)
                | SqlValue.Int _ ->
                    sprintf "%s は 0 以上 %d 以下の整数で指定してください" what System.Int32.MaxValue
                    |> DbError.create ErrorKind.SyntaxError
                    |> err
                | _ ->
                    sprintf "%s は 0 以上の整数で指定してください" what
                    |> DbError.create ErrorKind.SyntaxError
                    |> err

    /// bushy 木の畳み込みに使う入力（束縛・走査・述語）。
    type internal BushyEnv =
        {
            Bindings: SourceBinding list
            Scans: Logical array
            ByName: Map<string, int>
            OnPredicates: (int * Set<string> * Expr) array
            JoinPredicates: (Set<string> * Expr) array
        }

    /// bushy 木の畳み込み結果（部分木・出力スキーマ・名前集合・取り込み済み述語）。
    type internal BushyNode =
        {
            Tree: Logical
            Schema: Schema
            Names: Set<string>
            UsedOn: Set<int>
            UsedWhere: Set<int>
        }

    /// 述語が左右の部分木の両方を参照するか。
    let internal crossesNames
        (both: Set<string>)
        (leftNames: Set<string>)
        (rightNames: Set<string>)
        (refs: Set<string>)
        =
        Set.isSubset refs both
        && not (Set.isEmpty (Set.intersect refs leftNames))
        && not (Set.isEmpty (Set.intersect refs rightNames))

    /// 左右の部分木を結合し、両方を参照する述語を ON に取り込む。
    let internal joinBushy (env: BushyEnv) (left: BushyNode) (right: BushyNode) (rightName: string) =
        let both = Set.union left.Names right.Names

        let ons, usedOn =
            env.OnPredicates
            |> Array.fold
                (fun (take, used) (k, refs, e) ->
                    if not (Set.contains k used) && crossesNames both left.Names right.Names refs then
                        e :: take, Set.add k used
                    else
                        take, used)
                ([], right.UsedOn)

        let wheres, usedWhere =
            env.JoinPredicates
            |> Array.indexed
            |> Array.fold
                (fun (take, used) (k, (refs, p)) ->
                    if not (Set.contains k used) && crossesNames both left.Names right.Names refs then
                        p :: take, Set.add k used
                    else
                        take, used)
                ([], right.UsedWhere)

        let on =
            Predicate.joinConjuncts (List.rev wheres @ List.rev ons)
            |> Option.defaultValue (Expr.Literal(Literal.Bool true))

        {
            Tree = Logical.Join(JoinKind.Inner, rightName, on, left.Tree, right.Tree)
            Schema = Schema.concat left.Schema right.Schema
            Names = both
            UsedOn = usedOn
            UsedWhere = usedWhere
        }

    /// bushy 木を後行順に畳む（CPS）。
    /// 自己再帰は継続の末尾呼び出しだけなので、木の深さにスタックは依存しない。
    /// 右部分木への再帰は継続ラムダの中で、監査上は非末尾として扱われる。
    [<TailCall>]
    let rec internal foldBushy
        (env: BushyEnv)
        (tree: JoinOrderTree)
        (usedOn: Set<int>)
        (usedWhere: Set<int>)
        (k: BushyNode -> Result<'r, DbError>)
        =
        match tree with
        | JoinOrderTree.Leaf name ->
            match env.ByName |> Map.tryFind name with
            | None -> err (DbError.internalError "bushy 計画の葉が FROM / JOIN の別名に対応しません")
            | Some index ->
                {
                    Tree = env.Scans.[index]
                    Schema = bindingSchema env.Bindings.[index]
                    Names = Set.singleton name
                    UsedOn = usedOn
                    UsedWhere = usedWhere
                }
                |> k
        | JoinOrderTree.Branch(l, r) ->
            foldBushy env l usedOn usedWhere (fun left ->
                foldBushy env r left.UsedOn left.UsedWhere (fun right ->
                    let rightName =
                        match r with
                        | JoinOrderTree.Leaf n -> n
                        | JoinOrderTree.Branch _ -> ""

                    joinBushy env left right rightName |> k))

    /// 束縛の参照名（小文字）。
    let internal lowerName (b: SourceBinding) = (bindingName b).ToLowerInvariant()

    /// 全束縛の出力スキーマを左から連結する。
    let internal concatSchemas = List.map bindingSchema >> Schema.concatAll

    /// 述語が参照するテーブル名（小文字）の集合。
    /// 裸の列名が混ざる・修飾が混在する・相関サブクエリがある場合は判定できないので None。
    let internal referencedTables (p: Expr) =
        let hasBareName =
            Expr.fold
                (fun found e ->
                    found
                    || match e with
                       | Expr.Name _ -> true
                       | _ -> false)
                false
                p

        let allQualified =
            Expr.columnRefs p
            |> List.forall (fun (c: ColumnRef) -> Option.isSome c.Qualifier)

        if hasBareName || not allQualified || Expr.hasCorrelated p then
            None
        else
            Expr.columnRefs p
            |> List.choose (fun c -> c.Qualifier)
            |> List.map (fun q -> q.ToLowerInvariant())
            |> Set.ofList
            |> Some

    /// 述語のリストを node の上に張る（空ならそのまま）。
    let internal withPredicates (preds: Expr list) (node: Logical) =
        match Predicate.joinConjuncts preds with
        | None -> ret node
        | Some p -> ret (Logical.Filter(p, node))

    /// FROM / JOIN の 1テーブルを束縛する（派生テーブルは計画済みの計画を使う）。
    /// 派生の引き当ては参照名（別名があれば別名）で行う
    /// （実表名で引くと、別名付きの実表が他の派生の別名と衝突する）。
    let internal bindSource (ctx: ExecContext) (derived: Map<string, PlannedQuery>) (r: TableRef) =
        match derived |> Map.tryFind ((defaultArg r.Alias r.Name).ToLowerInvariant()) with
        | Some plan -> ret (DerivedSource(r, plan))
        | None -> Analyzer.bindTable ctx r |> Result.map Base

    /// FROM と JOIN の全テーブルを左から順に束縛する。
    let internal bindTables (ctx: ExecContext) (derived: Map<string, PlannedQuery>) (stmt: SelectStatement) =
        result {
            let! baseBindings =
                match stmt.From with
                | None -> ret []
                | Some(TableSource.Named r) -> bindSource ctx derived r |> Result.map (fun b -> [ b ])
                | Some(TableSource.Derived(_, alias)) ->
                    bindSource ctx derived { Name = alias; Alias = None }
                    |> Result.map (fun b -> [ b ])

            let! bindings =
                stmt.Joins
                |> List.fold
                    (fun acc j ->
                        result {
                            let! bs = acc

                            let! b =
                                match j.Table with
                                | TableSource.Named r -> bindSource ctx derived r
                                | TableSource.Derived(_, alias) ->
                                    bindSource ctx derived { Name = alias; Alias = None }

                            return bs @ [ b ]
                        })
                    (ret baseBindings)

            return bindings
        }

    /// 1つのテーブルだけを参照する述語を集める。
    let internal localPreds (name: string) =
        List.choose (fun (p, refs) ->
            match refs with
            | Some s when Set.count s = 1 && Catalog.eqName (Set.minElement s) name -> Some p
            | _ -> None)

    /// SELECT 項の `*` / `t.*` を検査する。
    let internal validateStars (stmt: SelectStatement) (schema: Schema) =
        stmt.Items
        |> List.tryPick (fun item ->
            match item.Expression with
            | Expr.Star when Array.isEmpty schema.Columns ->
                Some(DbError.create ErrorKind.SyntaxError "FROM のない SELECT では * を使えません（列を明示してください）")
            | Expr.QualifiedStar q when not (Schema.hasQualifier q schema) ->
                Some(sprintf "テーブルまたは別名 '%s' が FROM にありません" q |> DbError.name)
            | _ -> None)
        |> function
            | Some e -> err e
            | None -> ret ()

    /// 1つの束縛に対する走査を作り、走査で処理済みの述語を除いて残りを上に張る。
    let internal buildScan (catalog: Catalog) (local: Expr list) =
        function
        | DerivedSource(_, plan) -> withPredicates local (Logical.Derived plan)
        | Base tb as b ->
            result {
                let! method = Analyzer.chooseScanMethod tb catalog local

                let remaining =
                    local |> List.filter (fun p -> not (Analyzer.impliedByScan catalog tb method p))

                return! withPredicates remaining (Logical.Scan(bindingName b, method))
            }

    /// 右側の束縛を 1つ結合する。ON を修飾し、昇格済み述語を連結する。
    let internal buildJoin
        (bindings: SourceBinding list)
        (scans: Logical array)
        (acc: Logical)
        (accSchema: Schema)
        (kind: JoinKind)
        (rightIndex: int)
        (promoted: Expr list)
        (on: Expr)
        =
        let right = bindings.[rightIndex]
        let rightSchema = bindingSchema right

        Binder.qualify (Schema.concat accSchema rightSchema) on
        |> Result.map (fun qualified ->
            let onAll =
                match promoted with
                | [] -> qualified
                | ps -> Predicate.joinConjuncts (qualified :: ps) |> Option.defaultValue qualified

            Logical.Join(kind, bindingName right, onAll, acc, scans.[rightIndex]), Schema.concat accSchema rightSchema)

    /// 式が列参照なら修飾子を返す。
    let internal qualifierOfColumn (e: Expr) =
        match Schema.tryAsColumnRef e with
        | Some(r: ColumnRef) -> r.Qualifier
        | None -> None

    /// 等値述語を（参照テーブル集合, 述語, テーブル名 -> 結合キー列）に分解する。
    let internal equiLinks (schema: Schema) =
        Predicate.splitConjuncts
        >> List.choose (fun conjunct ->
            match conjunct with
            | Expr.Binary(BinaryOp.Eq, a, b) ->
                match qualifierOfColumn a, qualifierOfColumn b with
                | Some qa, Some qb when not (Catalog.eqName qa qb) ->
                    let columns =
                        if Analyzer.isJoinKeyEquality schema conjunct then
                            equalityColumns conjunct
                        else
                            Map.empty

                    Some(Set.ofList [ qa.ToLowerInvariant(); qb.ToLowerInvariant() ], conjunct, columns)
                | _ -> None
            | _ -> None)

    /// 次に結合するテーブルに取り込める WHERE 述語を集める。
    let internal promoteAt
        (joinPredicates: (Set<string> * Expr) array)
        (joined: Set<string>)
        (used: Set<int>)
        (next: string)
        =
        let take, used' =
            joinPredicates
            |> Array.indexed
            |> Array.fold
                (fun (take, used) (k, (refs, p)) ->
                    if
                        not (Set.contains k used)
                        && Set.contains next refs
                        && Set.isSubset refs (Set.add next joined)
                    then
                        p :: take, Set.add k used
                    else
                        take, used)
                ([], used)

        List.rev take, used'

    /// 結合順に従って結合を積むときの静的な入力。
    type internal JoinOrderInput =
        {
            Bindings: SourceBinding list
            Scans: Logical array
            JoinPredicates: (Set<string> * Expr) array
            OnPredicates: (int * Set<string> * Expr) list
            UnmovableOns: (int * Expr) list
            ByName: Map<string, int>
        }
