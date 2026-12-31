// ===========================================================================
// JoinBuild — 結合順の材料・bushy木・結合ノードの組み立て。
// 依存: Binder / CostModel / DbError / Eval / Expr / JoinBuildOrdered / JoinBuildSort / JoinItem / JoinStrategy / Logical / Predicate / ScanPlanner / Schema / SqlName / SqlValue
// ===========================================================================

namespace RykDb.Core

/// INNER JOIN区間の結合順解析に必要な入力（`buildSteps` の再帰で不変）。
type internal SegmentInput =
    {
        Ctx: ExecContext
        Bindings: SourceBinding list
        Scans: Logical array
        Estimates: float array
        Estimate: Logical -> float
        StatsOf: string -> TableStats option
        EdgeSelectivity: Expr -> float option
        JoinPredicates: (Set<string> * Expr) array
    }

module internal JoinBuild =
    /// 実テーブル束縛のスキーマ（派生テーブルはNone）。
    let bindingTableSchema =
        function
        | Base b -> Some b.Schema
        | DerivedSource _ -> None

    /// 等値述語の両側のテーブル名 -> 列名。
    let equalityColumns =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match Schema.tryAsColumnRef a, Schema.tryAsColumnRef b with
            | Some ca, Some cb ->
                match ca.Qualifier, cb.Qualifier with
                | Some qa, Some qb when not (SqlName.equal qa qb) ->
                    Map.ofList [ qa.ToLowerInvariant(), ca.Name; qb.ToLowerInvariant(), cb.Name ]
                | _ -> Map.empty
            | _ -> Map.empty
        | _ -> Map.empty

    /// LIMIT / OFFSETの定数式を評価する（0以上のint）。
    let evalCount (what: string) =
        function
        | Expr.Literal(Literal.Int i) when i >= 0L && i <= int64 System.Int32.MaxValue -> ret (int i)
        | e when Expr.hasCorrelated e -> sprintf "%sに相関サブクエリは使えません" what |> DbError.create ErrorKind.SyntaxError |> err
        | e ->
            Eval.eval Schema.Empty [||] e
            >>= function
                | SqlValue.Int i when i >= 0L && i <= int64 System.Int32.MaxValue -> ret (int i)
                | SqlValue.Int _ ->
                    sprintf "%sは0以上%d以下の整数で指定してください" what System.Int32.MaxValue
                    |> DbError.create ErrorKind.SyntaxError
                    |> err
                | _ -> sprintf "%sは0以上の整数で指定してください" what |> DbError.create ErrorKind.SyntaxError |> err

    /// 束縛の参照名（小文字）。
    let lowerName (b: SourceBinding) =
        (JoinItem.bindingName b).ToLowerInvariant()

    /// 全束縛の出力スキーマを左から連結する。
    let concatSchemas = List.map JoinItem.bindingSchema >> Schema.concatAll

    /// 裸の列名があるか。
    let private hasBareNameOf =
        Expr.exists (function
            | Expr.Name _ -> true
            | _ -> false)

    /// 修飾子付き列参照のテーブル名（小文字）を集める。
    let private qualifiedNamesOf =
        Expr.columnRefs
        >> List.choose (fun (c: ColumnRef) -> c.Qualifier)
        >> List.map (fun q -> q.ToLowerInvariant())
        >> Set.ofList

    /// 述語が参照するテーブル名（小文字）の集合。
    /// 裸の列名が混ざる・修飾が混在する・相関サブクエリがある場合は判定できないのでNone。
    let referencedTables (p: Expr) =
        let allQualified =
            Expr.columnRefs p
            |> List.forall (fun (c: ColumnRef) -> Option.isSome c.Qualifier)

        if hasBareNameOf p || not allQualified || Expr.hasCorrelated p then
            None
        else
            Some(qualifiedNamesOf p)

    /// 述語のリストをnodeの上に張る（空ならそのまま）。
    let withPredicates (preds: Expr list) (node: Logical) =
        match Predicate.joinConjuncts preds with
        | None -> ret node
        | Some p -> ret (Logical.Filter(p, node))

    /// FROM / JOINの1テーブルを束縛する（派生テーブルは計画済みの計画を使う）。
    /// 派生の引き当ては参照名（別名があれば別名）で行う
    /// （実表名で引くと、別名付きの実表が他の派生の別名と衝突する）。
    let private bindSource (ctx: ExecContext) (derived: Map<string, PlannedQuery>) (r: TableRef) =
        match derived |> Map.tryFind ((defaultArg r.Alias r.Name).ToLowerInvariant()) with
        | Some plan -> ret (DerivedSource(r, plan))
        | None -> ScanPlanner.bindTable ctx r |> Result.map Base

    /// TableSourceを束縛する（派生は別名で引く）。
    let private bindTableSource (ctx: ExecContext) (derived: Map<string, PlannedQuery>) =
        function
        | TableSource.Named r -> bindSource ctx derived r
        | TableSource.Derived(_, alias) -> bindSource ctx derived { Name = alias; Alias = None }

    /// FROMの1テーブルを束縛する。
    let private bindFrom (ctx: ExecContext) (derived: Map<string, PlannedQuery>) (stmt: SelectStatement) =
        match stmt.From with
        | None -> ret []
        | Some source -> bindTableSource ctx derived source |> Result.map (fun b -> [ b ])

    /// JOINのテーブルを左から順に追加する。
    let private bindJoins
        (ctx: ExecContext)
        (derived: Map<string, PlannedQuery>)
        (joins: JoinClause list)
        (initial: Result<SourceBinding list, DbError>)
        =
        joins
        |> List.fold
            (fun acc j ->
                result {
                    let! bs = acc
                    let! b = bindTableSource ctx derived j.Table
                    return bs @ [ b ]
                })
            initial

    /// FROMとJOINの全テーブルを左から順に束縛する。
    let bindTables (ctx: ExecContext) (derived: Map<string, PlannedQuery>) (stmt: SelectStatement) =
        bindFrom ctx derived stmt |> bindJoins ctx derived stmt.Joins

    /// 1つのテーブルだけを参照する述語を集める。
    let localPreds (name: string) =
        List.choose (fun (p, refs) ->
            match refs with
            | Some s when Set.count s = 1 && SqlName.equal (Set.minElement s) name -> Some p
            | _ -> None)

    /// SELECT項の `*` / `t.*` を検査する。
    let validateStars (stmt: SelectStatement) (schema: Schema) =
        stmt.Items
        |> List.tryPick (fun item ->
            match item.Expression with
            | Expr.Star when Array.isEmpty schema.Columns ->
                Some(DbError.create ErrorKind.SyntaxError "FROMのないSELECTでは '*' を使えません（列を明示してください）")
            | Expr.QualifiedStar q when not (Schema.hasQualifier q schema) ->
                Some(sprintf "テーブルまたは別名 '%s' がFROMにありません" q |> DbError.name)
            | _ -> None)
        |> function
            | Some e -> err e
            | None -> OkUnit

    /// 実テーブルの走査を作る（吸収済み述語を除く）。
    let private baseScanOf
        (statsOf: string -> TableStats option)
        (catalog: Catalog)
        (local: Expr list)
        (b: SourceBinding)
        (tb: TableBinding)
        =
        result {
            let! method = ScanMethod.chooseScanMethod statsOf tb catalog local

            let remaining =
                local
                |> List.filter (fun p -> not (ScanMethodImplication.impliedByScan catalog tb method p))

            return! withPredicates remaining (Logical.Scan(JoinItem.bindingName b, method))
        }

    /// 1つの束縛に対する走査を作り、走査で処理済みの述語を除いて残りを上に張る。
    let buildScan (statsOf: string -> TableStats option) (catalog: Catalog) (local: Expr list) =
        function
        | DerivedSource(_, plan) -> withPredicates local (Logical.Derived plan)
        | Base tb as b -> baseScanOf statsOf catalog local b tb

    /// 昇格済み述語をONへ連結する。
    let private onWithPromotedOf (qualified: Expr) =
        function
        | [] -> qualified
        | ps -> Predicate.joinConjuncts (qualified :: ps) |> Option.defaultValue qualified

    /// 右側の束縛を1つ結合する。ONを修飾し、昇格済み述語を連結する。
    let buildJoin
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
        let rightSchema = JoinItem.bindingSchema right

        Binder.qualify (Schema.concat accSchema rightSchema) on
        |> Result.map (fun qualified ->
            Logical.Join(
                kind,
                JoinItem.bindingName right,
                onWithPromotedOf qualified promoted,
                acc,
                scans.[rightIndex]
            ),
            Schema.concat accSchema rightSchema)

    /// 式が列参照なら修飾子を返す。
    let private qualifierOfColumn (e: Expr) =
        Schema.tryAsColumnRef e |> Option.bind _.Qualifier

    /// 等値連言1つを結合リンクへ分解する。
    let private equiLinkOf (schema: Schema) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) as conjunct ->
            match qualifierOfColumn a, qualifierOfColumn b with
            | Some qa, Some qb when not (SqlName.equal qa qb) ->
                let columns =
                    if CostModel.isJoinKeyEquality schema conjunct then
                        equalityColumns conjunct
                    else
                        Map.empty

                let hashable =
                    not (Map.isEmpty columns) || JoinStrategyKeys.isHashableEquality schema conjunct

                Some(Set.ofList [ qa.ToLowerInvariant(); qb.ToLowerInvariant() ], conjunct, columns, hashable)
            | _ -> None
        | _ -> None

    /// 等値述語を（参照テーブル集合, 述語, テーブル名 -> 結合キー列, ハッシュ可能）に分解する。
    let equiLinks (schema: Schema) (e: Expr) =
        Predicate.splitConjuncts e |> List.choose (equiLinkOf schema)

    /// 1つのWHERE述語を次テーブルへ昇格できるか。
    let private canPromoteAt (joined: Set<string>) (next: string) (used: Set<int>) (k: int) (refs: Set<string>) =
        not (Set.contains k used)
        && Set.contains next refs
        && Set.isSubset refs (Set.add next joined)

    /// 次に結合するテーブルに取り込めるWHERE述語を集める。
    let promoteAt (joinPredicates: (Set<string> * Expr) array) (joined: Set<string>) (used: Set<int>) (next: string) =
        let take, used' =
            joinPredicates
            |> Array.indexed
            |> Array.fold
                (fun (take, used) (k, (refs, p)) ->
                    if canPromoteAt joined next used k refs then
                        p :: take, Set.add k used
                    else
                        take, used)
                ([], used)

        List.rev take, used'

    /// 束縛の参照名（小文字）。
    let nameOfBinding (bindings: SourceBinding list) (i: int) = lowerName bindings.[i]

    /// 結合順を並べ替えてよいJoinか。
    /// `CROSS JOIN` は `ON TRUE` のINNERと同じなのでINNERと一緒に扱う。
    let isReorderableJoin =
        function
        | JoinKind.Inner
        | JoinKind.Cross -> true
        | JoinKind.Left -> false

    /// 区間に含まれるFROM位置（先頭 + INNER JOIN）。
    let allTablesOf (inner: (int * JoinClause) list) = 0 :: (inner |> List.map fst)

    /// FROM位置を別名（小文字）で引ける表へ変換する。
    let allByNameOf (input: SegmentInput) (allTables: int list) =
        allTables |> List.map (fun i -> lowerName input.Bindings.[i], i) |> Map.ofList

    /// コスト見積もり用のJoinItemを並べる。
    let allItemsOf (input: SegmentInput) (allTables: int list) =
        allTables
        |> List.map (fun i -> JoinItem.joinItem input.StatsOf i input.Scans.[i] input.Estimates.[i] input.Bindings.[i])

    /// スキーマから走査順を求める。
    let scanOrderOf (schema: TableSchema) (acc: Logical) =
        ScanPlanner.scanOrder (fun _ -> Some schema) acc

    /// 初期スキーマの行バイト数。
    let initialRowBytesOf (accSchema: Schema) =
        CostModel.rowBytesOfTypes (accSchema.Columns |> Seq.map _.DataType)
