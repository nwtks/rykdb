// ===========================================================================
// JoinBuildOrdered — 順序走査への置き換え・代替索引走査・被覆判定。
// 依存: Catalog / CostSelectivity / ExecContext / Expr / JoinBuildSort / Logical / ScanMethod / ScanPlanner / Schema / SqlName
// ===========================================================================

namespace RykDb.Core

module internal JoinBuildOrdered =
    /// 木に残っているFilter述語（WHEREから下限/上限を導く用）。
    [<TailCall>]
    let rec private filterPredicatesOfLoop acc =
        function
        | Logical.Filter(predicate, child) -> filterPredicatesOfLoop (predicate :: acc) child
        | Logical.Limit(_, _, child) -> filterPredicatesOfLoop acc child
        | _ -> acc

    /// 木に残っているFilter述語（ORDER BYの走査境界を導く用）。
    let filterPredicatesOf = filterPredicatesOfLoop []

    /// 積んだ述語を内側から順にFilterで包む。
    let private wrapWithPredicates (predicates: Expr list) (node: Logical) =
        predicates
        |> List.fold (fun acc predicate -> Logical.Filter(predicate, acc)) node

    /// SeqScanを指定の走査方法へ置き換える（Filterの下まで辿る）。
    /// 述語は明示スタックに積み、戻りで組み直す（末尾再帰）。
    [<TailCall>]
    let rec private replaceSeqScanLoop (predicates: Expr list) (method: ScanMethod) =
        function
        | Logical.Scan(name, ScanMethod.SeqScan) -> wrapWithPredicates predicates (Logical.Scan(name, method))
        | Logical.Filter(predicate, child) -> replaceSeqScanLoop (predicate :: predicates) method child
        | other -> wrapWithPredicates predicates other

    /// SeqScanを指定の走査方法へ置き換える。
    let private replaceSeqScanWith = replaceSeqScanLoop []

    /// 走査順がORDER BYの先頭と一致するか。
    let private scanOrderStartsWith (wanted: string list) (order: string list) =
        List.length order >= List.length wanted
        && List.forall2 SqlName.equal wanted (List.truncate wanted.Length order)

    /// 既存の走査を降順へ置き換える方法を作る。
    /// 走査が吸収済みの述語（Filterから消えた等値/範囲）を失わないよう、
    /// 既定の降順走査ではなく既存走査の境界を優先して引き継ぐ。
    let private descScanOfExisting (name: string) =
        function
        | ScanMethod.RangeScan(_, lower, upper) ->
            Some(ScanMethod.RangeScanDesc(name, (if lower.Length = 0 then None else Some lower), upper))
        | ScanMethod.IndexRangeScan(indexName, lower, upper) ->
            Some(ScanMethod.IndexRangeScanDesc(indexName, (if lower.Length = 0 then None else Some lower), upper))
        | ScanMethod.PkLookup values -> Some(ScanMethod.RangeScanDesc(name, Some values, Some values))
        | ScanMethod.PkPrefixScan(_, prefix) -> Some(ScanMethod.RangeScanDesc(name, Some prefix, Some prefix))
        | ScanMethod.PkPrefixRangeScan(_, lower, upper) -> Some(ScanMethod.RangeScanDesc(name, Some lower, upper))
        | ScanMethod.IndexLookup(indexName, values) ->
            Some(ScanMethod.IndexRangeScanDesc(indexName, Some values, Some values))
        | _ -> None

    /// 走査順がORDER BYの先頭と一致するか（固定プレフィックスは読み飛ばす）。
    let private scanOrderMatchesOrderBy (wanted: string list) (existing: ScanMethod) (order: string list) =
        if scanOrderStartsWith wanted order then
            true
        else
            let fixedCount = JoinBuildSort.scanFixedPrefixLength existing

            fixedCount > 0
            && List.length order > fixedCount
            && scanOrderStartsWith wanted (List.skip fixedCount order)

    /// 既存走査を降順へ差し替えるべきか（SeqScanは常に、範囲/索引は自然順が一致するときだけ）。
    let private shouldReplaceOrderedScanOf (orderNames: string list) (table: TableSchema) (name: string) =
        function
        | ScanMethod.SeqScan -> true
        | existing ->
            match ScanPlanner.scanOrder (fun _ -> Some table) (Logical.Scan(name, existing)) with
            | Some order -> scanOrderMatchesOrderBy orderNames existing order
            | None -> false

    /// 既に選ばれている走査がORDER BYの自然順と一致するなら、降順走査へ置き換える。
    /// SeqScanは常に置き換え、範囲/索引走査は自然順が一致する場合だけ置き換える。
    [<TailCall>]
    let rec private replaceOrderedScanLoop
        (predicates: Expr list)
        (method: ScanMethod)
        (orderNames: string list)
        (table: TableSchema)
        =
        function
        | Logical.Scan(name, existing) ->
            let replace = shouldReplaceOrderedScanOf orderNames table name existing

            if replace then
                let method = descScanOfExisting name existing |> Option.defaultValue method
                wrapWithPredicates predicates (Logical.Scan(name, method))
            else
                wrapWithPredicates predicates (Logical.Scan(name, existing))
        | Logical.Filter(predicate, child) ->
            replaceOrderedScanLoop (predicate :: predicates) method orderNames table child
        | other -> wrapWithPredicates predicates other

    /// 走査方法を差し替える（Filterは残して再評価する）。末尾再帰。
    [<TailCall>]
    let rec private replaceScanMethodWith (predicates: Expr list) (name: string) (method: ScanMethod) =
        function
        | Logical.Scan(n, _) when SqlName.equal n name -> wrapWithPredicates predicates (Logical.Scan(n, method))
        | Logical.Filter(predicate, child) -> replaceScanMethodWith (predicate :: predicates) name method child
        | other -> wrapWithPredicates predicates other

    /// Filterを剥がして走査ノード（名前と方法）を探す。
    [<TailCall>]
    let rec private baseScanNodeOf =
        function
        | Logical.Filter(_, child) -> baseScanNodeOf child
        | Logical.Scan(name, method) -> Some(name, method)
        | _ -> None

    /// スキーマの列名を大文字小文字を無視して引く。
    let private columnOfName (schema: TableSchema) (name: string) =
        schema.Columns
        |> List.tryFind (fun c -> SqlName.equal c.Name name)
        |> Option.map _.Name

    /// 文が参照する式を集める。
    let private referencedExpressionsOf (stmt: SelectStatement) =
        (stmt.Items |> List.map _.Expression)
        @ (stmt.Where |> Option.toList)
        @ stmt.GroupBy
        @ (stmt.Having |> Option.toList)
        @ (stmt.OrderBy |> List.map _.Expression)

    /// `*`の射影を含むか。
    let private hasStarProjection (stmt: SelectStatement) =
        stmt.Items
        |> List.exists (fun item ->
            match item.Expression with
            | Expr.Star
            | Expr.QualifiedStar _ -> true
            | _ -> false)

    /// スキーマの列として解決できない裸の列名を含むか。
    let private hasUnresolvedName (schema: TableSchema) (exprs: Expr list) =
        exprs
        |> List.exists (
            Expr.exists (function
                | Expr.Name name -> (columnOfName schema name).IsNone
                | _ -> false)
        )

    /// 式のノードから参照列名を集める。
    let private columnNamesInExpr (schema: TableSchema) (expr: Expr) =
        Expr.fold
            (fun acc node ->
                match node with
                | Expr.Column c -> c.Name :: acc
                | Expr.Name name -> (columnOfName schema name |> Option.toList) @ acc
                | _ -> acc)
            []
            expr

    /// 式が参照する列名を小文字で集める。
    let private referencedColumnNamesOf (schema: TableSchema) (exprs: Expr list) =
        exprs
        |> List.collect (columnNamesInExpr schema)
        |> List.map _.ToLowerInvariant()
        |> Set.ofList

    /// 文が参照する列名（小文字）。`*`の射影・未解決の名前・サブクエリを含む場合は
    /// 被覆を判定できないのでNone。
    /// この段階の文は束縛前で、列参照が `Expr.Name`（裸の名前）のことがあるため、
    /// テーブルの列名へ解決してから集める。
    let private neededColumnNamesOf (schema: TableSchema) (stmt: SelectStatement) =
        let exprs = referencedExpressionsOf stmt

        if
            hasStarProjection stmt
            || hasUnresolvedName schema exprs
            || exprs |> List.exists Expr.hasAnySubquery
        then
            None
        else
            referencedColumnNamesOf schema exprs |> Some

    /// 索引走査の索引名（索引を使わない走査ならNone）。
    let private indexNameOf =
        function
        | ScanMethod.IndexLookup(name, _) -> Some name
        | ScanMethod.IndexInLookup(name, _) -> Some name
        | ScanMethod.IndexRangeScan(name, _, _) -> Some name
        | ScanMethod.IndexRangeScanDesc(name, _, _) -> Some name
        | _ -> None

    /// 主キーの列名を集める。
    let private primaryKeyNamesOf (schema: TableSchema) =
        schema.PrimaryKey
        |> List.choose (fun i -> schema.Columns |> List.tryItem i |> Option.map _.Name)

    /// 索引列と主キー列を小文字の集合にまとめる。
    let private availableColumnsOf (schema: TableSchema) (idx: IndexSchema) =
        idx.Columns @ primaryKeyNamesOf schema
        |> List.map _.ToLowerInvariant()
        |> Set.ofList

    /// 走査が文の参照列を索引列 + 主キーで賄えるか（非索引走査は全列を返すのでtrue）。
    let private scanCoversColumnsOf
        (ctx: ExecContext)
        (binding: TableBinding)
        (method: ScanMethod)
        (needed: Set<string>)
        =
        match indexNameOf method with
        | Some indexName ->
            Catalog.indexSchemasOf binding.RealName ctx.Catalog
            |> List.tryFind (fun idx -> SqlName.equal idx.Name indexName)
            |> Option.map (fun idx -> Set.isSubset needed (availableColumnsOf binding.Schema idx))
            |> Option.defaultValue false
        | None -> true

    /// 述語の選択率（複数述語は積で合成する）。
    let private selectivityOf (ctx: ExecContext) (predicates: Expr list) =
        let statsOf name = ExecContext.statsOf name ctx

        predicates
        |> List.map (CostSelectivity.filterSelectivity statsOf)
        |> List.fold (*) 1.0

    /// LIMITが無くても索引順の走査へ差し替えてよいか。
    /// 参照列が索引 + 主キーで被覆され、かつWHEREが全走査の1/4未満には絞らないときだけ許す
    /// （選択的な索引引きがあるなら、その走査 + Sort のほうが読む行数が少ない）。
    let allowsOrderedScanWithoutLimit
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (binding: TableBinding)
        (method: ScanMethod)
        (predicates: Expr list)
        =
        let covered =
            neededColumnNamesOf binding.Schema stmt
            |> Option.exists (scanCoversColumnsOf ctx binding method)

        if not covered then false
        elif List.isEmpty predicates then true
        else selectivityOf ctx predicates >= 0.25

    /// テーブルスキーマに索引定義を添える。
    let private withIndexesOf (ctx: ExecContext) (name: string) (table: TableSchema) =
        { table with
            Indexes = Catalog.indexSchemasOf name ctx.Catalog
        }

    /// テーブル参照を実テーブルの束縛へ解決する（解決できなければNone）。
    /// 索引も添える（吸収済み述語の再構成と走査順の判定に使う）。
    let tryBindingOf (ctx: ExecContext) (r: TableRef) =
        Catalog.findTable r.Name ctx.Catalog
        |> Option.bind (
            Catalog.toTableSchema
            >> Result.toOption
            >> Option.map (fun table ->
                {
                    Ref = r
                    RealName = r.Name
                    Schema = withIndexesOf ctx r.Name table
                })
        )

    /// 降順のORDER BYに対する走査候補を選ぶ（索引順が無ければ既存走査の境界を引き継ぐ）。
    let private descendingCandidateOf (ctx: ExecContext) (binding: TableBinding) (names: string list) (tree: Logical) =
        let chosen =
            ScanPlanner.chooseOrderedScanDesc ctx.Catalog binding (filterPredicatesOf tree) names

        match chosen with
        | Some method -> Some(method, names, true, binding)
        | None ->
            baseScanNodeOf tree
            |> Option.bind (fun (scanName, existing) ->
                match descScanOfExisting scanName existing with
                | Some method when JoinBuildSort.descScanFixedPrefixLength method |> Option.exists (fun n -> n > 0) ->
                    Some(method, names, true, binding)
                | _ -> None)

    /// 定数式が非負の整数リテラルなら値を返す。
    let private intLiteralOf =
        function
        | Some e ->
            match CostModel.literalOf e with
            | Some(SqlValue.Int n) -> Some(int n)
            | _ -> None
        | None -> Some 0

    /// 定数のLIMITとOFFSETの合計（読む必要がある行数）を取り出す。
    let private pageSizeOf (stmt: SelectStatement) =
        stmt.Limit
        |> Option.bind (fun _ ->
            match intLiteralOf stmt.Limit, intLiteralOf stmt.Offset with
            | Some limit, Some offset -> Some(limit + offset)
            | _ -> None)

    /// 代替走査の期待行数が元の走査より少ないか。
    let private isAlternateScanCheaper
        (ctx: ExecContext)
        (binding: TableBinding)
        (predicates: Expr list)
        (page: int)
        (tree: Logical)
        =
        let selectivity = selectivityOf ctx predicates

        let tableRows =
            ExecContext.statsOf binding.RealName ctx
            |> Option.map (fun stats -> float stats.RowCount)
            |> Option.defaultValue System.Double.PositiveInfinity

        if selectivity <= 0.0 || not (System.Double.IsFinite tableRows) then
            false
        else
            let expectedRows = min tableRows (float page / selectivity)

            let baseRows =
                CostRows.estimateRowsWith (fun name -> ExecContext.statsOf name ctx) tree

            not (expectedRows >= baseRows)

    /// 期待行数が元の走査より少ないときだけ代替走査を選ぶ。
    let private chooseAlternateScanOf
        (choose: TableBinding -> Expr list -> string list -> ScanMethod option)
        (ctx: ExecContext)
        (binding: TableBinding)
        (predicates: Expr list)
        (names: string list)
        (page: int)
        (tree: Logical)
        =
        if isAlternateScanCheaper ctx binding predicates page tree then
            choose binding predicates names
        else
            None

    /// 既存の索引/範囲走査がORDER BYの自然順と違うとき、索引順の走査へ差し替える。
    /// 既存走査が吸収した等値はFilterへ戻して再評価し、結果を変えない。
    /// LIMIT件に届くまでに読むと見積れる行数が、元の走査の出力行数より少ないときだけ選ぶ。
    let private alternateOrderedScanCoreOf
        (choose: TableBinding -> Expr list -> string list -> ScanMethod option)
        (orderNames: Schema -> SortKey list -> string list option)
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        =
        match stmt.From, baseScanNodeOf tree, orderNames schema keys, pageSizeOf stmt with
        | Some(TableSource.Named _), Some(_, ScanMethod.SeqScan), _, _ -> tree
        | Some(TableSource.Named r), Some(scanName, existing), Some names, Some page ->
            tryBindingOf ctx r
            |> Option.bind (fun binding ->
                if not (SqlName.equal scanName binding.RealName) then
                    None
                else
                    JoinStrategyInl.absorbedPredicates binding.Schema binding.RealName existing
                    |> Option.bind (fun absorbed ->
                        let predicates = filterPredicatesOf tree @ absorbed

                        chooseAlternateScanOf choose ctx binding predicates names page tree
                        |> Option.map (fun method -> method, absorbed)))
            |> Option.map (fun (method, absorbed) -> replaceScanMethodWith absorbed scanName method tree)
            |> Option.defaultValue tree
        | _ -> tree

    /// 昇順のORDER BYに対する代替索引順の走査。
    let private alternateOrderedScanOf ctx stmt schema keys tree =
        alternateOrderedScanCoreOf
            (fun binding predicates names -> ScanPlanner.chooseOrderedScan ctx.Catalog binding predicates names)
            JoinBuildSort.orderNamesOf
            ctx
            stmt
            schema
            keys
            tree

    /// 降順のORDER BYに対する代替索引順の走査。
    let private alternateOrderedScanDescOf ctx stmt schema keys tree =
        alternateOrderedScanCoreOf
            (fun binding predicates names -> ScanPlanner.chooseOrderedScanDesc ctx.Catalog binding predicates names)
            JoinBuildSort.orderNamesDescOf
            ctx
            stmt
            schema
            keys
            tree

    /// ORDER BYに合う走査候補を選ぶ。
    let private orderedCandidateOf
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        =
        match stmt.From with
        | Some(TableSource.Named r) ->
            tryBindingOf ctx r
            |> Option.bind (fun binding ->
                match JoinBuildSort.orderNamesOf schema keys with
                | Some names ->
                    ScanPlanner.chooseOrderedScan ctx.Catalog binding (filterPredicatesOf tree) names
                    |> Option.map (fun method -> method, names, false, binding)
                | None ->
                    JoinBuildSort.orderNamesDescOf schema keys
                    |> Option.bind (fun names -> descendingCandidateOf ctx binding names tree))
        | _ -> None

    /// 既存走査をORDER BYの走査へ置き換えられるか。
    let private isOrderedScanReplaceable (names: string list) (table: TableSchema) (tree: Logical) =
        baseScanNodeOf tree
        |> Option.forall (fun (scanName, existing) -> shouldReplaceOrderedScanOf names table scanName existing)

    /// LIMITがあるか、LIMITなしでも被覆条件を満たせば順序走査を使ってよい。
    let private canUseOrderedScan
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (binding: TableBinding)
        (method: ScanMethod)
        (tree: Logical)
        =
        stmt.Limit.IsSome
        || allowsOrderedScanWithoutLimit ctx stmt binding method (filterPredicatesOf tree)

    /// 降順候補の走査を適用する（置き換え不可なら既存走査の境界を引き継ぐ）。
    let private applyDescendingOrderedCandidate
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        (method: ScanMethod)
        (names: string list)
        (binding: TableBinding)
        =
        let table = withIndexesOf ctx binding.RealName binding.Schema

        if not (isOrderedScanReplaceable names table tree) then
            alternateOrderedScanDescOf ctx stmt schema keys tree
        elif canUseOrderedScan ctx stmt binding method tree then
            replaceOrderedScanLoop [] method names table tree
        else
            tree

    /// 昇順候補の走査を適用する（SeqScanなら置き換え、別走査なら代替索引を探す）。
    let private applyAscendingOrderedCandidate
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        (method: ScanMethod)
        (binding: TableBinding)
        =
        match baseScanNodeOf tree with
        | Some(_, ScanMethod.SeqScan) ->
            if canUseOrderedScan ctx stmt binding method tree then
                replaceSeqScanWith method tree
            else
                tree
        | _ -> alternateOrderedScanOf ctx stmt schema keys tree

    /// 候補が得られない場合は代替索引走査を探す。
    let private alternateOrderedScanWhenMissing
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        =
        match JoinBuildSort.orderNamesOf schema keys with
        | Some _ -> alternateOrderedScanOf ctx stmt schema keys tree
        | None -> alternateOrderedScanDescOf ctx stmt schema keys tree

    /// ORDER BYを満たす主キー/索引走査へSeqScanを置き換える。
    /// 置き換えた走査の自然順を `sortIsRedundant` が認識し、Sortを省ける。
    /// LIMITが無いときは、参照列が索引 + 主キーで被覆されるときだけ差し替える。
    let tryOrderedScan
        (ctx: ExecContext)
        (stmt: SelectStatement)
        (schema: Schema)
        (keys: SortKey list)
        (tree: Logical)
        =
        if not (List.isEmpty stmt.Joins) || stmt.Distinct then
            tree
        else
            match orderedCandidateOf ctx stmt schema keys tree with
            | Some(method, names, true, binding) ->
                applyDescendingOrderedCandidate ctx stmt schema keys tree method names binding
            | Some(method, _, false, binding) -> applyAscendingOrderedCandidate ctx stmt schema keys tree method binding
            | None -> alternateOrderedScanWhenMissing ctx stmt schema keys tree
