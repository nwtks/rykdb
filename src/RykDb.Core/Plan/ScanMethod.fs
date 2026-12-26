// ===========================================================================
// ScanMethod — 走査方法の候補生成・統計/規則ベース選択・含意判定。
// 依存: Catalog / CostRows / Expr / Logical / Predicate / ScanBounds / Schema / SqlLiteral / SqlName / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module internal ScanMethod =
    open ScanBounds

    /// 索引引きの行数見積りに掛ける係数。
    /// 非被覆索引はヒット行ごとに主キーlookupが必要なので、
    /// 行数が表の1/4を超えるなら全走査を優先する（保守的な既定値）。
    [<Literal>]
    let private IndexLookupCostFactor = 4.0

    /// 範囲条件を持つ先頭索引列からIndexRangeScanを組み立てる。
    let private scanTryIndexRange (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        Catalog.indexesOf b.RealName catalog
        |> List.tryPick (rangeScanOf b predicates tn)

    /// 範囲走査の候補をすべて返す。
    let private indexRangeCandidates (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        Catalog.indexesOf b.RealName catalog
        |> List.choose (rangeScanOf b predicates tn)

    /// 索引の先頭から連続する等値列の値を取る。
    let private scanEqualityPrefix (b: TableBinding) (predicates: Expr list) (tn: string) (i: IndexDefinition) =
        i.Columns
        |> List.map (scanFindValue b predicates tn)
        |> List.takeWhile Option.isSome
        |> List.choose id

    /// 等値プレフィックスを持つ索引の候補をすべて返す。
    let private indexEqualityCandidates (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        Catalog.indexesOf b.RealName catalog
        |> List.choose (fun i ->
            let values = scanEqualityPrefix b predicates tn i
            if List.isEmpty values then None else Some(i, values))

    /// 最長の等値プレフィックスを持つ索引を選ぶ。
    let private scanTryIndexEquality (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        indexEqualityCandidates b catalog predicates tn
        |> List.sortByDescending (fun (_, values) -> List.length values)
        |> List.tryHead

    /// 範囲スキャンのキー長。
    let private rangeKeyLenOf =
        function
        | ScanMethod.IndexRangeScan(_, lower, _) -> lower.Length
        | _ -> 0

    /// 等値プレフィックスからIndexLookupを作る。
    let private indexLookupOf (i: IndexDefinition) (values: SqlValue list) =
        Some(ScanMethod.IndexLookup(i.IndexName, Array.ofList values))

    /// 等値と範囲のうち、より多くの列を絞れる方を選ぶ。
    let private scanTryIndexMethod (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        match scanTryIndexEquality b catalog predicates tn, scanTryIndexRange b catalog predicates tn with
        | Some(i, values), Some range ->
            if List.length values >= rangeKeyLenOf range then
                indexLookupOf i values
            else
                Some range
        | Some(i, values), None -> indexLookupOf i values
        | None, Some range -> Some range
        | None, None -> None

    /// 索引を試し、無ければSeqScan。
    let private indexOrSeqOf (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        match scanTryIndexMethod b catalog predicates tn with
        | Some m -> m
        | None -> ScanMethod.SeqScan

    /// ORの連鎖を左から順に平坦化する（明示スタック）。
    [<TailCall>]
    let rec private orChainLeavesLoop (acc: Expr list) =
        function
        | [] -> List.rev acc
        | Expr.Binary(BinaryOp.Or, a, b) :: rest -> orChainLeavesLoop acc (a :: b :: rest)
        | leaf :: rest -> orChainLeavesLoop (leaf :: acc) rest

    /// ORの連鎖が同じ列の等値だけなら、その値を左から順に集める。
    let private orEqualityValuesOf (tn: string) =
        function
        | Expr.Binary(BinaryOp.Eq, _, _) as e -> equalityPairOf tn e |> Option.map (fun (n, v) -> n, [ v ])
        | Expr.Binary(BinaryOp.Or, _, _) as e ->
            let pairs = orChainLeavesLoop [] [ e ] |> List.map (equalityPairOf tn)

            if pairs |> List.exists Option.isNone then
                None
            else
                let values = pairs |> List.choose id

                match values with
                | [] -> None
                | (name, _) :: tail when tail |> List.forall (fun (n, _) -> SqlName.equal n name) ->
                    Some(name, values |> List.map snd)
                | _ -> None
        | _ -> None

    /// 連言1つからINリストの候補（または同じ列のOR等値）を取り出す。
    let private inValuesCandidateOf (tn: string) =
        function
        | Expr.InList(x, values, false) ->
            match colOf tn x with
            | Some n ->
                let vs =
                    values
                    |> List.choose constantOf
                    |> List.filter (fun v -> not (SqlValue.isNull v))

                if vs.Length = values.Length && not (List.isEmpty vs) then
                    Some(n, vs)
                else
                    None
            | None -> None
        | Expr.Binary(BinaryOp.Or, _, _) as e -> orEqualityValuesOf tn e
        | _ -> None

    /// 連言からINリスト（または同じ列のOR等値）を取り出す。
    let private inValuesOf (tn: string) (predicates: Expr list) =
        predicates
        |> List.collect Predicate.splitConjuncts
        |> List.tryPick (inValuesCandidateOf tn)
        |> Option.map (fun (name, values) ->
            name,
            values
            |> List.filter (fun v -> not (SqlValue.isNull v))
            |> List.distinctBy SqlLiteral.toSqlLiteral)

    /// 複合主キーの等値前置 + 次の列のINからPkPrefixInLookupを作る。
    /// 前置列に等値が揃っているときだけ対象にする。
    let private pkPrefixInOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkNames: string list) =
        if pkNames.Length <= 1 then
            None
        else
            match inValuesOf (tn.ToLowerInvariant()) predicates with
            | Some(name, values) when
                not (List.isEmpty values)
                && values |> List.forall (scanTypeMatches b.Schema name)
                ->
                match pkNames |> List.tryFindIndex (fun pk -> SqlName.equal pk name) with
                | Some index ->
                    let prefixValues =
                        pkNames |> List.take index |> List.map (scanFindValue b predicates tn)

                    if prefixValues |> List.forall Option.isSome then
                        let prefix = prefixValues |> List.choose id

                        let keys =
                            values |> List.map (fun v -> Array.ofList (prefix @ [ v ])) |> Array.ofList

                        Some(ScanMethod.PkPrefixInLookup(List.take (index + 1) pkNames, keys))
                    else
                        None
                | None -> None
            | _ -> None

    /// 単一主キーへのIN引き候補。
    let private pkInCandidatesOf (pkNames: string list) (name: string) (keys: SqlValue array array) =
        match pkNames with
        | [ pk ] when SqlName.equal pk name -> [ ScanMethod.PkInLookup keys ]
        | _ -> []

    /// 先頭列がINの列と一致する索引の引き候補。
    let private indexInCandidatesOf (b: TableBinding) (catalog: Catalog) (name: string) (keys: SqlValue array array) =
        Catalog.indexesOf b.RealName catalog
        |> List.choose (fun i ->
            match i.Columns with
            | first :: _ when SqlName.equal first name -> Some(ScanMethod.IndexInLookup(i.IndexName, keys))
            | _ -> None)

    /// INリストの等値引き候補（主キーINと索引IN）。
    let private inLookupCandidates
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        =
        match inValuesOf (tn.ToLowerInvariant()) predicates with
        | Some(name, values) when
            not (List.isEmpty values)
            && values |> List.forall (scanTypeMatches b.Schema name)
            ->
            let keys = values |> List.map (fun v -> [| v |]) |> Array.ofList
            pkInCandidatesOf pkNames name keys @ indexInCandidatesOf b catalog name keys
        | _ -> []

    /// テーブル統計の列統計を引く。
    let private columnStatsOf (stats: TableStats) (name: string) =
        stats.Columns |> List.tryFind (fun c -> SqlName.equal c.Name name)

    /// MCVに載っている単一値の実測行数。
    let private mcvRowsOf (stats: TableStats) (indexDef: IndexDefinition) (values: SqlValue array) =
        if values.Length = 1 then
            indexDef.Columns
            |> List.tryHead
            |> Option.bind (columnStatsOf stats)
            |> Option.bind (fun column ->
                column.Mcv
                |> List.tryFind (fun (value, _) -> value = SqlLiteral.toSqlLiteral values.[0])
                |> Option.map (snd >> float))
        else
            None

    /// 索引prefix NDVからの推定行数。
    let private ndvRowsOf (stats: TableStats) (indexDef: IndexDefinition) (values: SqlValue array) (rows: float) =
        stats.Indexes
        |> List.tryFind (fun i -> SqlName.equal i.Name indexDef.IndexName)
        |> Option.bind (fun i -> i.PrefixNDV |> List.tryItem (values.Length - 1))
        |> Option.filter (fun ndv -> ndv > 0L)
        |> Option.map (fun ndv -> rows / float ndv)

    /// 索引の等値引きの推定行数（MCV → 索引prefix NDV → 既定値の順）。
    let private indexLookupRowsOfStats (stats: TableStats) (indexDef: IndexDefinition) (values: SqlValue array) =
        let rows = float stats.RowCount

        if rows <= 0.0 || values.Length = 0 then
            rows
        else
            let mcvRows = mcvRowsOf stats indexDef values
            let ndvRows = ndvRowsOf stats indexDef values rows
            let estimate = mcvRows |> Option.orElse ndvRows |> Option.defaultValue (rows / 10.0)
            max 1.0 (min rows estimate)

    /// 述語全体を適用した後の推定行数。
    let private filteredRowsOf (statsOf: string -> TableStats option) (b: TableBinding) (predicates: Expr list) =
        let rows =
            statsOf (refName b)
            |> Option.map (fun s -> float s.RowCount)
            |> Option.defaultValue 0.0

        match Predicate.joinConjuncts predicates with
        | None -> rows
        | Some predicate ->
            CostRows.estimateRowsWith statsOf (Logical.Filter(predicate, Logical.Scan(refName b, ScanMethod.SeqScan)))

    /// 走査方法1つの推定行数。
    let private scanRowsOfStats
        (statsOf: string -> TableStats option)
        (catalog: Catalog)
        (stats: TableStats)
        (b: TableBinding)
        (predicates: Expr list)
        =
        function
        | ScanMethod.PkLookup _ -> 1.0
        | ScanMethod.PkPrefixScan(columns, _) -> CostRows.pkPrefixRowsOf (float stats.RowCount) stats columns
        | ScanMethod.PkPrefixRangeScan _
        | ScanMethod.PkPrefixInLookup _ -> filteredRowsOf statsOf b predicates
        | ScanMethod.PkInLookup keys ->
            if stats.RowCount <= 0L then
                0.0
            else
                min (float stats.RowCount) (max 1.0 (float keys.Length))
        | ScanMethod.IndexInLookup(indexName, keys) ->
            match Catalog.findIndex indexName catalog with
            | Some indexDef ->
                keys
                |> Array.sumBy (fun values -> indexLookupRowsOfStats stats indexDef values)
                |> min (float stats.RowCount)
            | None ->
                if stats.RowCount <= 0L then
                    0.0
                else
                    max 1.0 (float stats.RowCount / 10.0)
        | ScanMethod.IndexLookup(indexName, values) ->
            match Catalog.findIndex indexName catalog with
            | Some indexDef -> indexLookupRowsOfStats stats indexDef values
            | None ->
                if stats.RowCount <= 0L then
                    0.0
                else
                    max 1.0 (float stats.RowCount / 10.0)
        | ScanMethod.RangeScan _
        | ScanMethod.RangeScanDesc _
        | ScanMethod.IndexRangeScan _
        | ScanMethod.IndexRangeScanDesc _ -> filteredRowsOf statsOf b predicates
        | ScanMethod.SeqScan -> float stats.RowCount

    /// 同点時の走査方法の優先順位（等値 → 範囲 → 全走査）。
    let private scanMethodRank =
        function
        | ScanMethod.PkLookup _ -> 0
        | ScanMethod.PkPrefixScan _ -> 1
        | ScanMethod.PkInLookup _ -> 1
        | ScanMethod.PkPrefixInLookup _ -> 1
        | ScanMethod.IndexLookup _ -> 1
        | ScanMethod.IndexInLookup _ -> 1
        | ScanMethod.RangeScan _
        | ScanMethod.RangeScanDesc _
        | ScanMethod.PkPrefixRangeScan _
        | ScanMethod.IndexRangeScan _
        | ScanMethod.IndexRangeScanDesc _ -> 2
        | ScanMethod.SeqScan -> 3

    /// 統計選択で比較する走査方法の候補を列挙する。
    let private candidateMethodsOf
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        =
        [
            for indexDef, values in indexEqualityCandidates b catalog predicates tn do
                yield ScanMethod.IndexLookup(indexDef.IndexName, Array.ofList values)

            for method in indexRangeCandidates b catalog predicates tn do
                yield method

            for method in inLookupCandidates b catalog predicates tn pkNames do
                yield method

            match pkPrefixOf b predicates tn pkNames with
            | Some method -> yield method
            | None -> ()

            match pkPrefixRangeOf b predicates tn pkNames with
            | Some method -> yield method
            | None -> ()

            match pkPrefixInOf b predicates tn pkNames with
            | Some method -> yield method
            | None -> ()

            match pkNames with
            | [ pk ] ->
                match pkRangeOf b predicates tn pk with
                | Some method -> yield method
                | None -> ()
            | _ -> ()
        ]

    /// 推定行数と同点時の優先順で最良の候補を選ぶ。
    let private bestMethodOf
        (statsOf: string -> TableStats option)
        (catalog: Catalog)
        (stats: TableStats)
        (b: TableBinding)
        (predicates: Expr list)
        (candidates: ScanMethod list)
        =
        candidates
        |> List.map (fun method -> method, scanRowsOfStats statsOf catalog stats b predicates method)
        |> List.sortBy (fun (method, rows) -> rows, scanMethodRank method)
        |> List.tryHead

    /// 統計に基づく走査方法の選択。
    let private chooseScanMethodWithStats
        (statsOf: string -> TableStats option)
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        (stats: TableStats)
        =
        match pkLookupOf b predicates tn pkNames with
        | Some m -> ret m
        | None ->
            let candidates = candidateMethodsOf b catalog predicates tn pkNames
            let best = bestMethodOf statsOf catalog stats b predicates candidates

            match best with
            | Some(method, rows) when rows <= 1.0 || rows * IndexLookupCostFactor < float stats.RowCount -> ret method
            | _ -> ret ScanMethod.SeqScan

    /// IN引き・主キー範囲・索引/全走査の順に選ぶ規則ベースの末尾。
    let private legacyIndexOrRangeOf
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        =
        match inLookupCandidates b catalog predicates tn pkNames with
        | method :: _ -> ret method
        | [] ->
            match pkNames with
            | [ pk ] ->
                match pkRangeOf b predicates tn pk with
                | Some m -> ret m
                | None -> ret (indexOrSeqOf b catalog predicates tn)
            | _ -> ret (indexOrSeqOf b catalog predicates tn)

    /// 統計が無いときの従来の規則ベース選択。
    let private chooseScanMethodLegacy (b: TableBinding) (catalog: Catalog) (predicates: Expr list) =
        let tn = refName b
        let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)

        match pkLookupOf b predicates tn pkNames with
        | Some m -> ret m
        | None ->
            match pkPrefixInOf b predicates tn pkNames with
            | Some m -> ret m
            | None ->
                match pkPrefixRangeOf b predicates tn pkNames with
                | Some m -> ret m
                | None ->
                    match pkPrefixOf b predicates tn pkNames with
                    | Some m -> ret m
                    | None -> legacyIndexOrRangeOf b catalog predicates tn pkNames

    /// WHEREから等価条件を探して走査方法を決める。
    /// 統計があるときは索引候補の推定行数と表の行数を比較し、
    /// 索引が十分に絞れない場合は全走査を選ぶ。
    let chooseScanMethod
        (statsOf: string -> TableStats option)
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        =
        let tn = refName b
        let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)

        match statsOf tn with
        | Some stats when stats.RowCount > 0L -> chooseScanMethodWithStats statsOf b catalog predicates tn pkNames stats
        | _ -> chooseScanMethodLegacy b catalog predicates

    /// 述語から列=リテラルを取り出す。
    let private equalityOf (tn: string) =
        function
        | Expr.Binary(BinaryOp.Eq, a, c) ->
            match colOf tn a, constantOf c with
            | Some n, Some v -> Some(n, v)
            | _ ->
                match colOf tn c, constantOf a with
                | Some n, Some v -> Some(n, v)
                | _ -> None
        | _ -> None

    /// 走査キーの位置に等値リテラルが入っているか。
    let private scanMatches (names: string list) (values: SqlValue array) (name: string) (value: SqlValue) =
        names
        |> List.tryFindIndex (SqlName.equal name)
        |> Option.exists (fun pos ->
            pos < values.Length
            && match SqlValueCompare.compareValuesV values.[pos] value with
               | DbOk 0 -> true
               | _ -> false)

    /// 走査方法が列=値を保証するか。
    let private scanImpliesOf
        (catalog: Catalog)
        (b: TableBinding)
        (method: ScanMethod)
        (name: string)
        (value: SqlValue)
        =
        match method with
        | ScanMethod.PkLookup values ->
            scanMatches (b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)) values name value
        | ScanMethod.PkPrefixScan(_, prefix) ->
            scanMatches (b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)) prefix name value
        | ScanMethod.PkPrefixRangeScan(columns, lower, _) ->
            scanMatches (List.take (max 0 (columns.Length - 1)) columns) lower name value
        | ScanMethod.PkPrefixInLookup(columns, keys) ->
            keys.Length > 0
            && scanMatches (List.take (max 0 (columns.Length - 1)) columns) keys.[0] name value
        | ScanMethod.IndexLookup(indexName, values) ->
            Catalog.findIndex indexName catalog
            |> Option.exists (fun idx -> scanMatches idx.Columns values name value)
        | _ -> false

    /// 走査キー配列の指定列の値が、すべて値の集合に含まれるか。
    let private keysWithinValues
        (names: string list)
        (keys: SqlValue array array)
        (name: string)
        (wanted: SqlValue list)
        =
        names
        |> List.tryFindIndex (SqlName.equal name)
        |> Option.exists (fun pos ->
            keys.Length > 0
            && keys
               |> Array.forall (fun key ->
                   pos < key.Length
                   && wanted
                      |> List.exists (fun v ->
                          match SqlValueCompare.compareValuesV key.[pos] v with
                          | DbOk 0 -> true
                          | _ -> false)))

    /// 走査が列の値をINリストの集合内に制限するか。
    let private scanImpliesIn
        (b: TableBinding)
        (catalog: Catalog)
        (method: ScanMethod)
        (name: string)
        (wanted: SqlValue list)
        =
        match method with
        | ScanMethod.PkInLookup keys ->
            let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)
            keysWithinValues pkNames keys name wanted
        | ScanMethod.PkPrefixInLookup(columns, keys) -> keysWithinValues columns keys name wanted
        | ScanMethod.IndexInLookup(indexName, keys) ->
            Catalog.findIndex indexName catalog
            |> Option.exists (fun idx -> keysWithinValues idx.Columns keys name wanted)
        | _ -> false

    /// 値比較が期待する関係ならtrue（比較不能ならfalse）。
    let private compareOk (expected: int -> bool) (a: SqlValue) (b: SqlValue) =
        match SqlValueCompare.compareValuesV a b with
        | DbOk c -> expected c
        | _ -> false

    /// 走査キーの指定位置が [lo, hi]（両端包含）の内側にあるか。
    /// 上限キーが無い・その位置が無いときは下限だけを検査する。
    let private withinBounds
        (lo: SqlValue)
        (hi: SqlValue)
        (lower: SqlValue array)
        (upper: SqlValue array option)
        (pos: int)
        =
        pos < lower.Length
        && compareOk (fun c -> c >= 0) lower.[pos] lo
        && upper
           |> Option.bind (fun u -> if pos < u.Length then Some u.[pos] else None)
           |> Option.exists (fun up -> compareOk (fun c -> c <= 0) up hi)

    /// 走査が列を [lo, hi]（両端包含）の内側に制限するか。
    /// 単一列の範囲走査（`RangeScan` / `IndexRangeScan`）は推定を Filter の範囲選択性に委ねるため対象外。
    let private scanImpliesBetween (method: ScanMethod) (name: string) (lo: SqlValue) (hi: SqlValue) =
        match method with
        | ScanMethod.PkPrefixRangeScan(columns, lower, upper) ->
            columns
            |> List.tryFindIndex (SqlName.equal name)
            |> Option.exists (withinBounds lo hi lower upper)
        | _ -> false

    /// 走査が列=リテラルを保証するか。
    let private impliedEqualityOf
        (catalog: Catalog)
        (b: TableBinding)
        (method: ScanMethod)
        (tn: string)
        (predicate: Expr)
        =
        equalityOf tn predicate
        |> Option.exists (fun (name, value) -> scanImpliesOf catalog b method name value)

    /// 走査が列IN(...)を保証するか（NULLは集合から外す）。
    let private impliedInOf (b: TableBinding) (catalog: Catalog) (method: ScanMethod) (tn: string) (predicate: Expr) =
        match inValuesCandidateOf tn predicate with
        | Some(name, values) ->
            let values = values |> List.filter (fun v -> not (SqlValue.isNull v))
            not (List.isEmpty values) && scanImpliesIn b catalog method name values
        | None -> false

    /// 走査が列BETWEENを保証するか。
    let private impliedBetweenOf (tn: string) (method: ScanMethod) =
        function
        | Expr.Between(x, lo, hi, false) ->
            match colOf tn x, constantOf lo, constantOf hi with
            | Some name, Some l, Some h -> scanImpliesBetween method name l h
            | _ -> false
        | _ -> false

    /// 走査方法が同じ等値条件を保証するか。
    /// `PkLookup` / `IndexLookup` が吸収済みの `col = 定数` をFilterから落とすために使う
    /// （残しても結果は変わらないが、行ごとに二重評価になる）。
    let impliedByScan (catalog: Catalog) (b: TableBinding) (method: ScanMethod) (predicate: Expr) =
        let tn = (refName b).ToLowerInvariant()

        impliedEqualityOf catalog b method tn predicate
        || impliedInOf b catalog method tn predicate
        || impliedBetweenOf tn method predicate
