// ===========================================================================
// ScanPlanner — テーブルの束縛と走査方法の選択。
// ===========================================================================

namespace RykDb.Core

module internal ScanPlanner =
    /// 索引引きの行数見積りに掛ける係数。
    /// 非被覆索引はヒット行ごとに主キーlookupが必要なので、
    /// 行数が表の1/4を超えるなら全走査を優先する（保守的な既定値）。
    [<Literal>]
    let private IndexLookupCostFactor = 4.0

    /// テーブル参照を解決してバインディングを作る。
    let bindTable (ctx: ExecContext) (r: TableRef) =
        let realName = r.Name

        ExecContext.schemaOf realName ctx
        |> Result.map (fun schema ->
            let schema =
                { schema with
                    Indexes = Catalog.indexSchemasOf realName ctx.Catalog
                }

            {
                Ref = r
                RealName = realName
                Schema = schema
            })

    /// テーブル参照の解決名（別名があれば別名）。
    let refName (b: TableBinding) = defaultArg b.Ref.Alias b.RealName

    /// 列参照を含まない定数式を評価する。
    /// `1 + 1` や `CAST(1 AS INTEGER)` のような式も走査条件に使えるようにする。
    let private constantOf (e: Expr) =
        match CostModel.literalOf e with
        | Some v -> Some v
        | None when List.isEmpty (Expr.columnRefs e) && not (Expr.hasAnySubquery e) ->
            match Eval.eval Schema.Empty [||] e with
            | Ok v -> Some v
            | Error _ -> None
        | _ -> None

    /// テーブルの出力スキーマ。
    let schemaOf (b: TableBinding) =
        Schema.ofTable b.RealName b.Ref.Alias b.Schema

    /// 主キー列の並びを返す（主キーが無ければNone）。
    let private primaryKeyOrder (t: TableSchema) =
        match TableSchema.primaryKeyColumns t |> Array.toList with
        | [] -> None
        | keys -> Some keys

    /// 索引走査が返す列順。一意索引は索引列そのまま、非一意索引は同じキー内の順序を
    /// 決める主キー列を末尾に補う（LSMのキーは索引列 + 主キー列のバイト順）。
    let private orderColumnsOf (columns: string list) (unique: bool) (pkNames: string list) =
        if unique then
            columns
        else
            let missing =
                pkNames
                |> List.filter (fun name -> columns |> List.forall (fun c -> not (SqlName.equal c name)))

            columns @ missing

    /// 索引スキーマの走査順。
    let private indexOrderColumns (pkNames: string list) (idx: IndexSchema) =
        orderColumnsOf idx.Columns idx.Unique pkNames

    /// 索引定義（カタログ）の走査順。
    let private indexDefOrderColumns (pkNames: string list) (idx: IndexDefinition) =
        orderColumnsOf idx.Columns idx.Unique pkNames

    /// 索引走査の列順を返す。
    let private indexOrderOf (tableOf: string -> TableSchema option) (name: string) (indexName: string) =
        tableOf name
        |> Option.bind (fun (t: TableSchema) ->
            t.Indexes
            |> List.tryFind (fun (i: IndexSchema) -> SqlName.equal i.Name indexName)
            |> Option.map (indexOrderColumns (TableSchema.primaryKeyColumns t |> Array.toList)))

    /// Scanノードの列順を返す。
    let private scanOrderOfScan (tableOf: string -> TableSchema option) (name: string) (method: ScanMethod) =
        match method with
        | ScanMethod.SeqScan
        | ScanMethod.RangeScan _
        | ScanMethod.PkPrefixScan _
        | ScanMethod.PkPrefixRangeScan _ -> tableOf name |> Option.bind primaryKeyOrder
        | ScanMethod.IndexLookup(indexName, _)
        | ScanMethod.IndexRangeScan(indexName, _, _) -> indexOrderOf tableOf name indexName
        | ScanMethod.PkLookup _ -> Some []
        | ScanMethod.RangeScanDesc _
        | ScanMethod.IndexRangeScanDesc _ -> None
        | ScanMethod.PkInLookup _
        | ScanMethod.PkPrefixInLookup _
        | ScanMethod.IndexInLookup _ -> None

    /// 走査結果が昇順で並ぶ列名（主キー / 索引の列）。
    /// 単一行しか返さない走査は空リスト（任意の順序でよい）。
    /// 並び順が保証されない木はNone。
    /// <remarks>
    /// マージ結合は「両入力が結合キーで昇順」の場合にだけ使える。
    /// LSMの走査はキーのバイト順 = 主キー / 索引列のSQL順なので、主キー走査・索引走査はこの並びを返す。
    /// `Filter` / `Limit` は順序を変えない。
    /// </remarks>
    [<TailCall>]
    let rec scanOrder (tableOf: string -> TableSchema option) =
        function
        | Logical.Scan(name, method) -> scanOrderOfScan tableOf name method
        | Logical.Filter(_, child)
        | Logical.Limit(_, _, child) -> scanOrder tableOf child
        | Logical.Values _ -> Some []
        | _ -> None

    /// 逆順走査が保証するキー降順の列名。`RangeScanDesc` 以外はNone。
    [<TailCall>]
    let rec scanOrderDesc (tableOf: string -> TableSchema option) =
        function
        | Logical.Scan(name, ScanMethod.RangeScanDesc _) -> tableOf name |> Option.bind primaryKeyOrder
        | Logical.Scan(name, ScanMethod.IndexRangeScanDesc(indexName, _, _)) -> indexOrderOf tableOf name indexName
        | Logical.Filter(_, child)
        | Logical.Limit(_, _, child) -> scanOrderDesc tableOf child
        | _ -> None

    /// テーブル名から列定義を引く関数を作る。
    let private colOf (tn: string) =
        function
        | Expr.Column { Qualifier = Some q; Name = n } when q.ToLowerInvariant() = tn -> Some n
        | _ -> None

    /// 指定列への等値リテラルを取り出す。
    let private rangeLiteralFor (tn: string) (colName: string) (a: Expr) (b: Expr) =
        match colOf tn a, constantOf b with
        | Some n, Some v when SqlName.equal n colName -> Some v
        | _ -> None

    /// 比較演算子から列の上下界の候補を求める（`Gt`/`Ge` は左辺、`Lt`/`Le` は右辺が列）。
    let private comparisonBounds (tn: string) (colName: string) (op: BinaryOp) (a: Expr) (b: Expr) =
        match op with
        | BinaryOp.Gt
        | BinaryOp.Ge -> rangeLiteralFor tn colName a b, rangeLiteralFor tn colName b a
        | _ -> rangeLiteralFor tn colName b a, rangeLiteralFor tn colName a b

    /// BETWEENから上下界を取り出す。
    let private betweenBoundsOf (tn: string) (colName: string) (x: Expr) (lo: Expr) (hi: Expr) =
        match colOf tn x with
        | Some n when SqlName.equal n colName ->
            match constantOf lo, constantOf hi with
            | Some lv, Some hv -> Some(Some lv, Some hv)
            | _ -> None
        | _ -> None

    /// LIKE prefixの上限文字列を作る。
    let private likeUpperOf (prefix: string) =
        if prefix = "" then
            None
        else
            let lastChar = prefix.[prefix.Length - 1]

            if int lastChar < 0xFFFF then
                Some(SqlValue.Text(prefix.Substring(0, prefix.Length - 1) + string (char (int lastChar + 1))))
            else
                None

    /// `LIKE 'prefix%'` のprefixから索引範囲の上下界を作る。
    let private likePrefixBounds (prefix: string) =
        Some(SqlValue.Text prefix), likeUpperOf prefix

    /// LIKEパターンの先頭から、最初のワイルドカード（`%` / `_`）までを取り出す。
    /// ワイルドカードが無ければパターン全体（`LIKE`は等値と同じ）。
    let private likeLiteralPrefixOf (pattern: string) =
        let stop =
            pattern
            |> Seq.tryFindIndex (fun c -> c = '%' || c = '_')
            |> Option.defaultValue pattern.Length

        pattern.Substring(0, stop)

    /// LIKEのprefixから上下界を取り出す。
    /// 途中にワイルドカードがあっても、その手前までは索引範囲で絞れる。
    let private likeBoundsOf (tn: string) (colName: string) (x: Expr) (p: Expr) =
        match colOf tn x, constantOf p with
        | Some n, Some(SqlValue.Text pattern) when SqlName.equal n colName ->
            let prefix = likeLiteralPrefixOf pattern
            if prefix = "" then None else Some(likePrefixBounds prefix)
        | _ -> None

    /// 連言1つから上下界の更新候補を求める（無関係な述語はNone）。
    let private updateRangeBounds (tn: string) (colName: string) =
        function
        | Expr.Binary(BinaryOp.Gt | BinaryOp.Ge | BinaryOp.Lt | BinaryOp.Le as op, a, b) ->
            Some(comparisonBounds tn colName op a b)
        | Expr.Between(x, lo, hi, false) -> betweenBoundsOf tn colName x lo hi
        | Expr.Like(x, p, false, None) -> likeBoundsOf tn colName x p
        | _ -> None

    /// 既に見つかった値を優先する。
    let private pickFirst (found: 'a option) (current: 'a option) =
        match found with
        | Some v -> Some v
        | None -> current

    /// 連言を走査して列の上下界を畳み込む。
    [<TailCall>]
    let rec private accumulateRangeBounds
        (tn: string)
        (colName: string)
        (lower: SqlValue option)
        (upper: SqlValue option)
        =
        function
        | [] -> lower, upper
        | e :: tail ->
            match updateRangeBounds tn colName e with
            | Some(lo, up) -> accumulateRangeBounds tn colName (pickFirst lo lower) (pickFirst up upper) tail
            | None -> accumulateRangeBounds tn colName lower upper tail

    /// 範囲比較から索引走査の境界を作る。
    let private rangeBounds (tn: string) (colName: string) (predicates: Expr list) =
        predicates
        |> List.collect Predicate.splitConjuncts
        |> accumulateRangeBounds tn colName None None

    /// 等値連言から(列名, 値)を取り出す。
    let private equalityPairOf (tn: string) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match colOf tn a, constantOf b with
            | Some n, Some v when not (SqlValue.isNull v) -> Some(n, v)
            | _ ->
                match colOf tn b, constantOf a with
                | Some n, Some v when not (SqlValue.isNull v) -> Some(n, v)
                | _ -> None
        | _ -> None

    /// WHEREから指定テーブルの等値条件を列挙する。
    let private scanEqualitiesOf (tn: string) (predicates: Expr list) =
        predicates
        |> List.collect Predicate.splitConjuncts
        |> List.choose (equalityPairOf tn)

    /// リテラルの型が列の宣言型と合うか。
    let private scanTypeMatches (schema: TableSchema) (colName: string) (value: SqlValue) =
        match SqlValueCompare.dataType value with
        | Ok t ->
            schema.Columns
            |> List.exists (fun c -> SqlName.equal c.Name colName && c.DataType = t)
        | Error _ -> false

    /// 指定列へ束縛できる等値リテラルを探す。
    let private scanFindValue (b: TableBinding) (predicates: Expr list) (tn: string) (colName: string) =
        scanEqualitiesOf (tn.ToLowerInvariant()) predicates
        |> List.tryPick (fun (n, v) ->
            if SqlName.equal n colName && scanTypeMatches b.Schema n v then
                Some v
            else
                None)

    /// 範囲条件を持つ先頭索引列の位置を引く。
    /// 下限・上限のどちらか一方だけでも範囲走査の候補にする。
    let private rangeColIndexOf (b: TableBinding) (predicates: Expr list) (tn: string) (cols: string list) =
        cols
        |> List.tryFindIndex (fun c ->
            let lo, hi = rangeBounds (tn.ToLowerInvariant()) c predicates

            lo |> Option.exists (scanTypeMatches b.Schema c)
            || hi |> Option.exists (scanTypeMatches b.Schema c))

    /// 範囲列より前の等値前置と上下界から索引キーを作る。
    /// 前置が揃わないときだけNone。
    let private indexRangeKeyOf
        (b: TableBinding)
        (predicates: Expr list)
        (tn: string)
        (cols: string list)
        (idx: int)
        (lower: SqlValue option)
        (upper: SqlValue option)
        =
        let prefixCols = cols |> List.take idx
        let prefixVals = prefixCols |> List.map (fun c -> scanFindValue b predicates tn c)

        if prefixVals |> List.forall Option.isSome then
            let prefix = prefixVals |> List.choose id

            let lowerKey =
                lower
                |> Option.map (fun lv -> prefix @ [ lv ])
                |> Option.defaultValue prefix
                |> Array.ofList

            let upperKey = upper |> Option.map (fun uv -> prefix @ [ uv ] |> Array.ofList)
            Some(lowerKey, upperKey)
        else
            None

    /// 1つの索引からIndexRangeScanを作る。
    /// 下限が無い（上限だけの）範囲は、索引の先頭から上限までを走査する。
    let private rangeScanOf (b: TableBinding) (predicates: Expr list) (tn: string) (i: IndexDefinition) =
        match i.Columns with
        | [] -> None
        | cols ->
            match rangeColIndexOf b predicates tn cols with
            | Some idx ->
                let rangeCol = cols.[idx]
                let lo, hi = rangeBounds (tn.ToLowerInvariant()) rangeCol predicates
                let lower = lo |> Option.filter (fun v -> scanTypeMatches b.Schema rangeCol v)
                let upper = hi |> Option.filter (fun v -> scanTypeMatches b.Schema rangeCol v)

                if lower.IsNone && upper.IsNone then
                    None
                else
                    indexRangeKeyOf b predicates tn cols idx lower upper
                    |> Option.map (fun (lowerKey, upperKey) ->
                        ScanMethod.IndexRangeScan(i.IndexName, lowerKey, upperKey))
            | None -> None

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

    /// 主キー全列の等値からPkLookupを作る。
    let private pkLookupOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkNames: string list) =
        let pkValues = pkNames |> List.map (scanFindValue b predicates tn)

        if not pkNames.IsEmpty && pkValues |> List.forall Option.isSome then
            Some(ScanMethod.PkLookup(pkValues |> List.choose id |> Array.ofList))
        else
            None

    /// 単一主キーの範囲からRangeScanを作る。
    /// 下限が無い（上限だけの）範囲は先頭から上限までを走査する。
    let private pkRangeOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkCol: string) =
        let lower, upper = rangeBounds (tn.ToLowerInvariant()) pkCol predicates
        let lower = lower |> Option.filter (fun v -> scanTypeMatches b.Schema pkCol v)
        let upper = upper |> Option.filter (fun v -> scanTypeMatches b.Schema pkCol v)

        if lower.IsNone && upper.IsNone then
            None
        else
            let startKey = lower |> Option.map (fun v -> [| v |]) |> Option.defaultValue [||]
            let endKey = upper |> Option.map (fun v -> [| v |])
            Some(ScanMethod.RangeScan(tn, startKey, endKey))

    /// 複合主キーの先頭から連続する等値の値を取る。
    let private pkPrefixValuesOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkNames: string list) =
        pkNames
        |> List.map (scanFindValue b predicates tn)
        |> List.takeWhile Option.isSome
        |> List.choose id

    /// 複合主キーの前置等値からPkPrefixScanを作る。
    /// 全列が揃っている場合は呼び出し側が先にPkLookupにする。
    let private pkPrefixOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkNames: string list) =
        if pkNames.Length <= 1 then
            None
        else
            let prefix = pkPrefixValuesOf b predicates tn pkNames

            if List.isEmpty prefix then
                None
            else
                Some(ScanMethod.PkPrefixScan(List.take prefix.Length pkNames, Array.ofList prefix))

    /// 複合主キーの等値前置 + 次の列の範囲からPkPrefixRangeScanを作る。
    /// 範囲の両端は包含で走査し、`<` / `>` の厳密さは上の Filter が担う。
    let private pkPrefixRangeOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkNames: string list) =
        if pkNames.Length <= 1 then
            None
        else
            let prefix = pkPrefixValuesOf b predicates tn pkNames

            if prefix.Length >= pkNames.Length then
                None
            else
                let rangeCol = pkNames.[prefix.Length]
                let lo, hi = rangeBounds (tn.ToLowerInvariant()) rangeCol predicates
                let lo = lo |> Option.filter (fun v -> scanTypeMatches b.Schema rangeCol v)
                let hi = hi |> Option.filter (fun v -> scanTypeMatches b.Schema rangeCol v)

                if lo.IsNone && hi.IsNone then
                    None
                else
                    let lower =
                        (lo |> Option.map (fun v -> prefix @ [ v ]) |> Option.defaultValue prefix)
                        |> Array.ofList

                    let upper =
                        match hi with
                        | Some v -> Some(prefix @ [ v ] |> Array.ofList)
                        | None when not (List.isEmpty prefix) -> Some(Array.ofList prefix)
                        | None -> None

                    Some(ScanMethod.PkPrefixRangeScan(List.take (prefix.Length + 1) pkNames, lower, upper))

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
        if pkNames.Length = 1 && SqlName.equal pkNames.Head name then
            [ ScanMethod.PkInLookup keys ]
        else
            []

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
            CostModel.estimateRowsWith statsOf (Logical.Filter(predicate, Logical.Scan(refName b, ScanMethod.SeqScan)))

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
        | ScanMethod.PkPrefixScan(columns, _) -> CostModel.pkPrefixRowsOf (float stats.RowCount) stats columns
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

            if pkNames.Length = 1 then
                match pkRangeOf b predicates tn pkNames.Head with
                | Some method -> yield method
                | None -> ()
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
            if pkNames.Length = 1 then
                match pkRangeOf b predicates tn pkNames.Head with
                | Some m -> ret m
                | None -> ret (indexOrSeqOf b catalog predicates tn)
            else
                ret (indexOrSeqOf b catalog predicates tn)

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

    /// 列名の並びが索引/主キーの先頭と一致するか。
    let private prefixMatches (wanted: string list) (columns: string list) =
        List.length columns >= List.length wanted
        && List.forall2 (fun w c -> SqlName.equal w c) wanted (List.truncate wanted.Length columns)

    /// 先頭列から順にWHEREの等値・範囲を辿り、走査の (下限, 上限) キーを左から積み上げる（末尾再帰）。
    /// 等値が続く限り両方のキーを伸ばし、範囲に当たったら上限と下限をそれぞれ採用する。
    /// 昇順は下限から、降順は上限から読むので、両方向で同じキーを使う。
    [<TailCall>]
    let rec private orderedKeysLoop
        (lowers: SqlValue list)
        (uppers: SqlValue list)
        (b: TableBinding)
        (predicates: Expr list)
        (tn: string)
        =
        function
        | [] ->
            let toKey xs =
                if List.isEmpty xs then
                    None
                else
                    Some(List.rev xs |> Array.ofList)

            toKey lowers, toKey uppers
        | c :: rest ->
            match scanFindValue b predicates tn c with
            | Some v -> orderedKeysLoop (v :: lowers) (v :: uppers) b predicates tn rest
            | None ->
                let lo, hi = rangeBounds (tn.ToLowerInvariant()) c predicates
                let lo = lo |> Option.filter (fun v -> scanTypeMatches b.Schema c v)
                let hi = hi |> Option.filter (fun v -> scanTypeMatches b.Schema c v)

                let lowers =
                    lo
                    |> Option.map (fun v -> List.rev (v :: lowers))
                    |> Option.defaultValue (List.rev lowers)

                let uppers =
                    hi
                    |> Option.map (fun v -> List.rev (v :: uppers))
                    |> Option.defaultValue (List.rev uppers)

                let toKey xs =
                    if List.isEmpty xs then None else Some(Array.ofList xs)

                toKey lowers, toKey uppers

    /// 先頭列から順にWHEREの等値・範囲を辿り、走査の下限・上限キーを作る。
    /// 先頭列に条件が無ければどちらもNone（全件を読む）。
    let private orderedKeysOf = orderedKeysLoop [] []

    /// ORDER BYを満たす索引範囲走査（昇順）を選ぶ。
    let private orderedIndexScanOf
        (catalog: Catalog)
        (b: TableBinding)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        (orderNames: string list)
        =
        Catalog.indexesOf b.RealName catalog
        |> List.filter (fun index -> prefixMatches orderNames (indexDefOrderColumns pkNames index))
        |> List.sortByDescending (fun index -> List.length (indexDefOrderColumns pkNames index))
        |> List.tryHead
        |> Option.map (fun index ->
            let lower, upper =
                orderedKeysOf b predicates tn (indexDefOrderColumns pkNames index)

            ScanMethod.IndexRangeScan(index.IndexName, Option.defaultValue [||] lower, upper))

    /// ORDER BYを満たす全走査（主キー範囲または索引範囲）を選ぶ。
    /// LIMIT付きのORDER BYで、先頭から必要な行だけを読むために使う。
    /// WHEREの等値/範囲があれば走査の境界として引き継ぎ、不要な行を読まない。
    let chooseOrderedScan (catalog: Catalog) (b: TableBinding) (predicates: Expr list) (orderNames: string list) =
        if List.isEmpty orderNames then
            None
        else
            let tn = refName b
            let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)

            if not (List.isEmpty pkNames) && prefixMatches orderNames pkNames then
                let lower, upper = orderedKeysOf b predicates tn pkNames
                Some(ScanMethod.RangeScan(tn, Option.defaultValue [||] lower, upper))
            else
                orderedIndexScanOf catalog b predicates tn pkNames orderNames

    /// ORDER BYを満たす索引範囲走査（降順）を選ぶ。
    let private orderedIndexScanDescOf
        (catalog: Catalog)
        (b: TableBinding)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        (orderNames: string list)
        =
        Catalog.indexSchemasOf b.RealName catalog
        |> List.tryPick (fun idx ->
            let columns = indexOrderColumns pkNames idx

            if prefixMatches orderNames columns then
                let lower, upper = orderedKeysOf b predicates tn columns
                Some(ScanMethod.IndexRangeScanDesc(idx.Name, lower, upper))
            else
                None)

    /// ORDER BYを満たす逆順走査（主キーまたは索引）を選ぶ。
    /// WHEREの上限があればその位置から読み始める。
    let chooseOrderedScanDesc (catalog: Catalog) (b: TableBinding) (predicates: Expr list) (orderNames: string list) =
        if List.isEmpty orderNames then
            None
        else
            let tn = refName b
            let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)

            if not (List.isEmpty pkNames) && prefixMatches orderNames pkNames then
                let lower, upper = orderedKeysOf b predicates tn pkNames
                Some(ScanMethod.RangeScanDesc(tn, lower, upper))
            else
                orderedIndexScanDescOf catalog b predicates tn pkNames orderNames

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
