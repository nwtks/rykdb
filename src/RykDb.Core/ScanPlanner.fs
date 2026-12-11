// ===========================================================================
// ScanPlanner — テーブルの束縛と走査方法の選択。
// ===========================================================================

namespace RykDb.Core

module internal ScanPlanner =
    /// テーブル参照を解決してバインディングを作る。
    let bindTable (ctx: ExecContext) (r: TableRef) =
        let realName = r.Name

        ExecContext.schemaOf realName ctx
        |> Result.map (fun schema ->
            {
                Ref = r
                RealName = realName
                Schema = schema
            })

    /// テーブル参照の解決名（別名があれば別名）。
    let refName (b: TableBinding) = defaultArg b.Ref.Alias b.RealName

    /// テーブルの出力スキーマ。
    let schemaOf (b: TableBinding) =
        Schema.ofTable b.RealName b.Ref.Alias b.Schema

    /// 主キー列の並びを返す（主キーが無ければNone）。
    let private primaryKeyOrder (t: TableSchema) =
        match TableSchema.primaryKeyColumns t |> Array.toList with
        | [] -> None
        | keys -> Some keys

    /// 索引走査の列順を返す。
    let private indexOrderOf (tableOf: string -> TableSchema option) (name: string) (indexName: string) =
        tableOf name
        |> Option.bind (fun (t: TableSchema) ->
            t.Indexes
            |> List.tryFind (fun (i: IndexSchema) -> SqlName.equal i.Name indexName)
            |> Option.map (fun i -> i.Columns))

    /// Scanノードの列順を返す。
    let private scanOrderOfScan (tableOf: string -> TableSchema option) (name: string) (method: ScanMethod) =
        match method with
        | ScanMethod.SeqScan
        | ScanMethod.RangeScan _ -> tableOf name |> Option.bind primaryKeyOrder
        | ScanMethod.IndexLookup(indexName, _)
        | ScanMethod.IndexRangeScan(indexName, _, _) -> indexOrderOf tableOf name indexName
        | ScanMethod.PkLookup _ -> Some []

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

    /// テーブル名から列定義を引く関数を作る。
    let private colOf (tn: string) =
        function
        | Expr.Column { Qualifier = Some q; Name = n } when q.ToLowerInvariant() = tn -> Some n
        | _ -> None

    /// 指定列への等値リテラルを取り出す。
    let private rangeLiteralFor (tn: string) (colName: string) (a: Expr) (b: Expr) =
        match colOf tn a, CostModel.literalOf b with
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
            match CostModel.literalOf lo, CostModel.literalOf hi with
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

    /// LIKEのprefixから上下界を取り出す。
    let private likeBoundsOf (tn: string) (colName: string) (x: Expr) (p: Expr) =
        match colOf tn x, CostModel.literalOf p with
        | Some n, Some(SqlValue.Text pattern) when SqlName.equal n colName ->
            if
                pattern.EndsWith "%"
                && not (pattern.Contains "_")
                && pattern.IndexOf "%" = pattern.Length - 1
            then
                Some(likePrefixBounds (pattern.Substring(0, pattern.Length - 1)))
            else
                None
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
            match colOf tn a, CostModel.literalOf b with
            | Some n, Some v when not (SqlValue.isNull v) -> Some(n, v)
            | _ ->
                match colOf tn b, CostModel.literalOf a with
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
    let private rangeColIndexOf (b: TableBinding) (predicates: Expr list) (tn: string) (cols: string list) =
        cols
        |> List.tryFindIndex (fun c ->
            let lo, _ = rangeBounds (tn.ToLowerInvariant()) c predicates

            match lo with
            | Some lv when scanTypeMatches b.Schema c lv -> true
            | _ -> false)

    /// 範囲スキャンの上下キーを作る。
    let private rangeKeysOf (prefixVals: SqlValue list) (lv: SqlValue) (upper: SqlValue option) =
        let lowerKey = prefixVals @ [ lv ] |> Array.ofList
        let upperKey = upper |> Option.map (fun uv -> prefixVals @ [ uv ] |> Array.ofList)
        lowerKey, upperKey

    /// 1つの索引からIndexRangeScanを作る。
    let private rangeScanOf (b: TableBinding) (predicates: Expr list) (tn: string) (i: IndexDefinition) =
        match i.Columns with
        | [] -> None
        | cols ->
            match rangeColIndexOf b predicates tn cols with
            | Some idx ->
                let rangeCol = cols.[idx]
                let lo, hi = rangeBounds (tn.ToLowerInvariant()) rangeCol predicates

                match lo with
                | Some lv when scanTypeMatches b.Schema rangeCol lv ->
                    let upper = hi |> Option.filter (fun v -> scanTypeMatches b.Schema rangeCol v)
                    let prefixCols = cols |> List.take idx
                    let prefixVals = prefixCols |> List.map (fun c -> scanFindValue b predicates tn c)

                    if prefixVals |> List.forall Option.isSome then
                        let lowerKey, upperKey = rangeKeysOf (prefixVals |> List.choose id) lv upper
                        Some(ScanMethod.IndexRangeScan(i.IndexName, lowerKey, upperKey))
                    else
                        None
                | _ -> None
            | None -> None

    /// 範囲条件を持つ先頭索引列からIndexRangeScanを組み立てる。
    let private scanTryIndexRange (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        Catalog.indexesOf b.RealName catalog
        |> List.tryPick (rangeScanOf b predicates tn)

    /// 索引の先頭から連続する等値列の値を取る。
    let private scanEqualityPrefix (b: TableBinding) (predicates: Expr list) (tn: string) (i: IndexDefinition) =
        i.Columns
        |> List.map (scanFindValue b predicates tn)
        |> List.takeWhile Option.isSome
        |> List.choose id

    /// 最長の等値プレフィックスを持つ索引を選ぶ。
    let private scanTryIndexEquality (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        Catalog.indexesOf b.RealName catalog
        |> List.choose (fun i ->
            let values = scanEqualityPrefix b predicates tn i
            if List.isEmpty values then None else Some(i, values))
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
    let private pkRangeOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkCol: string) =
        let lower, upper = rangeBounds (tn.ToLowerInvariant()) pkCol predicates

        match lower with
        | Some lv when scanTypeMatches b.Schema pkCol lv ->
            let startKey = [| lv |]

            let endKey =
                upper
                |> Option.filter (fun v -> scanTypeMatches b.Schema pkCol v)
                |> Option.map (fun v -> [| v |])

            Some(ScanMethod.RangeScan(tn, startKey, endKey))
        | _ -> None

    /// WHEREから等価条件を探して走査方法を決める。
    /// 複合主キーは全列の等値条件が揃ったときだけPkLookupにして、
    /// 複合索引は先頭から連続する等値列の範囲でIndexLookupにする。
    let chooseScanMethod (b: TableBinding) (catalog: Catalog) (predicates: Expr list) =
        let tn = refName b
        let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)

        match pkLookupOf b predicates tn pkNames with
        | Some m -> ret m
        | None ->
            if pkNames.Length = 1 then
                match pkRangeOf b predicates tn pkNames.Head with
                | Some m -> ret m
                | None -> ret (indexOrSeqOf b catalog predicates tn)
            else
                ret (indexOrSeqOf b catalog predicates tn)

    /// 述語から列=リテラルを取り出す。
    let private equalityOf (tn: string) =
        function
        | Expr.Binary(BinaryOp.Eq, a, c) ->
            match colOf tn a, CostModel.literalOf c with
            | Some n, Some v -> Some(n, v)
            | _ ->
                match colOf tn c, CostModel.literalOf a with
                | Some n, Some v -> Some(n, v)
                | _ -> None
        | _ -> None

    /// 走査キーの位置に等値リテラルが入っているか。
    let private scanMatches (names: string list) (values: SqlValue array) (name: string) (value: SqlValue) =
        names
        |> List.tryFindIndex (fun n -> SqlName.equal n name)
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
        | ScanMethod.IndexLookup(indexName, values) ->
            Catalog.findIndex indexName catalog
            |> Option.exists (fun idx -> scanMatches idx.Columns values name value)
        | _ -> false

    /// 走査方法が同じ等値条件を保証するか。
    /// `PkLookup` / `IndexLookup` が吸収済みの `col = 定数` をFilterから落とすために使う
    /// （残しても結果は変わらないが、行ごとに二重評価になる）。
    let impliedByScan (catalog: Catalog) (b: TableBinding) (method: ScanMethod) (predicate: Expr) =
        equalityOf ((refName b).ToLowerInvariant()) predicate
        |> Option.exists (fun (name, value) -> scanImpliesOf catalog b method name value)
