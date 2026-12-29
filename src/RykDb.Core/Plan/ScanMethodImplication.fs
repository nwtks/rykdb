// ===========================================================================
// ScanMethodImplication — 走査方法が保証する述語（等値・IN・BETWEEN）の含意判定。
// 依存: Catalog / Expr / Logical / ScanBounds / ScanMethodCandidates / SqlName / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal ScanMethodImplication =
    /// 述語から列=リテラルを取り出す。
    let private equalityOf (tn: string) =
        function
        | Expr.Binary(BinaryOp.Eq, a, c) ->
            match ScanBounds.colOf tn a, ScanBounds.constantOf c with
            | Some n, Some v -> Some(n, v)
            | _ ->
                match ScanBounds.colOf tn c, ScanBounds.constantOf a with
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
        match ScanMethodCandidates.inValuesCandidateOf tn predicate with
        | Some(name, values) ->
            let values = values |> List.filter (fun v -> not (SqlValue.isNull v))
            not (List.isEmpty values) && scanImpliesIn b catalog method name values
        | None -> false

    /// 走査が列BETWEENを保証するか。
    let private impliedBetweenOf (tn: string) (method: ScanMethod) =
        function
        | Expr.Between(x, lo, hi, false) ->
            match ScanBounds.colOf tn x, ScanBounds.constantOf lo, ScanBounds.constantOf hi with
            | Some name, Some l, Some h -> scanImpliesBetween method name l h
            | _ -> false
        | _ -> false

    /// 走査方法が同じ等値条件を保証するか。
    /// `PkLookup` / `IndexLookup` が吸収済みの `col = 定数` をFilterから落とすために使う
    /// （残しても結果は変わらないが、行ごとに二重評価になる）。
    let impliedByScan (catalog: Catalog) (b: TableBinding) (method: ScanMethod) (predicate: Expr) =
        let tn = (ScanBounds.refName b).ToLowerInvariant()

        impliedEqualityOf catalog b method tn predicate
        || impliedInOf b catalog method tn predicate
        || impliedBetweenOf tn method predicate
