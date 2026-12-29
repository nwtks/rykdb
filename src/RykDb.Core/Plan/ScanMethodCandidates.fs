// ===========================================================================
// ScanMethodCandidates — 走査方法の候補生成（索引・範囲・IN・主キーprefix）とOR/IN値抽出。
// 依存: Catalog / Expr / Predicate / ScanBounds / SqlLiteral / SqlName / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal ScanMethodCandidates =
    /// 範囲条件を持つ先頭索引列からIndexRangeScanを組み立てる。
    let private scanTryIndexRange (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        Catalog.indexesOf b.RealName catalog
        |> List.tryPick (ScanBounds.rangeScanOf b predicates tn)

    /// 範囲走査の候補をすべて返す。
    let indexRangeCandidates (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        Catalog.indexesOf b.RealName catalog
        |> List.choose (ScanBounds.rangeScanOf b predicates tn)

    /// 索引の先頭から連続する等値列の値を取る。
    let private scanEqualityPrefix (b: TableBinding) (predicates: Expr list) (tn: string) (i: IndexDefinition) =
        i.Columns
        |> List.map (ScanBounds.scanFindValue b predicates tn)
        |> List.takeWhile Option.isSome
        |> List.choose id

    /// 等値プレフィックスを持つ索引の候補をすべて返す。
    let indexEqualityCandidates (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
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
    let indexOrSeqOf (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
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
        | Expr.Binary(BinaryOp.Eq, _, _) as e -> ScanBounds.equalityPairOf tn e |> Option.map (fun (n, v) -> n, [ v ])
        | Expr.Binary(BinaryOp.Or, _, _) as e ->
            let pairs = orChainLeavesLoop [] [ e ] |> List.map (ScanBounds.equalityPairOf tn)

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
    let inValuesCandidateOf (tn: string) =
        function
        | Expr.InList(x, values, false) ->
            match ScanBounds.colOf tn x with
            | Some n ->
                let vs =
                    values
                    |> List.choose ScanBounds.constantOf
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
    let pkPrefixInOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkNames: string list) =
        if pkNames.Length <= 1 then
            None
        else
            match inValuesOf (tn.ToLowerInvariant()) predicates with
            | Some(name, values) when
                not (List.isEmpty values)
                && values |> List.forall (ScanBounds.scanTypeMatches b.Schema name)
                ->
                match pkNames |> List.tryFindIndex (fun pk -> SqlName.equal pk name) with
                | Some index ->
                    let prefixValues =
                        pkNames
                        |> List.take index
                        |> List.map (ScanBounds.scanFindValue b predicates tn)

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
    let inLookupCandidates
        (b: TableBinding)
        (catalog: Catalog)
        (predicates: Expr list)
        (tn: string)
        (pkNames: string list)
        =
        match inValuesOf (tn.ToLowerInvariant()) predicates with
        | Some(name, values) when
            not (List.isEmpty values)
            && values |> List.forall (ScanBounds.scanTypeMatches b.Schema name)
            ->
            let keys = values |> List.map (fun v -> [| v |]) |> Array.ofList
            pkInCandidatesOf pkNames name keys @ indexInCandidatesOf b catalog name keys
        | _ -> []
