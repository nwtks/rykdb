// ===========================================================================
// ScanBounds — 述語から走査境界・索引キー・主キー範囲・走査順を抽出する。
// 依存: CostModel / Eval / Expr / Predicate / ScanMethod / Schema / SqlName / SqlValue / SqlValueCompare / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal ScanBounds =
    /// テーブル参照の解決名（別名があれば別名）。
    let refName (b: TableBinding) = defaultArg b.Ref.Alias b.RealName

    /// 列参照を含まない定数式を評価する。
    /// `1 + 1` や `CAST(1 AS INTEGER)` のような式も走査条件に使えるようにする。
    let constantOf (e: Expr) =
        match CostModel.literalOf e with
        | Some v -> Some v
        | None when List.isEmpty (Expr.columnRefs e) && not (Expr.hasAnySubquery e) ->
            match Eval.eval Schema.Empty [||] e with
            | Ok v -> Some v
            | Error _ -> None
        | _ -> None

    /// 主キー列の並びを返す（主キーが無ければNone）。
    let primaryKeyOrder (t: TableSchema) =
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
    let indexOrderColumns (pkNames: string list) (idx: IndexSchema) =
        orderColumnsOf idx.Columns idx.Unique pkNames

    /// 索引定義（カタログ）の走査順。
    let indexDefOrderColumns (pkNames: string list) (idx: IndexDefinition) =
        orderColumnsOf idx.Columns idx.Unique pkNames

    /// 索引走査の列順を返す。
    let indexOrderOf (tableOf: string -> TableSchema option) (name: string) (indexName: string) =
        tableOf name
        |> Option.bind (fun (t: TableSchema) ->
            t.Indexes
            |> List.tryFind (fun (i: IndexSchema) -> SqlName.equal i.Name indexName)
            |> Option.map (indexOrderColumns (TableSchema.primaryKeyColumns t |> Array.toList)))

    /// Scanノードの列順を返す。
    let scanOrderOfScan (tableOf: string -> TableSchema option) (name: string) (method: ScanMethod) =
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

    /// テーブル名から列定義を引く関数を作る。
    let colOf (tn: string) =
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
    let equalityPairOf (tn: string) =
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
    let scanTypeMatches (schema: TableSchema) (colName: string) (value: SqlValue) =
        match SqlValueCompare.dataType value with
        | Ok t ->
            schema.Columns
            |> List.exists (fun c -> SqlName.equal c.Name colName && c.DataType = t)
        | Error _ -> false

    /// 指定列へ束縛できる等値リテラルを探す。
    let scanFindValue (b: TableBinding) (predicates: Expr list) (tn: string) (colName: string) =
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
    let rangeScanOf (b: TableBinding) (predicates: Expr list) (tn: string) (i: IndexDefinition) =
        match i.Columns with
        | [] -> None
        | cols ->
            rangeColIndexOf b predicates tn cols
            |> Option.bind (fun idx ->
                let rangeCol = cols.[idx]
                let lo, hi = rangeBounds (tn.ToLowerInvariant()) rangeCol predicates
                let lower = lo |> Option.filter (fun v -> scanTypeMatches b.Schema rangeCol v)
                let upper = hi |> Option.filter (fun v -> scanTypeMatches b.Schema rangeCol v)

                if lower.IsNone && upper.IsNone then
                    None
                else
                    indexRangeKeyOf b predicates tn cols idx lower upper
                    |> Option.map (fun (lowerKey, upperKey) ->
                        ScanMethod.IndexRangeScan(i.IndexName, lowerKey, upperKey)))

    /// 主キー全列の等値からPkLookupを作る。
    let pkLookupOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkNames: string list) =
        let pkValues = pkNames |> List.map (scanFindValue b predicates tn)

        if not pkNames.IsEmpty && pkValues |> List.forall Option.isSome then
            Some(ScanMethod.PkLookup(pkValues |> List.choose id |> Array.ofList))
        else
            None

    /// 単一主キーの範囲からRangeScanを作る。
    /// 下限が無い（上限だけの）範囲は先頭から上限までを走査する。
    let pkRangeOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkCol: string) =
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
    let pkPrefixOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkNames: string list) =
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
    let pkPrefixRangeOf (b: TableBinding) (predicates: Expr list) (tn: string) (pkNames: string list) =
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
                        lo
                        |> Option.map (fun v -> prefix @ [ v ])
                        |> Option.defaultValue prefix
                        |> Array.ofList

                    let upper =
                        match hi with
                        | Some v -> Some(prefix @ [ v ] |> Array.ofList)
                        | None when not (List.isEmpty prefix) -> Some(Array.ofList prefix)
                        | None -> None

                    Some(ScanMethod.PkPrefixRangeScan(List.take (prefix.Length + 1) pkNames, lower, upper))

    /// 列名の並びが索引/主キーの先頭と一致するか。
    let prefixMatches (wanted: string list) (columns: string list) =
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
    let orderedKeysOf = orderedKeysLoop [] []
