// ===========================================================================
// Analyzer — 結合アルゴリズムと走査方法の選択。
// ===========================================================================

namespace RykDb.Core

module internal Analyzer =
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

    /// 走査結果が昇順で並ぶ列名（主キー / 索引の列）。
    /// 単一行しか返さない走査は空リスト（任意の順序でよい）。
    /// 並び順が保証されない木は None。
    /// <remarks>
    /// マージ結合は「両入力が結合キーで昇順」の場合にだけ使える。
    /// LSM の走査はキーのバイト順 = 主キー / 索引列の SQL 順なので、主キー走査・索引走査はこの並びを返す。
    /// `Filter` / `Limit` は順序を変えない。
    /// </remarks>
    /// 主キー列の並びを返す（主キーが無ければ None）。
    let private primaryKeyOrder (t: TableSchema) =
        match TableSchema.primaryKeyColumns t |> Array.toList with
        | [] -> None
        | keys -> Some keys

    /// 走査順が保証される列名を木から辿る。
    [<TailCall>]
    let rec private scanOrderLoop (tableOf: string -> TableSchema option) =
        function
        | Logical.Scan(name, ScanMethod.SeqScan)
        | Logical.Scan(name, ScanMethod.RangeScan _) -> tableOf name |> Option.bind primaryKeyOrder
        | Logical.Scan(name, ScanMethod.IndexLookup(indexName, _))
        | Logical.Scan(name, ScanMethod.IndexRangeScan(indexName, _, _)) ->
            tableOf name
            |> Option.bind (fun (t: TableSchema) ->
                t.Indexes
                |> List.tryFind (fun (i: IndexSchema) -> Catalog.eqName i.Name indexName)
                |> Option.map (fun i -> i.Columns))
        | Logical.Scan(_, ScanMethod.PkLookup _) -> Some []
        | Logical.Filter(_, child)
        | Logical.Limit(_, _, child) -> scanOrderLoop tableOf child
        | Logical.Values _ -> Some []
        | _ -> None

    /// 走査が出力する列順（昇順）。
    /// 順序を保証できなければ None。
    let scanOrder (tableOf: string -> TableSchema option) = scanOrderLoop tableOf

    /// 列名を未使用の結合キー位置へ順に対応付ける。
    [<TailCall>]
    let rec private alignJoinKeysPick (schema: Schema) (indices: int array) (used: int list) (acc: int list) =
        function
        | [] -> Some(List.rev acc)
        | n :: rest ->
            let hit =
                indices
                |> Array.indexed
                |> Array.tryFind (fun (_, i) -> not (List.contains i used) && SqlName.equal schema.Columns.[i].Name n)

            match hit with
            | Some(_, i) -> alignJoinKeysPick schema indices (i :: used) (i :: acc) rest
            | None -> None

    /// 対応付いた列位置を配列へ整える。
    let private alignJoinKeysReorder (schema: Schema) (indices: int array) =
        alignJoinKeysPick schema indices [] [] >> Option.map List.toArray

    /// Filter を剥がしながら Scan と述語を探す。
    [<TailCall>]
    let rec private unwrapScanPreds (preds: Expr list) =
        function
        | Logical.Scan(name, method) -> Some(name, method, preds)
        | Logical.Filter(p, child) -> unwrapScanPreds (p :: preds) child
        | _ -> None

    /// 右部分木の `Scan`（`Filter` を重ねてもよい）から、走査名・走査方法・residual の述語を返す。
    /// インデックス入れ子ループは右部分木を実行しないため、`Filter` の述語は residual として結合時に評価する
    /// （捨てると WHERE の pushdown が消えて結果が変わる）。
    let private scanOfRight = unwrapScanPreds []

    /// 右部分木を索引で引ける形か（`Scan` か `Filter` の連なり）。
    /// インデックス入れ子ループは右部分木を実行しないため、`Filter` は residual に回して評価する。
    /// 結合順のコスト見積りが実行時と同じ条件で INL を選ぶために使う。
    let canScanJoinRight = scanOfRight >> Option.isSome

    /// 走査名で修飾した列参照を作る。
    let private absorbedColumn (rightName: string) (name: string) =
        Expr.Column
            {
                Qualifier = Some rightName
                Name = name
            }

    /// 吸収済み等値の述語を再構成する。
    let private absorbedEquality (rightName: string) (name: string) (value: SqlValue) =
        Expr.Binary(BinaryOp.Eq, absorbedColumn rightName name, Expr.Value value)

    /// 走査方法が吸収した等値述語を `Expr` に再構成する。
    /// `Analyzer.impliedByScan` は `PkLookup` / `IndexLookup` が保証する等値を`Filter` から除くため、
    /// INL では residual に戻さないと結果が変わる。
    /// 索引が見つからない・値の数が合わないなど再構成できないときは None を返し、INL にしない。
    let private absorbedPredicates (rightTable: TableSchema) (rightName: string) =
        function
        | ScanMethod.PkLookup values ->
            let pkNames =
                rightTable.PrimaryKey
                |> List.choose (fun i -> rightTable.Columns |> List.tryItem i |> Option.map _.Name)

            if pkNames.Length = values.Length then
                Some(List.map2 (absorbedEquality rightName) pkNames (List.ofArray values))
            else
                None
        | ScanMethod.IndexLookup(indexName, values) ->
            rightTable.Indexes
            |> List.tryFind (fun i -> Catalog.eqName i.Name indexName)
            |> Option.bind (fun idx ->
                if values.Length <= idx.Columns.Length then
                    Some(
                        List.map2
                            (absorbedEquality rightName)
                            (List.truncate values.Length idx.Columns)
                            (List.ofArray values)
                    )
                else
                    None)
        | _ -> Some []

    /// 列参照がスキーマ列に一致するか。
    let private joinRefMatches (r: ColumnRef) (c: OutputColumn) =
        match r.Qualifier with
        | Some q ->
            SqlName.equal c.Name r.Name
            && match c.Qualifier with
               | Some cq -> SqlName.equal cq q
               | None -> false
        | None -> SqlName.equal c.Name r.Name

    /// 列参照が一意に指す列位置を返す。
    let private joinColumnIndex (schema: Schema) (expr: Expr) =
        match Schema.tryAsColumnRef expr with
        | None -> None
        | Some r ->
            let hits =
                schema.Columns
                |> Array.indexed
                |> Array.filter (fun (_, c) -> joinRefMatches r c)

            match hits with
            | [| i, _ |] -> Some i
            | _ -> None

    /// 左右の列参照を結合キー位置の対にする。
    /// `mixed` が false なら型が一致するときだけ、true なら比較できる型ならキーにする。
    let private joinTryPairWith (mixed: bool) (leftSchema: Schema) (rightSchema: Schema) (l: Expr, r: Expr) =
        match joinColumnIndex leftSchema l, joinColumnIndex rightSchema r with
        | Some li, Some ri ->
            match leftSchema.Columns.[li].DataType, rightSchema.Columns.[ri].DataType with
            | Some lt, Some rt when (if mixed then SqlValue.typesComparable lt rt else lt = rt) -> Some(li, ri)
            | _ -> None
        | _ -> None

    /// ON から等値キーと残差を抽出する。
    /// `mixed` が true なら型が違っても比較可能ならキーにする。
    let private joinKeyPairsWith (mixed: bool) (leftSchema: Schema) (rightSchema: Schema) (on: Expr) =
        let keyPairs, residual =
            on
            |> Predicate.splitConjuncts
            |> List.fold
                (fun (keys, residual) conjunct ->
                    match conjunct with
                    | Expr.Binary(BinaryOp.Eq, a, b) ->
                        let pair =
                            match joinTryPairWith mixed leftSchema rightSchema (a, b) with
                            | Some p -> Some p
                            | None -> joinTryPairWith mixed leftSchema rightSchema (b, a)

                        match pair with
                        | Some(li, ri) -> (li, ri) :: keys, residual
                        | None -> keys, conjunct :: residual
                    | _ -> keys, conjunct :: residual)
                ([], [])

        if List.isEmpty keyPairs then
            None
        else
            let ordered = List.rev keyPairs

            Some
                {
                    LeftIndices = ordered |> List.map fst |> Array.ofList
                    RightIndices = ordered |> List.map snd |> Array.ofList
                    Residual = Predicate.joinConjuncts (List.rev residual)
                }

    /// ON から同型の等値キーと残差を取り出す。
    let joinKeyPairs = joinKeyPairsWith false

    /// ON から等値キーと残差を取り出す（型が違っても比較可能ならキーにする）。
    /// キーの等値は `keyNormalize` で判定する呼び出し側（マーク結合の `IN`）専用。
    let joinKeyPairsComparable = joinKeyPairsWith true

    let private joinLookupCovers (keyNames: string list) (cols: string list) =
        List.length cols = List.length keyNames
        && cols
           |> List.forall (fun c -> keyNames |> List.exists (fun k -> Catalog.eqName c k))
        && keyNames
           |> List.forall (fun k -> cols |> List.exists (fun c -> Catalog.eqName c k))

    let private joinLookupNdvOf (keyNames: string list) (c: JoinLookupCandidate) =
        c.PrefixNDV
        |> List.tryItem (List.length keyNames - 1)
        |> Option.defaultValue System.Int64.MaxValue

    /// 右を引く方法を選ぶ（主キー優先・索引は prefix NDV 最小）。
    /// 計画側の `JoinOrder.bestIndexFor` と実行側の `chooseJoinAlgorithmWith` が同じ判定を使う。
    let joinLookupFor (candidates: JoinLookupCandidate list) (keyNames: string list) =
        match
            candidates
            |> List.tryFind (fun c -> c.Lookup = JoinLookup.PrimaryKey && joinLookupCovers keyNames c.Columns)
        with
        | Some pk -> Some(pk.Lookup, pk.Columns)
        | None ->
            candidates
            |> List.choose (fun c ->
                let prefix = List.truncate (List.length keyNames) c.Columns

                if joinLookupCovers keyNames prefix then
                    Some(joinLookupNdvOf keyNames c, c.Lookup, prefix)
                else
                    None)
            |> List.sortBy (fun (ndv, _, _) -> ndv)
            |> List.tryPick (fun (_, lookup, cols) -> Some(lookup, cols))

    /// 右キー列名から対応する左キー位置を引く。
    let private joinFindLeft (rightSchema: Schema) (keys: JoinKeys) (colName: string) =
        keys.RightIndices
        |> Array.tryFindIndex (fun ri -> Catalog.eqName rightSchema.Columns.[ri].Name colName)
        |> Option.map (fun keyPos -> keys.LeftIndices.[keyPos])

    /// 右キー列集合を左キー位置の配列へ変換する。
    let private joinLeftIndices (rightSchema: Schema) (keys: JoinKeys) (cols: string list) =
        let lefts = cols |> List.map (joinFindLeft rightSchema keys)

        if lefts |> List.forall Option.isSome then
            Some(lefts |> List.choose id |> Array.ofList)
        else
            None

    /// 右テーブルを引く方法（主キー優先・索引は prefix NDV 最小）を選ぶ。
    let private joinRightLookup
        (statsOf: string -> TableStats option)
        (rightName: string)
        (rightSchema: Schema)
        (rightTable: TableSchema)
        (keys: JoinKeys)
        =
        let keyNames =
            keys.RightIndices
            |> Array.map (fun i -> rightSchema.Columns.[i].Name)
            |> Array.toList

        let pkNames =
            rightTable.PrimaryKey |> List.map (fun i -> rightTable.Columns.[i].Name)

        let candidates =
            (if List.isEmpty pkNames then
                 []
             else
                 [
                     {
                         Lookup = JoinLookup.PrimaryKey
                         Columns = pkNames
                         PrefixNDV = []
                     }
                 ])
            @ (rightTable.Indexes
               |> List.map (fun idx ->
                   {
                       Lookup = JoinLookup.Index idx.Name
                       Columns = idx.Columns
                       PrefixNDV =
                           statsOf rightName
                           |> Option.bind (fun stats ->
                               stats.Indexes |> List.tryFind (fun i -> Catalog.eqName i.Name idx.Name))
                           |> Option.map (fun i -> i.PrefixNDV)
                           |> Option.defaultValue []
                   }))

        joinLookupFor candidates keyNames
        |> Option.bind (fun (lookup, cols) ->
            joinLeftIndices rightSchema keys cols |> Option.map (fun lefts -> lookup, lefts))

    /// 右の走査順から、キー対を右基準で揃える（左は対応するキー列）。
    let private mergeKeysByRight (keyPairs: (string * string) list) (rightNames: string list) : MergeKeyOrder option =
        let n = List.length keyPairs

        if List.length rightNames < n then
            None
        else
            let prefix = List.truncate n rightNames

            let pairs =
                prefix
                |> List.choose (fun r -> keyPairs |> List.tryFind (fun (_, kr) -> Catalog.eqName kr r))

            if List.length pairs = n then
                Some
                    {
                        LeftKeys = pairs |> List.map fst
                        RightKeys = prefix
                    }
            else
                None

    /// 左の走査順から、キー対を左基準で揃える（右は対応するキー列）。
    let private mergeKeysByLeft (keyPairs: (string * string) list) (leftNames: string list) : MergeKeyOrder option =
        let n = List.length keyPairs

        if List.length leftNames < n then
            None
        else
            let prefix = List.truncate n leftNames

            let pairs =
                prefix
                |> List.choose (fun l -> keyPairs |> List.tryFind (fun (kl, _) -> Catalog.eqName kl l))

            if List.length pairs = n then
                Some
                    {
                        LeftKeys = prefix
                        RightKeys = pairs |> List.map snd
                    }
            else
                None

    /// 両方の走査順が、左基準でキー対の順に一致しているかを確かめる。
    let private mergeKeysAligned
        (keyPairs: (string * string) list)
        (leftNames: string list)
        (rightNames: string list)
        : MergeKeyOrder option =
        let n = List.length keyPairs

        if List.length leftNames < n || List.length rightNames < n then
            None
        else
            let lp = List.truncate n leftNames
            let rp = List.truncate n rightNames

            let aligned =
                List.forall2
                    (fun l r ->
                        match keyPairs |> List.tryFind (fun (kl, _) -> Catalog.eqName kl l) with
                        | Some(_, kr) -> Catalog.eqName kr r
                        | None -> false)
                    lp
                    rp

            if aligned then
                Some { LeftKeys = lp; RightKeys = rp }
            else
                None

    /// 走査順と等値キー対からマージ結合のキー対応を求める。
    /// 計画側の `JoinOrder.mergeKeyOrder` と実行側の `chooseJoinAlgorithmWith` が同じ判定を使う。
    /// 片側が単一行走査（順序なし）なら、もう片側のキー順に合わせる。
    let mergeKeyOrderFor
        (leftOrder: string list option)
        (rightOrder: string list option)
        (keyPairs: (string * string) list)
        =
        match leftOrder, rightOrder with
        | None, _
        | _, None -> None
        | Some [], Some [] ->
            Some
                {
                    LeftKeys = keyPairs |> List.map fst
                    RightKeys = keyPairs |> List.map snd
                }
        | Some [], Some rightNames -> mergeKeysByRight keyPairs rightNames
        | Some leftNames, Some [] -> mergeKeysByLeft keyPairs leftNames
        | Some leftNames, Some rightNames -> mergeKeysAligned keyPairs leftNames rightNames

    /// 両入力がキー順ならマージ結合用のキーへ整える。
    let private joinMergeKeys
        (tableOf: string -> TableSchema option)
        (leftTree: Logical)
        (rightTree: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (keys: JoinKeys)
        =
        let keyPairs =
            keys.LeftIndices
            |> Array.mapi (fun i li -> leftSchema.Columns.[li].Name, rightSchema.Columns.[keys.RightIndices.[i]].Name)
            |> Array.toList

        mergeKeyOrderFor (scanOrder tableOf leftTree) (scanOrder tableOf rightTree) keyPairs
        |> Option.bind (fun aligned ->
            match
                alignJoinKeysReorder leftSchema keys.LeftIndices aligned.LeftKeys,
                alignJoinKeysReorder rightSchema keys.RightIndices aligned.RightKeys
            with
            | Some l, Some r ->
                Some
                    { keys with
                        LeftIndices = l
                        RightIndices = r
                    }
            | _ -> None)

    /// 結合アルゴリズムを選ぶ共通処理。
    /// `mixed` が true なら型が違っても比較可能な等値キーを認め、ハッシュ結合だけにする
    /// （索引キーは型タグ付きで符号化するので INL には使えない）。
    let private chooseJoinAlgorithmCore
        (mixed: bool)
        (statsOf: string -> TableStats option)
        (tableOf: string -> TableSchema option)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (rightTable: TableSchema option)
        (leftTree: Logical)
        (rightTree: Logical)
        (on: Expr)
        =
        let keyPairs =
            if mixed then
                joinKeyPairsComparable leftSchema rightSchema on
            else
                joinKeyPairs leftSchema rightSchema on

        match keyPairs with
        | None -> JoinAlgorithm.NestedLoop, None, None
        | Some keys when mixed -> JoinAlgorithm.HashJoin, Some keys, None
        | Some keys ->
            let lookup =
                match scanOfRight rightTree, rightTable with
                | Some(rightName, method, rightPreds), Some table ->
                    absorbedPredicates table rightName method
                    |> Option.bind (fun absorbed ->
                        joinRightLookup statsOf rightName rightSchema table keys
                        |> Option.map (fun (target, leftIndices) -> target, leftIndices, rightPreds @ absorbed))
                | _ -> None

            match lookup with
            | Some(target, leftIndices, rightPreds) when AnalyzerStats.estimateRowsWith statsOf leftTree <= 32.0 ->
                let residual = Option.toList keys.Residual @ rightPreds |> Predicate.joinConjuncts
                JoinAlgorithm.IndexNestedLoop target, Some { keys with Residual = residual }, Some leftIndices
            | _ ->
                match joinMergeKeys tableOf leftTree rightTree leftSchema rightSchema keys with
                | Some aligned -> JoinAlgorithm.MergeJoin, Some aligned, None
                | None -> JoinAlgorithm.HashJoin, Some keys, None

    /// 結合アルゴリズムを選ぶ。
    /// - 等値キーなし: 入れ子ループ
    /// - 左が小さい（上限 32行）かつ右を主キー / 索引の前置で引ける: インデックス入れ子ループ
    ///   （右の `Filter` の述語と、走査が吸収した等値を residual として評価する）
    /// - 両入力が結合キー順に走査できる: マージ結合
    /// - それ以外の等値結合: ハッシュ結合
    let chooseJoinAlgorithmWith = chooseJoinAlgorithmCore false

    /// セミ/アンチ結合のアルゴリズムを選ぶ。
    /// 型が違っても比較可能な等値ならキーにする（キーの等値は `keyNormalize` で判定する）。
    let chooseSemiAntiAlgorithmWith = chooseJoinAlgorithmCore true

    /// 右の部分木（`Filter` を重ねた `Scan`）を索引で引けるかを調べる。
    /// 返り値は走査名・引く方法・左キー位置・右へ回す residual
    /// （内側の `Filter` と、走査が吸収した等値）。
    /// 索引キーは型タグ付きで符号化するので、型が違うキーは引けない（同型キーだけ渡す）。
    let joinRightLookupFor
        (statsOf: string -> TableStats option)
        (tableOf: string -> TableSchema option)
        (rightSchema: Schema)
        (rightTree: Logical)
        (keys: JoinKeys)
        =
        match scanOfRight rightTree with
        | Some(rightName, method, rightPreds) ->
            tableOf rightName
            |> Option.bind (fun table ->
                absorbedPredicates table rightName method
                |> Option.bind (fun absorbed ->
                    joinRightLookup statsOf rightName rightSchema table keys
                    |> Option.map (fun (target, leftIndices) -> rightName, target, leftIndices, rightPreds @ absorbed)))
        | None -> None

    /// テーブル名から列定義を引く関数を作る。
    let private colOf (tn: string) =
        function
        | Expr.Column { Qualifier = Some q; Name = n } when q.ToLowerInvariant() = tn -> Some n
        | _ -> None

    /// 指定列への等値リテラルを取り出す。
    let private rangeLiteralFor (tn: string) (colName: string) (a: Expr) (b: Expr) =
        match colOf tn a, AnalyzerStats.literalOf b with
        | Some n, Some v when Catalog.eqName n colName -> Some v
        | _ -> None

    /// 既に見つかった値を優先する。
    let private pickFirst (found: 'a option) (current: 'a option) =
        match found with
        | Some v -> Some v
        | None -> current

    /// 比較演算子から列の上下界の候補を求める（`Gt`/`Ge` は左辺、`Lt`/`Le` は右辺が列）。
    let private comparisonBounds (tn: string) (colName: string) (op: BinaryOp) (a: Expr) (b: Expr) =
        match op with
        | BinaryOp.Gt
        | BinaryOp.Ge -> rangeLiteralFor tn colName a b, rangeLiteralFor tn colName b a
        | _ -> rangeLiteralFor tn colName b a, rangeLiteralFor tn colName a b

    /// `LIKE 'prefix%'` の prefix から索引範囲の上下界を作る。
    let private likePrefixBounds (prefix: string) =
        let upper =
            if prefix = "" then
                None
            else
                let lastChar = prefix.[prefix.Length - 1]

                if int lastChar < 0xFFFF then
                    Some(SqlValue.Text(prefix.Substring(0, prefix.Length - 1) + string (char (int lastChar + 1))))
                else
                    None

        Some(SqlValue.Text prefix), upper

    /// 連言 1 つから上下界の更新候補を求める（無関係な述語は None）。
    let private updateRangeBounds (tn: string) (colName: string) (e: Expr) =
        match e with
        | Expr.Binary(BinaryOp.Gt | BinaryOp.Ge | BinaryOp.Lt | BinaryOp.Le as op, a, b) ->
            Some(comparisonBounds tn colName op a b)
        | Expr.Between(x, lo, hi, false) ->
            match colOf tn x with
            | Some n when Catalog.eqName n colName ->
                match AnalyzerStats.literalOf lo, AnalyzerStats.literalOf hi with
                | Some lv, Some hv -> Some(Some lv, Some hv)
                | _ -> None
            | _ -> None
        | Expr.Like(x, p, false, None) ->
            match colOf tn x, AnalyzerStats.literalOf p with
            | Some n, Some(SqlValue.Text pattern) when Catalog.eqName n colName ->
                if
                    pattern.EndsWith "%"
                    && not (pattern.Contains "_")
                    && pattern.IndexOf "%" = pattern.Length - 1
                then
                    Some(likePrefixBounds (pattern.Substring(0, pattern.Length - 1)))
                else
                    None
            | _ -> None
        | _ -> None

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

    /// WHERE から指定テーブルの等値条件を列挙する。
    let private scanEqualitiesOf (tn: string) (predicates: Expr list) =
        predicates
        |> List.collect Predicate.splitConjuncts
        |> List.choose (function
            | Expr.Binary(BinaryOp.Eq, a, b) ->
                match colOf tn a, AnalyzerStats.literalOf b with
                | Some n, Some v when not (SqlValue.isNull v) -> Some(n, v)
                | _ ->
                    match colOf tn b, AnalyzerStats.literalOf a with
                    | Some n, Some v when not (SqlValue.isNull v) -> Some(n, v)
                    | _ -> None
            | _ -> None)

    /// リテラルの型が列の宣言型と合うか。
    let private scanTypeMatches (schema: TableSchema) (colName: string) (value: SqlValue) =
        match SqlValue.dataType value with
        | Ok t ->
            schema.Columns
            |> List.exists (fun c -> Catalog.eqName c.Name colName && c.DataType = t)
        | Error _ -> false

    /// 指定列へ束縛できる等値リテラルを探す。
    let private scanFindValue (b: TableBinding) (predicates: Expr list) (tn: string) (colName: string) =
        scanEqualitiesOf (tn.ToLowerInvariant()) predicates
        |> List.tryPick (fun (n, v) ->
            if Catalog.eqName n colName && scanTypeMatches b.Schema n v then
                Some v
            else
                None)

    /// 範囲条件を持つ先頭索引列から IndexRangeScan を組み立てる。
    let private scanTryIndexRange (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        Catalog.indexesOf b.RealName catalog
        |> List.tryPick (fun i ->
            match i.Columns with
            | [] -> None
            | cols ->
                let rangeColIdx =
                    cols
                    |> List.tryFindIndex (fun c ->
                        let lo, _ = rangeBounds (tn.ToLowerInvariant()) c predicates

                        match lo with
                        | Some lv when scanTypeMatches b.Schema c lv -> true
                        | _ -> false)

                match rangeColIdx with
                | Some idx ->
                    let rangeCol = cols.[idx]
                    let lo, hi = rangeBounds (tn.ToLowerInvariant()) rangeCol predicates

                    match lo with
                    | Some lv when scanTypeMatches b.Schema rangeCol lv ->
                        let upper = hi |> Option.filter (fun v -> scanTypeMatches b.Schema rangeCol v)
                        let prefixCols = cols |> List.take idx
                        let prefixVals = prefixCols |> List.map (fun c -> scanFindValue b predicates tn c)

                        if prefixVals |> List.forall Option.isSome then
                            let lowerKey = (prefixVals |> List.choose id) @ [ lv ] |> Array.ofList

                            let upperKey =
                                upper
                                |> Option.map (fun uv -> (prefixVals |> List.choose id) @ [ uv ] |> Array.ofList)

                            Some(ScanMethod.IndexRangeScan(i.IndexName, lowerKey, upperKey))
                        else
                            None
                    | _ -> None
                | None -> None)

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

    /// 等値と範囲のうち、より多くの列を絞れる方を選ぶ。
    let private scanTryIndexMethod (b: TableBinding) (catalog: Catalog) (predicates: Expr list) (tn: string) =
        match scanTryIndexEquality b catalog predicates tn, scanTryIndexRange b catalog predicates tn with
        | Some(i, values), Some range ->
            let rangeLen =
                match range with
                | ScanMethod.IndexRangeScan(_, lower, _) -> lower.Length
                | _ -> 0

            if List.length values >= rangeLen then
                Some(ScanMethod.IndexLookup(i.IndexName, Array.ofList values))
            else
                Some range
        | Some(i, values), None -> Some(ScanMethod.IndexLookup(i.IndexName, Array.ofList values))
        | None, Some range -> Some range
        | None, None -> None

    /// WHERE から等価条件を探して走査方法を決める。
    /// 複合主キーは全列の等値条件が揃ったときだけ PkLookup にして、
    /// 複合索引は先頭から連続する等値列の範囲で IndexLookup にする。
    let chooseScanMethod (b: TableBinding) (catalog: Catalog) (predicates: Expr list) =
        let tn = refName b
        let pkNames = b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)
        let pkValues = pkNames |> List.map (scanFindValue b predicates tn)

        if not pkNames.IsEmpty && pkValues |> List.forall Option.isSome then
            ret (ScanMethod.PkLookup(pkValues |> List.choose id |> Array.ofList))
        else if pkNames.Length = 1 then
            let pkCol = pkNames.Head
            let lower, upper = rangeBounds (tn.ToLowerInvariant()) pkCol predicates

            match lower with
            | Some lv when scanTypeMatches b.Schema pkCol lv ->
                let startKey = [| lv |]

                let endKey =
                    upper
                    |> Option.filter (fun v -> scanTypeMatches b.Schema pkCol v)
                    |> Option.map (fun v -> [| v |])

                ret (ScanMethod.RangeScan(tn, startKey, endKey))
            | _ ->
                match scanTryIndexMethod b catalog predicates tn with
                | Some m -> ret m
                | None -> ret ScanMethod.SeqScan
        else
            match scanTryIndexMethod b catalog predicates tn with
            | Some m -> ret m
            | None -> ret ScanMethod.SeqScan

    /// 走査キーの位置に等値リテラルが入っているか。
    let private scanMatches (names: string list) (values: SqlValue array) (name: string) (value: SqlValue) =
        names
        |> List.tryFindIndex (fun n -> Catalog.eqName n name)
        |> Option.exists (fun pos ->
            pos < values.Length
            && match SqlValue.compareValuesV values.[pos] value with
               | DbOk 0 -> true
               | _ -> false)

    /// 走査方法が同じ等値条件を保証するか。
    /// `PkLookup` / `IndexLookup` が吸収済みの `col = 定数` を Filter から落とすために使う
    /// （残しても結果は変わらないが、行ごとに二重評価になる）。
    let impliedByScan (catalog: Catalog) (b: TableBinding) (method: ScanMethod) (predicate: Expr) =
        let tn = (refName b).ToLowerInvariant()

        match predicate with
        | Expr.Binary(BinaryOp.Eq, a, c) ->
            match colOf tn a, AnalyzerStats.literalOf c with
            | Some n, Some v -> Some(n, v)
            | _ ->
                match colOf tn c, AnalyzerStats.literalOf a with
                | Some n, Some v -> Some(n, v)
                | _ -> None
        | _ -> None
        |> Option.exists (fun (name, value) ->
            match method with
            | ScanMethod.PkLookup values ->
                scanMatches (b.Schema.PrimaryKey |> List.map (fun i -> b.Schema.Columns.[i].Name)) values name value
            | ScanMethod.IndexLookup(indexName, values) ->
                Catalog.findIndex indexName catalog
                |> Option.exists (fun idx -> scanMatches idx.Columns values name value)
            | _ -> false)
