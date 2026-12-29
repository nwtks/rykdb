// ===========================================================================
// JoinStrategy — 結合キーと結合アルゴリズムの選択。
// 依存: CostRows / DataType / Expr / Logical / Predicate / ScanMethod / ScanPlanner / Schema / SqlName / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal JoinStrategy =
    /// インデックス入れ子ループを選ぶ外側推定行数の上限。
    /// 計画側（JoinOrder / JoinPlan）と実行側で同じ値を使う。
    [<Literal>]
    let InlMaxOuterRows = 32.0

    /// ONから取り出した結合キー対。列位置か式のどちらか一方だけを使う。
    type private JoinKeyPairSpec =
        {
            LeftIndex: int
            RightIndex: int
            LeftExpr: Expr option
            RightExpr: Expr option
            FloatKey: bool
        }

    /// Filterを剥がしながらScanと述語を探す。
    [<TailCall>]
    let rec private unwrapScanPreds (preds: Expr list) =
        function
        | Logical.Scan(name, method) -> Some(name, method, preds)
        | Logical.Filter(p, child) -> unwrapScanPreds (p :: preds) child
        | _ -> None

    /// 右部分木の `Scan`（`Filter` を重ねてもよい）から、走査名・走査方法・residualの述語を返す。
    /// インデックス入れ子ループは右部分木を実行しないため、`Filter` の述語はresidualとして結合時に評価する
    /// （捨てるとWHEREのpushdownが消えて結果が変わる）。
    let private scanOfRight = unwrapScanPreds []

    /// 右部分木を索引で引ける形か（`Scan` か `Filter` の連なり）。
    /// インデックス入れ子ループは右部分木を実行しないため、`Filter` はresidualに回して評価する。
    /// 前置走査は吸収した等値を再構成できないのでINLにしない。
    let canScanJoinRight =
        scanOfRight
        >> Option.exists (fun (_, method, _) ->
            match method with
            | ScanMethod.PkPrefixScan _
            | ScanMethod.PkPrefixRangeScan _
            | ScanMethod.PkPrefixInLookup _ -> false
            | _ -> true)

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
        | Some r ->
            let hits =
                schema.Columns
                |> Array.indexed
                |> Array.filter (fun (_, c) -> joinRefMatches r c)

            match hits with
            | [| i, _ |] -> Some i
            | _ -> None
        | None -> None

    /// 左右の列参照を結合キー位置の対にする。
    /// `mixed` がfalseなら型が一致するときだけ、trueなら比較できる型ならキーにする。
    let private joinTryPairWith (mixed: bool) (leftSchema: Schema) (rightSchema: Schema) (l: Expr, r: Expr) =
        match joinColumnIndex leftSchema l, joinColumnIndex rightSchema r with
        | Some li, Some ri ->
            match leftSchema.Columns.[li].DataType, rightSchema.Columns.[ri].DataType with
            | Some lt, Some rt when
                if mixed then
                    SqlValueCompare.typesComparable lt rt
                else
                    lt = rt
                ->
                Some(li, ri)
            | _ -> None
        | _ -> None

    /// 連言1つから等値キー対を取り出す（無関係ならNone）。
    let private joinConjunctPair (mixed: bool) (leftSchema: Schema) (rightSchema: Schema) (conjunct: Expr) =
        match conjunct with
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match joinTryPairWith mixed leftSchema rightSchema (a, b) with
            | Some p -> Some p
            | None -> joinTryPairWith mixed leftSchema rightSchema (b, a)
        | _ -> None

    /// キー対と残差からJoinKeysを作る。
    let private joinKeysOf (keyPairs: JoinKeyPairSpec list) (residual: Expr option) =
        if List.isEmpty keyPairs then
            None
        else
            let ordered = List.rev keyPairs

            Some
                {
                    LeftIndices = ordered |> List.map (fun p -> p.LeftIndex) |> Array.ofList
                    RightIndices = ordered |> List.map (fun p -> p.RightIndex) |> Array.ofList
                    LeftExprs = ordered |> List.map (fun p -> p.LeftExpr) |> Array.ofList
                    RightExprs = ordered |> List.map (fun p -> p.RightExpr) |> Array.ofList
                    FloatKeys = ordered |> List.map (fun p -> p.FloatKey) |> Array.ofList
                    Residual = residual
                }

    /// 列位置だけのキー対を作る。
    let private columnKeyPair (li: int) (ri: int) (floatKey: bool) =
        {
            LeftIndex = li
            RightIndex = ri
            LeftExpr = None
            RightExpr = None
            FloatKey = floatKey
        }

    /// ONから等値キーと残差を抽出する。
    /// `mixed` がtrueなら型が違っても比較可能ならキーにする。
    let private joinKeyPairsWith (mixed: bool) (leftSchema: Schema) (rightSchema: Schema) (on: Expr) =
        let keyPairs, residual =
            on
            |> Predicate.splitConjuncts
            |> List.fold
                (fun (keys, residual) conjunct ->
                    match joinConjunctPair mixed leftSchema rightSchema conjunct with
                    | Some(li, ri) -> columnKeyPair li ri false :: keys, residual
                    | None -> keys, conjunct :: residual)
                ([], [])

        joinKeysOf keyPairs (Predicate.joinConjuncts (List.rev residual))

    /// ONから同型の等値キーと残差を取り出す。
    let joinKeyPairs = joinKeyPairsWith false

    /// ONから等値キーと残差を取り出す（型が違っても比較可能ならキーにする）。
    /// キーの等値は `keyNormalize` で判定する呼び出し側（マーク結合の `IN`）専用。
    let joinKeyPairsComparable = joinKeyPairsWith true

    /// 正規化キーで完全に一致させられる型の対か。
    /// `keyNormalize` が型を寄せる（INTEGER / DECIMAL, DATE / TIMESTAMP）組み合わせと、
    /// REAL と数値型の組み合わせ（float mode。丸めの誤一致は residual で再検査する）。
    let private hashComparableTypes = JoinKeyCodec.hashComparableTypes

    /// 左右の列参照を、正規化キーで比較できる結合キー位置の対にする。
    /// REAL が絡む対は3番目をtrueにし、元の等値を residual で再検査する。
    let private joinHashTryPair (leftSchema: Schema) (rightSchema: Schema) (l: Expr, r: Expr) =
        match joinColumnIndex leftSchema l, joinColumnIndex rightSchema r with
        | Some li, Some ri ->
            match leftSchema.Columns.[li].DataType, rightSchema.Columns.[ri].DataType with
            | Some lt, Some rt when hashComparableTypes lt rt -> Some(li, ri, lt = DataType.Real || rt = DataType.Real)
            | _ -> None
        | _ -> None

    /// 等値がハッシュ結合のキーになるか（同型、または `hashComparableTypes` の型違い）。
    /// 結合順の辺が「ハッシュ可能」かを決めるために使う。
    let isHashableEquality (schema: Schema) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match Schema.tryAsColumnRef a, Schema.tryAsColumnRef b with
            | Some ca, Some cb ->
                match Schema.resolve ca schema, Schema.resolve cb schema with
                | Ok ia, Ok ib ->
                    match schema.Columns.[ia].DataType, schema.Columns.[ib].DataType with
                    | Some lt, Some rt -> lt = rt || hashComparableTypes lt rt
                    | _ -> false
                | Error _, _
                | _, Error _ -> false
            | _ -> false
        | _ -> false

    /// 連言1つから正規化キーの等値対を取り出す。
    let private joinHashConjunctPair (leftSchema: Schema) (rightSchema: Schema) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match joinHashTryPair leftSchema rightSchema (a, b) with
            | Some p -> Some p
            | None -> joinHashTryPair leftSchema rightSchema (b, a)
        | _ -> None

    /// 連言1つから式を含む等値キー対を取り出す（両辺とも列の対は除く）。
    /// 型が静的に分かって比較可能な式だけをキーにし、元の等値は residual で再検査する。
    let private joinHashExprPair (leftSchema: Schema) (rightSchema: Schema) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            if
                Schema.tryAsColumnRef a |> Option.isSome
                && Schema.tryAsColumnRef b |> Option.isSome
            then
                None
            else
                match
                    JoinKeyCodec.exprSideTypeOf leftSchema rightSchema a,
                    JoinKeyCodec.exprSideTypeOf leftSchema rightSchema b
                with
                | Some(true, ta), Some(false, tb) when ta = tb || hashComparableTypes ta tb ->
                    Some(a, b, JoinKeyCodec.hashFloatKey ta tb)
                | Some(false, ta), Some(true, tb) when ta = tb || hashComparableTypes ta tb ->
                    Some(b, a, JoinKeyCodec.hashFloatKey ta tb)
                | _ -> None
        | _ -> None

    /// ONから型違いの正規化等値キーと残差を取り出す。
    /// ハッシュ結合専用（INL / マージ結合のキーには使わない）。
    /// 式キーを含む場合は、退避時のフォールバックでも使えるようON全体を residual に残す。
    let joinKeyPairsHashNormalized (leftSchema: Schema) (rightSchema: Schema) (on: Expr) =
        let keyPairs, residual =
            on
            |> Predicate.splitConjuncts
            |> List.fold
                (fun (keys, residual) conjunct ->
                    match joinHashConjunctPair leftSchema rightSchema conjunct with
                    | Some(li, ri, floatKey) ->
                        let residual = if floatKey then conjunct :: residual else residual
                        columnKeyPair li ri floatKey :: keys, residual
                    | None ->
                        match joinHashExprPair leftSchema rightSchema conjunct with
                        | Some(le, re, floatKey) ->
                            let spec =
                                {
                                    LeftIndex = -1
                                    RightIndex = -1
                                    LeftExpr = Some le
                                    RightExpr = Some re
                                    FloatKey = floatKey
                                }

                            spec :: keys, conjunct :: residual
                        | None -> keys, conjunct :: residual)
                ([], [])

        let hasExprKey =
            keyPairs
            |> List.exists (fun p -> Option.isSome p.LeftExpr || Option.isSome p.RightExpr)

        let residualExpr =
            if hasExprKey then
                Some on
            else
                Predicate.joinConjuncts (List.rev residual)

        joinKeysOf keyPairs residualExpr

    /// 結合キーと候補列が同じ集合か（大文字小文字を無視）。
    let private joinLookupCovers (keyNames: string list) (cols: string list) =
        List.length cols = List.length keyNames
        && cols |> List.forall (fun c -> keyNames |> List.exists (SqlName.equal c))
        && keyNames |> List.forall (fun k -> cols |> List.exists (SqlName.equal k))

    /// キー長に対応するprefix NDVを返す（欠けていれば最大値）。
    let private joinLookupNdvOf (keyNames: string list) (c: JoinLookupCandidate) =
        c.PrefixNDV
        |> List.tryItem (List.length keyNames - 1)
        |> Option.defaultValue System.Int64.MaxValue

    /// 索引候補をprefix NDV最小で選ぶ。
    let private indexLookupFor (candidates: JoinLookupCandidate list) (keyNames: string list) =
        candidates
        |> List.choose (fun c ->
            let prefix = List.truncate (List.length keyNames) c.Columns

            if joinLookupCovers keyNames prefix then
                Some(joinLookupNdvOf keyNames c, c.Lookup, prefix)
            else
                None)
        |> List.sortBy (fun (ndv, _, _) -> ndv)
        |> List.tryPick (fun (_, lookup, cols) -> Some(lookup, cols))

    /// 主キー候補を選ぶ。
    let private primaryLookupFor (candidates: JoinLookupCandidate list) (keyNames: string list) =
        candidates
        |> List.tryFind (fun c -> c.Lookup = JoinLookup.PrimaryKey && joinLookupCovers keyNames c.Columns)
        |> Option.map (fun pk -> pk.Lookup, pk.Columns)

    /// 右を引く方法を選ぶ（主キー優先・索引はprefix NDV最小）。
    /// 計画側の `JoinOrder.bestIndexFor` と実行側の `chooseJoinAlgorithmWith` が同じ判定を使う。
    let joinLookupFor (candidates: JoinLookupCandidate list) (keyNames: string list) =
        match primaryLookupFor candidates keyNames with
        | Some pk -> Some pk
        | None -> indexLookupFor candidates keyNames


    /// 片側の走査順からキー対応を作る（primaryIsLeftで基準側を指定）。
    let private mergeKeysOf (keyPairs: (string * string) list) (names: string list) (primaryIsLeft: bool) =
        let n = List.length keyPairs

        if List.length names < n then
            None
        else
            let prefix = List.truncate n names

            let pairs =
                prefix
                |> List.choose (fun p ->
                    keyPairs
                    |> List.tryFind (fun (kl, kr) -> SqlName.equal (if primaryIsLeft then kl else kr) p))

            if List.length pairs = n then
                Some
                    {
                        LeftKeys = if primaryIsLeft then prefix else pairs |> List.map fst
                        RightKeys = if primaryIsLeft then pairs |> List.map snd else prefix
                    }
            else
                None

    /// 右の走査順から、キー対を右基準で揃える（左は対応するキー列）。
    let private mergeKeysByRight (keyPairs: (string * string) list) (rightNames: string list) =
        mergeKeysOf keyPairs rightNames false

    /// 左の走査順から、キー対を左基準で揃える（右は対応するキー列）。
    let private mergeKeysByLeft (keyPairs: (string * string) list) (leftNames: string list) =
        mergeKeysOf keyPairs leftNames true

    /// 両方の走査順が、左基準でキー対の順に一致しているかを確かめる。
    let private mergeKeysAligned (keyPairs: (string * string) list) (leftNames: string list) (rightNames: string list) =
        let n = List.length keyPairs

        if List.length leftNames < n || List.length rightNames < n then
            None
        else
            let lp = List.truncate n leftNames
            let rp = List.truncate n rightNames

            let aligned =
                List.forall2
                    (fun l r ->
                        match keyPairs |> List.tryFind (fun (kl, _) -> SqlName.equal kl l) with
                        | Some(_, kr) -> SqlName.equal kr r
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
        | Some [], Some [] ->
            Some
                {
                    LeftKeys = keyPairs |> List.map fst
                    RightKeys = keyPairs |> List.map snd
                }
        | Some [], Some rightNames -> mergeKeysByRight keyPairs rightNames
        | Some leftNames, Some [] -> mergeKeysByLeft keyPairs leftNames
        | Some leftNames, Some rightNames -> mergeKeysAligned keyPairs leftNames rightNames
        | None, _
        | _, None -> None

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

    /// PkLookupが吸収した等値を再構成する。
    let private absorbedPkPredicates (rightTable: TableSchema) (rightName: string) (values: SqlValue array) =
        let pkNames =
            rightTable.PrimaryKey
            |> List.choose (fun i -> rightTable.Columns |> List.tryItem i |> Option.map _.Name)

        if pkNames.Length = values.Length then
            Some(List.map2 (absorbedEquality rightName) pkNames (List.ofArray values))
        else
            None

    /// IndexLookupが吸収した等値を再構成する。
    let private absorbedIndexPredicates
        (rightTable: TableSchema)
        (rightName: string)
        (indexName: string)
        (values: SqlValue array)
        =
        rightTable.Indexes
        |> List.tryFind (fun i -> SqlName.equal i.Name indexName)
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

    /// 走査方法が吸収した等値述語を `Expr` に再構成する。
    /// `ScanMethodImplication.impliedByScan` は `PkLookup` / `IndexLookup` が保証する等値を`Filter` から除くため、
    /// INLではresidualに戻さないと結果が変わる。
    /// 索引が見つからない・値の数が合わないなど再構成できないときはNoneを返し、INLにしない。
    let absorbedPredicates (rightTable: TableSchema) (rightName: string) =
        function
        | ScanMethod.PkLookup values -> absorbedPkPredicates rightTable rightName values
        | ScanMethod.IndexLookup(indexName, values) -> absorbedIndexPredicates rightTable rightName indexName values
        | ScanMethod.PkPrefixScan _
        | ScanMethod.PkPrefixRangeScan _
        | ScanMethod.PkPrefixInLookup _ -> None
        | _ -> Some []

    /// 主キー候補を作る。
    let private pkCandidateOf (rightTable: TableSchema) =
        let pkNames =
            rightTable.PrimaryKey |> List.map (fun i -> rightTable.Columns.[i].Name)

        if List.isEmpty pkNames then
            []
        else
            [
                {
                    Lookup = JoinLookup.PrimaryKey
                    Columns = pkNames
                    PrefixNDV = []
                }
            ]

    /// 索引候補のprefix NDVを統計から引く。
    let private prefixNdvOf (statsOf: string -> TableStats option) (rightName: string) (idx: IndexSchema) =
        statsOf rightName
        |> Option.bind (fun stats -> stats.Indexes |> List.tryFind (fun i -> SqlName.equal i.Name idx.Name))
        |> Option.map (fun i -> i.PrefixNDV)
        |> Option.defaultValue []

    /// 索引候補を作る。
    let private indexCandidatesOf (statsOf: string -> TableStats option) (rightName: string) (rightTable: TableSchema) =
        rightTable.Indexes
        |> List.map (fun idx ->
            {
                Lookup = JoinLookup.Index idx.Name
                Columns = idx.Columns
                PrefixNDV = prefixNdvOf statsOf rightName idx
            })

    /// 主キーと索引の候補を集める。
    let private lookupCandidatesOf
        (statsOf: string -> TableStats option)
        (rightName: string)
        (rightTable: TableSchema)
        =
        pkCandidateOf rightTable @ indexCandidatesOf statsOf rightName rightTable

    /// 右キー列名から対応する左キー位置を引く。
    let private joinFindLeft (rightSchema: Schema) (keys: JoinKeys) (colName: string) =
        keys.RightIndices
        |> Array.tryFindIndex (fun ri -> SqlName.equal rightSchema.Columns.[ri].Name colName)
        |> Option.map (fun keyPos -> keys.LeftIndices.[keyPos])

    /// 右キー列集合を左キー位置の配列へ変換する。
    let private joinLeftIndices (rightSchema: Schema) (keys: JoinKeys) (cols: string list) =
        let lefts = cols |> List.map (joinFindLeft rightSchema keys)

        if lefts |> List.forall Option.isSome then
            Some(lefts |> List.choose id |> Array.ofList)
        else
            None

    /// 右テーブルを引く方法（主キー優先・索引はprefix NDV最小）を選ぶ。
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

        joinLookupFor (lookupCandidatesOf statsOf rightName rightTable) keyNames
        |> Option.bind (fun (lookup, cols) ->
            joinLeftIndices rightSchema keys cols |> Option.map (fun lefts -> lookup, lefts))

    /// INLで右を引く方法を調べる。
    let private inlLookupOf
        (statsOf: string -> TableStats option)
        (rightSchema: Schema)
        (rightTable: TableSchema option)
        (rightTree: Logical)
        (keys: JoinKeys)
        =
        match scanOfRight rightTree, rightTable with
        | Some(rightName, method, rightPreds), Some table ->
            absorbedPredicates table rightName method
            |> Option.bind (fun absorbed ->
                joinRightLookup statsOf rightName rightSchema table keys
                |> Option.map (fun (target, leftIndices) -> target, leftIndices, rightPreds @ absorbed))
        | _ -> None

    /// 結合キーの列名対を作る。
    let private keyPairsOf (leftSchema: Schema) (rightSchema: Schema) (keys: JoinKeys) =
        keys.LeftIndices
        |> Array.mapi (fun i li -> leftSchema.Columns.[li].Name, rightSchema.Columns.[keys.RightIndices.[i]].Name)
        |> Array.toList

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
    let private alignJoinKeysReorder (schema: Schema) (indices: int array) (keys: string list) =
        keys |> alignJoinKeysPick schema indices [] [] |> Option.map List.toArray

    /// 列の宣言型がREALか。
    let private isRealType (schema: Schema) (i: int) =
        match schema.Columns.[i].DataType with
        | Some DataType.Real -> true
        | _ -> false

    /// 整列済みキーを列位置へ戻す。
    let private reorderKeysOf (leftSchema: Schema) (rightSchema: Schema) (keys: JoinKeys) (aligned: MergeKeyOrder) =
        match
            alignJoinKeysReorder leftSchema keys.LeftIndices aligned.LeftKeys,
            alignJoinKeysReorder rightSchema keys.RightIndices aligned.RightKeys
        with
        | Some l, Some r ->
            let floatKeys =
                Array.map2 (fun li ri -> isRealType leftSchema li || isRealType rightSchema ri) l r

            Some
                { keys with
                    LeftIndices = l
                    RightIndices = r
                    FloatKeys = floatKeys
                }
        | _ -> None

    /// 両入力がキー順ならマージ結合用のキーへ整える。
    let private joinMergeKeys
        (tableOf: string -> TableSchema option)
        (leftTree: Logical)
        (rightTree: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (keys: JoinKeys)
        =
        let keyPairs = keyPairsOf leftSchema rightSchema keys
        let leftOrder = ScanPlanner.scanOrder tableOf leftTree
        let rightOrder = ScanPlanner.scanOrder tableOf rightTree

        mergeKeyOrderFor leftOrder rightOrder keyPairs
        |> Option.bind (reorderKeysOf leftSchema rightSchema keys)

    /// INLが使えないときのマージ/ハッシュ選択。
    let private joinFallbackOf
        (tableOf: string -> TableSchema option)
        (leftTree: Logical)
        (rightTree: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (keys: JoinKeys)
        =
        match joinMergeKeys tableOf leftTree rightTree leftSchema rightSchema keys with
        | Some aligned -> JoinAlgorithm.MergeJoin, Some aligned, None
        | None -> JoinAlgorithm.HashJoin, Some keys, None

    /// 結合アルゴリズムを選ぶ共通処理。
    /// `mixed` がtrueなら型が違っても比較可能な等値キーを認め、ハッシュ結合だけにする
    /// （索引キーは型タグ付きで符号化するのでINLには使えない）。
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
        | Some keys when mixed -> JoinAlgorithm.HashJoin, Some keys, None
        | Some keys ->
            match inlLookupOf statsOf rightSchema rightTable rightTree keys with
            | Some(target, leftIndices, rightPreds) when CostRows.estimateRowsWith statsOf leftTree <= InlMaxOuterRows ->
                let residual = Option.toList keys.Residual @ rightPreds |> Predicate.joinConjuncts
                JoinAlgorithm.IndexNestedLoop target, Some { keys with Residual = residual }, Some leftIndices
            | _ -> joinFallbackOf tableOf leftTree rightTree leftSchema rightSchema keys
        | None ->
            if mixed then
                JoinAlgorithm.NestedLoop, None, None
            else
                match joinKeyPairsHashNormalized leftSchema rightSchema on with
                | Some keys -> JoinAlgorithm.HashJoin, Some keys, None
                | None -> JoinAlgorithm.NestedLoop, None, None

    /// 結合アルゴリズムを選ぶ。
    /// - 等値キーなし: 入れ子ループ
    /// - 左が小さい（上限32行）かつ右を主キー / 索引の前置で引ける: インデックス入れ子ループ
    ///   （右の `Filter` の述語と、走査が吸収した等値をresidualとして評価する）
    /// - 両入力が結合キー順に走査できる: マージ結合
    /// - それ以外の等値結合: ハッシュ結合
    let chooseJoinAlgorithmWith = chooseJoinAlgorithmCore false

    /// セミ/アンチ結合のアルゴリズムを選ぶ。
    /// 型が違っても比較可能な等値ならキーにする（キーの等値は `keyNormalize` で判定する）。
    let chooseSemiAntiAlgorithmWith = chooseJoinAlgorithmCore true

    /// 右の部分木（`Filter` を重ねた `Scan`）を索引で引けるかを調べる。
    /// 返り値は走査名・引く方法・左キー位置・右へ回すresidual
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
