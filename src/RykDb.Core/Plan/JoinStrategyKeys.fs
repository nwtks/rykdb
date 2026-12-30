// ===========================================================================
// JoinStrategyKeys — 結合述語から同型・比較可能・正規化ハッシュの結合キーを取り出す。
// 依存: DataType / Expr / JoinKeyCodec / Logical / Predicate / Schema / SqlName / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal JoinStrategyKeys =
    /// ONから取り出した結合キー対。列位置か式のどちらか一方だけを使う。
    type private JoinKeyPairSpec =
        {
            LeftIndex: int
            RightIndex: int
            LeftExpr: Expr option
            RightExpr: Expr option
            FloatKey: bool
        }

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
        Schema.tryAsColumnRef expr
        |> Option.bind (fun r ->
            let hits =
                schema.Columns
                |> Array.indexed
                |> Array.filter (fun (_, c) -> joinRefMatches r c)

            match hits with
            | [| i, _ |] -> Some i
            | _ -> None)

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
