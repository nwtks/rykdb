// ===========================================================================
// JoinStrategyInl — インデックス入れ子ループの右走査判定・吸収述語・右Lookup解決。
// 依存: Expr / JoinStrategyLookup / Logical / ScanMethod / Schema / SqlName / TableSchema / TableStats / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal JoinStrategyInl =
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

        JoinStrategyLookup.joinLookupFor (JoinStrategyLookup.lookupCandidatesOf statsOf rightName rightTable) keyNames
        |> Option.bind (fun (lookup, cols) ->
            joinLeftIndices rightSchema keys cols |> Option.map (fun lefts -> lookup, lefts))

    /// INLで右を引く方法を調べる。
    let inlLookupOf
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
        scanOfRight rightTree
        |> Option.bind (fun (rightName, method, rightPreds) ->
            tableOf rightName
            |> Option.bind (fun table ->
                absorbedPredicates table rightName method
                |> Option.bind (fun absorbed ->
                    joinRightLookup statsOf rightName rightSchema table keys
                    |> Option.map (fun (target, leftIndices) ->
                        rightName, target, leftIndices, rightPreds @ absorbed))))
