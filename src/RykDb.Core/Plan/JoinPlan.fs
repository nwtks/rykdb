// ===========================================================================
// JoinPlan — 結合の実行プラン（アルゴリズム・キー・build側）。
// 依存: CostRows / ExecContext / JoinStrategy / Logical / OutputSchema / Predicate
// ===========================================================================

namespace RykDb.Core

/// ハッシュ結合のbuild側。
/// 左が小さいときは左をbuildして右を1回だけ流す。
type internal HashBuildSide =
    | HashBuildRight
    | HashBuildLeft

/// Joinの結合待ち情報。
/// 右部分木のOpは左部分木を評価した後に作る
/// （評価順をleft → right → joinに保つため）。
type internal JoinFrame =
    {
        /// この結合の `Logical` ノード（EXPLAIN ANALYZEの実測行数のキー）。
        Node: Logical
        Kind: JoinKind
        Right: Logical
        On: Expr
        /// 右テーブルを除いたスキーマ（左部分木へ下ろすもの）
        LeftSchema: Schema
        RightSchema: Schema
        /// 右テーブルの参照名（別名含む）
        RightName: string
        Algorithm: JoinAlgorithm
        Keys: JoinKeys option
        /// インデックス列順の左キー位置
        LeftKeyIndices: int array
        /// ハッシュ結合のbuild側
        BuildSide: HashBuildSide
    }

/// セミ/アンチ結合の実行方法（アルゴリズム・キー・索引引きの素材）。
type internal SemiAntiPlan =
    {
        Algorithm: JoinAlgorithm
        Keys: JoinKeys option
        LeftKeyIndices: int array
        RightName: string option
        RightScan: Logical option
        /// 右の内側の文脈（索引と別名の解決に使う）。
        RightContext: ExecContext option
    }

/// セミ / アンチ結合の実行プラン。
/// 出力スキーマは左のみ（右の行は出力しない）。
type internal SemiAntiFrame =
    {
        /// このノード（EXPLAIN ANALYZEの実測行数のキー）。
        Node: Logical
        /// アンチ結合ならtrue。
        IsAnti: bool
        On: Expr
        Right: Logical
        LeftSchema: Schema
        RightSchema: Schema
        Algorithm: JoinAlgorithm
        Keys: JoinKeys option
        /// インデックス列順の左キー位置
        LeftKeyIndices: int array
        /// 索引引きの対象（右の内側のテーブル名）。
        RightName: string option
        /// 索引引きで列マスクを引くための、右の内側の `Scan`。
        RightScan: Logical option
        /// 右の内側の文脈（索引と別名の解決に使う）。
        RightContext: ExecContext option
    }

/// マーク結合の実行プラン。
/// 出力は「左 + マーカー列」。
type internal MarkJoinFrame =
    {
        /// このノード（EXPLAIN ANALYZEの実測行数のキー）。
        Node: Logical
        MarkerName: string
        /// 内側WHERE（相関を含む）。
        WhereOn: Expr
        /// `IN` のキー等値（`EXISTS` ではNone）。
        KeyOn: Expr option
        /// NULLになる条件（`EXISTS` ではNone）。
        NullKey: Expr option
        Right: Logical
        LeftSchema: Schema
        RightSchema: Schema
        Algorithm: JoinAlgorithm
        Keys: JoinKeys option
        /// `IN` のキー（`keyOn`）から取ったハッシュキー。
        /// 相関（`whereOn`）に等値キーが無いときだけ入り、`IN` のキーで内側を引く。
        InKeys: JoinKeys option
        /// インデックス列順の左キー位置
        LeftKeyIndices: int array
    }

module internal JoinPlan =
    /// 文脈からテーブル統計を引く。
    let statsOfContext (ctx: ExecContext) (name: string) = ExecContext.statsOf name ctx

    /// ハッシュ結合のbuild側を推定行数で決める。
    /// LEFT JOINは左行を保存する必要があるため常に右をbuildする。
    let hashBuildSide
        (statsOf: string -> TableStats option)
        (algorithm: JoinAlgorithm)
        (kind: JoinKind)
        (left: Logical)
        (right: Logical)
        =
        match algorithm, kind with
        | JoinAlgorithm.HashJoin, (JoinKind.Inner | JoinKind.Cross) ->
            if CostRows.estimateRowsWith statsOf left < CostRows.estimateRowsWith statsOf right then
                HashBuildLeft
            else
                HashBuildRight
        | _ -> HashBuildRight

    /// セミ/アンチ結合の右（派生テーブル）の内側の `Scan`。
    /// 索引引きの列マスクは、内側の走査が要求するマスクから作る。
    [<TailCall>]
    let rec private innerScanOf =
        function
        | Logical.Scan _ as scan -> Some scan
        | Logical.Filter(_, child) -> innerScanOf child
        | Logical.Derived plan -> innerScanOf plan.Tree
        | _ -> None

    /// セミ/アンチ結合の索引引き候補（右が派生テーブルで、外側が小さいときだけ）。
    let private semiAntiIndexedPlan
        (ctx: ExecContext)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Logical)
        (right: Logical)
        (on: Expr)
        (keys: JoinKeys option)
        =
        match right, keys with
        | Logical.Derived plan, Some _ ->
            JoinStrategyKeys.joinKeyPairs leftSchema rightSchema on
            |> Option.bind (fun strict ->
                let leftRows = CostRows.estimateRowsWith (statsOfContext ctx) left

                if leftRows > JoinStrategy.InlMaxOuterRows then
                    None
                else
                    JoinStrategyInl.joinRightLookupFor
                        (statsOfContext plan.Context)
                        (OutputSchema.tableOf plan.Context)
                        rightSchema
                        plan.Tree
                        strict
                    |> Option.map (fun (rightName, lookup, lefts, extra) ->
                        let residual = Option.toList strict.Residual @ extra |> Predicate.joinConjuncts
                        plan.Context, rightName, lookup, lefts, strict, residual))
        | _ -> None

    /// セミ/アンチ結合の実行方法（アルゴリズム・キー・索引引きの素材）。
    let semiAntiPlan
        (ctx: ExecContext)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Logical)
        (right: Logical)
        (on: Expr)
        =
        let algorithm, keys, leftKeyIndices =
            JoinStrategy.chooseSemiAntiAlgorithmWith
                (statsOfContext ctx)
                (OutputSchema.tableOf ctx)
                leftSchema
                rightSchema
                None
                left
                right
                on

        let indexed = semiAntiIndexedPlan ctx leftSchema rightSchema left right on keys

        match indexed with
        | Some(rightContext, rightName, lookup, lefts, strict, residual) ->
            {
                Algorithm = JoinAlgorithm.IndexNestedLoop lookup
                Keys = Some { strict with Residual = residual }
                LeftKeyIndices = lefts
                RightName = Some rightName
                RightScan = innerScanOf right
                RightContext = Some rightContext
            }
        | None ->
            let algorithm =
                match algorithm with
                | JoinAlgorithm.MergeJoin -> JoinAlgorithm.HashJoin
                | other -> other

            {
                Algorithm = algorithm
                Keys = keys
                LeftKeyIndices = defaultArg leftKeyIndices [||]
                RightName = None
                RightScan = None
                RightContext = None
            }
