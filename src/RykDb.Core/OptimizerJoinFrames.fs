// ===========================================================================
// OptimizerJoinFrames — 結合の実行フレーム（JoinFrame / SemiAntiFrame / MarkJoinFrame）の組み立て。
// ===========================================================================

namespace RykDb.Core

module internal OptimizerJoinFrames =
    /// セミ/アンチ結合の実行フレームのレコードを組み立てる。
    let private makeSemiAntiFrame
        (node: Logical)
        (isAnti: bool)
        (on: Expr)
        (right: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (plan: SemiAntiPlan)
        =
        {
            Node = node
            IsAnti = isAnti
            On = on
            Right = right
            LeftSchema = leftSchema
            RightSchema = rightSchema
            Algorithm = plan.Algorithm
            Keys = plan.Keys
            LeftKeyIndices = plan.LeftKeyIndices
            RightName = plan.RightName
            RightScan = plan.RightScan
            RightContext = plan.RightContext
        }

    /// 結合ノードの左右の出力スキーマを求める。
    let private joinSchemasOf
        (ctx: ExecContext)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (left: Logical)
        (right: Logical)
        =
        OutputSchema.outputOfMemo ctx inSchema memo left, OutputSchema.outputOfMemo ctx inSchema memo right

    /// セミ/アンチ結合の実行フレームを組み立てる。
    /// 右は派生テーブル（decorrelationが作る）を想定し、マージ結合はハッシュ結合へ落とす。
    let buildSemiAntiFrame
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (node: Logical)
        (isAnti: bool)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema, rightSchema = joinSchemasOf ctx memo inSchema left right
        let plan = JoinPlan.semiAntiPlan ctx leftSchema rightSchema left right on

        let on =
            OptimizerJoinExec.adaptCorrelated root (Schema.concat leftSchema rightSchema) on

        makeSemiAntiFrame node isAnti on right leftSchema rightSchema plan, leftSchema

    /// JoinKeysの残差を実行時の列並びへ詰め替える。
    let private adaptJoinKeys (root: Schema) (joined: Schema) (keys: JoinKeys option) =
        keys
        |> Option.map (fun k ->
            { k with
                Residual = k.Residual |> Option.map (OptimizerJoinExec.adaptCorrelated root joined)
            })

    /// マーク結合の式とキー残差を、実行時の列並びへ詰め替える。
    let private adaptMarkInputs
        (root: Schema)
        (joined: Schema)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (keys: JoinKeys option)
        =
        let whereOn = OptimizerJoinExec.adaptCorrelated root joined whereOn
        let keyOn = keyOn |> Option.map (OptimizerJoinExec.adaptCorrelated root joined)
        let nullKey = nullKey |> Option.map (OptimizerJoinExec.adaptCorrelated root joined)
        let keys = adaptJoinKeys root joined keys
        whereOn, keyOn, nullKey, keys

    /// マーク結合で使えるアルゴリズムへ変換する。
    /// マージはハッシュへ、索引入れ子ループは通常の入れ子ループへ落とす。
    let private markAlgorithmOf
        (statsOf: string -> TableStats option)
        (tableOf: string -> TableSchema option)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Logical)
        (right: Logical)
        (whereOn: Expr)
        =
        let algorithm, keys, _ =
            Analyzer.chooseJoinAlgorithmWith statsOf tableOf leftSchema rightSchema None left right whereOn

        match algorithm with
        | JoinAlgorithm.MergeJoin -> JoinAlgorithm.HashJoin, keys
        | JoinAlgorithm.IndexNestedLoop _ -> JoinAlgorithm.NestedLoop, None
        | other -> other, keys

    /// INキーからハッシュ引き用のキー対を作る（キー残差が無いときだけ）。
    let private markInKeysOf (leftSchema: Schema) (rightSchema: Schema) (keys: JoinKeys option) (keyOn: Expr option) =
        match keys, keyOn with
        | None, Some k -> Analyzer.joinKeyPairsComparable leftSchema rightSchema k
        | _ -> None

    /// マーク結合の実行フレームのレコードを組み立てる。
    let private makeMarkFrame
        (node: Logical)
        (markerName: string)
        (right: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (algorithm: JoinAlgorithm)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (keys: JoinKeys option)
        (inKeys: JoinKeys option)
        : MarkJoinFrame =
        {
            Node = node
            MarkerName = markerName
            WhereOn = whereOn
            KeyOn = keyOn
            NullKey = nullKey
            Right = right
            LeftSchema = leftSchema
            RightSchema = rightSchema
            Algorithm = algorithm
            Keys = keys
            InKeys = inKeys
            LeftKeyIndices = [||]
        }

    /// マーク結合の式・キーを実行時の列並びへ詰め替え、INキーを求める。
    let private prepareMarkInputs
        (root: Schema)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (keys: JoinKeys option)
        =
        let joined = Schema.concat leftSchema rightSchema

        let whereOn, keyOn, nullKey, keys =
            adaptMarkInputs root joined whereOn keyOn nullKey keys

        let inKeys = markInKeysOf leftSchema rightSchema keys keyOn
        whereOn, keyOn, nullKey, keys, inKeys

    /// マーク結合の実行フレームを組み立てる。
    /// ハッシュキーは内側WHEREの相関等値だけにする（`IN` キーの等値は残差で評価する）。
    let buildMarkFrame
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (node: Logical)
        (markerName: string)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema, rightSchema = joinSchemasOf ctx memo inSchema left right
        let statsOf = JoinPlan.statsOfContext ctx

        let algorithm, keys =
            markAlgorithmOf statsOf (OutputSchema.tableOf ctx) leftSchema rightSchema left right whereOn

        let whereOn, keyOn, nullKey, keys, inKeys =
            prepareMarkInputs root leftSchema rightSchema whereOn keyOn nullKey keys

        makeMarkFrame node markerName right leftSchema rightSchema algorithm whereOn keyOn nullKey keys inKeys,
        leftSchema

    /// 結合右側の出力スキーマと実テーブル（派生・結合部分木ならNone）。
    let private joinRightSchemaOf
        (ctx: ExecContext)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (name: string)
        (right: Logical)
        =
        match OutputSchema.stripWrappers right with
        | Logical.Derived plan -> plan.Output, None
        | Logical.Join _ -> OutputSchema.outputOfMemo ctx inSchema memo right, None
        | _ ->
            let table = OutputSchema.defaultSchema ctx name
            Schema.ofTable name None table, Some table

    /// 結合のONとキー残差を、実行時の列並びへ詰め替える。
    let private adaptJoinInputs (root: Schema) (evalSchema: Schema) (on: Expr) (keys: JoinKeys option) =
        let on = OptimizerJoinExec.adaptCorrelated root evalSchema on

        let keys =
            keys
            |> Option.map (fun k ->
                { k with
                    Residual = k.Residual |> Option.map (OptimizerJoinExec.adaptCorrelated root evalSchema)
                })

        on, keys

    /// 通常結合のアルゴリズム・キー・左キー位置を選ぶ。
    let private joinAlgorithmOf
        (statsOf: string -> TableStats option)
        (tableOf: string -> TableSchema option)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (rightTable: TableSchema option)
        (left: Logical)
        (right: Logical)
        (on: Expr)
        =
        Analyzer.chooseJoinAlgorithmWith statsOf tableOf leftSchema rightSchema rightTable left right on

    /// 結合実行フレームのレコードを組み立てる。
    let private makeJoinFrame
        (statsOf: string -> TableStats option)
        (node: Logical)
        (kind: JoinKind)
        (name: string)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (algorithm: JoinAlgorithm)
        (keys: JoinKeys option)
        (leftKeyIndices: int array option)
        =
        {
            Node = node
            Kind = kind
            Right = right
            On = on
            LeftSchema = leftSchema
            RightSchema = rightSchema
            RightName = name
            Algorithm = algorithm
            Keys = keys
            LeftKeyIndices = defaultArg leftKeyIndices [||]
            BuildSide = JoinPlan.hashBuildSide statsOf algorithm kind left right
        }

    /// キャッシュに無い結合ノードの実行フレームを組み立てる。
    let private buildUncachedJoinFrame
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (node: Logical)
        (kind: JoinKind)
        (name: string)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        let leftSchema = OutputSchema.outputOfMemo ctx inSchema memo left
        let rightSchema, rightTable = joinRightSchemaOf ctx memo inSchema name right
        let statsOf = JoinPlan.statsOfContext ctx

        let algorithm, keys, leftKeyIndices =
            joinAlgorithmOf statsOf (OutputSchema.tableOf ctx) leftSchema rightSchema rightTable left right on

        let evalSchema = Schema.concat leftSchema rightSchema
        let on, keys = adaptJoinInputs root evalSchema on keys

        let frame =
            makeJoinFrame statsOf node kind name on left right leftSchema rightSchema algorithm keys leftKeyIndices

        frame, leftSchema

    /// ONの相関サブクエリが外側行を読むときの並び。
    let buildJoinFrame
        (ctx: ExecContext)
        (root: Schema)
        (memo: OutputSchemaMemo)
        (inSchema: Schema)
        (node: Logical)
        (kind: JoinKind)
        (name: string)
        (on: Expr)
        (left: Logical)
        (right: Logical)
        =
        match ctx.JoinPlans.TryGetValue(box node) with
        | true, (:? JoinFrame as cached) -> cached, cached.LeftSchema
        | _ -> buildUncachedJoinFrame ctx root memo inSchema node kind name on left right
