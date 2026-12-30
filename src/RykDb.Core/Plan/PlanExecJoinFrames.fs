// ===========================================================================
// PlanExecJoinFrames — 結合の実行フレーム（JoinFrame / SemiAntiFrame / MarkJoinFrame）の組み立て。
// 依存: JoinPlan / JoinStrategy / Logical / OutputSchema / Schema
// ===========================================================================

namespace RykDb.Core

module internal PlanExecJoinFrames =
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

    /// ONの相関サブクエリを結合後スキーマへ詰め替える。
    let private adaptedOnOf (root: Schema) (leftSchema: Schema) (rightSchema: Schema) (on: Expr) =
        PlanExecJoinCorrelated.adaptCorrelated root (Schema.concat leftSchema rightSchema) on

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
        let on = adaptedOnOf root leftSchema rightSchema on
        makeSemiAntiFrame node isAnti on right leftSchema rightSchema plan, leftSchema

    /// Expr option の相関サブクエリへ行の写しを挟む。
    let private adaptExprOption (root: Schema) (joined: Schema) (e: Expr option) =
        e |> Option.map (PlanExecJoinCorrelated.adaptCorrelated root joined)

    /// JoinKeysの残差を実行時の列並びへ詰め替える。
    let private adaptJoinKeys (root: Schema) (joined: Schema) (keys: JoinKeys option) =
        keys
        |> Option.map (fun k ->
            { k with
                Residual = adaptExprOption root joined k.Residual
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
        let whereOn = PlanExecJoinCorrelated.adaptCorrelated root joined whereOn
        let keyOn = adaptExprOption root joined keyOn
        let nullKey = adaptExprOption root joined nullKey
        let keys = adaptJoinKeys root joined keys
        whereOn, keyOn, nullKey, keys

    /// マーク結合で使えないアルゴリズムを実行可能なものへ落とす。
    /// 式キーのハッシュはマーク結合側が未対応なので入れ子ループへ落とす。
    let private downgradeMarkAlgorithm (keys: JoinKeys option) =
        function
        | _ when keys |> Option.exists _.HasExpressionKeys -> JoinAlgorithm.NestedLoop, None
        | JoinAlgorithm.MergeJoin -> JoinAlgorithm.HashJoin, keys
        | JoinAlgorithm.IndexNestedLoop _ -> JoinAlgorithm.NestedLoop, None
        | other -> other, keys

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
            JoinStrategy.chooseJoinAlgorithmWith statsOf tableOf leftSchema rightSchema None left right whereOn

        downgradeMarkAlgorithm keys algorithm

    /// 実行コンテキストからマーク結合のアルゴリズムとキーを選ぶ。
    let private markAlgorithmFor
        (ctx: ExecContext)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Logical)
        (right: Logical)
        (whereOn: Expr)
        =
        markAlgorithmOf
            (JoinPlan.statsOfContext ctx)
            (OutputSchema.tableOf ctx)
            leftSchema
            rightSchema
            left
            right
            whereOn

    /// INキーからハッシュ引き用のキー対を作る（キー残差が無いときだけ）。
    let private markInKeysOf (leftSchema: Schema) (rightSchema: Schema) (keys: JoinKeys option) (keyOn: Expr option) =
        match keys, keyOn with
        | None, Some k -> JoinStrategyKeys.joinKeyPairsComparable leftSchema rightSchema k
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
        =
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
        let algorithm, keys = markAlgorithmFor ctx leftSchema rightSchema left right whereOn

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
        let on = PlanExecJoinCorrelated.adaptCorrelated root evalSchema on
        let keys = adaptJoinKeys root evalSchema keys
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
        JoinStrategy.chooseJoinAlgorithmWith statsOf tableOf leftSchema rightSchema rightTable left right on

    /// 実行コンテキストから通常結合のアルゴリズム・キー・左キー位置を選ぶ。
    let private joinAlgorithmFor
        (ctx: ExecContext)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (rightTable: TableSchema option)
        (left: Logical)
        (right: Logical)
        (on: Expr)
        =
        joinAlgorithmOf
            (JoinPlan.statsOfContext ctx)
            (OutputSchema.tableOf ctx)
            leftSchema
            rightSchema
            rightTable
            left
            right
            on

    /// 結合実行フレームのレコードを組み立てる。
    let private makeJoinFrame
        (ctx: ExecContext)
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
            BuildSide = JoinPlan.hashBuildSide (JoinPlan.statsOfContext ctx) algorithm kind left right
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

        let algorithm, keys, leftKeyIndices =
            joinAlgorithmFor ctx leftSchema rightSchema rightTable left right on

        let evalSchema = Schema.concat leftSchema rightSchema
        let on, keys = adaptJoinInputs root evalSchema on keys

        let frame =
            makeJoinFrame ctx node kind name on left right leftSchema rightSchema algorithm keys leftKeyIndices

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
