// ===========================================================================
// AggregateBucket — GROUP BYキー評価、バケットの更新・確定、グループ出力。
// 依存: AggregateDistinct / AggregateState / DbError / DbResult / Eval / KeyBuilder / MemoryBudget / Op / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal AggregateBucket =
    /// GROUP BY式1つを評価してキー配列へ詰める。
    let private aggFillOne (resolve: Prepared) (row: Row) (keys: SqlValue array) (i: int) (e: Expr) =
        match Eval.evalWithV resolve row e with
        | DbOk v ->
            keys.[i] <- v
            DbOk()
        | DbErr er -> DbErr er

    /// GROUP BY式を評価してキー配列へ詰める再帰本体。
    [<TailCall>]
    let rec private aggFillKeys (resolve: Prepared) (row: Row) (keys: SqlValue array) (i: int) =
        function
        | [] -> DbOk keys
        | e :: tail ->
            match aggFillOne resolve row keys i e with
            | DbOk() -> aggFillKeys resolve row keys (i + 1) tail
            | DbErr er -> DbErr er

    /// 入力行からGROUP BYキーを作る。
    let aggKeyOfRow (resolve: Prepared) (groupBy: Expr list) (row: Row) =
        match groupBy with
        | [] -> DbOk Array.empty<SqlValue>
        | _ ->
            let keys = Array.zeroCreate<SqlValue> groupBy.Length
            aggFillKeys resolve row keys 0 groupBy

    /// GROUP BYキーを符号化する。
    let aggKeyOf
        (resolve: Prepared)
        (groupBy: Expr list)
        (normalizeKey: SqlValue array -> SqlValue array)
        (r: SqlValue array)
        =
        match groupBy with
        | [] -> ret Array.empty<byte>
        | _ ->
            match aggKeyOfRow resolve groupBy r with
            | DbOk k -> KeyBuilder.ofValues (normalizeKey k)
            | DbErr e -> err e

    /// 集約に数える値（`*` はNULL 1個、NULLは数えない）。
    let private aggCountedValue (isStar: bool) (value: SqlValue option) =
        if isStar then
            Some SqlValue.Null
        else
            match value with
            | Some v when not (SqlValue.isNull v) -> Some v
            | _ -> None

    /// 集約1項目のアキュムレータ更新（DISTINCT判定と退避を含む）。
    let private aggAddAcc
        (budget: MemoryBudget)
        (acc: AggregateState.Acc)
        (value: SqlValue option)
        (isStar: bool)
        (distinct: bool)
        =
        if isStar && not distinct then
            DbOk { acc with Count = acc.Count + 1L }
        else
            let seenKey = AggregateDistinct.aggSeenKeyOf value

            if AggregateDistinct.aggAlreadySeenOf acc distinct seenKey then
                DbOk acc
            else
                match AggregateDistinct.aggUpdateSeen budget acc distinct seenKey value with
                | DbOk a ->
                    match aggCountedValue isStar value with
                    | Some v -> AggregateState.aggAddRawValue a v
                    | None -> DbOk a
                | DbErr e -> DbErr e

    /// 集約引数を評価して1項目を更新する。
    let private aggAdd
        (resolve: Prepared)
        (budget: MemoryBudget)
        (star: bool)
        (distinct: bool)
        (arg: Expr)
        (acc: AggregateState.Acc)
        (row: Row)
        =
        if star then
            aggAddAcc budget acc None true distinct
        else
            match Eval.evalWithV resolve row arg with
            | DbOk v -> aggAddAcc budget acc (Some v) false distinct
            | DbErr e -> DbErr e

    /// 1行をバケットの全アキュムレータへ畳み込む再帰本体。
    [<TailCall>]
    let rec private aggAddStep
        (aggs: (AggFunc * bool * bool * Expr) list)
        (resolve: Prepared)
        (budget: MemoryBudget)
        (row: Row)
        (defs: (AggFunc * bool * bool * Expr) list)
        (accs: AggregateState.Acc list)
        (out: AggregateState.Acc list)
        =
        match defs, accs with
        | [], [] -> DbOk(List.rev out)
        | (_, star, distinct, arg) :: defsTail, acc :: accsTail ->
            match aggAdd resolve budget star distinct arg acc row with
            | DbOk next -> aggAddStep aggs resolve budget row defsTail accsTail (next :: out)
            | DbErr e -> DbErr e
        | _ -> DbError.internalError "集約の状態数が一致しません（内部不整合）" |> DbErr

    /// 1行をバケットの全アキュムレータへ畳み込む。
    let aggAddToBucket
        (aggs: (AggFunc * bool * bool * Expr) list)
        (resolve: Prepared)
        (budget: MemoryBudget)
        (bucket: AggregateState.Acc list)
        (row: Row)
        =
        match aggs, bucket with
        | [ _, star, distinct, arg ], [ acc ] ->
            match aggAdd resolve budget star distinct arg acc row with
            | DbOk next -> DbOk [ next ]
            | DbErr e -> DbErr e
        | _ -> aggAddStep aggs resolve budget row aggs bucket []

    /// 空のバケットを作る。
    let aggNewBucket (aggs: (AggFunc * bool * bool * Expr) list) =
        aggs |> List.map (fun (f, _, _, _) -> AggregateState.aggEmptyAcc f)

    /// バケットを出力行へ変換する。
    let private aggRowOf (key: SqlValue array) (bucket: AggregateState.Acc list) =
        bucket
        |> List.map AggregateState.aggFinishAcc
        |> List.toArray
        |> Array.append key

    /// グループ出力の固定設定。
    type private AggEmitGroupsConfig =
        {
            OutputKeys: System.Collections.Generic.Dictionary<SqlValue array, SqlValue array>
            Buckets: System.Collections.Generic.Dictionary<SqlValue array, AggregateState.Acc list>
        }

    /// 最初の出現順にグループ行を出す1ステップ。
    /// <remarks>
    /// 継続として自分自身を `Op.ofState` に渡すため `[<TailCall>]` は付けられない。
    /// </remarks>
    let rec private aggEmitGroupsStep (configObj: obj) (keysObj: obj) =
        match unbox<SqlValue array list> keysObj with
        | [] -> OpStep.OpDone
        | key :: rest ->
            let config = unbox<AggEmitGroupsConfig> configObj

            OpStep.OpRow(
                aggRowOf config.OutputKeys.[key] config.Buckets.[key],
                Op.ofState configObj (box rest) aggEmitGroupsStep
            )

    /// 最初の出現順にグループ行を出す。
    let private aggEmitGroups
        (outputKeys: System.Collections.Generic.Dictionary<SqlValue array, SqlValue array>)
        (buckets: System.Collections.Generic.Dictionary<SqlValue array, AggregateState.Acc list>)
        (keys: SqlValue array list)
        =
        match keys with
        | [] -> Op.Empty
        | _ ->
            let config =
                {
                    OutputKeys = outputKeys
                    Buckets = buckets
                }

            Op.ofState (box config) (box keys) aggEmitGroupsStep

    /// バケットのアキュムレータを確定する。
    let aggFinalizeBucket (budget: MemoryBudget) (bucket: AggregateState.Acc list) =
        bucket
        |> List.map (AggregateDistinct.aggFinalizeAcc budget >> DbResult.toResult)
        |> all

    /// 全バケットのアキュムレータを確定して書き戻す。
    let private aggFinalizeBuckets (ctx: AggregateState.AggContext) =
        ctx.Buckets
        |> Seq.map (fun kv -> kv.Key, kv.Value)
        |> List.ofSeq
        |> List.map (fun (k, bucket) -> aggFinalizeBucket ctx.Budget bucket |> Result.map (fun final -> k, final))
        |> all
        |> Result.map (fun finalized -> finalized |> List.iter (fun (k, bucket) -> ctx.Buckets.[k] <- bucket))

    /// 0行かつGROUP BY無しのときの単一行を出す。
    let private aggEmptyOrOrdered (ctx: AggregateState.AggContext) (order: Row list) =
        if List.isEmpty order && List.isEmpty ctx.GroupBy then
            Op.ofArray [| AggregateState.aggEmptyResult ctx.Aggs |]
        else
            aggEmitGroups ctx.OutputKeys ctx.Buckets (List.rev order)

    /// 全バケットを確定し、グループ出力のOpを作る。
    let aggFinish (ctx: AggregateState.AggContext) (order: Row list) =
        aggFinalizeBuckets ctx |> Result.map (fun () -> aggEmptyOrOrdered ctx order)
