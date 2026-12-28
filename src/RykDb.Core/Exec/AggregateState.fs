// ===========================================================================
// AggregateState — 集約アキュムレータ（Acc/AggContext）の更新・DISTINCT退避・確定。
// 依存: AggFunc / Bytes / Cursor / DbError / DbResult / Eval / ExtSort / Op / SpillSpool / SpillRun / SqlLiteral / SqlValue / SqlValueCompare / ValueCodec / Writer
// ===========================================================================

namespace RykDb.Core

module internal AggregateState =
    /// バケット1件（`Acc`）あたりの上乗せ（レコード・Mapノード・リスト参照）。
    [<Literal>]
    let AccOverheadBytes = 96L

    /// `SeenRuns` のrun 1件あたりの上乗せ（リストセル + パス文字列）。
    [<Literal>]
    let SeenRunOverheadBytes = 64L

    /// バケット辞書エントリ1件あたりの上乗せ（バケット + ノード）。
    [<Literal>]
    let BucketEntryOverheadBytes = 64L

    /// 集約の1項目分のアキュムレータ。
    /// SUM / AVGはREALが現れるまではdecimal、現れた後はdoubleで累積し、最後に型を決める
    /// （整数・DECIMALの丸め誤差を避ける）。
    type Acc =
        {
            Kind: AggFunc
            Count: int64
            SumDecimal: decimal
            SawReal: bool
            SumReal: double
            Min: SqlValue option
            Max: SqlValue option
            /// DISTINCTの重複判定キー（`keyNormalize`）→ 最初に現れた元の値。
            /// 退避時は「キー」と「元の値」を別の列で書く
            /// （再集計はキーで重複排除し、集計値には型・スケールを保った元の値を使う）。
            Seen: Map<SqlValue, SqlValue>
            /// `Seen` の件数。`Map.count` は木全体の走査（O(n)）なので、
            /// 行ごとの上限判定のために件数を別に持つ。
            SeenCount: int
            SeenRuns: string list
        }

    /// 集約の実行状態。
    type AggContext =
        {
            Budget: MemoryBudget
            Resolve: Prepared
            GroupBy: Expr list
            Aggs: (AggFunc * bool * bool * Expr) list
            NormalizeKey: SqlValue array -> SqlValue array
            SeenBytes: Acc list -> int64
            Buckets: System.Collections.Generic.Dictionary<SqlValue array, Acc list>
            OutputKeys: System.Collections.Generic.Dictionary<SqlValue array, SqlValue array>
            FirstSeen: System.Collections.Generic.Dictionary<SqlValue array, int64>
        }

    /// 集約の退避書き込み失敗時にライターを破棄する。
    let aggAbandon (writer: PartitionWriter) (e: DbError) =
        writer.Abandon()
        err e

    /// 数値以外へのSUMの型エラー。
    let private aggSumTypeError (acc: Acc) (v: SqlValue) =
        sprintf "%sは数値だけを受け付けますが%sです" acc.Kind.Name (SqlLiteral.toSqlLiteral v)
        |> DbError.typeError
        |> DbErr

    /// DISTINCT判定用の正規化キーを作る。
    let private aggSeenKeyOf (value: SqlValue option) =
        match value with
        | Some v when not (SqlValue.isNull v) -> Some(SqlValueCompare.keyNormalize v)
        | _ -> None

    /// 既に見た値か。
    let private aggAlreadySeenOf (acc: Acc) (distinct: bool) (seenKey: SqlValue option) =
        distinct && seenKey |> Option.exists (fun k -> Map.containsKey k acc.Seen)

    /// DISTINCTのSeenを更新する（退避判定は呼び出し側）。
    let private aggSeenUpdatedOf (acc: Acc) (distinct: bool) (seenKey: SqlValue option) (value: SqlValue option) =
        if distinct then
            match seenKey, value with
            | Some k, Some original when not (SqlValue.isNull original) ->
                let added = not (Map.containsKey k acc.Seen)

                Map.add k original acc.Seen, (if added then acc.SeenCount + 1 else acc.SeenCount)
            | _ -> acc.Seen, acc.SeenCount
        else
            acc.Seen, acc.SeenCount

    /// DISTINCTのSeen上限を求める。
    let private aggSeenLimitOf (budget: MemoryBudget) =
        if budget.Work < 0L then
            System.Int64.MaxValue
        else
            max 64L (budget.Work / 32L)

    /// 集約値を符号化してBLOBにする（スピル用）。
    let private aggSpillEncode (v: SqlValue) =
        ValueCodec.writeValues [| v |] Writer.Empty
        |> Result.map (fun w -> SqlValue.Blob(Writer.toArray w))

    /// DISTINCTの見た値1件を退避行（キー, 元の値）へ変換する。
    let private aggSpillSeenRowOf (k: SqlValue) (v: SqlValue) =
        aggSpillEncode k
        >>= fun key -> aggSpillEncode v |> Result.map (fun value -> [| key; value |])

    /// DISTINCTの見た値を退避行へ変換する。
    let private aggSpillRowsOf (acc: Acc) =
        acc.Seen |> Map.toList |> List.map (fun (k, v) -> aggSpillSeenRowOf k v) |> all

    /// 退避行をファイルへ書き、runを登録する。
    let private aggSpillWrite (budget: MemoryBudget) (stamp: string) (rows: SqlValue array list) =
        match SpillRun.writeChunk budget.Directory stamp 0 (List.toArray rows) with
        | Ok path ->
            SpillRun.registerRun budget.Scope path
            DbOk path
        | Error e -> DbErr e

    /// 退避後のアキュムレータを作る。
    let private aggSpillAccOf (acc: Acc) (path: string) =
        { acc with
            Seen = Map.empty
            SeenCount = 0
            SeenRuns = path :: acc.SeenRuns
        }

    /// DISTINCTの見た値を退避ファイルへ流す。
    /// 1行は「正規化キー」「元の値」の2列。
    /// キーで重複を判定するので、型・スケールの違う同じ値（`1` と `1.0`）も1つに畳める。
    let private aggSpillSeen (budget: MemoryBudget) (acc: Acc) =
        let stamp = System.Guid.NewGuid().ToString "N"

        match aggSpillRowsOf acc with
        | Ok rows ->
            match aggSpillWrite budget stamp rows with
            | DbOk path -> DbOk(aggSpillAccOf acc path)
            | DbErr e -> DbErr e
        | Error e -> DbErr e

    /// DISTINCTのSeenを更新し、上限を超えたら退避する。
    let private aggUpdateSeen
        (budget: MemoryBudget)
        (acc: Acc)
        (distinct: bool)
        (seenKey: SqlValue option)
        (value: SqlValue option)
        =
        if not distinct then
            DbOk acc
        else
            let newSeen, newSeenCount = aggSeenUpdatedOf acc distinct seenKey value

            let updated =
                { acc with
                    Seen = newSeen
                    SeenCount = newSeenCount
                }

            if int64 newSeenCount > aggSeenLimitOf budget then
                aggSpillSeen budget updated
            else
                DbOk updated

    /// 集約に数える値（`*` はNULL 1個、NULLは数えない）。
    let private aggCountedValue (isStar: bool) (value: SqlValue option) =
        if isStar then
            Some SqlValue.Null
        else
            match value with
            | Some v when not (SqlValue.isNull v) -> Some v
            | _ -> None

    /// REAL加算の非有限を検査する。
    let private aggRealSumOf (sum: double) (finiteInputs: bool) =
        if not (System.Double.IsFinite sum) && finiteInputs then
            DbErr(DbError.constraintViolation "SUMの結果がREALの範囲を超えました")
        else
            DbOk sum

    /// REALの加算（非有限を検査する）。
    let private aggAddReal (acc: Acc) (bump: Acc) (newSeen: Map<SqlValue, SqlValue>) (f: double) =
        let sum = acc.SumReal + float acc.SumDecimal + f

        match aggRealSumOf sum (System.Double.IsFinite acc.SumReal && System.Double.IsFinite f) with
        | DbOk sum ->
            { bump with
                SawReal = true
                SumReal = sum
                SumDecimal = 0M
                Seen = newSeen
            }
            |> DbOk
        | DbErr e -> DbErr e

    /// DECIMALの加算（範囲超過を検査する）。
    let private aggAddDecimal (a: decimal) (b: decimal) =
        let maxD = System.Decimal.MaxValue
        let minD = System.Decimal.MinValue

        if a > 0M && b > 0M && a > maxD - b || a < 0M && b < 0M && a < minD - b then
            DbErr(DbError.constraintViolation "SUMの結果がDECIMALの範囲を超えました")
        else
            DbOk(a + b)

    /// INTEGER / DECIMALの加算（SawRealならREALへ切り替える）。
    let private aggAddNumeric (acc: Acc) (bump: Acc) (newSeen: Map<SqlValue, SqlValue>) (d: decimal) =
        if acc.SawReal then
            let sum = acc.SumReal + float d

            match aggRealSumOf sum (System.Double.IsFinite acc.SumReal) with
            | DbOk sum ->
                { bump with
                    SumReal = sum
                    Seen = newSeen
                }
                |> DbOk
            | DbErr e -> DbErr e
        else
            match aggAddDecimal acc.SumDecimal d with
            | DbOk sum ->
                { bump with
                    SumDecimal = sum
                    Seen = newSeen
                }
                |> DbOk
            | DbErr e -> DbErr e

    /// SUM / AVGの1値加算。
    /// REALは非有限、INTEGER / DECIMALは桁あふれを検査する。
    let private aggAddSum (acc: Acc) (bump: Acc) (newSeen: Map<SqlValue, SqlValue>) (v: SqlValue) =
        match v with
        | SqlValue.Real f -> aggAddReal acc bump newSeen f
        | SqlValue.Int _
        | SqlValue.Decimal _ ->
            match SqlValueCompare.asNumeric v with
            | Some d -> aggAddNumeric acc bump newSeen d
            | None -> DbErr(DbError.internalError "数値の変換に失敗しました（内部不整合）")
        | _ -> aggSumTypeError acc v

    /// 比較結果が更新条件なら新しい値を採用する（MIN/MAXで共有）。
    let private aggBetterValueOf (better: int -> bool) (cur: SqlValue option) (v: SqlValue) =
        match cur with
        | Some c ->
            match SqlValueCompare.compareValuesV v c with
            | DbOk x -> if better x then DbOk(Some v) else DbOk cur
            | DbErr e -> DbErr e
        | None -> DbOk(Some v)

    /// MINを更新する。
    let private aggAddMin (bump: Acc) (newSeen: Map<SqlValue, SqlValue>) (cur: SqlValue option) (v: SqlValue) =
        let updated = { bump with Seen = newSeen }

        match aggBetterValueOf (fun x -> x < 0) cur v with
        | DbOk min -> DbOk { updated with Min = min }
        | DbErr e -> DbErr e

    /// MAXを更新する。
    let private aggAddMax (bump: Acc) (newSeen: Map<SqlValue, SqlValue>) (cur: SqlValue option) (v: SqlValue) =
        let updated = { bump with Seen = newSeen }

        match aggBetterValueOf (fun x -> x > 0) cur v with
        | DbOk max -> DbOk { updated with Max = max }
        | DbErr e -> DbErr e

    /// 1つの値をアキュムレータへ畳み込む。
    let private aggAddValue (acc: Acc) (bump: Acc) (v: SqlValue) (newSeen: Map<SqlValue, SqlValue>) =
        match acc.Kind with
        | AggFunc.Count -> DbOk { bump with Seen = newSeen }
        | AggFunc.Sum
        | AggFunc.Avg -> aggAddSum acc bump newSeen v
        | AggFunc.Min -> aggAddMin bump newSeen acc.Min v
        | AggFunc.Max -> aggAddMax bump newSeen acc.Max v

    /// 集約1項目のアキュムレータ更新（DISTINCT判定と退避を含む）。
    let private aggAddAcc (budget: MemoryBudget) (acc: Acc) (value: SqlValue option) (isStar: bool) (distinct: bool) =
        if isStar && not distinct then
            DbOk { acc with Count = acc.Count + 1L }
        else
            let seenKey = aggSeenKeyOf value

            if aggAlreadySeenOf acc distinct seenKey then
                DbOk acc
            else
                match aggUpdateSeen budget acc distinct seenKey value with
                | DbOk a ->
                    match aggCountedValue isStar value with
                    | Some v ->
                        let bump = { a with Count = a.Count + 1L }

                        match a.Kind with
                        | AggFunc.Count -> DbOk bump
                        | _ -> aggAddValue a bump v a.Seen
                    | None -> DbOk a
                | DbErr e -> DbErr e

    /// 集約引数を評価して1項目を更新する。
    let private aggAdd
        (resolve: Prepared)
        (budget: MemoryBudget)
        (star: bool)
        (distinct: bool)
        (arg: Expr)
        (acc: Acc)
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
        (accs: Acc list)
        (out: Acc list)
        =
        match defs, accs with
        | [], [] -> DbOk(List.rev out)
        | (_, star, distinct, arg) :: defsTail, acc :: accsTail ->
            match aggAdd resolve budget star distinct arg acc row with
            | DbOk next -> aggAddStep aggs resolve budget row defsTail accsTail (next :: out)
            | DbErr e -> DbErr e
        | _ -> DbErr(DbError.internalError "集約の状態数が一致しません（内部不整合）")

    /// 1行をバケットの全アキュムレータへ畳み込む。
    let aggAddToBucket
        (aggs: (AggFunc * bool * bool * Expr) list)
        (resolve: Prepared)
        (budget: MemoryBudget)
        (bucket: Acc list)
        (row: Row)
        =
        match aggs, bucket with
        | [ _, star, distinct, arg ], [ acc ] ->
            match aggAdd resolve budget star distinct arg acc row with
            | DbOk next -> DbOk [ next ]
            | DbErr e -> DbErr e
        | _ -> aggAddStep aggs resolve budget row aggs bucket []

    /// アキュムレータをSQL値へ変換する。
    let aggFinishAcc (acc: Acc) =
        match acc.Kind with
        | AggFunc.Count -> SqlValue.Int acc.Count
        | AggFunc.Sum ->
            if acc.Count = 0L then SqlValue.Null
            elif acc.SawReal then SqlValue.vReal acc.SumReal
            else SqlValue.Decimal acc.SumDecimal
        | AggFunc.Avg ->
            if acc.Count = 0L then
                SqlValue.Null
            elif acc.SawReal then
                SqlValue.vReal (acc.SumReal / float acc.Count)
            else
                SqlValue.vReal (float acc.SumDecimal / float acc.Count)
        | AggFunc.Min -> defaultArg acc.Min SqlValue.Null
        | AggFunc.Max -> defaultArg acc.Max SqlValue.Null

    /// バケットを出力行へ変換する。
    let private aggRowOf (key: SqlValue array) (bucket: Acc list) =
        bucket |> List.map aggFinishAcc |> List.toArray |> Array.append key

    /// グループ出力の固定設定。
    type private AggEmitGroupsConfig =
        {
            OutputKeys: System.Collections.Generic.Dictionary<SqlValue array, SqlValue array>
            Buckets: System.Collections.Generic.Dictionary<SqlValue array, Acc list>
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
        (buckets: System.Collections.Generic.Dictionary<SqlValue array, Acc list>)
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

    /// 残っているSeenを退避する。
    let private aggFlushSeen (budget: MemoryBudget) (acc: Acc) =
        if Map.isEmpty acc.Seen then
            DbOk acc
        else
            aggSpillSeen budget acc

    /// 退避行のキー列（先頭）を比較する。
    let private aggCompareBlob (a: SqlValue array) (b: SqlValue array) =
        match a.[0], b.[0] with
        | SqlValue.Blob x, SqlValue.Blob y -> Bytes.compare x y
        | _ -> 0

    /// 退避済みSeenを開いてキー順に整列する。
    let private aggSortedSeenOf (budget: MemoryBudget) (paths: string list) =
        match SpillSpool.reopen budget.Scope (RowSpool.Disk(paths, 0, -1L)) with
        | Ok src -> ExtSort.sortRowsWithLimit budget () (fun () _ -> DbOk()) aggCompareBlob None src
        | Error e -> Error e

    /// 退避runを忘れる。
    let private aggForgetRuns (budget: MemoryBudget) (paths: string list) =
        SpillRun.forget paths
        paths |> List.iter (SpillRun.forgetRun budget.Scope)

    /// DISTINCT退避行1つをデコードしてアキュムレータへ畳み込む。
    let private aggFoldDistinctOne (a: Acc) (row: Row) =
        match row.[0], row.[1] with
        | SqlValue.Blob key, SqlValue.Blob value ->
            match ValueCodec.readValues (Cursor.create value) with
            | Ok(values, _) ->
                let v = values.[0]
                let bump = { a with Count = a.Count + 1L }

                match aggAddValue a bump v Map.empty with
                | DbOk next -> DbOk(next, Some key)
                | DbErr e -> DbErr e
            | Error e -> DbErr e
        | _ -> DbErr(DbError.internalError "DISTINCT集約の退避行が不正です")

    /// DISTINCT集約の退避行を1つのアキュムレータへ畳み込む再帰本体。
    /// 同じ正規化キーの行は最初の1行だけを使う
    /// （複数のrunに同じキーが現れても1回だけ数える）。
    [<TailCall>]
    let rec private aggFoldDistinct (a: Acc) (previous: byte array option) (op: Op) =
        match Op.next op with
        | OpStep.OpError e -> DbErr e
        | OpStep.OpDone -> DbOk a
        | OpStep.OpRow(row, nxt) ->
            match row.[0] with
            | SqlValue.Blob key when previous = Some key -> aggFoldDistinct a previous nxt
            | SqlValue.Blob _ ->
                match aggFoldDistinctOne a row with
                | DbOk(next, key) -> aggFoldDistinct next key nxt
                | DbErr e -> DbErr e
            | _ -> DbErr(DbError.internalError "DISTINCT集約の退避行が不正です")

    /// 空のアキュムレータを作る。
    let aggEmptyAcc (kind: AggFunc) =
        {
            Kind = kind
            Count = 0L
            SumDecimal = 0M
            SawReal = false
            SumReal = 0.0
            Min = None
            Max = None
            Seen = Map.empty
            SeenCount = 0
            SeenRuns = []
        }

    /// 退避済みSeenをマージして確定アキュムレータを作る。
    let private aggMergeSpilledSeenOf (budget: MemoryBudget) (acc: Acc) =
        let paths = acc.SeenRuns

        match aggSortedSeenOf budget paths with
        | Ok sorted ->
            aggForgetRuns budget paths

            match aggFoldDistinct (aggEmptyAcc acc.Kind) None sorted with
            | DbOk final -> DbOk { final with SeenRuns = [] }
            | DbErr e -> DbErr e
        | Error e ->
            aggForgetRuns budget paths
            DbErr e

    /// 退避済みDISTINCT値をマージして確定させる。
    let private aggFinalizeAcc (budget: MemoryBudget) (acc: Acc) =
        if List.isEmpty acc.SeenRuns then
            DbOk acc
        else
            match aggFlushSeen budget acc with
            | DbOk acc -> aggMergeSpilledSeenOf budget acc
            | DbErr e -> DbErr e

    /// バケットのアキュムレータを確定する。
    let aggFinalizeBucket (budget: MemoryBudget) (bucket: Acc list) =
        bucket |> List.map (aggFinalizeAcc budget >> DbResult.toResult) |> all

    /// 全バケットのアキュムレータを確定して書き戻す。
    let private aggFinalizeBuckets (ctx: AggContext) =
        ctx.Buckets
        |> Seq.map (fun kv -> kv.Key, kv.Value)
        |> List.ofSeq
        |> List.map (fun (k, bucket) -> aggFinalizeBucket ctx.Budget bucket |> Result.map (fun final -> k, final))
        |> all
        |> Result.map (fun finalized -> finalized |> List.iter (fun (k, bucket) -> ctx.Buckets.[k] <- bucket))

    /// 集約結果が0行のときの行を作る。
    let aggEmptyResult =
        List.map (fun (f, _, _, _) -> aggFinishAcc (aggEmptyAcc f)) >> List.toArray

    /// 0行かつGROUP BY無しのときの単一行を出す。
    let private aggEmptyOrOrdered (ctx: AggContext) (order: Row list) =
        if List.isEmpty order && List.isEmpty ctx.GroupBy then
            Op.ofArray [| aggEmptyResult ctx.Aggs |]
        else
            aggEmitGroups ctx.OutputKeys ctx.Buckets (List.rev order)

    /// 全バケットを確定し、グループ出力のOpを作る。
    let aggFinish (ctx: AggContext) (order: Row list) =
        aggFinalizeBuckets ctx |> Result.map (fun () -> aggEmptyOrOrdered ctx order)
