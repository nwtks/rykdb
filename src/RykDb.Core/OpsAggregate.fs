// ===========================================================================
// OpsAggregate — HAVINGと集約。
// ===========================================================================

namespace RykDb.Core

module internal OpsAggregate =
    /// バケット1件（`Acc`）あたりの上乗せ（レコード・Mapノード・リスト参照）。
    [<Literal>]
    let private AccOverheadBytes = 96L

    /// `SeenRuns` のrun 1件あたりの上乗せ（リストセル + パス文字列）。
    [<Literal>]
    let private SeenRunOverheadBytes = 64L

    /// バケット辞書エントリ1件あたりの上乗せ（バケット + ノード）。
    [<Literal>]
    let private BucketEntryOverheadBytes = 64L

    /// HAVINGを張る。
    /// 集約値・グループ値をスロット参照へ置き換えた述語を計画時に1回だけ作り、
    /// 行ごとの評価では列位置を引くだけにする。
    /// 置換後に残った列参照はスロットのスキーマで解決できずNameErrorになる。
    let havingFilter (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) (predicate: Expr) =
        match AggExpr.prepareAggExprs groupBy aggs [ predicate ] with
        | Error e -> err e
        | Ok(resolve, [ p ]) -> ret (fun row -> Eval.matchesWithV resolve row p)
        | Ok _ -> err (DbError.internalError "HAVINGの置換結果が不正です")

    /// 集約の1項目分のアキュムレータ。
    /// SUM / AVGはREALが現れるまではdecimal、現れた後はdoubleで累積し、最後に型を決める
    /// （整数・DECIMALの丸め誤差を避ける）。
    type private Acc =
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
    type private AggContext =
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
    let private aggAbandon (writer: SpillRun.PartitionWriter) (e: DbError) =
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
        | Error e -> DbErr e
        | Ok path ->
            SpillRun.registerRun budget.Scope path
            DbOk path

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
        | Error e -> DbErr e
        | Ok rows -> aggSpillWrite budget stamp rows |> DbResult.map (aggSpillAccOf acc)

    /// DISTINCTのSeenを更新し、上限を超えたら退避する。
    let private aggUpdateSeen
        (budget: MemoryBudget)
        (acc: Acc)
        (distinct: bool)
        (seenKey: SqlValue option)
        (value: SqlValue option)
        =
        let newSeen, newSeenCount = aggSeenUpdatedOf acc distinct seenKey value

        let updated =
            { acc with
                Seen = newSeen
                SeenCount = newSeenCount
            }

        if distinct && int64 newSeenCount > aggSeenLimitOf budget then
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

        aggRealSumOf sum (System.Double.IsFinite acc.SumReal && System.Double.IsFinite f)
        |> DbResult.map (fun sum ->
            { bump with
                SawReal = true
                SumReal = sum
                SumDecimal = 0M
                Seen = newSeen
            })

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

            aggRealSumOf sum (System.Double.IsFinite acc.SumReal)
            |> DbResult.map (fun sum ->
                { bump with
                    SumReal = sum
                    Seen = newSeen
                })
        else
            aggAddDecimal acc.SumDecimal d
            |> DbResult.map (fun sum ->
                { bump with
                    SumDecimal = sum
                    Seen = newSeen
                })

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
        | None -> DbOk(Some v)
        | Some c ->
            match SqlValueCompare.compareValuesV v c with
            | DbErr e -> DbErr e
            | DbOk x -> if better x then DbOk(Some v) else DbOk cur

    /// MINを更新する。
    let private aggAddMin (bump: Acc) (newSeen: Map<SqlValue, SqlValue>) (cur: SqlValue option) (v: SqlValue) =
        let updated = { bump with Seen = newSeen }

        aggBetterValueOf (fun x -> x < 0) cur v
        |> DbResult.map (fun min -> { updated with Min = min })

    /// MAXを更新する。
    let private aggAddMax (bump: Acc) (newSeen: Map<SqlValue, SqlValue>) (cur: SqlValue option) (v: SqlValue) =
        let updated = { bump with Seen = newSeen }

        aggBetterValueOf (fun x -> x > 0) cur v
        |> DbResult.map (fun max -> { updated with Max = max })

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
        let seenKey = aggSeenKeyOf value

        if aggAlreadySeenOf acc distinct seenKey then
            DbOk acc
        else
            match aggUpdateSeen budget acc distinct seenKey value with
            | DbErr e -> DbErr e
            | DbOk a ->
                match aggCountedValue isStar value with
                | None -> DbOk a
                | Some v ->
                    let bump = { a with Count = a.Count + 1L }
                    aggAddValue a bump v a.Seen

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
            | DbErr e -> DbErr e
            | DbOk v -> aggAddAcc budget acc (Some v) false distinct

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
            | DbErr e -> DbErr e
            | DbOk next -> aggAddStep aggs resolve budget row defsTail accsTail (next :: out)
        | _ -> DbErr(DbError.internalError "集約の状態数が一致しません（内部不整合）")

    /// 1行をバケットの全アキュムレータへ畳み込む。
    let private aggAddToBucket
        (aggs: (AggFunc * bool * bool * Expr) list)
        (resolve: Prepared)
        (budget: MemoryBudget)
        (bucket: Acc list)
        (row: Row)
        =
        aggAddStep aggs resolve budget row aggs bucket []

    /// アキュムレータをSQL値へ変換する。
    let private aggFinishAcc (acc: Acc) =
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

    /// 最初の出現順にグループ行を出す。
    [<TailCall>]
    let rec private aggEmitGroups
        (outputKeys: System.Collections.Generic.Dictionary<SqlValue array, SqlValue array>)
        (buckets: System.Collections.Generic.Dictionary<SqlValue array, Acc list>)
        =
        function
        | [] -> Op.Empty
        | key :: rest ->
            Op.compute (fun () ->
                OpStep.OpRow(aggRowOf outputKeys.[key] buckets.[key], aggEmitGroups outputKeys buckets rest))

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
        match Spill.reopen budget.Scope (RowSpool.Disk(paths, 0, -1L)) with
        | Error e -> Error e
        | Ok src -> ExtSort.sortRows budget () (fun () _ -> DbOk()) aggCompareBlob src

    /// 退避runを忘れる。
    let private aggForgetRuns (budget: MemoryBudget) (paths: string list) =
        SpillRun.forget paths
        paths |> List.iter (SpillRun.forgetRun budget.Scope)

    /// DISTINCT退避行1つをデコードしてアキュムレータへ畳み込む。
    let private aggFoldDistinctOne (a: Acc) (row: Row) =
        match row.[0], row.[1] with
        | SqlValue.Blob key, SqlValue.Blob value ->
            match ValueCodec.readValues (Cursor.create value) with
            | Error e -> DbErr e
            | Ok(values, _) ->
                let v = values.[0]
                let bump = { a with Count = a.Count + 1L }

                aggAddValue a bump v Map.empty |> DbResult.map (fun next -> next, Some key)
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
                | DbErr e -> DbErr e
                | DbOk(next, key) -> aggFoldDistinct next key nxt
            | _ -> DbErr(DbError.internalError "DISTINCT集約の退避行が不正です")

    /// 空のアキュムレータを作る。
    let private aggEmptyAcc (kind: AggFunc) =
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
        | Error e ->
            aggForgetRuns budget paths
            DbErr e
        | Ok sorted ->
            aggForgetRuns budget paths

            aggFoldDistinct (aggEmptyAcc acc.Kind) None sorted
            |> DbResult.map (fun final -> { final with SeenRuns = [] })

    /// 退避済みDISTINCT値をマージして確定させる。
    let private aggFinalizeAcc (budget: MemoryBudget) (acc: Acc) =
        if List.isEmpty acc.SeenRuns then
            DbOk acc
        else
            match aggFlushSeen budget acc with
            | DbErr e -> DbErr e
            | DbOk acc -> aggMergeSpilledSeenOf budget acc

    /// バケットのアキュムレータを確定する。
    let private aggFinalizeBucket (budget: MemoryBudget) (bucket: Acc list) =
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
    let private aggEmptyResult =
        List.map (fun (f, _, _, _) -> aggFinishAcc (aggEmptyAcc f)) >> List.toArray

    /// 0行かつGROUP BY無しのときの単一行を出す。
    let private aggEmptyOrOrdered (ctx: AggContext) (order: Row list) =
        if List.isEmpty order && List.isEmpty ctx.GroupBy then
            Op.ofArray [| aggEmptyResult ctx.Aggs |]
        else
            aggEmitGroups ctx.OutputKeys ctx.Buckets (List.rev order)

    /// 全バケットを確定し、グループ出力のOpを作る。
    let private aggFinish (ctx: AggContext) (order: Row list) =
        aggFinalizeBuckets ctx |> Result.map (fun () -> aggEmptyOrOrdered ctx order)

    /// 既存バケットの増分バイト数。
    let private aggGrownBytesOf (ctx: AggContext) (bucket: Acc list) (next: Acc list) =
        max 0L (ctx.SeenBytes next - ctx.SeenBytes bucket)

    /// 使用量が上限を超えるか。
    let private aggExceededOf (ctx: AggContext) (used: int64) (size: int64) =
        MemoryBudget.exceeded (ctx.Budget.Work, used + size)

    /// GROUP BY式1つを評価してキー配列へ詰める。
    let private aggFillOne (resolve: Prepared) (row: Row) (keys: SqlValue array) (i: int) (e: Expr) =
        match Eval.evalWithV resolve row e with
        | DbErr er -> DbErr er
        | DbOk v ->
            keys.[i] <- v
            DbOk()

    /// GROUP BY式を評価してキー配列へ詰める再帰本体。
    [<TailCall>]
    let rec private aggFillKeys (resolve: Prepared) (row: Row) (keys: SqlValue array) (i: int) =
        function
        | [] -> DbOk keys
        | e :: tail ->
            match aggFillOne resolve row keys i e with
            | DbErr er -> DbErr er
            | DbOk() -> aggFillKeys resolve row keys (i + 1) tail

    /// 入力行からGROUP BYキーを作る。
    let private aggKeyOfRow (resolve: Prepared) (groupBy: Expr list) (row: Row) =
        let keys = Array.zeroCreate<SqlValue> groupBy.Length
        aggFillKeys resolve row keys 0 groupBy

    /// GROUP BYキーを符号化する。
    let private aggKeyOf
        (resolve: Prepared)
        (groupBy: Expr list)
        (normalizeKey: SqlValue array -> SqlValue array)
        (r: SqlValue array)
        =
        match aggKeyOfRow resolve groupBy r with
        | DbErr e -> err e
        | DbOk k -> KeyBuilder.ofValues (normalizeKey k)

    /// 退避行に連番を付ける。
    let private aggFrame (s: int64) = Array.append [| SqlValue.Int s |]

    /// グループ表をパーティションへ書き出す。
    let private aggWriteExternal (ctx: AggContext) (writer: SpillRun.PartitionWriter) (startSeq: int64) (start: Op) =
        Spill.fillPartitions writer (aggKeyOf ctx.Resolve ctx.GroupBy ctx.NormalizeKey) aggFrame startSeq start

    /// 退避ライターを閉じる（失敗時は破棄）。
    let private aggCloseWriter (writer: SpillRun.PartitionWriter) =
        match writer.Close() with
        | Error e -> aggAbandon writer e
        | Ok() -> ret ()

    /// 既存バケットをパーティションの初期状態へ変換する。
    let private aggSeedsOf (ctx: AggContext) =
        ctx.Buckets
        |> Seq.map (fun kv ->
            KeyBuilder.ofValues kv.Key
            |> Result.map (fun encoded -> encoded, struct (ctx.OutputKeys.[kv.Key], kv.Value, ctx.FirstSeen.[kv.Key])))
        |> all

    /// 退避行からGROUP BYキー部分を取り出す。
    let private aggFrameRowOf (f: SqlValue array) = Array.sub f 1 (f.Length - 1)

    /// 退避行から連番とGROUP BYキー部分を取り出す。
    let private aggFramePartsOf (f: Row) =
        match f.[0] with
        | SqlValue.Int s -> Ok(s, aggFrameRowOf f)
        | _ -> err (DbError.internalError "GROUP BYの退避行が不正です")

    /// 退避行からGROUP BYキーを復元する。
    let private aggKeyOfFrame
        (resolve: Prepared)
        (groupBy: Expr list)
        (normalizeKey: SqlValue array -> SqlValue array)
        (f: SqlValue array)
        =
        aggFramePartsOf f
        |> Result.bind (fun (_, row) -> aggKeyOf resolve groupBy normalizeKey row)

    /// 空のバケットを作る。
    let private aggNewBucket = List.map (fun (f, _, _, _) -> aggEmptyAcc f)

    /// パーティション畳み込みの初期状態を作る。
    let private aggSeed (aggs: (AggFunc * bool * bool * Expr) list) =
        struct (Array.empty<SqlValue>, aggNewBucket aggs, System.Int64.MaxValue)

    /// 退避行1つをパーティション状態へ畳み込む。
    let private aggAddFrameRow
        (resolve: Prepared)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (budget: MemoryBudget)
        (accs: Acc list)
        (first: int64)
        (s: int64)
        (r: SqlValue array)
        =
        match aggKeyOfRow resolve groupBy r with
        | DbErr e -> err e
        | DbOk k ->
            match aggAddToBucket aggs resolve budget accs r with
            | DbErr e -> err e
            | DbOk next -> ret struct (k, next, min first s)

    /// 退避行をパーティション状態へ畳み込む。
    let private aggAddFrame
        (resolve: Prepared)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (budget: MemoryBudget)
        struct (_, accs: Acc list, first: int64)
        (f: Row)
        =
        aggFramePartsOf f
        |> Result.bind (fun (s, row) -> aggAddFrameRow resolve groupBy aggs budget accs first s row)

    /// SeenRunsのバイト数を見積もる。
    let private aggSeenRunBytes (bucket: Acc list) =
        bucket
        |> List.sumBy (fun a -> int64 (List.length a.SeenRuns) * SeenRunOverheadBytes)

    /// バケットの使用バイト数を見積もる。
    let private aggBucketBytes seenBytes (key: SqlValue array) (bucket: Acc list) =
        int64 (ValueCodec.managedRowBytes key)
        + AccOverheadBytes * int64 bucket.Length
        + seenBytes bucket
        + aggSeenRunBytes bucket
        + BucketEntryOverheadBytes

    /// パーティション状態のバイト数。
    let private aggStateBytes (seenBytes: Acc list -> int64) struct (key: SqlValue array, accs: Acc list, _) =
        aggBucketBytes seenBytes key accs

    /// 退避グループの出力行を作る。
    let private aggGroupRowOf (key: SqlValue array) (first: int64) (finalAccs: Acc list) =
        Array.append [| SqlValue.Int first |] (Array.append key (finalAccs |> List.map aggFinishAcc |> List.toArray))

    /// パーティション状態を出力行へ変換する。
    let private aggEmitGroup (budget: MemoryBudget) struct (key: SqlValue array, accs: Acc list, first: int64) =
        aggFinalizeBucket budget accs
        |> Result.map (fun finalAccs -> Some(aggGroupRowOf key first finalAccs))

    /// 退避パーティションを畳み込む。
    let private aggGroupExternal (ctx: AggContext) (stamp: string) (writer: SpillRun.PartitionWriter) seeds =
        Spill.groupPartitions
            ctx.Budget
            stamp
            (aggKeyOfFrame ctx.Resolve ctx.GroupBy ctx.NormalizeKey)
            (fun () -> aggSeed ctx.Aggs)
            (aggAddFrame ctx.Resolve ctx.GroupBy ctx.Aggs ctx.Budget)
            (aggStateBytes ctx.SeenBytes)
            (aggEmitGroup ctx.Budget)
            seeds
            (writer.Paths |> Array.toList)

    /// 退避行の連番を比較する。
    let private aggCompareFirst (a: SqlValue array) (b: SqlValue array) =
        match a.[0], b.[0] with
        | SqlValue.Int x, SqlValue.Int y -> compare x y
        | _ -> 0

    /// 退避結果を最初の出現順へ並べ、連番列を落とす。
    let private aggSortExternal (ctx: AggContext) (rows: Op) =
        ExtSort.sortRows ctx.Budget () (fun () _ -> DbOk()) aggCompareFirst rows
        |> Result.map (Op.map (fun f -> DbOk(aggFrameRowOf f)))

    /// グループ表をパーティションへ書き出してライターを閉じる。
    let private aggWriteAndCloseOf (ctx: AggContext) (writer: SpillRun.PartitionWriter) (startSeq: int64) (start: Op) =
        match aggWriteExternal ctx writer startSeq start with
        | Error e -> aggAbandon writer e
        | Ok _ ->
            match aggCloseWriter writer with
            | Error e -> err e
            | Ok() -> ret ()

    /// グループ表をパーティションへ退避し、マージ済みの遅延Opを返す。
    let private aggExternalize (ctx: AggContext) (startSeq: int64) (start: Op) =
        let stamp = System.Guid.NewGuid().ToString "N"

        SpillRun.openPartitions ctx.Budget.Directory stamp 0 SpillRun.Partitions
        >>= fun writer ->
            aggWriteAndCloseOf ctx writer startSeq start
            >>= fun () ->
                aggSeedsOf ctx
                >>= fun seeds -> aggGroupExternal ctx stamp writer seeds >>= aggSortExternal ctx

    /// 既存バケットへ1行を畳み込む。
    let private aggAddExistingOf (ctx: AggContext) (bucket: Acc list) (row: Row) =
        aggAddToBucket ctx.Aggs ctx.Resolve ctx.Budget bucket row

    /// 新規バケットを登録する。
    let private aggRegisterNewOf
        (ctx: AggContext)
        (key: SqlValue array)
        (k: SqlValue array)
        (bucket: Acc list)
        (seq: int64)
        =
        ctx.Buckets.[key] <- bucket
        ctx.OutputKeys.[key] <- k
        ctx.FirstSeen.[key] <- seq

    /// 入力行をグループ表へ畳み込む（末尾再帰）。上限超過時は退避する。
    [<TailCall>]
    let rec private aggConsume (ctx: AggContext) (order: Row list) (used: int64) (seq: int64) (cur: Op) =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> aggFinish ctx order
        | OpStep.OpRow(row, nxt) ->
            match aggKeyOfRow ctx.Resolve ctx.GroupBy row with
            | DbErr e -> err e
            | DbOk k ->
                let key = ctx.NormalizeKey k

                match ctx.Buckets.TryGetValue key with
                | true, bucket ->
                    match aggAddExistingOf ctx bucket row with
                    | DbErr e -> err e
                    | DbOk next ->
                        ctx.Buckets.[key] <- next
                        let grown = aggGrownBytesOf ctx bucket next

                        if aggExceededOf ctx used grown then
                            aggExternalize ctx (seq + 1L) nxt
                        else
                            aggConsume ctx order (used + grown) (seq + 1L) nxt
                | _ ->
                    let size = aggBucketBytes ctx.SeenBytes key (aggNewBucket ctx.Aggs)

                    if aggExceededOf ctx used size then
                        aggExternalize ctx seq (Op.emit row nxt)
                    else
                        let bucket = aggNewBucket ctx.Aggs

                        match aggAddExistingOf ctx bucket row with
                        | DbErr e -> err e
                        | DbOk next ->
                            aggRegisterNewOf ctx key k next seq
                            aggConsume ctx (key :: order) (used + size) (seq + 1L) nxt

    /// 準備済みの評価器を検査してから入力を畳み込む。
    let private aggRun (ctx: AggContext) (src: Op) =
        EvalPrepare.checkPrepared ctx.Resolve >>= fun () -> aggConsume ctx [] 0L 0L src

    /// 集約式の評価器を準備する。
    let private aggResolveOf (schema: Schema) (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) =
        EvalPrepare.prepare schema (groupBy @ (aggs |> List.map (fun (_, _, _, e) -> e)))

    /// GROUP BYキーの正規化関数。
    let private aggNormalizeKeyOf = Array.map SqlValueCompare.keyNormalize

    /// Seenのバイト数を見積もる。
    let private aggSeenBytesOf =
        List.sumBy (fun a -> int64 a.SeenCount * ValueCodec.RowOverheadBytes)

    /// 構造等価な辞書を作る。
    let private aggDictionaryOf<'T> () =
        System.Collections.Generic.Dictionary<SqlValue array, 'T>(
            HashIdentity.Structural: System.Collections.Generic.IEqualityComparer<SqlValue array>
        )

    /// 集約の作業領域（辞書・正規化・見積り）を作る。
    let private aggContextOf
        (budget: MemoryBudget)
        (schema: Schema)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        =
        {
            Budget = budget
            Resolve = aggResolveOf schema groupBy aggs
            GroupBy = groupBy
            Aggs = aggs
            NormalizeKey = aggNormalizeKeyOf
            SeenBytes = aggSeenBytesOf
            Buckets = aggDictionaryOf<Acc list>()
            OutputKeys = aggDictionaryOf<SqlValue array>()
            FirstSeen = aggDictionaryOf<int64>()
        }

    /// GROUP BY + 集約。
    /// groupByが空でも集約があれば1グループだけ出す
    /// （`SELECT COUNT(*) FROM空のテーブル` が1行を返すSQLの挙動）。
    /// <remarks>
    /// 入力行は抱え込まない。
    /// メモリは「グループ数 × アキュムレータ」に比例し、行数には比例しない。
    /// グループ数が上限を超えたら以降の行をグループキーでパーティションへ退避し、
    /// パーティションごとに畳み込んでから最初の出現順に並べ直す（`CapacityError` にせず完走する）。
    /// </remarks>
    let aggregate
        (budget: MemoryBudget)
        (schema: Schema)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (src: Op)
        =
        aggRun (aggContextOf budget schema groupBy aggs) src

    /// バケットを確定して出力行を作る（順序付き集約で共有）。
    let private aggOrderedOutputOf (ctx: AggContext) (outKey: SqlValue array) (bucket: Acc list) =
        aggFinalizeBucket ctx.Budget bucket
        |> Result.map (fun finalAccs -> Array.append outKey (finalAccs |> List.map aggFinishAcc |> List.toArray))

    /// 入力がグループキー順に並んでいるときのストリーミング集約。
    /// 隣接行の符号化キーが変わったら前のグループを確定して出す。
    let rec private aggOrderedLoop
        (ctx: AggContext)
        (previous: byte array option)
        (outKey: SqlValue array)
        (bucket: Acc list)
        (cur: Op)
        =
        Op.compute (fun () ->
            match Op.next cur with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                match previous with
                | None ->
                    if List.isEmpty ctx.GroupBy then
                        OpStep.OpRow(aggEmptyResult ctx.Aggs, Op.Empty)
                    else
                        OpStep.OpDone
                | Some _ ->
                    match aggOrderedOutputOf ctx outKey bucket with
                    | Error e -> OpStep.OpError e
                    | Ok outRow -> OpStep.OpRow(outRow, Op.Empty)
            | OpStep.OpRow(row, nxt) ->
                match aggKeyOfRow ctx.Resolve ctx.GroupBy row with
                | DbErr e -> OpStep.OpError e
                | DbOk k ->
                    let normalized = ctx.NormalizeKey k

                    match KeyBuilder.ofValues normalized with
                    | Error e -> OpStep.OpError e
                    | Ok bytes ->
                        match previous with
                        | Some p when Bytes.compare p bytes = 0 ->
                            match aggAddExistingOf ctx bucket row with
                            | DbErr e -> OpStep.OpError e
                            | DbOk next -> Op.next (aggOrderedLoop ctx (Some bytes) outKey next nxt)
                        | Some _ ->
                            match aggOrderedOutputOf ctx outKey bucket with
                            | Error e -> OpStep.OpError e
                            | Ok outRow ->
                                let nextBucket = aggNewBucket ctx.Aggs

                                match aggAddExistingOf ctx nextBucket row with
                                | DbErr e -> OpStep.OpError e
                                | DbOk next -> OpStep.OpRow(outRow, aggOrderedLoop ctx (Some bytes) k next nxt)
                        | None ->
                            let firstBucket = aggNewBucket ctx.Aggs

                            match aggAddExistingOf ctx firstBucket row with
                            | DbErr e -> OpStep.OpError e
                            | DbOk next -> Op.next (aggOrderedLoop ctx (Some bytes) k next nxt))

    /// 入力がグループキー順に並んでいるときの集約（GROUP BYの索引順利用）。
    /// キー順が崩れているとグループが分かれるため、呼び出し側が順序を保証すること。
    let aggregateOrdered
        (budget: MemoryBudget)
        (schema: Schema)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (src: Op)
        =
        let ctx = aggContextOf budget schema groupBy aggs

        EvalPrepare.checkPrepared ctx.Resolve
        |> Result.bind (fun () -> ret (aggOrderedLoop ctx None [||] [] src))
