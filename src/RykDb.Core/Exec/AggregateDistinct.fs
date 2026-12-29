// ===========================================================================
// AggregateDistinct — DISTINCT集約のSeen管理・退避・再集計。
// 依存: AggregateState / Bytes / Cursor / DbError / DbResult / ExtSort / MemoryBudget / Op / SpillSpool / SpillRun / SqlValue / SqlValueCompare / ValueCodec / Writer
// ===========================================================================

namespace RykDb.Core

module internal AggregateDistinct =
    /// DISTINCT判定用の正規化キーを作る。
    let aggSeenKeyOf =
        function
        | Some v when not (SqlValue.isNull v) -> Some(SqlValueCompare.keyNormalize v)
        | _ -> None

    /// 既に見た値か。
    let aggAlreadySeenOf (acc: AggregateState.Acc) (distinct: bool) (seenKey: SqlValue option) =
        distinct && seenKey |> Option.exists (fun k -> Map.containsKey k acc.Seen)

    /// DISTINCTのSeenを更新する（退避判定は呼び出し側）。
    let private aggSeenUpdatedOf
        (acc: AggregateState.Acc)
        (distinct: bool)
        (seenKey: SqlValue option)
        (value: SqlValue option)
        =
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
    let private aggSpillRowsOf (acc: AggregateState.Acc) =
        acc.Seen |> Map.toList |> List.map (fun (k, v) -> aggSpillSeenRowOf k v) |> all

    /// 退避行をファイルへ書き、runを登録する。
    let private aggSpillWrite (budget: MemoryBudget) (stamp: string) (rows: SqlValue array list) =
        match SpillRun.writeChunk budget.Directory stamp 0 (List.toArray rows) with
        | Ok path ->
            SpillRun.registerRun budget.Scope path
            DbOk path
        | Error e -> DbErr e

    /// 退避後のアキュムレータを作る。
    let private aggSpillAccOf (acc: AggregateState.Acc) (path: string) =
        { acc with
            Seen = Map.empty
            SeenCount = 0
            SeenRuns = path :: acc.SeenRuns
        }

    /// DISTINCTの見た値を退避ファイルへ流す。
    /// 1行は「正規化キー」「元の値」の2列。
    /// キーで重複を判定するので、型・スケールの違う同じ値（`1` と `1.0`）も1つに畳める。
    let private aggSpillSeen (budget: MemoryBudget) (acc: AggregateState.Acc) =
        let stamp = System.Guid.NewGuid().ToString "N"

        match aggSpillRowsOf acc with
        | Ok rows ->
            match aggSpillWrite budget stamp rows with
            | DbOk path -> DbOk(aggSpillAccOf acc path)
            | DbErr e -> DbErr e
        | Error e -> DbErr e

    /// DISTINCTのSeenを更新し、上限を超えたら退避する。
    let aggUpdateSeen
        (budget: MemoryBudget)
        (acc: AggregateState.Acc)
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

    /// 残っているSeenを退避する。
    let private aggFlushSeen (budget: MemoryBudget) (acc: AggregateState.Acc) =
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
        SpillSpool.reopen budget.Scope (RowSpool.Disk(paths, 0, -1L))
        >>= fun src -> ExtSort.sortRowsWithLimit budget () (fun () _ -> DbOk()) aggCompareBlob None src

    /// 退避runを忘れる。
    let private aggForgetRuns (budget: MemoryBudget) (paths: string list) =
        SpillRun.forget paths
        paths |> List.iter (SpillRun.forgetRun budget.Scope)

    /// DISTINCT退避行1つをデコードしてアキュムレータへ畳み込む。
    let private aggFoldDistinctOne (a: AggregateState.Acc) (row: Row) =
        match row.[0], row.[1] with
        | SqlValue.Blob key, SqlValue.Blob value ->
            match ValueCodec.readValues (Cursor.create value) with
            | Ok(values, _) ->
                let v = values.[0]

                match AggregateState.aggAddRawValue a v with
                | DbOk next -> DbOk(next, Some key)
                | DbErr e -> DbErr e
            | Error e -> DbErr e
        | _ -> DbError.internalError "DISTINCT集約の退避行が不正です" |> DbErr

    /// DISTINCT集約の退避行を1つのアキュムレータへ畳み込む再帰本体。
    /// 同じ正規化キーの行は最初の1行だけを使う
    /// （複数のrunに同じキーが現れても1回だけ数える）。
    [<TailCall>]
    let rec private aggFoldDistinct (a: AggregateState.Acc) (previous: byte array option) (op: Op) =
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
            | _ -> DbError.internalError "DISTINCT集約の退避行が不正です" |> DbErr

    /// 退避済みSeenをマージして確定アキュムレータを作る。
    let private aggMergeSpilledSeenOf (budget: MemoryBudget) (acc: AggregateState.Acc) =
        let paths = acc.SeenRuns

        match aggSortedSeenOf budget paths with
        | Ok sorted ->
            aggForgetRuns budget paths

            match aggFoldDistinct (AggregateState.aggEmptyAcc acc.Kind) None sorted with
            | DbOk final -> DbOk { final with SeenRuns = [] }
            | DbErr e -> DbErr e
        | Error e ->
            aggForgetRuns budget paths
            DbErr e

    /// 退避済みDISTINCT値をマージして確定させる。
    let aggFinalizeAcc (budget: MemoryBudget) (acc: AggregateState.Acc) =
        if List.isEmpty acc.SeenRuns then
            DbOk acc
        else
            match aggFlushSeen budget acc with
            | DbOk acc -> aggMergeSpilledSeenOf budget acc
            | DbErr e -> DbErr e
