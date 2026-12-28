// ===========================================================================
// OpsJoinHashSpill — ハッシュ結合の退避（パーティション分割・再分割・マージフォールバック）。
// 依存: DbError / DbResult / ExtSort / JoinKeyCodec / MemoryBudget / Op / OpsJoinMerge / SpillSpool / SpillRun / SqlValue / SqlValueCompare / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// ハッシュprobe / 索引入れ子ループで共通の走査引数。
type internal JoinProbeContext<'Key> =
    {
        IsLeft: bool
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Residual: Expr option
        KeyFor: Row -> Result<'Key, DbError>
        LookupRows: 'Key -> Result<Op, DbError>
        /// バッチ版のlookup（指定時は左行をブロック単位でまとめて引く）。
        LookupBatch: ('Key array -> Result<Op array, DbError>) option
        /// 1バッチの左行数（0ならLookupRowsを1件ずつ呼ぶ）。
        BatchSize: int
        /// 式キーのprobe用（Noneなら `LeftKeys` と `KeyFor` を使う）。
        LeftKeyMaybeNull: (Row -> Result<'Key option, DbError>) option
    }

/// ハッシュ結合の共通引数。
type internal HashJoinContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        LeftExprs: Expr option array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        RightExprs: Expr option array
        FloatKeys: bool array
        Residual: Expr option
    }

module internal OpsJoinHashSpill =
    /// ハッシュ結合の実行中にモジュール内で回す値。
    type HashJoinRun =
        {
            IsLeft: bool
            Context: HashJoinContext
            LeftKey: JoinKeyPlan
            RightKey: JoinKeyPlan
            Spools: System.Collections.Generic.List<RowSpool>
            Stamp: string
        }

    /// 再分割の深さ上限。
    [<Literal>]
    let private MaxPartitionDepth = 4

    /// 再分割の総数の上限（1回で両側16本ずつ作る）。
    [<Literal>]
    let private MaxPartitionSplits = 128

    /// メモリ上のバケットをPartitionWriterへ書き出す。
    let private writeBucketsOf (writer: PartitionWriter) (buckets: Row list array) =
        buckets
        |> Array.mapi (fun i rows ->
            rows
            |> List.rev
            |> List.fold (fun acc r -> acc >>= fun () -> writer.Write(i, r)) (ret ()))
        |> Array.fold (fun acc step -> acc >>= fun () -> step) (ret ())

    /// PartitionWriterを閉じ、失敗時はabandonする。
    let private closePartitionsOf (writer: PartitionWriter) =
        match writer.Close() with
        | Ok() -> ret ()
        | Error e ->
            writer.Abandon()
            err e

    /// 退避したspoolをスコープへ登録して台帳に積む。
    let private hashRegister (run: HashJoinRun) (spool: RowSpool) =
        SpillSpool.registerSpool run.Context.Budget.Scope spool
        run.Spools.Add spool
        spool

    /// 書き出したパーティションのspoolを作業スコープへ登録する。
    let private registerPartitionSpools (run: HashJoinRun) (writer: PartitionWriter) =
        writer.Paths
        |> Array.mapi (fun i p -> hashRegister run (RowSpool.Disk([ p ], writer.Counts.[i], writer.BytesWritten.[i])))

    /// 作業メモリを超えた左のバケットをパーティションへ書き出し、残りを同じ分割へ流す。
    let private spillLeftBuckets (run: HashJoinRun) (buckets: Row list array) (row: Row) (nxt: Op) =
        SpillPartition.openPartitions run.Context.Budget.Directory run.Stamp 0 SpillPartition.Partitions
        >>= fun writer ->
            let written = writeBucketsOf writer buckets

            match written with
            | Ok() ->
                match
                    SpillPartition.fillPartitions
                        writer
                        (JoinKeyCodec.encodePlanKey run.LeftKey)
                        (fun _ row -> row)
                        0L
                        (Op.emit row nxt)
                with
                | Ok _ -> closePartitionsOf writer >>= fun () -> registerPartitionSpools run writer |> ret
                | Error e ->
                    writer.Abandon()
                    err e
            | Error e ->
                writer.Abandon()
                err e

    /// メモリ上のバケットをMemory spoolへ変換する。
    let private memorySpoolsOf (buckets: Row list array) =
        buckets
        |> Array.map (fun rows -> RowSpool.Memory(List.rev rows |> List.toArray))

    /// 行の概算バイト数。
    let private rowBytesOf (row: Row) =
        int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

    /// 左側をメモリバケットへ溜め、上限超過時はspoolへ書き出す。
    [<TailCall>]
    let rec private hashPartitionLeftGather (run: HashJoinRun) (buckets: Row list array) (used: int64) (cur: Op) =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> memorySpoolsOf buckets |> ret
        | OpStep.OpRow(row, nxt) ->
            match JoinKeyCodec.encodePlanKey run.LeftKey row with
            | Ok key ->
                let size = rowBytesOf row

                if MemoryBudget.exceeded (run.Context.Budget.Work, used + size) then
                    spillLeftBuckets run buckets row nxt
                else
                    let p = SpillPartition.partitionOfKey 0UL key
                    buckets.[p] <- row :: buckets.[p]
                    hashPartitionLeftGather run buckets (used + size) nxt
            | Error e -> err e

    /// 左側をパーティションへ分割する。
    /// まずメモリ上の16バケットへ溜め、作業メモリに収まればrunを作らずに返す。
    /// 超えた時点で溜めた行を `PartitionWriter` へ書き出し、残りを既存経路で分割する
    /// （`Op` はone-shotなので、事前判定のために読み切ってからやり直すことはできない）。
    let hashPartitionLeft (run: HashJoinRun) (src: Op) =
        let buckets = Array.init SpillPartition.Partitions (fun _ -> [])
        hashPartitionLeftGather run buckets 0L src

    /// 片側をパーティションへ分割し、spoolとして登録する。
    let hashPartitionSide (run: HashJoinRun) (serial: int) (plan: JoinKeyPlan) (src: Op) =
        SpillPartition.openPartitions run.Context.Budget.Directory run.Stamp serial SpillPartition.Partitions
        >>= fun writer ->
            match SpillPartition.fillPartitions writer (JoinKeyCodec.encodePlanKey plan) (fun _ row -> row) 0L src with
            | Ok _ -> closePartitionsOf writer >>= fun () -> registerPartitionSpools run writer |> ret
            | Error e ->
                writer.Abandon()
                err e

    /// 再分割後のパーティション対を作る。
    /// INNER結合では左右どちらかが空の対を、LEFT結合では左が空の対を落とす。
    let private splitPairsOf
        (isLeft: bool)
        (depth: int)
        (salt: uint64)
        (lparts: RowSpool array)
        (rparts: RowSpool array)
        =
        Array.map2 (fun l r -> depth + 1, salt + 1UL, l, r) lparts rparts
        |> Array.filter (fun (_, _, l, r) -> SpillSpool.spoolCount l > 0 && (isLeft || SpillSpool.spoolCount r > 0))
        |> Array.toList

    /// さらに分割できるか。
    let canSplitOf (depth: int) (splits: int) =
        depth < MaxPartitionDepth && splits < MaxPartitionSplits

    /// バケットをMemory spool列へ変換する。
    /// メモリ上の行をsalt付きパーティションへ振り分ける。
    [<TailCall>]
    let rec private splitMemory (salt: uint64) (plan: JoinKeyPlan) (buckets: Row list array) =
        function
        | [] -> memorySpoolsOf buckets |> ret
        | row :: rest ->
            match JoinKeyCodec.encodePlanKey plan row with
            | Ok key ->
                let p = SpillPartition.partitionOfKey salt key
                buckets.[p] <- row :: buckets.[p]
                splitMemory salt plan buckets rest
            | Error e -> err e

    /// ディスクspoolをsalt付きで再分割する。
    let private repartitionDiskOf (run: HashJoinRun) (salt: uint64) (side: string) (plan: JoinKeyPlan) (path: string) =
        let callStamp = System.Guid.NewGuid().ToString "N"

        SpillPartition.repartitionRun
            run.Context.Budget.Directory
            (sprintf "%s-%s-%s" run.Stamp side callStamp)
            0
            SpillPartition.Partitions
            salt
            (JoinKeyCodec.encodePlanKey plan)
            path
        |> Result.map (
            List.map (fun (p, count, bytes) -> hashRegister run (RowSpool.Disk([ p ], count, bytes)))
            >> Array.ofList
        )

    /// 1つのspoolをsalt付きで再分割する。
    let private hashRepartitionOne (run: HashJoinRun) (salt: uint64) (side: string) (plan: JoinKeyPlan) =
        function
        | RowSpool.Memory rows ->
            let buckets = Array.init SpillPartition.Partitions (fun _ -> [])
            splitMemory salt plan buckets (rows |> Array.toList)
        | RowSpool.Disk([ path ], _, _) -> repartitionDiskOf run salt side plan path
        | RowSpool.Disk _ -> err (DbError.internalError "hash join: パーティションが複数のrunです")

    /// パーティション1組の処理結果。
    type HashJoinStep =
        /// ハッシュ結合のOpを作れた。
        | HashJoinEmit of Op
        /// 再分割したパーティション（深さ, salt, 左, 右）。
        | HashJoinSplit of (int * uint64 * RowSpool * RowSpool) list
        /// 深さ上限に達したのでマージ結合へフォールバックした。
        | HashJoinMergeFallback of Op
        /// 式キーのためマージ結合できず入れ子ループへフォールバックした。
        | HashJoinNestedFallback of Op

    /// 左右のパーティションをsaltを変えて再分割する。
    let hashSplitBoth (run: HashJoinRun) (salt: uint64) (depth: int) lspool rspool =
        let parentLeft = SpillSpool.spoolCount lspool
        let parentRight = SpillSpool.spoolCount rspool

        match hashRepartitionOne run salt "l" run.LeftKey lspool with
        | Ok lparts ->
            match hashRepartitionOne run salt "r" run.RightKey rspool with
            | Ok rparts ->
                let pairs = splitPairsOf run.IsLeft depth salt lparts rparts

                let nextDepth =
                    match pairs with
                    | [ _, _, l, r ] when SpillSpool.spoolCount l = parentLeft && SpillSpool.spoolCount r = parentRight ->
                        MaxPartitionDepth
                    | _ -> depth + 1

                let pairs = pairs |> List.map (fun (_, s, l, r) -> nextDepth, s, l, r)
                ret (HashJoinSplit pairs)
            | Error e -> err e
        | Error e -> err e

    /// 結合キーでの行の比較（外部ソート用）。
    /// NULLは最小として並べる（NULLキーは結合しないので順序は任意）。
    /// 比較できない値（Unloaded・型不一致）は0を返して並びを保つ。
    /// エラー自体はマージ結合の `compareKeyVectors` が返す。
    /// 結合キーを位置から順に比較する本体。
    [<TailCall>]
    let rec private compareKeyRowsAt (i: int) (keys: int array) (a: Row) (b: Row) =
        if i >= keys.Length then
            0
        else
            match a.[keys.[i]], b.[keys.[i]] with
            | SqlValue.Null, SqlValue.Null -> compareKeyRowsAt (i + 1) keys a b
            | SqlValue.Null, _ -> -1
            | _, SqlValue.Null -> 1
            | x, y ->
                match SqlValueCompare.compareValuesV x y with
                | DbOk 0 -> compareKeyRowsAt (i + 1) keys a b
                | DbOk c -> c
                | DbErr _ -> 0

    /// 結合キー列だけで2行を比較する。
    let private compareKeyRows = compareKeyRowsAt 0

    /// 代表値へ1行の結合キーを追加する。
    let private checkOneJoinKeyOf (row: Row) (acc: Result<(int * SqlValue) list, DbError>) (i: int) =
        match acc with
        | Ok rs ->
            match SqlValueCompare.checkComparabilityRep rs row.[i] with
            | DbOk rs' -> ret rs'
            | DbErr e -> err e
        | Error e -> err e

    /// 結合キーの代表値で比較可能性を検査する（マージフォールバック用）。
    let private checkJoinKey (keys: int array) (reps: (int * SqlValue) list) (row: Row) =
        keys |> Array.fold (checkOneJoinKeyOf row) (Ok reps) |> DbResult.ofResult

    /// 外部ソート用のメモリ上限（作業メモリを超えないようにする）。
    let private sortBudgetOf (budget: MemoryBudget) =
        { budget with
            Sort =
                if budget.Work < 0L then budget.Sort
                elif budget.Sort < 0L then budget.Work
                else min budget.Sort budget.Work
        }

    /// マージ結合フォールバック用に、パーティションのrunをキー順に外部ソートする。
    /// 退避に使うメモリは作業メモリを超えないようにする。
    /// 比較可能性は型クラスごとの代表値で事前検査し、比較関数の `DbErr` が出ないようにする。
    let private sortByJoinKey (budget: MemoryBudget) (keys: int array) (src: Op) =
        ExtSort.sortRowsWithLimit (sortBudgetOf budget) [] (checkJoinKey keys) (compareKeyRows keys) None src

    /// 左行に対する右の一致行を集めるループ本体。
    [<TailCall>]
    let rec private matchingRowsLoop
        (i: int)
        (acc: ResizeArray<Row>)
        (resolve: Prepared)
        (on: Expr)
        (lrow: Row)
        (rightRows: Row array)
        =
        if i >= rightRows.Length then
            Ok acc
        else
            match Eval.matchesJoinedV resolve lrow rightRows.[i] on with
            | DbOk true ->
                acc.Add(Array.append lrow rightRows.[i])
                matchingRowsLoop (i + 1) acc resolve on lrow rightRows
            | DbOk false -> matchingRowsLoop (i + 1) acc resolve on lrow rightRows
            | DbErr e -> Error e

    /// 左行に対する右の一致行を集める（フォールバックの入れ子ループ用）。
    let private matchingRowsOf resolve on lrow rightRows =
        matchingRowsLoop 0 (ResizeArray<Row>()) resolve on lrow rightRows

    /// 入れ子ループのフォールバックの固定設定。
    type private NestedFallbackConfig =
        {
            IsLeft: bool
            Resolve: Prepared
            On: Expr
            RightRows: Row array
            RightWidth: int
        }

    /// 入れ子ループのフォールバックの状態。
    type private NestedFallbackState =
        /// 次の左行を読む。
        | ReadLeft of Op
        /// 左1行の一致行を順に返す（残りの左Opも持つ）。
        | EmitMatches of ResizeArray<Row> * int * Op

    /// 入れ子ループのフォールバックの1ステップ（`Op.ofState` 用）。
    /// <remarks>
    /// 継続として自分自身を `Op.ofState` に渡すため `[<TailCall>]` は付けられない。
    /// 左行の読み飛ばしと一致行の切り替えは末尾再帰で行う。
    /// </remarks>
    let rec private nestedFallbackStep (configObj: obj) (stateObj: obj) =
        let config = unbox<NestedFallbackConfig> configObj
        let state = unbox<NestedFallbackState> stateObj

        match state with
        | ReadLeft cur ->
            match Op.next cur with
            | OpStep.OpDone -> OpStep.OpDone
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpRow(lrow, lnext) ->
                match matchingRowsOf config.Resolve config.On lrow config.RightRows with
                | Ok matches ->
                    if matches.Count = 0 then
                        if config.IsLeft then
                            let padded = JoinKeyCodec.padWithNulls lrow config.RightWidth

                            OpStep.OpRow(padded, Op.ofState configObj (box (ReadLeft lnext)) nestedFallbackStep)
                        else
                            nestedFallbackStep configObj (box (ReadLeft lnext))
                    else
                        nestedFallbackStep configObj (box (EmitMatches(matches, 0, lnext)))
                | Error e -> OpStep.OpError e
        | EmitMatches(matches, i, lnext) ->
            let nextState =
                if i + 1 >= matches.Count then
                    ReadLeft lnext
                else
                    EmitMatches(matches, i + 1, lnext)

            OpStep.OpRow(matches.[i], Op.ofState configObj (box nextState) nestedFallbackStep)

    /// 入れ子ループのフォールバックで左行を1つずつ進める。
    let private nestedFallbackRows
        (run: HashJoinRun)
        (resolve: Prepared)
        (on: Expr)
        (rightRows: Row array)
        (rightWidth: int)
        (cur: Op)
        =
        let config =
            {
                IsLeft = run.IsLeft
                Resolve = resolve
                On = on
                RightRows = rightRows
                RightWidth = rightWidth
            }

        Op.ofState (box config) (box (ReadLeft cur)) nestedFallbackStep

    /// 深さ上限で入れ子ループへフォールバックする（式キー用。residualはON全体）。
    let private nestedFallbackOf (run: HashJoinRun) (lspool: RowSpool) (rspool: RowSpool) =
        match run.Context.Residual with
        | Some on ->
            let resolve =
                EvalPrepare.prepare (Schema.concat run.Context.LeftSchema run.Context.RightSchema) [ on ]

            let rightWidth = run.Context.RightSchema.Columns.Length

            match SpillSpool.reopen run.Context.Budget.Scope rspool with
            | Ok rightOp ->
                match Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue rightOp with
                | Ok rightRows ->
                    match SpillSpool.reopen run.Context.Budget.Scope lspool with
                    | Ok leftOp ->
                        nestedFallbackRows run resolve on rightRows rightWidth leftOp
                        |> HashJoinNestedFallback
                        |> ret
                    | Error e -> err e
                | Error e -> err e
            | Error e -> err e
        | None -> DbError.internalError "式キーのフォールバックにON句がありません" |> err

    /// 深さ上限でマージ結合へフォールバックする。
    /// 式キーは列位置の比較でソートできないため入れ子ループへ落とす。
    let mergeFallbackOf (run: HashJoinRun) (lspool: RowSpool) (rspool: RowSpool) =
        if run.LeftKey.HasExpressions || run.RightKey.HasExpressions then
            nestedFallbackOf run lspool rspool
        else
            match SpillSpool.reopen run.Context.Budget.Scope lspool with
            | Ok l ->
                match sortByJoinKey run.Context.Budget run.Context.LeftKeys l with
                | Ok sortedLeft ->
                    match SpillSpool.reopen run.Context.Budget.Scope rspool with
                    | Ok r ->
                        match sortByJoinKey run.Context.Budget run.Context.RightKeys r with
                        | Ok sortedRight ->
                            OpsJoinMerge.mergeJoinWith
                                run.IsLeft
                                {
                                    Budget = run.Context.Budget
                                    LeftSchema = run.Context.LeftSchema
                                    Left = sortedLeft
                                    LeftKeys = run.Context.LeftKeys
                                    RightSchema = run.Context.RightSchema
                                    Right = sortedRight
                                    RightKeys = run.Context.RightKeys
                                    Residual = run.Context.Residual
                                }
                            |> HashJoinMergeFallback
                            |> ret
                        | Error e -> err e
                    | Error e -> err e
                | Error e -> err e
            | Error e -> err e
