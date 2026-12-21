// ===========================================================================
// OpsJoinHashSpill — ハッシュ結合の退避（パーティション分割・再分割・マージフォールバック）。
// 依存: DbError / DbResult / ExtSort / JoinKeyCodec / MemoryBudget / Op / OpsJoinMerge / Spill / SpillRun / SqlValue / SqlValueCompare / ValueCodec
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
    }

/// ハッシュ結合の共通引数。
type internal HashJoinContext =
    {
        Budget: MemoryBudget
        LeftSchema: Schema
        Left: Op
        LeftKeys: int array
        RightSchema: Schema
        Right: Op
        RightKeys: int array
        FloatKeys: bool array
        Residual: Expr option
    }

module internal OpsJoinHashSpill =
    /// ハッシュ結合の実行中にモジュール内で回す値。
    type HashJoinRun =
        {
            IsLeft: bool
            Context: HashJoinContext
            Spools: System.Collections.Generic.List<RowSpool>
            Stamp: string
        }

    /// 再分割の深さ上限。
    [<Literal>]
    let private MaxPartitionDepth = 4

    /// 再分割の総数の上限（1回で両側16本ずつ作る）。
    [<Literal>]
    let private MaxPartitionSplits = 128

    /// 結合キーを順序保持符号化する。
    /// ハッシュの等値判定をSQLの等値（`DISTINCT` / `ValueSet` と同じ `keyNormalize`）と一致させる:
    /// 整数値のDECIMAL / REALはINTEGERへ、深夜UTCのTIMESTAMPはDATEへ寄せる。
    /// パーティション分割も同じ符号化を使うので、等しいキーは必ず同じパーティションに入る。
    let encodeKey (floatKeys: bool array) (row: Row) (keys: int array) =
        JoinKeyCodec.encodeHashKey row keys floatKeys

    /// パーティション分割用に結合キーを順序保持符号化する。
    let private hashKeyBytes (floatKeys: bool array) (keys: int array) (row: Row) = encodeKey floatKeys row keys

    /// メモリ上のバケットをPartitionWriterへ書き出す。
    let private writeBucketsOf (writer: SpillRun.PartitionWriter) (buckets: Row list array) =
        buckets
        |> Array.mapi (fun i rows ->
            rows
            |> List.rev
            |> List.fold (fun acc r -> acc >>= fun () -> writer.Write(i, r)) (ret ()))
        |> Array.fold (fun acc step -> acc >>= fun () -> step) (ret ())

    /// PartitionWriterを閉じ、失敗時はabandonする。
    let private closePartitionsOf (writer: SpillRun.PartitionWriter) =
        match writer.Close() with
        | Error e ->
            writer.Abandon()
            err e
        | Ok() -> ret ()

    /// 退避したspoolをスコープへ登録して台帳に積む。
    let private hashRegister (run: HashJoinRun) (spool: RowSpool) =
        Spill.registerSpool run.Context.Budget.Scope spool
        run.Spools.Add spool
        spool

    /// 書き出したパーティションのspoolを作業スコープへ登録する。
    let private registerPartitionSpools (run: HashJoinRun) (writer: SpillRun.PartitionWriter) =
        writer.Paths
        |> Array.mapi (fun i p -> hashRegister run (RowSpool.Disk([ p ], writer.Counts.[i], writer.BytesWritten.[i])))

    /// 作業メモリを超えた左のバケットをパーティションへ書き出し、残りを同じ分割へ流す。
    let private spillLeftBuckets (run: HashJoinRun) (keys: int array) (buckets: Row list array) (row: Row) (nxt: Op) =
        SpillRun.openPartitions run.Context.Budget.Directory run.Stamp 0 SpillRun.Partitions
        >>= fun writer ->
            let written = writeBucketsOf writer buckets

            match written with
            | Error e ->
                writer.Abandon()
                err e
            | Ok() ->
                match
                    Spill.fillPartitions
                        writer
                        (hashKeyBytes run.Context.FloatKeys keys)
                        (fun _ row -> row)
                        0L
                        (Op.emit row nxt)
                with
                | Error e ->
                    writer.Abandon()
                    err e
                | Ok _ -> closePartitionsOf writer >>= fun () -> registerPartitionSpools run writer |> ret

    /// メモリ上のバケットをMemory spoolへ変換する。
    let private memorySpoolsOf (buckets: Row list array) =
        buckets
        |> Array.map (fun rows -> RowSpool.Memory(List.rev rows |> List.toArray))

    /// 行の概算バイト数。
    let private rowBytesOf (row: Row) =
        int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

    /// 左側をメモリバケットへ溜め、上限超過時はspoolへ書き出す。
    [<TailCall>]
    let rec private hashPartitionLeftGather
        (run: HashJoinRun)
        (keys: int array)
        (buckets: Row list array)
        (used: int64)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> memorySpoolsOf buckets |> ret
        | OpStep.OpRow(row, nxt) ->
            match hashKeyBytes run.Context.FloatKeys keys row with
            | Error e -> err e
            | Ok key ->
                let size = rowBytesOf row

                if MemoryBudget.exceeded (run.Context.Budget.Work, used + size) then
                    spillLeftBuckets run keys buckets row nxt
                else
                    let p = SpillRun.partitionOfKey 0UL key
                    buckets.[p] <- row :: buckets.[p]
                    hashPartitionLeftGather run keys buckets (used + size) nxt

    /// 左側をパーティションへ分割する。
    /// まずメモリ上の16バケットへ溜め、作業メモリに収まればrunを作らずに返す。
    /// 超えた時点で溜めた行を `PartitionWriter` へ書き出し、残りを既存経路で分割する
    /// （`Op` はone-shotなので、事前判定のために読み切ってからやり直すことはできない）。
    let hashPartitionLeft (run: HashJoinRun) (keys: int array) (src: Op) =
        let buckets = Array.init SpillRun.Partitions (fun _ -> [])
        hashPartitionLeftGather run keys buckets 0L src

    /// 片側をパーティションへ分割し、spoolとして登録する。
    let hashPartitionSide (run: HashJoinRun) (serial: int) (keys: int array) (src: Op) =
        SpillRun.openPartitions run.Context.Budget.Directory run.Stamp serial SpillRun.Partitions
        >>= fun writer ->
            match Spill.fillPartitions writer (hashKeyBytes run.Context.FloatKeys keys) (fun _ row -> row) 0L src with
            | Error e ->
                writer.Abandon()
                err e
            | Ok _ -> closePartitionsOf writer >>= fun () -> registerPartitionSpools run writer |> ret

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
        |> Array.filter (fun (_, _, l, r) -> Spill.spoolCount l > 0 && (isLeft || Spill.spoolCount r > 0))
        |> Array.toList

    /// さらに分割できるか。
    let canSplitOf (depth: int) (splits: int) =
        depth < MaxPartitionDepth && splits < MaxPartitionSplits

    /// バケットをMemory spool列へ変換する。
    /// メモリ上の行をsalt付きパーティションへ振り分ける。
    [<TailCall>]
    let rec private splitMemory (salt: uint64) (floatKeys: bool array) (keys: int array) (buckets: Row list array) =
        function
        | [] -> memorySpoolsOf buckets |> ret
        | row :: rest ->
            match hashKeyBytes floatKeys keys row with
            | Error e -> err e
            | Ok key ->
                let p = SpillRun.partitionOfKey salt key
                buckets.[p] <- row :: buckets.[p]
                splitMemory salt floatKeys keys buckets rest

    /// ディスクspoolをsalt付きで再分割する。
    let private repartitionDiskOf (run: HashJoinRun) (salt: uint64) (side: string) (keys: int array) (path: string) =
        let callStamp = System.Guid.NewGuid().ToString "N"

        SpillRun.repartitionRun
            run.Context.Budget.Directory
            (sprintf "%s-%s-%s" run.Stamp side callStamp)
            0
            SpillRun.Partitions
            salt
            (hashKeyBytes run.Context.FloatKeys keys)
            path
        |> Result.map (
            List.map (fun (p, count, bytes) -> hashRegister run (RowSpool.Disk([ p ], count, bytes)))
            >> Array.ofList
        )

    /// 1つのspoolをsalt付きで再分割する。
    let private hashRepartitionOne (run: HashJoinRun) (salt: uint64) (side: string) (keys: int array) =
        function
        | RowSpool.Memory rows ->
            let buckets = Array.init SpillRun.Partitions (fun _ -> [])
            splitMemory salt run.Context.FloatKeys keys buckets (rows |> Array.toList)
        | RowSpool.Disk([ path ], _, _) -> repartitionDiskOf run salt side keys path
        | RowSpool.Disk _ -> err (DbError.internalError "hash join: パーティションが複数のrunです")

    /// パーティション1組の処理結果。
    type HashJoinStep =
        /// ハッシュ結合のOpを作れた。
        | HashJoinEmit of Op
        /// 再分割したパーティション（深さ, salt, 左, 右）。
        | HashJoinSplit of (int * uint64 * RowSpool * RowSpool) list
        /// 深さ上限に達したのでマージ結合へフォールバックした。
        | HashJoinMergeFallback of Op

    /// 左右のパーティションをsaltを変えて再分割する。
    let hashSplitBoth (run: HashJoinRun) (salt: uint64) (depth: int) lspool rspool =
        let parentLeft = Spill.spoolCount lspool
        let parentRight = Spill.spoolCount rspool

        match hashRepartitionOne run salt "l" run.Context.LeftKeys lspool with
        | Ok lparts ->
            match hashRepartitionOne run salt "r" run.Context.RightKeys rspool with
            | Ok rparts ->
                let pairs = splitPairsOf run.IsLeft depth salt lparts rparts

                let nextDepth =
                    match pairs with
                    | [ _, _, l, r ] when Spill.spoolCount l = parentLeft && Spill.spoolCount r = parentRight ->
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
        | Error e -> Error e
        | Ok rs ->
            match SqlValueCompare.checkComparabilityRep rs row.[i] with
            | DbErr e -> Error e
            | DbOk rs' -> Ok rs'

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
        ExtSort.sortRows (sortBudgetOf budget) [] (checkJoinKey keys) (compareKeyRows keys) src

    /// 深さ上限でマージ結合へフォールバックする。
    let mergeFallbackOf (run: HashJoinRun) (lspool: RowSpool) (rspool: RowSpool) =
        match Spill.reopen run.Context.Budget.Scope lspool with
        | Error e -> err e
        | Ok l ->
            match sortByJoinKey run.Context.Budget run.Context.LeftKeys l with
            | Error e -> err e
            | Ok sortedLeft ->
                match Spill.reopen run.Context.Budget.Scope rspool with
                | Error e -> err e
                | Ok r ->
                    match sortByJoinKey run.Context.Budget run.Context.RightKeys r with
                    | Error e -> err e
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
