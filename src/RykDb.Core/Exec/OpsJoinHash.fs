// ===========================================================================
// OpsJoinHash — ハッシュ結合（パーティション分割を含む）。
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

/// ハッシュ結合の実行中にモジュール内で回す値。
type private HashJoinRun =
    {
        IsLeft: bool
        Context: HashJoinContext
        Spools: System.Collections.Generic.List<RowSpool>
        Stamp: string
    }

module internal OpsJoinHash =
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
    let private encodeKey (floatKeys: bool array) (row: Row) (keys: int array) =
        OpsJoinShared.encodeHashKey row keys floatKeys

    /// 左行を右幅までNULLで埋める。
    let private joinPadded (rightWidth: int) (lrow: Row) =
        OpsJoinShared.padWithNulls lrow rightWidth

    /// バッチlookupの結果を左行へ対応付ける（NULLキーや結果不足は空Op）。
    [<TailCall>]
    let rec private attachProbeBatchRows (acc: (Row * Op) list) (entries: (Row * 'Key option) list) (ops: Op list) =
        match entries, ops with
        | [], _ -> List.rev acc
        | (lrow, None) :: rest, _ -> attachProbeBatchRows ((lrow, Op.Empty) :: acc) rest ops
        | (lrow, Some _) :: rest, op :: restOps -> attachProbeBatchRows ((lrow, op) :: acc) rest restOps
        | (lrow, Some _) :: rest, [] -> attachProbeBatchRows ((lrow, Op.Empty) :: acc) rest []

    /// 結合キーで右側を引く走査（`joinProbe` の左行側）。
    /// バッチlookupが指定されれば左行をブロック単位で集めて1回で引く。
    let rec private joinProbeLoop (ctx: JoinProbeContext<'Key>) (rightWidth: int) (resolve: Prepared) (cur: Op) =
        match ctx.LookupBatch with
        | Some _ -> joinProbeBatch ctx rightWidth resolve ctx.BatchSize [] cur
        | None ->
            Op.pull
                (fun lrow lnext ->
                    if OpsJoinShared.hasNullKey lrow ctx.LeftKeys then
                        if ctx.IsLeft then
                            OpStep.OpRow(joinPadded rightWidth lrow, joinProbeLoop ctx rightWidth resolve lnext)
                        else
                            Op.next (joinProbeLoop ctx rightWidth resolve lnext)
                    else
                        match ctx.KeyFor lrow with
                        | Error e -> OpStep.OpError e
                        | Ok key ->
                            match ctx.LookupRows key with
                            | Error e -> OpStep.OpError e
                            | Ok rows ->
                                Op.next (
                                    joinProbeEmit
                                        ctx
                                        rightWidth
                                        resolve
                                        lrow
                                        (fun () -> joinProbeLoop ctx rightWidth resolve lnext)
                                        rows
                                        false
                                ))
                cur

    /// バッチ結果を左行順にemitする。
    and private joinProbeBatchEmit
        (ctx: JoinProbeContext<'Key>)
        (rightWidth: int)
        (resolve: Prepared)
        (pending: (Row * Op) list)
        (finalNext: Op)
        (lrow: Row)
        (rows: Op)
        =
        joinProbeEmit
            ctx
            rightWidth
            resolve
            lrow
            (fun () -> joinProbeBatchContinue ctx rightWidth resolve pending finalNext)
            rows
            false

    /// ブロックの残りを順にemitする。
    and private joinProbeBatchContinue
        (ctx: JoinProbeContext<'Key>)
        (rightWidth: int)
        (resolve: Prepared)
        (pending: (Row * Op) list)
        (finalNext: Op)
        =
        Op.compute (fun () ->
            match pending with
            | [] -> Op.next (joinProbeLoop ctx rightWidth resolve finalNext)
            | (lrow, rows) :: rest -> Op.next (joinProbeBatchEmit ctx rightWidth resolve rest finalNext lrow rows))

    /// 集めたブロックを1回のバッチlookupで引いて左行順にemitする。
    and private flushProbeBatch
        (ctx: JoinProbeContext<'Key>)
        (rightWidth: int)
        (resolve: Prepared)
        (acc: (Row * 'Key option) list)
        (cur: Op)
        =
        let entries = acc |> List.rev
        let keys = entries |> List.choose snd |> List.toArray

        match ctx.LookupBatch.Value keys with
        | Error e -> Op.compute (fun () -> OpStep.OpError e)
        | Ok ops ->
            Op.compute (fun () ->
                match attachProbeBatchRows [] entries (ops |> Array.toList) with
                | [] -> Op.next cur
                | (lrow, rows) :: rest -> Op.next (joinProbeBatchEmit ctx rightWidth resolve rest cur lrow rows))

    /// 左行をブロック単位で集めてバッチlookupする。
    and private joinProbeBatch
        (ctx: JoinProbeContext<'Key>)
        (rightWidth: int)
        (resolve: Prepared)
        (remaining: int)
        (acc: (Row * 'Key option) list)
        (cur: Op)
        =
        if remaining <= 0 then
            flushProbeBatch ctx rightWidth resolve acc cur
        else
            Op.compute (fun () ->
                match Op.next cur with
                | OpStep.OpDone -> Op.next (flushProbeBatch ctx rightWidth resolve acc cur)
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpRow(lrow, lnext) ->
                    if OpsJoinShared.hasNullKey lrow ctx.LeftKeys then
                        Op.next (joinProbeBatch ctx rightWidth resolve (remaining - 1) ((lrow, None) :: acc) lnext)
                    else
                        match ctx.KeyFor lrow with
                        | Error e -> OpStep.OpError e
                        | Ok key ->
                            Op.next (
                                joinProbeBatch ctx rightWidth resolve (remaining - 1) ((lrow, Some key) :: acc) lnext
                            ))

    /// 結合キーで引いた右行を評価する（`joinProbe` の右行側）。
    and private joinProbeEmit
        (ctx: JoinProbeContext<'Key>)
        (rightWidth: int)
        (resolve: Prepared)
        (lrow: Row)
        (next: unit -> Op)
        (rows: Op)
        (matched: bool)
        =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                if ctx.IsLeft && not matched then
                    OpStep.OpRow(joinPadded rightWidth lrow, next ())
                else
                    Op.next (next ())
            | OpStep.OpRow(rrow, rest) ->
                match OpsJoinShared.residualMatches resolve lrow rrow ctx.Residual with
                | DbErr e -> OpStep.OpError e
                | DbOk false -> Op.next (joinProbeEmit ctx rightWidth resolve lrow next rest matched)
                | DbOk true ->
                    OpStep.OpRow(Array.append lrow rrow, joinProbeEmit ctx rightWidth resolve lrow next rest true))

    /// ハッシュ結合 / インデックス入れ子ループの共通ループ。
    /// `keyFor` は左行からルックアップ用のキーを作る
    /// （ハッシュ結合は符号化したバイト列、インデックス探索は索引列の値）。
    /// lookupRowsは左キーから右の行を返す（空のOpでもよい）。
    /// <remarks>
    /// Op.computeの継続内の相互再帰は「次の行を要求されたとき」に1段ずつ進むので、スタックは積み上がらない。
    /// </remarks>
    let joinProbe (ctx: JoinProbeContext<'Key>) =
        let rightWidth = ctx.RightSchema.Columns.Length

        let resolve =
            EvalPrepare.prepare
                (Schema.concat ctx.LeftSchema ctx.RightSchema)
                (OpsJoinShared.residualExprs ctx.Residual)

        joinProbeLoop ctx rightWidth resolve ctx.Left

    /// ハッシュ表（キー → 一致行）。1段構築のためResizeArrayをそのまま保持する。
    type private HashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>

    /// ハッシュ表からキーの行を引く。
    let private lookupHash (table: HashTable) (key: byte array) =
        match table.TryGetValue key with
        | true, bucket -> ret (Op.ofResizeArray bucket)
        | _ -> ret Op.Empty

    /// パーティション分割用に結合キーを順序保持符号化する。
    let private hashKeyBytes (floatKeys: bool array) (keys: int array) (row: Row) = encodeKey floatKeys row keys

    /// ハッシュ表の1バケットへ行を追加する。
    let private hashAdd (table: HashTable) (key: byte array) (rrow: Row) =
        match table.TryGetValue key with
        | true, bucket -> bucket.Add rrow
        | _ ->
            let bucket = ResizeArray<Row>()
            bucket.Add rrow
            table.[key] <- bucket

    /// 右行1つをハッシュ表へ登録する。
    let private addRightRowOf (table: HashTable) (floatKeys: bool array) (rightKeys: int array) (rrow: Row) =
        if OpsJoinShared.hasNullKey rrow rightKeys then
            OkUnit
        else
            match encodeKey floatKeys rrow rightKeys with
            | Error e -> err e
            | Ok key ->
                hashAdd table key rrow
                OkUnit

    /// 右側のハッシュ表を作る（NULLキーは登録しない）。
    /// キーは順序保持符号化のバイト列（`encodeKey`）なので、
    /// `SqlValue` の構造的等価とSQLの比較が食い違う値（NaNなど）も正しく一致する。
    /// バケットは右入力の順序を保つ（マージ結合と同じ出力順にするため）。
    let private buildHashTable (floatKeys: bool array) (rightRows: Row array) (rightKeys: int array) =
        let table =
            System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>> HashIdentity.Structural

        rightRows
        |> foldOk (fun () rrow -> addRightRowOf table floatKeys rightKeys rrow) ()
        |> Result.map (fun () -> table)

    /// メモリ上の右行でハッシュprobeする。
    let private probeMemoryRightOf (run: HashJoinRun) (rightRows: Row array) =
        buildHashTable run.Context.FloatKeys rightRows run.Context.RightKeys
        >>= fun table ->
            joinProbe
                {
                    IsLeft = run.IsLeft
                    LeftSchema = run.Context.LeftSchema
                    Left = run.Context.Left
                    LeftKeys = run.Context.LeftKeys
                    RightSchema = run.Context.RightSchema
                    Residual = run.Context.Residual
                    KeyFor = fun row -> encodeKey run.Context.FloatKeys row run.Context.LeftKeys
                    LookupRows = lookupHash table
                    LookupBatch = None
                    BatchSize = 0
                }
            |> ret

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
        |> Array.mapi (fun i p -> hashRegister run (RowSpool.Disk([ p ], 0, writer.BytesWritten.[i])))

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
    let private hashPartitionLeft (run: HashJoinRun) (keys: int array) (src: Op) =
        let buckets = Array.init SpillRun.Partitions (fun _ -> [])
        hashPartitionLeftGather run keys buckets 0L src

    /// 片側をパーティションへ分割し、spoolとして登録する。
    let private hashPartitionSide (run: HashJoinRun) (serial: int) (keys: int array) (src: Op) =
        SpillRun.openPartitions run.Context.Budget.Directory run.Stamp serial SpillRun.Partitions
        >>= fun writer ->
            match Spill.fillPartitions writer (hashKeyBytes run.Context.FloatKeys keys) (fun _ row -> row) 0L src with
            | Error e ->
                writer.Abandon()
                err e
            | Ok _ -> closePartitionsOf writer >>= fun () -> registerPartitionSpools run writer |> ret

    /// 再分割後のパーティション対を作る。
    let private splitPairsOf (depth: int) (salt: uint64) (lparts: RowSpool array) (rparts: RowSpool array) =
        Array.map2 (fun l r -> depth + 1, salt + 1UL, l, r) lparts rparts
        |> Array.toList

    /// さらに分割できるか。
    let private canSplitOf (depth: int) (splits: int) =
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
            List.map (fun (p, bytes) -> hashRegister run (RowSpool.Disk([ p ], 0, bytes)))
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
    type private HashJoinStep =
        /// ハッシュ結合のOpを作れた。
        | HashJoinEmit of Op
        /// 再分割したパーティション（深さ, salt, 左, 右）。
        | HashJoinSplit of (int * uint64 * RowSpool * RowSpool) list
        /// 深さ上限に達したのでマージ結合へフォールバックした。
        | HashJoinMergeFallback of Op

    /// 左右のパーティションをsaltを変えて再分割する。
    let private hashSplitBoth (run: HashJoinRun) (salt: uint64) (depth: int) lspool rspool =
        match hashRepartitionOne run salt "l" run.Context.LeftKeys lspool with
        | Ok lparts ->
            match hashRepartitionOne run salt "r" run.Context.RightKeys rspool with
            | Ok rparts -> ret (HashJoinSplit(splitPairsOf depth salt lparts rparts))
            | Error e -> err e
        | Error e -> err e

    /// 右をハッシュ表にして左をprobeする。
    let private probeHashOf (run: HashJoinRun) (rightRows: Row array) (lspool: RowSpool) (rspool: RowSpool) =
        match buildHashTable run.Context.FloatKeys rightRows run.Context.RightKeys with
        | Error e -> err e
        | Ok table ->
            Spill.forgetSpool run.Context.Budget.Scope rspool
            Spill.deleteSpool rspool

            match Spill.reopen run.Context.Budget.Scope lspool with
            | Error e -> err e
            | Ok l ->
                joinProbe
                    {
                        IsLeft = run.IsLeft
                        LeftSchema = run.Context.LeftSchema
                        Left = l
                        LeftKeys = run.Context.LeftKeys
                        RightSchema = run.Context.RightSchema
                        Residual = run.Context.Residual
                        KeyFor = fun row -> encodeKey run.Context.FloatKeys row run.Context.LeftKeys
                        LookupRows = lookupHash table
                        LookupBatch = None
                        BatchSize = 0
                    }
                |> HashJoinEmit
                |> ret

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
    let private mergeFallbackOf (run: HashJoinRun) (lspool: RowSpool) (rspool: RowSpool) =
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

    /// パーティション1組を処理する。
    /// メモリに載ればハッシュ表を作ってprobeし、超過なら再分割、深さ上限ならマージ結合へ落とす。
    let private hashJoinStep
        (run: HashJoinRun)
        (depth: int)
        (salt: uint64)
        (canSplit: bool)
        (lspool: RowSpool)
        (rspool: RowSpool)
        =
        if
            canSplit
            && MemoryBudget.exceeded (run.Context.Budget.Work, Spill.spoolBytes rspool)
        then
            hashSplitBoth run salt depth lspool rspool
        else
            match Spill.loadSpoolLimited run.Context.Budget.Work rspool with
            | Ok(Some rightRows) -> probeHashOf run rightRows lspool rspool
            | Ok None when canSplit -> hashSplitBoth run salt depth lspool rspool
            | Ok None -> mergeFallbackOf run lspool rspool
            | Error e -> err e

    /// パーティションを1つずつ遅延処理する。
    /// 先頭の1行を返す前に全パーティションのハッシュ表を作らない
    /// （LIMITや早期終了で残りを構築しない）。
    /// 再帰は `Op.compute` の継続内で1パーティションずつ進む（スタックは積まれない）。
    let rec private hashJoinWorkOp (run: HashJoinRun) (splits: int) (work: (int * uint64 * RowSpool * RowSpool) list) =
        Op.compute (fun () ->
            match work with
            | [] -> OpStep.OpDone
            | (depth, salt, lspool, rspool) :: rest ->
                let canSplit = canSplitOf depth splits

                match hashJoinStep run depth salt canSplit lspool rspool with
                | Error e -> OpStep.OpError e
                | Ok(HashJoinEmit op) -> Op.next (Op.append op (hashJoinWorkOp run splits rest))
                | Ok(HashJoinSplit next) -> Op.next (hashJoinWorkOp run (splits + 1) (next @ rest))
                | Ok(HashJoinMergeFallback op) -> Op.next (Op.append op (hashJoinWorkOp run splits rest)))

    /// 退避spoolをすべて忘れて削除する。
    /// 初期パーティション対を作る。
    let private initialWorkOf (lparts: RowSpool array) (rparts: RowSpool array) =
        Array.map2 (fun l r -> 0, 1UL, l, r) lparts rparts |> Array.toList

    /// 結合結果が尽きたら `cleanup` を呼ぶ（退避したファイルを確実に消す）。
    let rec private onExhausted (cleanup: unit -> unit) (cur: Op) =
        Op.compute (fun () ->
            match Op.next cur with
            | OpStep.OpDone ->
                cleanup ()
                OpStep.OpDone
            | OpStep.OpError e ->
                cleanup ()
                OpStep.OpError e
            | OpStep.OpRow(row, nxt) -> OpStep.OpRow(row, onExhausted cleanup nxt))

    let private cleanupSpoolsOf (run: HashJoinRun) =
        fun () ->
            for sp in run.Spools do
                Spill.forgetSpool run.Context.Budget.Scope sp
                Spill.deleteSpool sp

    /// ハッシュ結合の外部版。
    /// 両側を結合キーで `Spill.Partitions` 本に分割し、
    /// 各パーティションの右をハッシュ表にして左をprobeする。
    /// 上限を超えるパーティションはsaltを変えて再分割し、
    /// 深さ上限でマージ結合へフォールバックする。
    /// <remarks>
    /// 出力順はパーティション順（ORDER BYが無い限りSQLは順序を保証しない）。
    /// 一時ファイルは `Spill.registerSpool` で `ScanScope` に登録する。
    /// `joinWork` は明示スタックで1パーティションずつ処理する。
    /// </remarks>
    let private hashJoinPartitioned (run: HashJoinRun) =
        hashPartitionLeft run run.Context.LeftKeys run.Context.Left
        >>= fun lparts ->
            hashPartitionSide run SpillRun.Partitions run.Context.RightKeys run.Context.Right
            >>= fun rparts ->
                ret (
                    hashJoinWorkOp run 0 (initialWorkOf lparts rparts)
                    |> onExhausted (cleanupSpoolsOf run)
                )

    /// 退避した右行を外部ハッシュ結合で処理する。
    let private probeSpilledRightOf (run: HashJoinRun) (spool: RowSpool) =
        Spill.forgetSpool run.Context.Budget.Scope spool

        Spill.reopen run.Context.Budget.Scope spool
        >>= fun rightRows ->
            hashJoinPartitioned
                { run with
                    Context = { run.Context with Right = rightRows }
                }

    /// ハッシュ結合の共通本体。`isLeft` だけがINNER / LEFTの差。
    let private hashJoinWith (isLeft: bool) (ctx: HashJoinContext) =
        match OpsJoinShared.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual with
        | Error e -> err e
        | Ok() ->
            let run =
                {
                    IsLeft = isLeft
                    Context = ctx
                    Spools = System.Collections.Generic.List<RowSpool>()
                    Stamp = System.Guid.NewGuid().ToString "N"
                }

            Spill.spool ctx.Budget ctx.Right
            >>= function
                | RowSpool.Memory rightRows -> probeMemoryRightOf run rightRows
                | spool -> probeSpilledRightOf run spool

    /// INNER JOIN（ハッシュ結合）。右側をハッシュ表にする。
    let innerJoinHash = hashJoinWith false

    /// LEFT JOIN（ハッシュ結合）。
    let leftJoinHash = hashJoinWith true

    /// 左build版ハッシュ結合のprobe（右行を1つずつ進める）。
    let rec private buildLeftProbe (ctx: HashJoinContext) (table: HashTable) (resolve: Prepared) (cur: Op) =
        Op.pull
            (fun rrow rnext ->
                if OpsJoinShared.hasNullKey rrow ctx.RightKeys then
                    Op.next (buildLeftProbe ctx table resolve rnext)
                else
                    match encodeKey ctx.FloatKeys rrow ctx.RightKeys with
                    | Error e -> OpStep.OpError e
                    | Ok key ->
                        match lookupHash table key with
                        | Error e -> OpStep.OpError e
                        | Ok rows -> Op.next (buildLeftEmit ctx table resolve rrow rnext rows))
            cur

    /// 左build版ハッシュ結合の一致行を出す。
    and private buildLeftEmit
        (ctx: HashJoinContext)
        (table: HashTable)
        (resolve: Prepared)
        (rrow: Row)
        (rnext: Op)
        (rows: Op)
        =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone -> Op.next (buildLeftProbe ctx table resolve rnext)
            | OpStep.OpRow(lrow, rest) ->
                match OpsJoinShared.residualMatches resolve lrow rrow ctx.Residual with
                | DbErr e -> OpStep.OpError e
                | DbOk false -> Op.next (buildLeftEmit ctx table resolve rrow rnext rest)
                | DbOk true -> OpStep.OpRow(Array.append lrow rrow, buildLeftEmit ctx table resolve rrow rnext rest))

    /// 左をハッシュ表にしたINNERハッシュ結合のprobe。
    /// 右行ごとに左の一致行を引き、`左行 ++ 右行` の順で返す（列順は通常のJOINと同じ）。
    let private joinProbeBuildLeft (ctx: HashJoinContext) (table: HashTable) =
        let resolve =
            EvalPrepare.prepare
                (Schema.concat ctx.LeftSchema ctx.RightSchema)
                (OpsJoinShared.residualExprs ctx.Residual)

        buildLeftProbe ctx table resolve ctx.Right

    /// INNER JOIN（ハッシュ結合）。左側をハッシュ表にし、右を1回だけ流す。
    /// 左が小さい場合のメモリ使用量を右のサイズから切り離す。
    /// 左が上限を超えて退避したときは、右をbuildする通常の経路へフォールバックする。
    let innerJoinHashBuildLeft (ctx: HashJoinContext) =
        match OpsJoinShared.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual with
        | Error e -> err e
        | Ok() ->
            Spill.spool ctx.Budget ctx.Left
            >>= function
                | RowSpool.Memory leftRows ->
                    buildHashTable ctx.FloatKeys leftRows ctx.LeftKeys
                    >>= fun table -> ret (joinProbeBuildLeft ctx table)
                | spool ->
                    Spill.forgetSpool ctx.Budget.Scope spool

                    Spill.reopen ctx.Budget.Scope spool
                    >>= fun leftRows -> innerJoinHash { ctx with Left = leftRows }
