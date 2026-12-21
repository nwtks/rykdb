// ===========================================================================
// OpsJoinHash — ハッシュ結合（メモリ上のprobe/buildと公開入口）。
// 依存: EvalPrepare / JoinKeyCodec / MemoryBudget / Op / OpsJoinHashSpill / Schema / Spill / SpillRun
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinHash =
    open OpsJoinHashSpill

    /// 左行を右幅までNULLで埋める。
    let private joinPadded (rightWidth: int) (lrow: Row) =
        JoinKeyCodec.padWithNulls lrow rightWidth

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
                    if JoinKeyCodec.hasNullKey lrow ctx.LeftKeys then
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
                    if JoinKeyCodec.hasNullKey lrow ctx.LeftKeys then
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
                match JoinKeyCodec.residualMatches resolve lrow rrow ctx.Residual with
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
            EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (JoinKeyCodec.residualExprs ctx.Residual)

        joinProbeLoop ctx rightWidth resolve ctx.Left

    /// ハッシュ表（キー → 一致行）。1段構築のためResizeArrayをそのまま保持する。
    type private HashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<Row>>

    /// ハッシュ表からキーの行を引く。
    let private lookupHash (table: HashTable) (key: byte array) =
        match table.TryGetValue key with
        | true, bucket -> ret (Op.ofResizeArray bucket)
        | _ -> ret Op.Empty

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
        if JoinKeyCodec.hasNullKey rrow rightKeys then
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
        let rightCount = Spill.spoolCount rspool

        if rightCount = 0 then
            probeHashOf run [||] lspool rspool
        elif
            canSplit
            && rightCount > 1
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
    /// INNER結合では左右どちらかが空の対を、LEFT結合では左が空の対を落とす。
    let private initialWorkOf (isLeft: bool) (lparts: RowSpool array) (rparts: RowSpool array) =
        Array.map2 (fun l r -> 0, 1UL, l, r) lparts rparts
        |> Array.filter (fun (_, _, l, r) -> Spill.spoolCount l > 0 && (isLeft || Spill.spoolCount r > 0))
        |> Array.toList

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
                hashJoinWorkOp run 0 (initialWorkOf run.IsLeft lparts rparts)
                |> onExhausted (cleanupSpoolsOf run)
                |> ret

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
        match JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual with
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
                if JoinKeyCodec.hasNullKey rrow ctx.RightKeys then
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
                match JoinKeyCodec.residualMatches resolve lrow rrow ctx.Residual with
                | DbErr e -> OpStep.OpError e
                | DbOk false -> Op.next (buildLeftEmit ctx table resolve rrow rnext rest)
                | DbOk true -> OpStep.OpRow(Array.append lrow rrow, buildLeftEmit ctx table resolve rrow rnext rest))

    /// 左をハッシュ表にしたINNERハッシュ結合のprobe。
    /// 右行ごとに左の一致行を引き、`左行 ++ 右行` の順で返す（列順は通常のJOINと同じ）。
    let private joinProbeBuildLeft (ctx: HashJoinContext) (table: HashTable) =
        let resolve =
            EvalPrepare.prepare (Schema.concat ctx.LeftSchema ctx.RightSchema) (JoinKeyCodec.residualExprs ctx.Residual)

        buildLeftProbe ctx table resolve ctx.Right

    /// INNER JOIN（ハッシュ結合）。左側をハッシュ表にし、右を1回だけ流す。
    /// 左が小さい場合のメモリ使用量を右のサイズから切り離す。
    /// 左が上限を超えて退避したときは、右をbuildする通常の経路へフォールバックする。
    let innerJoinHashBuildLeft (ctx: HashJoinContext) =
        match JoinKeyCodec.checkResidual ctx.LeftSchema ctx.RightSchema ctx.Residual with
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
