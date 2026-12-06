// ===========================================================================
// OpsJoinMerge — マージ結合。
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinMerge =
    /// マージ結合の入力側の状態。
    /// `MergeStart` はまだ1行も取り出していない入力、`MergeAt` は現在行と続き。
    type private MergeSide =
        | MergeStart of Op
        | MergeAt of SqlValue array * Op
        | MergeDone

    /// Opから次の1行を先読みする。
    let private mergeSideFromOp (op: Op) =
        match Op.next op with
        | OpStep.OpError e -> DbErr e
        | OpStep.OpDone -> DbOk MergeDone
        | OpStep.OpRow(row, rest) -> DbOk(MergeAt(row, rest))

    /// 次の1行を先読みした状態にする。
    let private pullMergeSide =
        function
        | MergeStart op
        | MergeAt(_, op) -> mergeSideFromOp op
        | MergeDone -> DbOk MergeDone

    /// まだ1行も取り出していなければ、先頭行を先読みする。
    let private ensureMergeSide (side: MergeSide) =
        match side with
        | MergeStart _ -> pullMergeSide side
        | _ -> DbOk side

    /// 結合キーの比較（NULLは呼び出し側で除く）。
    /// キー配列を作らずに、行とキー列位置から直接比較する。
    [<TailCall>]
    let rec private compareKeyVectors
        (i: int)
        (leftKeys: int array)
        (left: SqlValue array)
        (rightKeys: int array)
        (right: SqlValue array)
        =
        if i >= leftKeys.Length then
            DbOk 0
        else
            match SqlValue.compareValuesV left.[leftKeys.[i]] right.[rightKeys.[i]] with
            | DbErr e -> DbErr e
            | DbOk 0 -> compareKeyVectors (i + 1) leftKeys left rightKeys right
            | DbOk c -> DbOk c

    /// 結合キーでの行の比較（外部ソート用）。
    /// NULLは最小として並べる（NULLキーは結合しないので順序は任意）。
    /// 比較できない値（Unloaded・型不一致）は0を返して並びを保つ。
    /// エラー自体はマージ結合の `compareKeyVectors` が返す。
    /// 結合キーを位置から順に比較する本体。
    [<TailCall>]
    let rec private compareKeyRowsAt (i: int) (keys: int array) (a: SqlValue array) (b: SqlValue array) =
        if i >= keys.Length then
            0
        else
            match a.[keys.[i]], b.[keys.[i]] with
            | SqlValue.Null, SqlValue.Null -> compareKeyRowsAt (i + 1) keys a b
            | SqlValue.Null, _ -> -1
            | _, SqlValue.Null -> 1
            | x, y ->
                match SqlValue.compareValuesV x y with
                | DbOk 0 -> compareKeyRowsAt (i + 1) keys a b
                | DbOk c -> c
                | DbErr _ -> 0

    /// 結合キー列だけで2行を比較する。
    let private compareKeyRows = compareKeyRowsAt 0

    /// 結合キーの代表値で比較可能性を検査する（マージフォールバック用）。
    let private checkJoinKey (keys: int array) (reps: (int * SqlValue) list) (row: SqlValue array) =
        keys
        |> Array.fold
            (fun acc i ->
                match acc with
                | Error e -> Error e
                | Ok rs ->
                    match SqlValue.checkComparabilityRep rs row.[i] with
                    | DbErr e -> Error e
                    | DbOk rs' -> Ok rs')
            (Ok reps)
        |> DbResult.ofResult

    /// マージ結合フォールバック用に、パーティションのrunをキー順に外部ソートする。
    /// 退避に使うメモリは作業メモリを超えないようにする。
    /// 比較可能性は型クラスごとの代表値で事前検査し、比較関数の `DbErr` が出ないようにする。
    let sortByJoinKey (budget: MemoryBudget) (keys: int array) (src: Op) =
        let sortBudget =
            { budget with
                Sort =
                    if budget.Work < 0L then budget.Sort
                    elif budget.Sort < 0L then budget.Work
                    else min budget.Sort budget.Work
            }

        ExtSort.sortRows sortBudget [] (checkJoinKey keys) (compareKeyRows keys) src

    /// 先頭行と同じ結合キーかどうかを比較する。
    let private mergeSameKey (keys: int array) (first: SqlValue array) (row: SqlValue array) =
        match compareKeyVectors 0 keys first keys row with
        | DbErr e -> err e
        | DbOk 0 -> ret true
        | DbOk _ -> ret false

    /// メモリ内に同じキーの行を集める。
    [<TailCall>]
    let rec private mergeFill
        (budget: MemoryBudget)
        (keys: int array)
        (first: SqlValue array)
        (buf: SqlValue array list)
        (bufBytes: int64)
        (current: MergeSide)
        =
        match pullMergeSide current with
        | DbErr e -> err e
        | DbOk MergeDone -> ret (List.rev buf, None, MergeDone)
        | DbOk(MergeStart _) -> err (DbError.internalError "merge join: 入力状態が不正です")
        | DbOk(MergeAt(row, _) as next) ->
            match mergeSameKey keys first row with
            | Ok false -> ret (List.rev buf, None, next)
            | Ok true ->
                let size = int64 (ValueCodec.managedRowBytes row) + ValueCodec.RowOverheadBytes

                if MemoryBudget.exceeded (budget.Work, bufBytes + size) then
                    ret (List.rev buf, Some row, next)
                else
                    mergeFill budget keys first (row :: buf) (bufBytes + size) next
            | Error e -> err e

    /// 退避ファイルへ行をすべて書き出す。
    [<TailCall>]
    let rec private mergeWriteAll (sink: Sink) (rest: SqlValue array list) =
        match rest with
        | [] -> ret ()
        | r :: tail ->
            match SpillRun.writeRow r sink with
            | Ok() -> mergeWriteAll sink tail
            | x -> x

    /// 残りの同じキー行を退避ファイルへ流す。
    [<TailCall>]
    let rec private mergeDrain
        (keys: int array)
        (sink: Sink)
        (first: SqlValue array)
        (count: int)
        (current: MergeSide)
        =
        match pullMergeSide current with
        | DbErr e -> err e
        | DbOk MergeDone -> ret (count, MergeDone)
        | DbOk(MergeStart _) -> err (DbError.internalError "merge join: 入力状態が不正です")
        | DbOk(MergeAt(row, _) as next) ->
            match mergeSameKey keys first row with
            | Ok false -> ret (count, next)
            | Ok true ->
                match SpillRun.writeRow row sink with
                | Ok() -> mergeDrain keys sink first (count + 1) next
                | Error e -> err e
            | Error e -> err e

    /// 等値キーの行をまとめて取り出す（入力はキー昇順）。
    /// 返り値は (グループの行, グループの次の行を含む状態)。
    /// グループも上限つきで退避する（`RowSpool`）。
    let private takeMergeGroup (budget: MemoryBudget) (keys: int array) =
        function
        | MergeStart _
        | MergeDone as side -> ret (RowSpool.Memory [||], side)
        | MergeAt(first, _) as side ->
            let firstBytes =
                int64 (ValueCodec.managedRowBytes first) + ValueCodec.RowOverheadBytes

            match mergeFill budget keys first [ first ] firstBytes side with
            | Ok(rows, None, next) -> ret (RowSpool.Memory(List.toArray rows), next)
            | Ok(rows, Some pending, next) ->
                let path = SpillRun.runPath budget.Directory (System.Guid.NewGuid().ToString "N") 0

                SpillRun.openSink path
                >>= fun sink ->
                    let buffered = rows @ [ pending ]

                    match mergeWriteAll sink buffered with
                    | Error e ->
                        SpillRun.closeSink sink
                        SpillRun.unlink path
                        err e
                    | Ok() ->
                        match mergeDrain keys sink first buffered.Length next with
                        | Error e ->
                            SpillRun.closeSink sink
                            SpillRun.unlink path
                            err e
                        | Ok(count, next') ->
                            match SpillRun.closeSinkResult sink with
                            | Error e ->
                                SpillRun.unlink path
                                err e
                            | Ok() ->
                                let spool = RowSpool.Disk([ path ], count, -1L)
                                Spill.registerSpool budget.Scope spool
                                ret (spool, next')
            | Error e -> err e

    /// 開始状態の側を1行先読みして次へ進む。
    let private advanceMergeSide (next: MergeSide -> Op) (side: MergeSide) =
        Op.compute (fun () ->
            match ensureMergeSide side with
            | DbErr e -> OpStep.OpError e
            | DbOk advanced -> Op.next (next advanced))

    /// 左側を1行進める（LEFT JOINなら現在行をNULL拡張して出す）。
    let private advanceMergeLeft
        (isLeft: bool)
        (padded: SqlValue array -> SqlValue array)
        (loop: MergeSide -> MergeSide -> Op)
        (lside: MergeSide)
        (rside: MergeSide)
        (lrow: SqlValue array)
        =
        Op.compute (fun () ->
            match pullMergeSide lside with
            | DbErr e -> OpStep.OpError e
            | DbOk lnext ->
                if isLeft then
                    OpStep.OpRow(padded lrow, loop lnext rside)
                else
                    Op.next (loop lnext rside))

    /// 右側を1行進める。
    let private advanceMergeRight (loop: MergeSide -> MergeSide -> Op) (lside: MergeSide) (rside: MergeSide) =
        Op.compute (fun () ->
            match pullMergeSide rside with
            | DbErr e -> OpStep.OpError e
            | DbOk rnext -> Op.next (loop lside rnext))

    /// キーが等しい行のグループを両側から取り出して交叉結合へ渡す。
    let private emitMergeGroup
        (budget: MemoryBudget)
        (leftKeys: int array)
        (rightKeys: int array)
        (emitGroup: RowSpool -> RowSpool -> MergeSide -> MergeSide -> Op)
        (lside: MergeSide)
        (rside: MergeSide)
        =
        match takeMergeGroup budget leftKeys lside with
        | Error e -> Op.compute (fun () -> OpStep.OpError e)
        | Ok(lgroup, lnext) ->
            match takeMergeGroup budget rightKeys rside with
            | Error e -> Op.compute (fun () -> OpStep.OpError e)
            | Ok(rgroup, rnext) -> emitGroup lgroup rgroup lnext rnext

    /// 両側に現在行があるときの1ステップ（NULLキー・大小・等値を振り分ける）。
    let private stepMerge
        (isLeft: bool)
        (budget: MemoryBudget)
        (leftKeys: int array)
        (rightKeys: int array)
        (padded: SqlValue array -> SqlValue array)
        (emitGroup: RowSpool -> RowSpool -> MergeSide -> MergeSide -> Op)
        (loop: MergeSide -> MergeSide -> Op)
        (lside: MergeSide)
        (rside: MergeSide)
        (lrow: SqlValue array)
        (rrow: SqlValue array)
        =
        if OpsJoinShared.hasNullKey lrow leftKeys then
            advanceMergeLeft isLeft padded loop lside rside lrow
        elif OpsJoinShared.hasNullKey rrow rightKeys then
            advanceMergeRight loop lside rside
        else
            match compareKeyVectors 0 leftKeys lrow rightKeys rrow with
            | DbErr e -> Op.compute (fun () -> OpStep.OpError e)
            | DbOk c when c < 0 -> advanceMergeLeft isLeft padded loop lside rside lrow
            | DbOk c when c > 0 -> advanceMergeRight loop lside rside
            | DbOk _ -> emitMergeGroup budget leftKeys rightKeys emitGroup lside rside

    /// マージ結合で左行を右幅までNULLで埋める。
    let private mergePadded (rightWidth: int) (lrow: SqlValue array) =
        OpsJoinShared.padWithNulls lrow rightWidth

    /// マージ結合で残った入力を捨てるOp。
    let private mergeDrainOp =
        function
        | MergeStart op
        | MergeAt(_, op) -> Op.filter (fun _ -> DbOk false) op
        | MergeDone -> Op.Empty

    /// マージ結合のメインループ。
    let rec private mergeJoinLoop
        (isLeft: bool)
        (budget: MemoryBudget)
        (leftKeys: int array)
        (rightKeys: int array)
        (rightWidth: int)
        (resolve: Prepared)
        (residual: Expr option)
        (lside: MergeSide)
        (rside: MergeSide)
        =
        match lside, rside with
        | MergeStart _, _ ->
            advanceMergeSide
                (fun lnext -> mergeJoinLoop isLeft budget leftKeys rightKeys rightWidth resolve residual lnext rside)
                lside
        | _, MergeStart _ ->
            advanceMergeSide
                (fun rnext -> mergeJoinLoop isLeft budget leftKeys rightKeys rightWidth resolve residual lside rnext)
                rside
        | MergeDone, _ -> mergeDrainOp rside
        | _, MergeDone ->
            if not isLeft then
                mergeDrainOp lside
            else
                match lside with
                | MergeAt(lrow, _) ->
                    Op.compute (fun () ->
                        match pullMergeSide lside with
                        | DbErr e -> OpStep.OpError e
                        | DbOk lnext ->
                            OpStep.OpRow(
                                mergePadded rightWidth lrow,
                                mergeJoinLoop
                                    isLeft
                                    budget
                                    leftKeys
                                    rightKeys
                                    rightWidth
                                    resolve
                                    residual
                                    lnext
                                    MergeDone
                            ))
                | _ -> Op.Empty
        | MergeAt(lrow, _), MergeAt(rrow, _) ->
            stepMerge
                isLeft
                budget
                leftKeys
                rightKeys
                (mergePadded rightWidth)
                (mergeJoinEmitGroup isLeft budget leftKeys rightKeys rightWidth resolve residual)
                (mergeJoinLoop isLeft budget leftKeys rightKeys rightWidth resolve residual)
                lside
                rside
                lrow
                rrow

    /// マージ結合で一致したグループを出力する。
    and private mergeJoinEmitGroup
        (isLeft: bool)
        (budget: MemoryBudget)
        (leftKeys: int array)
        (rightKeys: int array)
        (rightWidth: int)
        (resolve: Prepared)
        (residual: Expr option)
        (lspool: RowSpool)
        (rspool: RowSpool)
        (lnext: MergeSide)
        (rnext: MergeSide)
        =
        match lspool, rspool with
        | RowSpool.Memory leftRows, RowSpool.Disk _ ->
            match Spill.reopenKeep budget.Scope rspool with
            | Error e -> Op.compute (fun () -> OpStep.OpError e)
            | Ok rrows ->
                let matched = if isLeft then Array.create leftRows.Length false else [||]

                mergeJoinRightOuter
                    isLeft
                    budget
                    leftKeys
                    rightKeys
                    rightWidth
                    resolve
                    residual
                    leftRows
                    matched
                    lnext
                    rnext
                    lspool
                    rspool
                    rrows
        | _ ->
            match Spill.reopenKeep budget.Scope lspool with
            | Error e -> Op.compute (fun () -> OpStep.OpError e)
            | Ok lrows ->
                mergeJoinNextLeft
                    isLeft
                    budget
                    leftKeys
                    rightKeys
                    rightWidth
                    resolve
                    residual
                    lspool
                    rspool
                    lnext
                    rnext
                    lrows

    /// メモリ上の左グループを内側にして、退避した右グループを外側に流す。
    /// `LEFT` では一致しなかった左行を最後にNULL拡張する。
    and private mergeJoinRightOuter
        (isLeft: bool)
        (budget: MemoryBudget)
        (leftKeys: int array)
        (rightKeys: int array)
        (rightWidth: int)
        (resolve: Prepared)
        (residual: Expr option)
        (leftRows: SqlValue array array)
        (matched: bool array)
        (lnext: MergeSide)
        (rnext: MergeSide)
        (lspool: RowSpool)
        (rspool: RowSpool)
        (rrows: Op)
        =
        Op.compute (fun () ->
            match Op.next rrows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                Spill.forgetSpool budget.Scope lspool
                Spill.deleteSpool lspool
                Spill.forgetSpool budget.Scope rspool
                Spill.deleteSpool rspool

                if isLeft then
                    Op.next (
                        mergeJoinUnmatchedLeft
                            isLeft
                            budget
                            leftKeys
                            rightKeys
                            rightWidth
                            resolve
                            residual
                            leftRows
                            matched
                            0
                            lnext
                            rnext
                    )
                else
                    Op.next (mergeJoinLoop isLeft budget leftKeys rightKeys rightWidth resolve residual lnext rnext)
            | OpStep.OpRow(rrow, rrest) ->
                Op.next (
                    mergeJoinRightRow
                        isLeft
                        rightWidth
                        resolve
                        residual
                        leftRows
                        matched
                        0
                        rrow
                        (mergeJoinRightOuter
                            isLeft
                            budget
                            leftKeys
                            rightKeys
                            rightWidth
                            resolve
                            residual
                            leftRows
                            matched
                            lnext
                            rnext
                            lspool
                            rspool
                            rrest)
                ))

    /// 1右行とメモリ上の全左行を突き合わせる。
    and private mergeJoinRightRow
        (isLeft: bool)
        (rightWidth: int)
        (resolve: Prepared)
        (residual: Expr option)
        (leftRows: SqlValue array array)
        (matched: bool array)
        (rowIndex: int)
        (rrow: SqlValue array)
        (rest: Op)
        =
        if rowIndex >= leftRows.Length then
            rest
        else
            Op.compute (fun () ->
                let lrow = leftRows.[rowIndex]

                match OpsJoinShared.residualMatches resolve lrow rrow residual with
                | DbErr e -> OpStep.OpError e
                | DbOk false ->
                    Op.next (
                        mergeJoinRightRow isLeft rightWidth resolve residual leftRows matched (rowIndex + 1) rrow rest
                    )
                | DbOk true ->
                    if isLeft then
                        matched.[rowIndex] <- true

                    OpStep.OpRow(
                        Array.append lrow rrow,
                        mergeJoinRightRow isLeft rightWidth resolve residual leftRows matched (rowIndex + 1) rrow rest
                    ))

    /// 右グループを流し終えたあと、`LEFT` で一致しなかった左行をNULL拡張して出す。
    and private mergeJoinUnmatchedLeft
        (isLeft: bool)
        (budget: MemoryBudget)
        (leftKeys: int array)
        (rightKeys: int array)
        (rightWidth: int)
        (resolve: Prepared)
        (residual: Expr option)
        (leftRows: SqlValue array array)
        (matched: bool array)
        (rowIndex: int)
        (lnext: MergeSide)
        (rnext: MergeSide)
        =
        if rowIndex >= leftRows.Length then
            mergeJoinLoop isLeft budget leftKeys rightKeys rightWidth resolve residual lnext rnext
        else
            Op.compute (fun () ->
                if matched.[rowIndex] then
                    Op.next (
                        mergeJoinUnmatchedLeft
                            isLeft
                            budget
                            leftKeys
                            rightKeys
                            rightWidth
                            resolve
                            residual
                            leftRows
                            matched
                            (rowIndex + 1)
                            lnext
                            rnext
                    )
                else
                    OpStep.OpRow(
                        mergePadded rightWidth leftRows.[rowIndex],
                        mergeJoinUnmatchedLeft
                            isLeft
                            budget
                            leftKeys
                            rightKeys
                            rightWidth
                            resolve
                            residual
                            leftRows
                            matched
                            (rowIndex + 1)
                            lnext
                            rnext
                    ))

    /// 一致グループの左行を順に出力する。
    and private mergeJoinNextLeft
        (isLeft: bool)
        (budget: MemoryBudget)
        (leftKeys: int array)
        (rightKeys: int array)
        (rightWidth: int)
        (resolve: Prepared)
        (residual: Expr option)
        (lspool: RowSpool)
        (rspool: RowSpool)
        (lnext: MergeSide)
        (rnext: MergeSide)
        (lrows: Op)
        =
        Op.compute (fun () ->
            match Op.next lrows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                Spill.forgetSpool budget.Scope lspool
                Spill.deleteSpool lspool
                Spill.forgetSpool budget.Scope rspool
                Spill.deleteSpool rspool
                Op.next (mergeJoinLoop isLeft budget leftKeys rightKeys rightWidth resolve residual lnext rnext)
            | OpStep.OpRow(lrow, lrest) ->
                match Spill.reopenKeep budget.Scope rspool with
                | Error e -> OpStep.OpError e
                | Ok rrows ->
                    Op.next (
                        mergeJoinNextRight
                            isLeft
                            budget
                            leftKeys
                            rightKeys
                            rightWidth
                            resolve
                            residual
                            lspool
                            rspool
                            lnext
                            rnext
                            lrow
                            lrest
                            rrows
                            false
                    ))

    /// 一致グループの右行を評価する。
    and private mergeJoinNextRight
        (isLeft: bool)
        (budget: MemoryBudget)
        (leftKeys: int array)
        (rightKeys: int array)
        (rightWidth: int)
        (resolve: Prepared)
        (residual: Expr option)
        (lspool: RowSpool)
        (rspool: RowSpool)
        (lnext: MergeSide)
        (rnext: MergeSide)
        (lrow: SqlValue array)
        (lrest: Op)
        (rrows: Op)
        (matched: bool)
        =
        Op.compute (fun () ->
            match Op.next rrows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                if isLeft && not matched then
                    OpStep.OpRow(
                        mergePadded rightWidth lrow,
                        mergeJoinNextLeft
                            isLeft
                            budget
                            leftKeys
                            rightKeys
                            rightWidth
                            resolve
                            residual
                            lspool
                            rspool
                            lnext
                            rnext
                            lrest
                    )
                else
                    Op.next (
                        mergeJoinNextLeft
                            isLeft
                            budget
                            leftKeys
                            rightKeys
                            rightWidth
                            resolve
                            residual
                            lspool
                            rspool
                            lnext
                            rnext
                            lrest
                    )
            | OpStep.OpRow(rrow, rrest) ->
                match OpsJoinShared.residualMatches resolve lrow rrow residual with
                | DbErr e -> OpStep.OpError e
                | DbOk false ->
                    Op.next (
                        mergeJoinNextRight
                            isLeft
                            budget
                            leftKeys
                            rightKeys
                            rightWidth
                            resolve
                            residual
                            lspool
                            rspool
                            lnext
                            rnext
                            lrow
                            lrest
                            rrest
                            matched
                    )
                | DbOk true ->
                    OpStep.OpRow(
                        Array.append lrow rrow,
                        mergeJoinNextRight
                            isLeft
                            budget
                            leftKeys
                            rightKeys
                            rightWidth
                            resolve
                            residual
                            lspool
                            rspool
                            lnext
                            rnext
                            lrow
                            lrest
                            rrest
                            true
                    ))

    /// マージ結合。両入力は結合キーで昇順に並んでいる必要がある
    /// （`Analyzer.chooseJoinAlgorithm` が走査の並び順を確認して選ぶ）。
    /// 右側をmaterializeせず、両側を1行ずつ流す。
    /// <remarks>
    /// `Op.compute` の継続内で `loop` / `emitGroup` を呼ぶので、1行ごとに1段だけ進む。
    /// </remarks>
    let mergeJoinWith
        (isLeft: bool)
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (right: Op)
        (rightKeys: int array)
        (residual: Expr option)
        =
        let rightWidth = rightSchema.Columns.Length

        let resolve =
            Eval.prepare (Schema.concat leftSchema rightSchema) (OpsJoinShared.residualExprs residual)

        mergeJoinLoop isLeft budget leftKeys rightKeys rightWidth resolve residual (MergeStart left) (MergeStart right)

    /// INNER JOIN（マージ結合）。両入力は結合キーで昇順であること。
    let innerJoinMerge
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (right: Op)
        (rightKeys: int array)
        (residual: Expr option)
        =
        match OpsJoinShared.checkResidual leftSchema rightSchema residual with
        | Error e -> err e
        | Ok() -> ret (mergeJoinWith false budget leftSchema left leftKeys rightSchema right rightKeys residual)

    /// LEFT JOIN（マージ結合）。両入力は結合キーで昇順であること。
    let leftJoinMerge
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (right: Op)
        (rightKeys: int array)
        (residual: Expr option)
        =
        match OpsJoinShared.checkResidual leftSchema rightSchema residual with
        | Error e -> err e
        | Ok() -> ret (mergeJoinWith true budget leftSchema left leftKeys rightSchema right rightKeys residual)
