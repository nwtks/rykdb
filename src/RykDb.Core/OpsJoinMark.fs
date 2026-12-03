// ===========================================================================
// OpsJoinMark — マーク結合（真偽値として使う EXISTS / IN）。
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinMark =
    // -----------------------------------------------------------------------
    // マーク結合（真偽値として使う EXISTS / IN）
    //
    // 出力は「左の行 + マーカー列 1個」。
    // マーカーは 一致 = TRUE、一致なし & NULL 条件 = NULL、それ以外 = FALSE。
    // EXISTS はキー等値も NULL 条件も持たない（2値）、IN は両方持つ（3値）。
    // -----------------------------------------------------------------------

    /// マーク結合のマーカー値。
    let private markValue (matched: bool) (hasUnknown: bool) =
        if matched then SqlValue.ofBool true
        elif hasUnknown then SqlValue.Null
        else SqlValue.ofBool false

    /// 左ブロック 1行分のマーカーを求める素材。
    type private MarkProbe =
        {
            WhereResolve: Prepared
            WhereOn: Expr
            KeyResolve: Prepared option
            KeyOn: Expr option
            NullResolve: Prepared option
            NullKey: Expr option
            RightRows: SqlValue array array
        }

    /// 左 1 行と右 1 行のマーク判定。
    type private MarkRowHit =
        | MarkMiss
        | MarkMatched
        | MarkUnknown

    /// 左 1 行と右 1 行をマーカーの観点で分類する。
    /// `whereOn` を通り、キー等値があれば一致、無ければ NULL 条件で UNKNOWN かを決める。
    let private classifyMarkRow
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (lrow: SqlValue array)
        (rrow: SqlValue array)
        =
        match Eval.matchesJoinedV whereResolve lrow rrow whereOn with
        | DbErr e -> DbErr e
        | DbOk false -> DbOk MarkMiss
        | DbOk true ->
            let keyHit =
                match keyResolve, keyOn with
                | Some resolve, Some pred ->
                    match Eval.matchesJoinedV resolve lrow rrow pred with
                    | DbErr e -> DbErr e
                    | DbOk b -> DbOk b
                | _ -> DbOk true

            match keyHit with
            | DbErr e -> DbErr e
            | DbOk true -> DbOk MarkMatched
            | DbOk false ->
                let nullHit =
                    match nullResolve, nullKey with
                    | Some resolve, Some pred ->
                        match Eval.matchesJoinedV resolve lrow rrow pred with
                        | DbErr e -> DbErr e
                        | DbOk b -> DbOk b
                    | _ -> DbOk false

                match nullHit with
                | DbErr e -> DbErr e
                | DbOk true -> DbOk MarkUnknown
                | DbOk false -> DbOk MarkMiss

    /// 右の 1行を読んで、左 1行の一致 / NULL フラグを更新する（配列版の走査）。
    [<TailCall>]
    let rec private markScanRow (probe: MarkProbe) (lrow: SqlValue array) (i: int) (matched: bool) (hasUnknown: bool) =
        if matched then
            DbOk(true, hasUnknown)
        elif i >= probe.RightRows.Length then
            DbOk(matched, hasUnknown)
        else
            match
                classifyMarkRow
                    probe.WhereResolve
                    probe.WhereOn
                    probe.KeyResolve
                    probe.KeyOn
                    probe.NullResolve
                    probe.NullKey
                    lrow
                    probe.RightRows.[i]
            with
            | DbErr e -> DbErr e
            | DbOk MarkMiss -> markScanRow probe lrow (i + 1) matched hasUnknown
            | DbOk MarkMatched -> markScanRow probe lrow (i + 1) true hasUnknown
            | DbOk MarkUnknown -> markScanRow probe lrow (i + 1) matched true

    /// マーク結合の本体（右はメモリ上の配列）。
    /// 自己再帰は `OpStep.OpRow` の引数なので TailAudit は非末尾と数える（1行ずつ遅延される）。
    let rec private markJoinRows (probe: MarkProbe) (cur: Op) =
        Op.pull
            (fun lrow lnext ->
                match markScanRow probe lrow 0 false false with
                | DbErr e -> OpStep.OpError e
                | DbOk(matched, hasUnknown) ->
                    OpStep.OpRow(Array.append lrow [| markValue matched hasUnknown |], markJoinRows probe lnext))
            cur

    /// 右行 1 つ分、左ブロックのフラグを立てる（退避版）。
    [<TailCall>]
    let rec private markMarkBlock
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (leftRows: SqlValue array array)
        (matched: bool array)
        (hasUnknown: bool array)
        (rrow: SqlValue array)
        (i: int)
        =
        if i >= leftRows.Length then
            DbOk()
        else
            match classifyMarkRow whereResolve whereOn keyResolve keyOn nullResolve nullKey leftRows.[i] rrow with
            | DbErr e -> DbErr e
            | DbOk MarkMiss ->
                markMarkBlock
                    whereResolve
                    whereOn
                    keyResolve
                    keyOn
                    nullResolve
                    nullKey
                    leftRows
                    matched
                    hasUnknown
                    rrow
                    (i + 1)
            | DbOk MarkMatched ->
                matched.[i] <- true

                markMarkBlock
                    whereResolve
                    whereOn
                    keyResolve
                    keyOn
                    nullResolve
                    nullKey
                    leftRows
                    matched
                    hasUnknown
                    rrow
                    (i + 1)
            | DbOk MarkUnknown ->
                hasUnknown.[i] <- true

                markMarkBlock
                    whereResolve
                    whereOn
                    keyResolve
                    keyOn
                    nullResolve
                    nullKey
                    leftRows
                    matched
                    hasUnknown
                    rrow
                    (i + 1)

    /// 退避版: 左ブロックの出力（マーカー付き）。
    let rec private markBlockEmit
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        (hasUnknown: bool array)
        (i: int)
        =
        if i >= leftRows.Length then
            markBlockLoad
                budget
                spool
                whereResolve
                whereOn
                keyResolve
                keyOn
                nullResolve
                nullKey
                (ResizeArray<SqlValue array>())
                lnext
        else
            let row = Array.append leftRows.[i] [| markValue matched.[i] hasUnknown.[i] |]

            Op.emit
                row
                (markBlockEmit
                    budget
                    spool
                    whereResolve
                    whereOn
                    keyResolve
                    keyOn
                    nullResolve
                    nullKey
                    leftRows
                    lnext
                    matched
                    hasUnknown
                    (i + 1))

    /// 退避版: 右の 1 行を読む。
    and private markBlockScan
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (leftRows: SqlValue array array)
        (lnext: Op)
        (matched: bool array)
        (hasUnknown: bool array)
        (rows: Op)
        =
        Op.compute (fun () ->
            match Op.next rows with
            | OpStep.OpError e -> OpStep.OpError e
            | OpStep.OpDone ->
                Op.next (
                    markBlockEmit
                        budget
                        spool
                        whereResolve
                        whereOn
                        keyResolve
                        keyOn
                        nullResolve
                        nullKey
                        leftRows
                        lnext
                        matched
                        hasUnknown
                        0
                )
            | OpStep.OpRow(rrow, rest) ->
                match
                    markMarkBlock
                        whereResolve
                        whereOn
                        keyResolve
                        keyOn
                        nullResolve
                        nullKey
                        leftRows
                        matched
                        hasUnknown
                        rrow
                        0
                with
                | DbErr e -> OpStep.OpError e
                | DbOk() ->
                    Op.next (
                        markBlockScan
                            budget
                            spool
                            whereResolve
                            whereOn
                            keyResolve
                            keyOn
                            nullResolve
                            nullKey
                            leftRows
                            lnext
                            matched
                            hasUnknown
                            rest
                    ))

    /// 退避版: 左ブロックを 1 つ取り、右を先頭から 1 回だけ流す。
    and private markBlockStart
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (leftRows: SqlValue array array)
        (lnext: Op)
        =
        match Spill.reopenKeep budget.Scope spool with
        | Error e -> Op.compute (fun () -> OpStep.OpError e)
        | Ok rows ->
            let matched = Array.create leftRows.Length false
            let hasUnknown = Array.create leftRows.Length false

            Op.compute (fun () ->
                Op.next (
                    markBlockScan
                        budget
                        spool
                        whereResolve
                        whereOn
                        keyResolve
                        keyOn
                        nullResolve
                        nullKey
                        leftRows
                        lnext
                        matched
                        hasUnknown
                        rows
                ))

    /// 退避版: 左を 64 行ずつのブロックに溜める。
    and private markBlockLoad
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (acc: ResizeArray<SqlValue array>)
        (cur: Op)
        =
        if acc.Count >= OpsJoinShared.SpilledBlockRows then
            markBlockStart budget spool whereResolve whereOn keyResolve keyOn nullResolve nullKey (acc.ToArray()) cur
        else
            Op.compute (fun () ->
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone ->
                    if acc.Count = 0 then
                        Spill.forgetSpool budget.Scope spool
                        Spill.deleteSpool spool
                        OpStep.OpDone
                    else
                        Op.next (
                            markBlockStart
                                budget
                                spool
                                whereResolve
                                whereOn
                                keyResolve
                                keyOn
                                nullResolve
                                nullKey
                                (acc.ToArray())
                                cur
                        )
                | OpStep.OpRow(lrow, nxt) ->
                    acc.Add lrow

                    Op.next (
                        markBlockLoad budget spool whereResolve whereOn keyResolve keyOn nullResolve nullKey acc nxt
                    ))

    /// マーク結合で使う 3 つの評価器をまとめて準備する。
    let private markResolves (joined: Schema) (whereOn: Expr) (keyOn: Expr option) (nullKey: Expr option) =
        let whereResolve = Eval.prepare joined [ whereOn ]
        let keyResolve = keyOn |> Option.map (fun p -> Eval.prepare joined [ p ])
        let nullResolve = nullKey |> Option.map (fun p -> Eval.prepare joined [ p ])
        whereResolve, keyResolve, nullResolve

    /// メモリに収まった右で入れ子ループを回す。
    let private markNestedMemory
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (rightRows: SqlValue array array)
        (left: Op)
        =
        let probe =
            {
                WhereResolve = whereResolve
                WhereOn = whereOn
                KeyResolve = keyResolve
                KeyOn = keyOn
                NullResolve = nullResolve
                NullKey = nullKey
                RightRows = rightRows
            }

        ret (markJoinRows probe left)

    /// 退避した右をブロック読み込みする。
    let private markNestedSpilled
        (budget: MemoryBudget)
        (spool: Spill.RowSpool)
        (whereResolve: Prepared)
        (whereOn: Expr)
        (keyResolve: Prepared option)
        (keyOn: Expr option)
        (nullResolve: Prepared option)
        (nullKey: Expr option)
        (left: Op)
        =
        ret (
            markBlockLoad
                budget
                spool
                whereResolve
                whereOn
                keyResolve
                keyOn
                nullResolve
                nullKey
                (ResizeArray<SqlValue array>())
                left
        )

    /// マーク結合（入れ子ループ。右が退避したらブロック単位で流す）。
    let markJoin
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (left: Op)
        (rightSchema: Schema)
        (right: Op)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        =
        let exprs = whereOn :: (Option.toList keyOn @ Option.toList nullKey)

        match OpsJoinShared.checkExprs leftSchema rightSchema exprs with
        | Error e -> err e
        | Ok() ->
            let joined = Schema.concat leftSchema rightSchema

            let whereResolve, keyResolve, nullResolve =
                markResolves joined whereOn keyOn nullKey

            Spill.spool budget right
            >>= function
                | Spill.RowSpool.Memory rightRows ->
                    markNestedMemory whereResolve whereOn keyResolve keyOn nullResolve nullKey rightRows left
                | spool -> markNestedSpilled budget spool whereResolve whereOn keyResolve keyOn nullResolve nullKey left

    /// ハッシュ版の候補 1 行を、マーカーの観点で分類する。
    /// `keyOn` / `nullKey` が `Literal` のときは「条件なし」を表す（`markJoinHash` の呼び出し規約）。
    let private classifyHashCandidate
        (resolve: Prepared)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (lrow: SqlValue array)
        (rrow: SqlValue array)
        (hasUnknown: bool)
        =
        let evaluate (pred: Expr option) =
            match pred with
            | None -> Ok false
            | Some(Expr.Literal _) -> Ok false
            | Some p ->
                match Eval.matchesJoinedV resolve lrow rrow p with
                | DbErr e -> Error e
                | DbOk b -> Ok b

        let keyHit =
            match keyOn with
            | None -> Ok true
            | Some _ -> evaluate keyOn

        match keyHit with
        | Error e -> Error e
        | Ok true -> Ok MarkMatched
        | Ok false ->
            if hasUnknown then
                Ok MarkMiss
            else
                match evaluate nullKey with
                | Error e -> Error e
                | Ok true -> Ok MarkUnknown
                | Ok false -> Ok MarkMiss

    type private HashTable = System.Collections.Generic.Dictionary<byte array, ResizeArray<SqlValue array>>

    /// ハッシュ表から候補を引き、残差（WHERE の残り）で一致を確かめる。
    let rec private markHashProbe
        (leftKeys: int array)
        (table: HashTable)
        (resolve: Prepared)
        (residual: Expr option)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (lrow: SqlValue array)
        (lnext: Op)
        (bucket: ResizeArray<SqlValue array>)
        (i: int)
        (matched: bool)
        (hasUnknown: bool)
        =
        Op.compute (fun () ->
            if matched || i >= bucket.Count then
                OpStep.OpRow(
                    Array.append lrow [| markValue matched hasUnknown |],
                    markHashRows leftKeys table resolve residual keyOn nullKey lnext
                )
            else
                let rrow = bucket.[i]

                match OpsJoinShared.residualMatches resolve lrow rrow residual with
                | DbErr e -> OpStep.OpError e
                | DbOk false ->
                    Op.next (
                        markHashProbe
                            leftKeys
                            table
                            resolve
                            residual
                            keyOn
                            nullKey
                            lrow
                            lnext
                            bucket
                            (i + 1)
                            matched
                            hasUnknown
                    )
                | DbOk true ->
                    match classifyHashCandidate resolve keyOn nullKey lrow rrow hasUnknown with
                    | Error e -> OpStep.OpError e
                    | Ok hit ->
                        let nextMatched, nextUnknown =
                            match hit with
                            | MarkMatched -> true, hasUnknown
                            | MarkUnknown -> matched, true
                            | MarkMiss -> matched, hasUnknown

                        Op.next (
                            markHashProbe
                                leftKeys
                                table
                                resolve
                                residual
                                keyOn
                                nullKey
                                lrow
                                lnext
                                bucket
                                (i + 1)
                                nextMatched
                                nextUnknown
                        ))

    /// ハッシュ版の本体。
    and private markHashRows
        (leftKeys: int array)
        (table: HashTable)
        (resolve: Prepared)
        (residual: Expr option)
        (keyOn: Expr option)
        (nullKey: Expr option)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                if OpsJoinShared.hasNullKey lrow leftKeys then
                    OpStep.OpRow(
                        Array.append lrow [| markValue false false |],
                        markHashRows leftKeys table resolve residual keyOn nullKey lnext
                    )
                else
                    match OpsJoinShared.encodeNormalizedKey lrow leftKeys with
                    | Error e -> OpStep.OpError e
                    | Ok key ->
                        match table.TryGetValue key with
                        | true, bucket ->
                            Op.next (
                                markHashProbe
                                    leftKeys
                                    table
                                    resolve
                                    residual
                                    keyOn
                                    nullKey
                                    lrow
                                    lnext
                                    bucket
                                    0
                                    false
                                    false
                            )
                        | _ ->
                            OpStep.OpRow(
                                Array.append lrow [| markValue false false |],
                                markHashRows leftKeys table resolve residual keyOn nullKey lnext
                            ))
            cur

    /// メモリに収まった右からハッシュ表を組み、マーク走査を返す。
    let private markHashMemory
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightRows: SqlValue array array)
        (rightKeys: int array)
        (residual: Expr option)
        (keyOn: Expr option)
        (nullKey: Expr option)
        =
        OpsJoinSemiAnti.semiHashBuild OpsJoinShared.encodeNormalizedKey rightRows rightKeys
        |> Result.map (fun table ->
            let resolve =
                Eval.prepare (Schema.concat leftSchema rightSchema) (OpsJoinShared.residualExprs residual)

            markHashRows leftKeys table resolve residual keyOn nullKey left)

    /// 退避した右をブロック読み込みするマーク走査を返す。
    let private markHashSpilled
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Op)
        (spool: Spill.RowSpool)
        (whereOn: Expr)
        (keyOn: Expr option)
        (nullKey: Expr option)
        =
        let joined = Schema.concat leftSchema rightSchema
        let whereResolve = Eval.prepare joined [ whereOn ]
        let keyResolve = keyOn |> Option.map (fun p -> Eval.prepare joined [ p ])
        let nullResolve = nullKey |> Option.map (fun p -> Eval.prepare joined [ p ])

        ret (
            markBlockLoad
                budget
                spool
                whereResolve
                whereOn
                keyResolve
                keyOn
                nullResolve
                nullKey
                (ResizeArray<SqlValue array>())
                left
        )

    /// マーク結合（ハッシュ。右を build し、相関キーで引く）。
    /// `whereOn` は分割前の内側 WHERE で、右が退避したときの入れ子ループに使う。
    let markJoinHash
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (right: Op)
        (rightKeys: int array)
        (whereOn: Expr)
        (residual: Expr option)
        (keyOn: Expr option)
        (nullKey: Expr option)
        =
        let exprs = whereOn :: (Option.toList keyOn @ Option.toList nullKey)

        match OpsJoinShared.checkExprs leftSchema rightSchema exprs with
        | Error e -> err e
        | Ok() ->
            Spill.spool budget right
            >>= function
                | Spill.RowSpool.Memory rightRows ->
                    markHashMemory leftSchema rightSchema left leftKeys rightRows rightKeys residual keyOn nullKey
                | spool -> markHashSpilled budget leftSchema rightSchema left spool whereOn keyOn nullKey

    /// 内側の行のうち、`whereOn` を通るものがあるかを調べる。
    /// `IN` のマーカーが `NULL` になるか（内側に NULL があるか・集合が空か）の判定に使う。
    [<TailCall>]
    let rec private markAnyRow
        (resolve: Prepared)
        (whereOn: Expr)
        (lrow: SqlValue array)
        (rows: SqlValue array array)
        (i: int)
        =
        if i >= rows.Length then
            DbOk false
        else
            match Eval.matchesJoinedV resolve lrow rows.[i] whereOn with
            | DbErr e -> DbErr e
            | DbOk true -> DbOk true
            | DbOk false -> markAnyRow resolve whereOn lrow rows (i + 1)

    /// バケットの中に `whereOn` を通る行があるかを調べる。
    [<TailCall>]
    let rec private markAnyBucket
        (resolve: Prepared)
        (whereOn: Expr)
        (lrow: SqlValue array)
        (bucket: ResizeArray<SqlValue array>)
        (i: int)
        =
        if i >= bucket.Count then
            DbOk false
        else
            match Eval.matchesJoinedV resolve lrow bucket.[i] whereOn with
            | DbErr e -> DbErr e
            | DbOk true -> DbOk true
            | DbOk false -> markAnyBucket resolve whereOn lrow bucket (i + 1)

    /// キーで引くマーク結合の本体。
    /// 一致は「同じキーで `whereOn` を通る行がある」こと、`NULL` は
    /// 「一致せず、キーが NULL の行が `whereOn` を通る」こと（左辺が NULL なら全行が対象）。
    let rec private markKeyedRows
        (leftKeys: int array)
        (table: HashTable)
        (nullRows: SqlValue array array)
        (allRows: SqlValue array array)
        (resolve: Prepared)
        (whereOn: Expr)
        (cur: Op)
        =
        Op.pull
            (fun lrow lnext ->
                let decided =
                    if OpsJoinShared.hasNullKey lrow leftKeys then
                        match markAnyRow resolve whereOn lrow allRows 0 with
                        | DbErr e -> Error e
                        | DbOk hit -> Ok(markValue false hit)
                    else
                        match OpsJoinShared.encodeNormalizedKey lrow leftKeys with
                        | Error e -> Error e
                        | Ok key ->
                            let matched =
                                match table.TryGetValue key with
                                | true, bucket -> markAnyBucket resolve whereOn lrow bucket 0
                                | _ -> DbOk false

                            match matched with
                            | DbErr e -> Error e
                            | DbOk true -> Ok(markValue true false)
                            | DbOk false ->
                                match markAnyRow resolve whereOn lrow nullRows 0 with
                                | DbErr e -> Error e
                                | DbOk hit -> Ok(markValue false hit)

                match decided with
                | Error e -> OpStep.OpError e
                | Ok marker ->
                    OpStep.OpRow(
                        Array.append lrow [| marker |],
                        markKeyedRows leftKeys table nullRows allRows resolve whereOn lnext
                    ))
            cur

    /// キー引き版のメモリ側: ハッシュ表と NULL 行を作って走査を返す。
    let private markKeyedMemory
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightRows: SqlValue array array)
        (rightKeys: int array)
        (whereOn: Expr)
        =
        let joined = Schema.concat leftSchema rightSchema

        OpsJoinSemiAnti.semiHashBuild OpsJoinShared.encodeNormalizedKey rightRows rightKeys
        |> Result.map (fun table ->
            let nullRows =
                rightRows |> Array.filter (fun rrow -> OpsJoinShared.hasNullKey rrow rightKeys)

            let resolve = Eval.prepare joined [ whereOn ]
            markKeyedRows leftKeys table nullRows rightRows resolve whereOn left)

    /// キー引き版の退避側: ブロック読み込みへ落とす。
    let private markKeyedSpilled
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (left: Op)
        (spool: Spill.RowSpool)
        (whereOn: Expr)
        (keyOn: Expr)
        (nullKey: Expr)
        =
        let joined = Schema.concat leftSchema rightSchema
        let whereResolve = Eval.prepare joined [ whereOn ]
        let keyResolve = Eval.prepare joined [ keyOn ]
        let nullResolve = Eval.prepare joined [ nullKey ]

        ret (
            markBlockLoad
                budget
                spool
                whereResolve
                whereOn
                (Some keyResolve)
                (Some keyOn)
                (Some nullResolve)
                (Some nullKey)
                (ResizeArray<SqlValue array>())
                left
        )

    /// マーク結合（`IN` のキーでハッシュ。相関に等値キーが無いときの経路）。
    /// 左右のキー列の型が同じときだけ選ばれる（符号化の等値が SQL の等値と一致するため）。
    /// 右が作業メモリを超えたら、`markJoin` と同じブロック単位の入れ子ループへ落とす。
    let markJoinKeyed
        (budget: MemoryBudget)
        (leftSchema: Schema)
        (left: Op)
        (leftKeys: int array)
        (rightSchema: Schema)
        (right: Op)
        (rightKeys: int array)
        (whereOn: Expr)
        (keyOn: Expr)
        (nullKey: Expr)
        =
        match OpsJoinShared.checkExprs leftSchema rightSchema [ whereOn; keyOn; nullKey ] with
        | Error e -> err e
        | Ok() ->
            Spill.spool budget right
            >>= function
                | Spill.RowSpool.Memory rightRows ->
                    markKeyedMemory leftSchema rightSchema left leftKeys rightRows rightKeys whereOn
                | spool -> markKeyedSpilled budget leftSchema rightSchema left spool whereOn keyOn nullKey
