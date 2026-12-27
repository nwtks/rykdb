// ===========================================================================
// ExecFetch — 索引被覆スキャンの不足列を主キーlookupで埋めるバッチ取得。
// 依存: DbError / ExecContext / KeyBuilder / Op / RowPrimary / SqlValue / TableSchema
// ===========================================================================

namespace RykDb.Core

module internal ExecFetch =
    /// バッチfetchの1回で引く行数。
    [<Literal>]
    let private FetchBatchSize = 64

    /// 索引行から主キー値を取り出す。
    let private primaryKeyValuesOf (pkPositions: int array) (row: Row) =
        pkPositions |> Array.map (fun i -> row.[i])

    /// 復号されていない主キーがあるか。
    let private hasUnloadedPk =
        Array.exists (function
            | SqlValue.Unloaded -> true
            | _ -> false)

    /// fetchした列だけを差し替えて行を統合する。
    let private mergeFetchedRowOf (width: int) (fetchMask: Mask) (row: Row) (fetched: Row) =
        Array.init width (fun i ->
            if i < fetchMask.Length && fetchMask.[i] then
                fetched.[i]
            else
                row.[i])

    /// 索引行から主キーの符号化バイト列を作る。
    let private keyOfRow (pkPositions: int array) (row: Row) =
        let pk = primaryKeyValuesOf pkPositions row

        if hasUnloadedPk pk then
            DbError.internalError "索引fetch: 主キーが復号されていません" |> err
        else
            KeyBuilder.ofValues pk

    /// 索引fetchで1行の主キーを組み立てて本体を引く。
    let private fetchOneRow
        (ctx: ExecContext)
        (fetchMask: Mask)
        (schema: TableSchema)
        (pkPositions: int array)
        (row: Row)
        =
        keyOfRow pkPositions row
        >>= fun keyBytes ->
            RowPrimary.getByPrimaryKeyBytesWithTxnMask ctx.Store schema keyBytes fetchMask ctx.Visible ctx.Txn
            |> Result.map (Option.map (mergeFetchedRowOf schema.Columns.Length fetchMask row))

    /// 入力Opから取り出したフェッチ対象の塊（後続Opと保留エラー）。
    type private FetchChunk =
        | FetchChunk of Row array * byte array array * Op * DbError option
        | FetchChunkDone
        | FetchChunkError of DbError

    /// 入力Opから最大FetchBatchSize行を先読みし、主キーを符号化する再帰本体。
    /// 更新後の次Opと保留エラーを返す。
    [<TailCall>]
    let rec private collectFetchChunkLoop
        (pkPositions: int array)
        (rows: Row list)
        (keys: byte array list)
        (cur: Op)
        (error: DbError option)
        =
        if rows.Length >= FetchBatchSize then
            rows, keys, cur, error
        else
            match Op.next cur with
            | OpStep.OpDone -> rows, keys, Op.Empty, error
            | OpStep.OpError e -> rows, keys, Op.Empty, Some e
            | OpStep.OpRow(row, next) ->
                match keyOfRow pkPositions row with
                | Ok key -> collectFetchChunkLoop pkPositions (row :: rows) (key :: keys) next error
                | Error e -> rows, keys, Op.Empty, Some e

    /// 入力Opから最大FetchBatchSize行を先読みし、主キーを符号化する。
    let private collectFetchChunk (pkPositions: int array) (op: Op) =
        let rows, keys, rest, error = collectFetchChunkLoop pkPositions [] [] op None

        match error with
        | Some e when rows.Length = 0 -> FetchChunkError e
        | Some e -> FetchChunk(rows |> List.rev |> List.toArray, keys |> List.rev |> List.toArray, Op.Empty, Some e)
        | None when rows.Length = 0 -> FetchChunkDone
        | None -> FetchChunk(rows |> List.rev |> List.toArray, keys |> List.rev |> List.toArray, rest, None)

    /// バッチ取得結果を索引行と統合する（見つからない行は捨てる）。
    let private mergeFetchedChunkOf (width: int) (fetchMask: Mask) (rows: Row array) (fetchedRows: Row option array) =
        rows
        |> Array.mapi (fun i row -> fetchedRows.[i] |> Option.map (mergeFetchedRowOf width fetchMask row))
        |> Array.choose id

    /// 索引fetchの不変設定。
    type private FetchConfig =
        {
            Context: ExecContext
            FetchMask: Mask
            Schema: TableSchema
            PkPositions: int array
        }

    /// 索引fetchの状態。
    type private FetchState =
        /// バッチ版: 入力Opからチャンクを集める。
        | Batch of Op
        /// バッチ版: マージ済みチャンクを1行ずつ出す。
        | EmitChunk of Row array * int * Op
        /// バッチ失敗時: チャンクの行を1行ずつ再取得する。
        | Fallback of Row array * int * Op

    /// 索引fetchのステップ本体。
    [<TailCall>]
    let rec private fetchStep (configObj: obj) (stateObj: obj) =
        let config = unbox<FetchConfig> configObj
        let state = unbox<FetchState> stateObj
        let ctx = config.Context
        let fetchMask = config.FetchMask
        let schema = config.Schema
        let pkPositions = config.PkPositions
        let resume s = Op.ofState configObj (box s) fetchStep

        match state with
        | Batch cur ->
            match collectFetchChunk pkPositions cur with
            | FetchChunkDone -> OpStep.OpDone
            | FetchChunkError e -> OpStep.OpError e
            | FetchChunk(rows, keys, next, pendingError) ->
                let rest =
                    match pendingError with
                    | Some e -> Op.compute (fun () -> OpStep.OpError e)
                    | None -> resume (Batch next)

                match
                    RowPrimary.getManyByPrimaryKeyBytesWithTxnMask ctx.Store schema keys fetchMask ctx.Visible ctx.Txn
                with
                | Ok fetchedRows ->
                    let merged = mergeFetchedChunkOf schema.Columns.Length fetchMask rows fetchedRows

                    if merged.Length = 0 then
                        Op.next rest
                    else
                        OpStep.OpRow(merged.[0], resume (EmitChunk(merged, 1, rest)))
                | Error _ -> fetchStep configObj (box (Fallback(rows, 0, rest)))
        | EmitChunk(merged, i, rest) ->
            if i >= merged.Length then
                Op.next rest
            else
                OpStep.OpRow(merged.[i], resume (EmitChunk(merged, i + 1, rest)))
        | Fallback(rows, i, rest) ->
            if i >= rows.Length then
                Op.next rest
            else
                match fetchOneRow ctx fetchMask schema pkPositions rows.[i] with
                | Ok(Some merged) -> OpStep.OpRow(merged, resume (Fallback(rows, i + 1, rest)))
                | Ok None -> fetchStep configObj (box (Fallback(rows, i + 1, rest)))
                | Error e -> OpStep.OpError e

    /// 索引スキャンで被覆できなかった列を、同じスナップショットの主キーlookupで埋める。
    /// 表行が見つからない索引エントリ（防御）は行ごと捨てる。
    let fetchMissing (ctx: ExecContext) (table: string) (fetchMask: Mask) (op: Op) =
        result {
            let! schema = ExecContext.schemaOf table ctx

            let config =
                {
                    Context = ctx
                    FetchMask = fetchMask
                    Schema = schema
                    PkPositions = schema.PrimaryKey |> Array.ofList
                }

            return Op.ofState (box config) (box (Batch op)) fetchStep
        }
