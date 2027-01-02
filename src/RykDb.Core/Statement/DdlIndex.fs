// ===========================================================================
// DdlIndex — CREATE / DROP INDEXとbackfill。
// 依存: Bytes / Catalog / Cursor / DbError / DdlStorageName / DropCleanup / ExecState / KeyBuilder / Keyspace / OrderPreserving / RowKey / RowPrimary / RowStore / SqlName / SqlValue / SstEntry / SstScan / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal DdlIndex =
    /// 索引名の検証（未使用で、予約名でないこと）。
    let private validateIndexName (ci: CreateIndex) (state: ExecState) =
        result {
            do! Keyspace.validateName "索引" ci.Name

            if Catalog.isReservedIndexName ci.Name then
                return! sprintf "索引名%sは予約されています" ci.Name |> DbError.name |> err
            else
                match Catalog.findIndex ci.Name state.Catalog with
                | Some _ -> return! sprintf "索引%sは既に存在します" ci.Name |> DbError.alreadyExists |> err
                | None -> return ()
        }

    /// 索引列の名前検査（空でなく、重複しないこと）。
    let private validateIndexColumnNames (ci: CreateIndex) =
        result {
            if List.isEmpty ci.Columns then
                return! sprintf "索引%sの列が空です" ci.Name |> DbError.constraintViolation |> err
            else
                match SqlName.duplicate ci.Columns with
                | Some name -> return! sprintf "索引%sの列%sが重複しています" ci.Name name |> DbError.name |> err
                | None -> return ()
        }

    /// 索引列がテーブルに存在することを検査する。
    let private validateIndexColumnsExist (ci: CreateIndex) (tableDef: TableDefinition) =
        let missing =
            ci.Columns
            |> List.filter (fun n -> tableDef.Columns |> List.exists (fun c -> SqlName.equal n c.Name) |> not)

        if not (List.isEmpty missing) then
            sprintf "テーブル%sに列%sがありません" ci.Table (System.String.Join(", ", missing))
            |> DbError.notFound
            |> err
        else
            OkUnit

    /// 索引列の検証（空でなく、重複せず、テーブルに存在すること）。
    let private validateIndexColumns (ci: CreateIndex) (tableDef: TableDefinition) =
        result {
            do! validateIndexColumnNames ci
            do! validateIndexColumnsExist ci tableDef
        }

    /// CREATE INDEXのカタログ定義。
    let private indexDefinition (ci: CreateIndex) (state: ExecState) =
        {
            IndexName = ci.Name
            TableName = ci.Table
            Columns = ci.Columns
            Unique = ci.Unique
            StorageName = Some(DdlStorageName.uniqueStorage (Keyspace.index ci.Name) state.Catalog)
        }

    /// backfill前にカタログ定義とジャーナルを準備する。
    let private prepareIndexCreation (ci: CreateIndex) (state: ExecState) =
        result {
            let defn = indexDefinition ci state
            let idxSchema = Catalog.toIndexSchema defn
            let next = Catalog.addIndex defn state.Catalog
            let space = Catalog.indexStorage defn
            let! _ = DropCleanup.add state.Store.Root [ space ]
            return defn, idxSchema, next, space
        }

    /// backfillに必要な列だけを復号するマスクを作る。
    let private indexScanMask (schema: TableSchema) (idx: IndexSchema) =
        result {
            let! positions = idx.Columns |> List.map (TableSchema.requireIndexOf schema) |> all
            let needed = Set.ofList (positions @ schema.PrimaryKey)
            return Array.init schema.Columns.Length (fun i -> Set.contains i needed)
        }

    /// 走査した行から索引エントリを書き込む。
    let private writeIndexEntries
        (space: string)
        (withIndex: TableSchema)
        (idx: IndexSchema)
        (rows: Op)
        (state: ExecState)
        =
        ExecState.applyOpChunks
            (fun txn row ->
                result {
                    let! key = RowKey.indexKey withIndex idx row
                    return Transaction.put space key Array.empty txn
                })
            rows
            state

    /// 索引キーの重複を走査して検査する。
    /// チャンク内の索引キーを検査する（previousは最後に検査した非NULLキー）。
    [<TailCall>]
    let rec private checkUniqueChunk
        (cancel: System.Threading.CancellationToken)
        (idx: IndexSchema)
        (previous: byte array option)
        (entries: SstEntry array)
        (i: int)
        (stop: int)
        =
        if cancel.IsCancellationRequested then
            DbError.cancelled "UNIQUE索引の検査はキャンセルされました" |> err
        elif i >= stop then
            ret previous
        else
            match OrderPreserving.readValues idx.Columns.Length (Cursor.create (SstEntry.key entries.[i])) with
            | Ok(values, _) ->
                if values |> Array.exists SqlValue.isNull then
                    checkUniqueChunk cancel idx previous entries (i + 1) stop
                else
                    match KeyBuilder.ofValues values with
                    | Ok prefix ->
                        match previous with
                        | Some before when Bytes.compare before prefix = 0 ->
                            sprintf "UNIQUE制約に違反: %s" idx.Name |> DbError.constraintViolation |> err
                        | _ -> checkUniqueChunk cancel idx (Some prefix) entries (i + 1) stop
                    | Error e -> err e
            | Error e -> err e

    [<TailCall>]
    let rec private checkUniqueEntries
        (cancel: System.Threading.CancellationToken)
        (idx: IndexSchema)
        (previous: byte array option)
        (scan: SstScan)
        =
        if cancel.IsCancellationRequested then
            DbError.cancelled "UNIQUE索引の検査はキャンセルされました" |> err
        else
            match SstScan.nextStep scan with
            | SstStepEntries(entries, start, stop, rest) ->
                match checkUniqueChunk cancel idx previous entries start stop with
                | Ok previous2 -> checkUniqueEntries cancel idx previous2 rest
                | Error e -> err e
            | SstStepDone -> OkUnit
            | SstStepError e -> err e

    /// 索引keyspaceのUNIQUE制約を検査する。
    let private checkUniqueIndex (idx: IndexSchema) (store: RowStore) (cancel: System.Threading.CancellationToken) =
        result {
            let! scan = RowStoreScan.scanKeys idx.Storage [||] 0 store
            return! SstScan.withScan (checkUniqueEntries cancel idx None) scan
        }

    /// 後始末の失敗を無視してkeyspaceを空にする。
    let private clearSpaceIgnoringError (space: string) (state: ExecState) =
        match ExecState.clearSpaceChunksResult space state with
        | Ok next -> next
        | Error _ -> state

    /// UNIQUE索引の重複を検査し、失敗時は書き込んだkeyspaceを空にする。
    let private checkBackfillUnique (idx: IndexSchema) (state: ExecState) =
        if not idx.Unique then
            ret state
        else
            match checkUniqueIndex idx state.Store state.Cancel with
            | Ok() -> ret state
            | Error e ->
                clearSpaceIgnoringError idx.Storage state |> ignore
                err e

    /// 索引keyspaceに全行の索引エントリを書き込む。
    let private backfillIndex (tableName: string) (idx: IndexSchema) (state: ExecState) =
        result {
            match Catalog.findTable tableName state.Catalog with
            | Some defn ->
                let! schema = Catalog.toTableSchema defn

                let withIndex =
                    { schema with
                        Indexes = idx :: schema.Indexes
                    }

                let space = idx.Storage
                let! cleared = ExecState.clearSpaceChunksResult space state
                let! mask = indexScanMask schema idx
                let! rows = RowPrimary.scanByPrimaryKeyMasked cleared.Store withIndex 0 mask None
                let! filled = writeIndexEntries space withIndex idx rows cleared
                return! checkBackfillUnique idx filled
            | None -> return state
        }

    /// backfill後にカタログを保存し、ジャーナルを取り消す。
    let private finishIndexCreation (space: string) (next: Catalog) (filled: ExecState) (state: ExecState) =
        result {
            let! saved = ExecState.saved next filled
            DropCleanup.remove state.Store.Root [ space ] |> ignore
            return saved
        }

    /// CREATE INDEX本体（排他は呼び出し側で取る）。
    let private createIndexCore (ci: CreateIndex) (state: ExecState) =
        result {
            match Catalog.findTable ci.Table state.Catalog with
            | Some tableDef ->
                do! validateIndexName ci state
                do! validateIndexColumns ci tableDef
                let! _, idxSchema, next, space = prepareIndexCreation ci state
                let! filled = backfillIndex ci.Table idxSchema state
                return! finishIndexCreation space next filled state
            | None -> return! sprintf "テーブル%sが存在しません" ci.Table |> DbError.notFound |> err
        }

    /// CREATE INDEX
    /// （索引keyspaceを空にしてからbackfillする）。
    let createIndex (ci: CreateIndex) (state: ExecState) =
        match Catalog.findIndex ci.Name state.Catalog with
        | Some _ when ci.IfNotExists -> ret state
        | _ -> createIndexCore ci |> ExecState.exclusiveDdl state

    /// 索引keyspaceをチャンク単位で消し、成功したらジャーナルを外す。
    let private clearIndexSpace (space: string) (state: ExecState) =
        match ExecState.clearSpaceChunksResult space state with
        | Ok cleaned ->
            DropCleanup.remove state.Store.Root [ space ] |> ignore
            cleaned
        | Error _ -> state

    /// DROP INDEX。
    /// 先にカタログから定義を外して索引を見えなくし、
    /// その後で索引keyspaceをチャンク単位でtombstone消去する。
    /// 後始末が中断しても、次回のCREATE INDEXが同名keyspaceを空にしてから作る。
    let private dropIndexCore (name: string) (ifExists: bool) (state: ExecState) =
        result {
            match Catalog.findIndex name state.Catalog with
            | Some defn when Catalog.isReservedIndexName defn.IndexName ->
                return!
                    sprintf "索引%sはUNIQUE制約用のためDROPできません" defn.IndexName
                    |> DbError.constraintViolation
                    |> err
            | Some defn ->
                let space = Catalog.indexStorage defn
                let! () = DropCleanup.add state.Store.Root [ space ]
                let! next = ExecState.saved (Catalog.removeIndex name state.Catalog) state
                return clearIndexSpace space next
            | None ->
                if ifExists then
                    return state
                else
                    return! sprintf "索引%sが存在しません" name |> DbError.notFound |> err
        }

    /// DROP INDEX。
    /// `IF EXISTS` で対象が無ければ排他を取る前に返す。
    let dropIndex (name: string) (ifExists: bool) (state: ExecState) =
        match Catalog.findIndex name state.Catalog with
        | None when ifExists -> ret state
        | _ -> dropIndexCore name ifExists |> ExecState.exclusiveDdl state
