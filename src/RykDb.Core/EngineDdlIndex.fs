// ===========================================================================
// EngineDdlIndex — CREATE / DROP INDEX と backfill。
// ===========================================================================

namespace RykDb.Core

open EngineDdlShared

module internal EngineDdlIndex =
    /// 索引キーの重複を走査して検査する。
    [<TailCall>]
    let rec private checkUniqueEntries (idx: IndexSchema) (previous: byte array option) (scan: SstScan) =
        match SstScan.next scan with
        | Ok None -> ret ()
        | Ok(Some(e, rest)) ->
            match OrderPreserving.readValues idx.Columns.Length (Cursor.create e.Key) with
            | Ok(values, _) ->
                if values |> Array.exists SqlValue.isNull then
                    checkUniqueEntries idx previous rest
                else
                    match KeyBuilder.ofValues values with
                    | Ok prefix ->
                        match previous with
                        | Some before when Bytes.compare before prefix = 0 ->
                            err (DbError.constraintViolation (sprintf "UNIQUE 制約に違反: %s" idx.Name))
                        | _ -> checkUniqueEntries idx (Some prefix) rest
                    | Error e -> err e
            | Error e -> err e
        | Error e -> err e

    /// 索引 keyspace の UNIQUE 制約を検査する。
    let private checkUniqueIndex (idx: IndexSchema) (store: RowStore) =
        RowStore.scanKeys idx.Storage [||] 0 store
        >>= SstScan.withScan (checkUniqueEntries idx None)

    /// 後始末の失敗を無視して keyspace を空にする。
    let private clearSpaceIgnoringError (state: ExecState) (space: string) =
        match ExecState.clearSpaceChunksResult space state with
        | Ok next -> next
        | Error _ -> state

    /// 索引 keyspace に全行の索引エントリを書き込む。
    let private backfillIndex (tableName: string) (idx: IndexSchema) (state: ExecState) =
        match Catalog.findTable tableName state.Catalog with
        | None -> ret state
        | Some defn ->
            result {
                let! schema = Catalog.toSchema defn

                let withIndex =
                    { schema with
                        Indexes = idx :: schema.Indexes
                    }

                let space = idx.Storage
                let! cleared = ExecState.clearSpaceChunksResult space state

                let! indexPositions =
                    idx.Columns |> List.map (TableSchema.requireIndexOf schema) |> all

                let needed = Set.ofList (indexPositions @ schema.PrimaryKey)
                let mask = Array.init schema.Columns.Length (fun i -> Set.contains i needed)
                let! rows = Dml.scanByPrimaryKeyMasked cleared.Store withIndex 0 mask None

                let! filled =
                    ExecState.applyOpChunks
                        (fun txn row ->
                            RowKey.indexKey withIndex idx row
                            |> Result.map (fun key -> Transaction.put space key Array.empty txn))
                        rows
                        cleared

                if idx.Unique then
                    match checkUniqueIndex idx filled.Store with
                    | Ok() -> return filled
                    | Error e ->
                        clearSpaceIgnoringError filled space |> ignore
                        return! err e
                else
                    return filled
            }

    /// 索引名の検証（未使用で、予約名でないこと）。
    let private validateIndexName (ci: CreateIndex) (state: ExecState) =
        result {
            do! Keyspace.validateName "索引" ci.Name

            do!
                if Catalog.isReservedIndexName ci.Name then
                    err (DbError.name (sprintf "索引名 %s は予約されています" ci.Name))
                else
                    ret ()

            do!
                match Catalog.findIndex ci.Name state.Catalog with
                | Some _ -> err (sprintf "索引 %s は既に存在します" ci.Name |> DbError.alreadyExists)
                | None -> ret ()
        }

    /// 索引列の検証（空でなく、重複せず、テーブルに存在すること）。
    let private validateIndexColumns (ci: CreateIndex) (tableDef: TableDefinition) =
        result {
            do!
                if List.isEmpty ci.Columns then
                    err (DbError.constraintViolation (sprintf "索引 %s の列が空です" ci.Name))
                else
                    ret ()

            do!
                match SqlName.duplicate ci.Columns with
                | Some name -> err (DbError.name (sprintf "索引 %s の列 %s が重複しています" ci.Name name))
                | None -> ret ()

            let missing =
                ci.Columns
                |> List.filter (fun n -> tableDef.Columns |> List.exists (fun c -> Catalog.eqName n c.Name) |> not)

            do!
                if not (List.isEmpty missing) then
                    err (
                        sprintf "テーブル %s に列 %s がありません" ci.Table (System.String.Join(", ", missing))
                        |> DbError.notFound
                    )
                else
                    ret ()
        }

    /// CREATE INDEX のカタログ定義。
    let private indexDefinition (ci: CreateIndex) (state: ExecState) =
        {
            IndexName = ci.Name
            TableName = ci.Table
            Columns = ci.Columns
            Unique = ci.Unique
            StorageName = Some(uniqueStorage (Keyspace.index ci.Name) state.Catalog)
        }

    /// CREATE INDEX 本体（排他は呼び出し側で取る）。
    let private createIndexCore (ci: CreateIndex) (state: ExecState) =
        match Catalog.findTable ci.Table state.Catalog with
        | None -> err (sprintf "テーブル %s が存在しません" ci.Table |> DbError.notFound)
        | Some tableDef ->
            result {
                do! validateIndexName ci state
                do! validateIndexColumns ci tableDef

                let defn = indexDefinition ci state
                let idxSchema = Catalog.toIndexSchema defn
                let next = Catalog.addIndex defn state.Catalog
                let space = Catalog.indexStorage defn
                let! () = DropCleanup.add state.Store.Root [ space ]
                let! filled = backfillIndex ci.Table idxSchema state
                let! saved = ExecState.saved next filled
                DropCleanup.remove state.Store.Root [ space ] |> ignore
                return saved
            }

    /// CREATE INDEX
    /// （索引 keyspace を空にしてから backfill する）。
    let createIndex (ci: CreateIndex) (state: ExecState) =
        match Catalog.findIndex ci.Name state.Catalog with
        | Some _ when ci.IfNotExists -> ret state
        | _ -> createIndexCore ci |> ExecState.exclusiveDdl state

    /// DROP INDEX。
    /// 先にカタログから定義を外して索引を見えなくし、
    /// その後で索引 keyspace をチャンク単位で tombstone 消去する。
    /// 後始末が中断しても、次回の CREATE INDEX が同名 keyspace を空にしてから作る。
    let private dropIndexCore (name: string) (ifExists: bool) (state: ExecState) =
        match Catalog.findIndex name state.Catalog with
        | None ->
            if ifExists then
                ret state
            else
                err (sprintf "索引 %s が存在しません" name |> DbError.notFound)
        | Some defn when Catalog.isReservedIndexName defn.IndexName ->
            err (DbError.constraintViolation (sprintf "索引 %s は UNIQUE 制約用のため DROP できません" defn.IndexName))
        | Some defn ->
            result {
                let space = Catalog.indexStorage defn
                let! () = DropCleanup.add state.Store.Root [ space ]
                let! next = ExecState.saved (Catalog.removeIndex name state.Catalog) state

                match ExecState.clearSpaceChunksResult space next with
                | Ok cleaned ->
                    DropCleanup.remove state.Store.Root [ space ] |> ignore
                    return cleaned
                | Error _ -> return next
            }

    /// DROP INDEX。
    /// `IF EXISTS` で対象が無ければ排他を取る前に返す。
    let dropIndex (name: string) (ifExists: bool) (state: ExecState) =
        match Catalog.findIndex name state.Catalog with
        | None when ifExists -> ret state
        | _ -> dropIndexCore name ifExists |> ExecState.exclusiveDdl state
