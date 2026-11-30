// ===========================================================================
// EngineDdl — テーブル・索引の DDL。
// ===========================================================================

namespace RykDb.Core

module internal EngineDdl =
    /// 既定値の式に、カタログへ保存できない非有限の REAL が含まれるか。
    /// 既定式は表示文字列で保存するため、`Infinity` / `NaN` へ表示される値は
    /// 再オープン後に式として読み戻せない（`CAST('NaN' AS REAL)` のような式は保存できる）。
    let private hasNonFiniteRealDefault (col: ColumnDefinition) =
        match col.Constraint.Default with
        | None -> false
        | Some d ->
            Expr.fold
                (fun found node ->
                    found
                    || match node with
                       | Expr.Literal(Literal.Real f) -> not (System.Double.IsFinite f)
                       | Expr.Value(SqlValue.Real f) -> not (System.Double.IsFinite f)
                       | _ -> false)
                false
                d

    /// カタログへ保存できない（または再パースで意味が変わる）ノードを含むか。
    let private hasNonPersistableDefaultNode (d: Expr) =
        Expr.fold
            (fun found node ->
                found
                || match node with
                   | Expr.Subquery _
                   | Expr.Exists _
                   | Expr.InSubquery _
                   | Expr.CorrelatedSubquery _
                   | Expr.InSet(_, _, _)
                   | Expr.Value _ -> true
                   | _ -> false)
            false
            d

    /// 既定値が永続化できることを確かめる。
    let private validateDefaultPersistable (col: ColumnDefinition) =
        match col.Constraint.Default with
        | None -> ret ()
        | Some d ->
            if hasNonFiniteRealDefault col then
                sprintf "列 %s の DEFAULT に非有限の REAL は指定できません" col.Name
                |> DbError.constraintViolation
                |> err
            elif hasNonPersistableDefaultNode d then
                sprintf "列 %s の DEFAULT にサブクエリや実行時の値は指定できません" col.Name
                |> DbError.constraintViolation
                |> err
            else
                let text = Expr.toPersistentString d

                match Parser.parseExpression text with
                | Error e ->
                    sprintf "列 %s の DEFAULT を保存できません: %s" col.Name e.Message
                    |> DbError.constraintViolation
                    |> err
                | Ok reparsed ->
                    if Expr.toPersistentString reparsed = text then
                        ret ()
                    else
                        sprintf "列 %s の DEFAULT を保存できません（式が往復しません）" col.Name
                        |> DbError.constraintViolation
                        |> err

    /// 既定値を評価し、列型へ変換でき、NOT NULL を満たすことを確かめる。
    /// 評価結果は保存せず、実際の値は INSERT / ALTER の行埋めで再評価する。
    let private validateDefaultValue (col: ColumnDefinition) =
        match col.Constraint.Default with
        | None -> ret ()
        | Some d ->
            result {
                let! value = Eval.eval Schema.Empty [||] d
                let! coerced = SqlValue.coerce col.DataType value

                do!
                    if col.Constraint.NotNull && SqlValue.isNull coerced then
                        err (DbError.constraintViolation (sprintf "NOT NULL 列 %s の DEFAULT が NULL です" col.Name))
                    else
                        ret ()

                return ()
            }

    /// 既定値の保存形と評価結果を検証する。
    let private validateColumnDefault (col: ColumnDefinition) =
        validateDefaultPersistable col >>= fun () -> validateDefaultValue col

    /// ALTER の行書き換えが 1 transaction の上限を超える見込みか。
    /// 統計（ANALYZE）があるときだけ判定する。
    let private alterEstimateExceedsLimit =
        function
        | Some s when s.RowCount > 0L && s.RowBytes > 0.0 ->
            float s.RowCount * s.RowBytes >= float Transaction.DefaultLimitBytes
        | _ -> false

    /// 物理 keyspace 名が既に使われているか（RENAME で論理名から切り離されたものも含む）。
    let private storageInUse (catalog: Catalog) (space: string) =
        catalog.Tables |> List.exists (fun t -> Catalog.tableStorage t = space)
        || catalog.Indexes |> List.exists (fun i -> Catalog.indexStorage i = space)

    /// 使われていない物理 keyspace 名を割り当てる。
    /// RENAME で旧名を空けたあと、同じ論理名を作り直すと派生名が衝突するため、`#2` 以降を付ける。
    let private uniqueStorage (baseName: string) (catalog: Catalog) =
        if not (storageInUse catalog baseName) then
            baseName
        else
            Seq.initInfinite (fun i -> sprintf "%s#%d" baseName (i + 2))
            |> Seq.find (fun space -> not (storageInUse catalog space))

    /// ALTER の上限超過メッセージ。
    let private alterCapacityError (tableName: string) =
        sprintf
            "ALTER TABLE は全行を 1 つの transaction で書き換えます。テーブル %s は上限（%d MiB）を超える見込みです（ANALYZE の統計による見積り）"
            tableName
            (Transaction.DefaultLimitBytes / (1024L * 1024L))
        |> DbError.capacity

    /// CREATE TABLE 本体（排他は呼び出し側で取る）。
    let private createTableCore (c: CreateTable) (state: ExecState) =
        let existing = Catalog.findTable c.Name state.Catalog

        match existing, c.IfNotExists with
        | Some _, true -> ret state
        | Some _, false -> err (sprintf "テーブル %s は既に存在します" c.Name |> DbError.alreadyExists)
        | None, _ ->
            result {
                do! Keyspace.validateName "テーブル" c.Name
                let! schema = TableSchema.ofCreateTable c
                do! schema.Columns |> List.map validateColumnDefault |> all |> Result.map ignore
                let! foreignKeys = ForeignKey.resolveCreatedTable state.Catalog schema c

                let implicitUniqueCols =
                    (schema.Columns
                     |> List.filter (fun col -> col.Constraint.Unique)
                     |> List.map (fun col -> [ col.Name ]))
                    @ (c.Constraints
                       |> List.choose (fun tc ->
                           match tc with
                           | TableConstraint.UniqueColumns cols -> Some cols
                           | _ -> None))

                let tableStorage = uniqueStorage (Keyspace.table c.Name) state.Catalog

                let implicitIndexes =
                    implicitUniqueCols
                    |> List.mapi (fun i cols ->
                        let indexName = Catalog.implicitIndexName c.Name i

                        {
                            IndexName = indexName
                            TableName = c.Name
                            Columns = cols
                            Unique = true
                            StorageName = Some(uniqueStorage (Keyspace.index indexName) state.Catalog)
                        })

                let tableDefn =
                    { Catalog.toDefinitionWithForeignKeys schema foreignKeys with
                        StorageName = Some tableStorage
                    }

                let catalog1 = Catalog.addTable tableDefn state.Catalog

                let catalog2 =
                    implicitIndexes |> List.fold (fun cat idx -> Catalog.addIndex idx cat) catalog1

                let spaces =
                    tableStorage
                    :: (implicitIndexes |> List.map (fun idx -> Catalog.indexStorage idx))

                let! cleaned =
                    spaces |> foldOk (fun st sp -> ExecState.clearSpaceChunksResult sp st) state

                return! ExecState.saved catalog2 cleaned
            }

    /// CREATE TABLE。
    /// カタログ更新と後始末を排他で行う。
    /// 既存の `IF NOT EXISTS` は何もしないので、排他を取る前に返す。
    let createTable (c: CreateTable) (state: ExecState) =
        match Catalog.findTable c.Name state.Catalog with
        | Some _ when c.IfNotExists -> ret state
        | _ -> createTableCore c |> ExecState.exclusiveDdl state

    /// DROP TABLE。
    /// 手順:
    ///   1. 先にカタログから定義を外してテーブルを見えなくする
    ///   2. テーブルと全索引 keyspace の全エントリをチャンク単位で tombstone 消去する
    /// 後始末が中断しても、次回の CREATE TABLE が同名 keyspace を空にしてから作る。
    let private dropTableCore (name: string) (ifExists: bool) (state: ExecState) =
        match Catalog.findTable name state.Catalog with
        | None ->
            if ifExists then
                ret state
            else
                err (sprintf "テーブル %s が存在しません" name |> DbError.notFound)
        | Some defn ->
            result {
                let! () =
                    match
                        state.Catalog.Tables
                        |> List.filter (fun t -> not (Catalog.eqName t.Name defn.Name))
                        |> List.tryFind (fun t ->
                            t.ForeignKeys |> List.exists (fun fk -> Catalog.eqName fk.ParentTable defn.Name))
                    with
                    | Some child ->
                        sprintf "テーブル %s は %s の外部キーから参照されているため削除できません" defn.Name child.Name
                        |> DbError.constraintViolation
                        |> err
                    | None -> ret ()

                let! schema = Catalog.toSchema defn

                let withIndexes =
                    { schema with
                        Indexes = Catalog.indexSchemasOf schema.Name state.Catalog
                    }

                let spaces =
                    Catalog.tableStorage defn
                    :: (withIndexes.Indexes |> List.map (fun index -> index.Storage))

                let! () = DropCleanup.add state.Store.Root spaces
                let! next = ExecState.saved (Catalog.removeTable name state.Catalog) state

                match spaces |> foldOk (fun st sp -> ExecState.clearSpaceChunksResult sp st) next with
                | Ok cleaned ->
                    DropCleanup.remove state.Store.Root spaces |> ignore
                    return cleaned
                | Error _ -> return next
            }

    /// DROP TABLE
    /// （後始末をジャーナルに書いてからカタログを削除する）。
    /// `IF EXISTS` で対象が無ければ排他を取る前に返す。
    let dropTable (name: string) (ifExists: bool) (state: ExecState) =
        match Catalog.findTable name state.Catalog with
        | None when ifExists -> ret state
        | _ -> dropTableCore name ifExists |> ExecState.exclusiveDdl state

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

    /// CREATE INDEX 本体（排他は呼び出し側で取る）。
    let private createIndexCore (ci: CreateIndex) (state: ExecState) =
        match Catalog.findTable ci.Table state.Catalog with
        | None -> err (sprintf "テーブル %s が存在しません" ci.Table |> DbError.notFound)
        | Some tableDef ->
            result {
                do! Keyspace.validateName "索引" ci.Name

                do!
                    if Catalog.isReservedIndexName ci.Name then
                        err (DbError.name (sprintf "索引名 %s は予約されています" ci.Name))
                    else
                        ret ()

                let! () =
                    match Catalog.findIndex ci.Name state.Catalog with
                    | Some _ -> err (sprintf "索引 %s は既に存在します" ci.Name |> DbError.alreadyExists)
                    | None -> ret ()

                do!
                    if List.isEmpty ci.Columns then
                        err (DbError.constraintViolation (sprintf "索引 %s の列が空です" ci.Name))
                    else
                        ret ()

                let! () =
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

                let defn =
                    {
                        IndexName = ci.Name
                        TableName = ci.Table
                        Columns = ci.Columns
                        Unique = ci.Unique
                        StorageName = Some(uniqueStorage (Keyspace.index ci.Name) state.Catalog)
                    }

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

    /// 列を追加するときの既存行の値。
    /// DEFAULT を評価して列の型へ強制する（無ければ NULL）。
    let private addedColumnValue (col: ColumnDefinition) =
        match col.Constraint.Default with
        | Some d ->
            Eval.eval Schema.Empty [||] d
            >>= fun value -> SqlValue.coerce col.DataType value
        | None -> ret SqlValue.Null

    /// ALTER で行数を合わせるときの、想定外の列数のエラー。
    let private widthError (schema: TableSchema) (row: SqlValue array) (expected: int) =
        sprintf "テーブル %s の行の列数が想定外です（%d 列、期待 %d 列）" schema.Name row.Length expected
        |> DbError.corruption
        |> err

    /// keyspace の走査を畳み込んで transaction に積む。
    [<TailCall>]
    let rec private rewriteSpaceLoop
        (space: string)
        (transform: SqlValue array -> Result<SqlValue array option, DbError>)
        (txn: Transaction)
        (scan: SstScan)
        =
        match SstScan.next scan with
        | Ok None -> ret txn
        | Ok(Some(e, rest)) ->
            match e.Value with
            | None -> rewriteSpaceLoop space transform txn rest
            | Some row ->
                match transform row with
                | Ok None -> rewriteSpaceLoop space transform txn rest
                | Ok(Some next) ->
                    match Transaction.put space e.Key next txn |> Transaction.checkLimit with
                    | Ok txn2 -> rewriteSpaceLoop space transform txn2 rest
                    | Error e -> err e
                | Error e -> err e
        | Error e -> err e

    /// keyspace の全行を変換して transaction に積む。
    /// `transform` が None を返した行は書き換えない（対象外・変換済み）。
    let private rewriteSpace
        (space: string)
        (transform: SqlValue array -> Result<SqlValue array option, DbError>)
        (txn: Transaction)
        (store: RowStore)
        =
        RowStore.scan space [||] 0 store
        >>= SstScan.withScan (rewriteSpaceLoop space transform txn)

    /// テーブル keyspace の行変換器を作る。
    let private rewriteTableOf (schema: TableSchema) = rewriteSpace schema.Storage

    /// 行の書き換えとカタログ更新を 1 transaction で commit する。
    let private commitRewrite
        (state: ExecState)
        (catalog: Catalog)
        (build: Transaction -> Result<Transaction, DbError>)
        =
        let mgr, txn = TransactionManager.beginTxn state.Manager

        result {
            let! txn2 = build txn

            let! store, mgr2 =
                RowStore.commitToStoreWith
                    state.DeferDurability
                    state.Root
                    state.ActiveRegistration
                    mgr
                    txn2
                    state.Store
                |> Result.mapError (fun e ->
                    if e.Kind = ErrorKind.CapacityError then
                        { e with
                            Message =
                                sprintf
                                    "ALTER TABLE は全行を 1 つの transaction で書き換えます（上限 %d MiB）。%s"
                                    (Transaction.DefaultLimitBytes / (1024L * 1024L))
                                    e.Message
                        }
                    else
                        e)

            return
                { state with
                    Committed =
                        { state.Committed with
                            Store = store
                            Manager = mgr2
                            Catalog = catalog
                        }
                }
        }

    /// 列追加時に既存行へ既定値を付ける。
    let private addColumnTransform
        (schema: TableSchema)
        (oldWidth: int)
        (newWidth: int)
        (pad: SqlValue)
        (row: SqlValue array)
        =
        if row.Length = newWidth then
            ret None
        elif row.Length = oldWidth then
            ret (Some(Array.append row [| pad |]))
        else
            widthError schema row oldWidth

    /// 列追加の行書き換え transaction を組み立てる。
    let private addColumnBuild
        (state: ExecState)
        (tableName: string)
        (withIndexes: TableSchema)
        (nextDefn: TableDefinition)
        (transform: SqlValue array -> Result<SqlValue array option, DbError>)
        (txn: Transaction)
        =
        let nextSchema =
            { withIndexes with
                Columns = nextDefn.Columns
            }

        rewriteTableOf nextSchema transform txn state.Store
        |> Result.map (fun txn -> txn |> Catalog.putTableInTxn nextDefn |> Catalog.removeStatsInTxn tableName)

    /// 列削除時に既存行から 1列を除く。
    let private dropColumnTransform
        (schema: TableSchema)
        (oldWidth: int)
        (newWidth: int)
        (pos: int)
        (row: SqlValue array)
        =
        if row.Length = newWidth then
            ret None
        elif row.Length = oldWidth then
            ret (Some(Array.init newWidth (fun i -> row.[if i < pos then i else i + 1])))
        else
            widthError schema row oldWidth

    /// 列削除の行書き換え transaction を組み立てる。
    let private dropColumnBuild
        (state: ExecState)
        (tableName: string)
        (withIndexes: TableSchema)
        (newColumns: ColumnDefinition list)
        (nextDefn: TableDefinition)
        (transform: SqlValue array -> Result<SqlValue array option, DbError>)
        (txn: Transaction)
        =
        let nextSchema =
            { withIndexes with
                Columns = newColumns
            }

        rewriteTableOf nextSchema transform txn state.Store
        |> Result.map (fun txn -> txn |> Catalog.putTableInTxn nextDefn |> Catalog.removeStatsInTxn tableName)

    /// 列名の変更を 1列へ適用する。
    let private renameColumn (oldName: string) (newName: string) (column: string) =
        if SqlName.equal column oldName then newName else column

    /// 外部キー定義の列名を変更する（参照先が自テーブルの場合だけ親側も変える）。
    let private renameForeignKeyLocal (selfName: string) (rename: string -> string) (fk: ForeignKeyDefinition) =
        { fk with
            Columns = fk.Columns |> List.map rename
            ParentColumns =
                if Catalog.eqName fk.ParentTable selfName then
                    fk.ParentColumns |> List.map rename
                else
                    fk.ParentColumns
        }

    /// 列名変更の transaction を組み立てる。
    let private renameColumnBuild
        (selfName: string)
        (nextDefn: TableDefinition)
        (nextIndexes: IndexDefinition list)
        (referencing: TableDefinition list)
        (txn: Transaction)
        =
        referencing
        |> List.fold
            (fun t childDefn -> Catalog.putTableInTxn childDefn t)
            (nextIndexes
             |> List.fold
                 (fun t idx -> Catalog.putIndexInTxn idx t)
                 (txn |> Catalog.putTableInTxn nextDefn |> Catalog.removeStatsInTxn selfName))
        |> ret

    /// ADD COLUMN の制約を検証する。
    let private validateAddedColumn (schema: TableSchema) (col: ColumnDefinition) =
        result {
            do! validateColumnDefault col

            do!
                if (TableSchema.indexOf schema col.Name).IsSome then
                    err (DbError.name (sprintf "列 %s は既に存在します" col.Name))
                else
                    ret ()

            do!
                if col.Constraint.PrimaryKey then
                    err (DbError.constraintViolation "ALTER TABLE ... ADD COLUMN で PRIMARY KEY は指定できません")
                else
                    ret ()

            do!
                if col.Constraint.References.IsSome then
                    err (DbError.constraintViolation "ALTER TABLE ... ADD COLUMN で REFERENCES は指定できません（テーブルを作り直してください）")
                else
                    ret ()

            do!
                if col.Constraint.Unique then
                    err (
                        DbError.constraintViolation
                            "ALTER TABLE ... ADD COLUMN で UNIQUE は指定できません（CREATE UNIQUE INDEX を使ってください）"
                    )
                else
                    ret ()

            do!
                if col.Constraint.NotNull && col.Constraint.Default.IsNone then
                    err (DbError.constraintViolation (sprintf "NOT NULL 列 %s を追加するには DEFAULT が必要です" col.Name))
                else
                    ret ()
        }

    /// 列を追加し、既存行へ既定値を付ける。
    let private alterAddColumn
        (state: ExecState)
        (defn: TableDefinition)
        (schema: TableSchema)
        (withIndexes: TableSchema)
        (col: ColumnDefinition)
        =
        result {
            do! validateAddedColumn schema col

            let! pad = addedColumnValue col
            let oldWidth = schema.Columns.Length
            let newWidth = oldWidth + 1

            let nextDefn =
                { defn with
                    Columns = defn.Columns @ [ col ]
                }

            let transform = addColumnTransform schema oldWidth newWidth pad
            let build = addColumnBuild state defn.Name withIndexes nextDefn transform

            return! commitRewrite state (Catalog.addTable nextDefn (Catalog.removeStats defn.Name state.Catalog)) build
        }

    /// DROP COLUMN の制約を検証する。
    let private validateDropColumn
        (state: ExecState)
        (defn: TableDefinition)
        (schema: TableSchema)
        (withIndexes: TableSchema)
        (pos: int)
        (name: string)
        =
        result {
            do!
                if schema.PrimaryKey |> List.contains pos then
                    err (DbError.constraintViolation (sprintf "主キー列 %s は削除できません（主キーは LSM のキーに使われています）" name))
                else
                    ret ()

            do!
                if
                    defn.ForeignKeys
                    |> List.exists (fun fk -> fk.Columns |> List.exists (fun c -> SqlName.equal c name))
                then
                    err (DbError.constraintViolation (sprintf "列 %s は外部キーで使われているため削除できません" name))
                else
                    ret ()

            do!
                if
                    state.Catalog.Tables
                    |> List.exists (fun t ->
                        t.ForeignKeys
                        |> List.exists (fun fk ->
                            Catalog.eqName fk.ParentTable defn.Name
                            && fk.ParentColumns |> List.exists (fun c -> SqlName.equal c name)))
                then
                    err (DbError.constraintViolation (sprintf "列 %s は外部キーの参照先になっているため削除できません" name))
                else
                    ret ()

            do!
                match
                    withIndexes.Indexes
                    |> List.tryFind (fun idx -> idx.Columns |> List.exists (fun c -> SqlName.equal c name))
                with
                | Some idx when Catalog.isReservedIndexName idx.Name ->
                    err (DbError.constraintViolation (sprintf "列 %s は UNIQUE 制約で使われているため削除できません" name))
                | Some idx -> err (DbError.constraintViolation (sprintf "列 %s は索引 %s で使われているため削除できません" name idx.Name))
                | None -> ret ()
        }

    /// 列を削除し、既存行から値を取り除く。
    let private alterDropColumn
        (state: ExecState)
        (defn: TableDefinition)
        (schema: TableSchema)
        (withIndexes: TableSchema)
        (name: string)
        =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            do! validateDropColumn state defn schema withIndexes pos name

            let oldWidth = schema.Columns.Length
            let newWidth = oldWidth - 1

            let newColumns =
                schema.Columns
                |> List.indexed
                |> List.choose (fun (i, c) -> if i = pos then None else Some c)

            let nextDefn = { defn with Columns = newColumns }
            let transform = dropColumnTransform schema oldWidth newWidth pos

            let build =
                dropColumnBuild state defn.Name withIndexes newColumns nextDefn transform

            return! commitRewrite state (Catalog.addTable nextDefn (Catalog.removeStats defn.Name state.Catalog)) build
        }

    /// 列名の変更を、その列を参照する子テーブルの外部キーへ伝播させる。
    let private renameReferencingTables (catalog: Catalog) (tableName: string) (rename: string -> string) =
        catalog.Tables
        |> List.filter (fun t -> not (Catalog.eqName t.Name tableName))
        |> List.choose (fun t ->
            let renamed =
                t.ForeignKeys
                |> List.map (fun fk ->
                    if Catalog.eqName fk.ParentTable tableName then
                        { fk with
                            ParentColumns = fk.ParentColumns |> List.map rename
                        }
                    else
                        fk)

            if renamed = t.ForeignKeys then
                None
            else
                Some { t with ForeignKeys = renamed })

    /// 列名を変更し、主キー・外部キー・索引定義を追随させる。
    let private alterRenameColumn
        (state: ExecState)
        (defn: TableDefinition)
        (schema: TableSchema)
        (oldName: string)
        (newName: string)
        =
        result {
            let! pos = TableSchema.requireIndexOf schema oldName

            do!
                if
                    schema.Columns
                    |> List.indexed
                    |> List.exists (fun (i, c) -> i <> pos && SqlName.equal c.Name newName)
                then
                    err (DbError.name (sprintf "列 %s は既に存在します" newName))
                else
                    ret ()

            let rename = renameColumn oldName newName
            let renameLocal = renameForeignKeyLocal defn.Name rename
            let referencing = renameReferencingTables state.Catalog defn.Name rename

            let nextDefn =
                { defn with
                    Columns =
                        schema.Columns
                        |> List.mapi (fun i c -> if i = pos then { c with Name = newName } else c)
                    PrimaryKeyColumns = defn.PrimaryKeyColumns |> List.map rename
                    ForeignKeys = defn.ForeignKeys |> List.map renameLocal
                }

            let nextIndexes =
                Catalog.indexesOf defn.Name state.Catalog
                |> List.map (fun idx ->
                    { idx with
                        Columns = idx.Columns |> List.map rename
                    })

            let nextCatalog =
                referencing
                |> List.fold
                    (fun cat t -> Catalog.addTable t cat)
                    (nextIndexes
                     |> List.fold
                         (fun cat i -> Catalog.addIndex i cat)
                         (Catalog.addTable nextDefn (Catalog.renameStatsColumn oldName newName defn.Name state.Catalog)))

            let build = renameColumnBuild defn.Name nextDefn nextIndexes referencing

            return! commitRewrite state nextCatalog build
        }

    /// 列定義を名前で置き換える。
    let private mapColumnDefinition (name: string) (f: ColumnDefinition -> ColumnDefinition) (defn: TableDefinition) =
        { defn with
            Columns = defn.Columns |> List.map (fun c -> if SqlName.equal c.Name name then f c else c)
        }

    /// 走査で位置 `pos` の列値が NULL の行を見つけたらエラーにする。
    [<TailCall>]
    let rec private checkNoNullRows (pos: int) (name: string) (scan: SstScan) =
        match SstScan.next scan with
        | Ok None -> ret ()
        | Ok(Some(e, rest)) ->
            match e.Value with
            | Some row when row.Length > pos && SqlValue.isNull row.[pos] ->
                sprintf "列 %s に NULL の行があるため NOT NULL にできません" name
                |> DbError.constraintViolation
                |> err
            | _ -> checkNoNullRows pos name rest
        | Error e -> err e

    /// 既存行の列位置 `pos` に NULL が無いことを確かめる（その列だけを復号する）。
    let private checkNoNulls (state: ExecState) (schema: TableSchema) (pos: int) (name: string) =
        let mask = Array.init schema.Columns.Length (fun i -> i = pos)

        RowStore.scanAtRawMasked schema.Storage [||] 0 mask None None state.Store
        >>= SstScan.withScan (checkNoNullRows pos name)

    /// 列の制約だけをカタログで更新する（行は書き換えない）。
    let private saveColumnDefinition (state: ExecState) (next: TableDefinition) =
        ExecState.saved (Catalog.addTable next state.Catalog) state

    /// `ALTER [COLUMN] 列 SET DEFAULT 式`。
    let private alterSetDefault
        (state: ExecState)
        (defn: TableDefinition)
        (schema: TableSchema)
        (name: string)
        (value: Expr)
        =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            let col = schema.Columns.[pos]

            let next =
                { col with
                    Constraint =
                        { col.Constraint with
                            Default = Some value
                        }
                }

            do! validateColumnDefault next
            return! saveColumnDefinition state (mapColumnDefinition name (fun _ -> next) defn)
        }

    /// `ALTER [COLUMN] 列 DROP DEFAULT`。
    let private alterDropDefault (state: ExecState) (defn: TableDefinition) (schema: TableSchema) (name: string) =
        result {
            let! _ = TableSchema.requireIndexOf schema name

            let next =
                mapColumnDefinition
                    name
                    (fun c ->
                        { c with
                            Constraint = { c.Constraint with Default = None }
                        })
                    defn

            return! saveColumnDefinition state next
        }

    /// `ALTER [COLUMN] 列 SET NOT NULL`（既存行の NULL と NULL を返す DEFAULT を拒否する）。
    let private alterSetNotNull (state: ExecState) (defn: TableDefinition) (schema: TableSchema) (name: string) =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            let col = schema.Columns.[pos]

            let next =
                { col with
                    Constraint = { col.Constraint with NotNull = true }
                }

            do! validateDefaultValue next

            do!
                if col.Constraint.NotNull then
                    ret ()
                else
                    checkNoNulls state schema pos name

            return! saveColumnDefinition state (mapColumnDefinition name (fun _ -> next) defn)
        }

    /// `ALTER [COLUMN] 列 DROP NOT NULL`（主キー列は拒否する）。
    let private alterDropNotNull (state: ExecState) (defn: TableDefinition) (schema: TableSchema) (name: string) =
        result {
            let! pos = TableSchema.requireIndexOf schema name

            do!
                if schema.PrimaryKey |> List.contains pos then
                    err (DbError.constraintViolation (sprintf "主キー列 %s の NOT NULL は外せません" name))
                else
                    ret ()

            let next =
                mapColumnDefinition
                    name
                    (fun c ->
                        { c with
                            Constraint = { c.Constraint with NotNull = false }
                        })
                    defn

            return! saveColumnDefinition state next
        }

    /// 暗黙 UNIQUE 索引の連番（名前の末尾）を取り出す。
    let private implicitOrdinal (indexName: string) =
        let i = indexName.LastIndexOf '_'

        if i < 0 then
            None
        else
            match System.Int32.TryParse(indexName.Substring(i + 1)) with
            | true, n -> Some n
            | _ -> None

    /// テーブル名を変更する。
    /// 行と索引エントリは物理 keyspace ごとそのまま使い、カタログの名前だけを変える。
    /// 暗黙 UNIQUE 索引は新しいテーブル名の連番へ改名する（旧名の再作成と衝突させない）。
    let private alterRenameTable (state: ExecState) (defn: TableDefinition) (newName: string) =
        result {
            do! Keyspace.validateName "テーブル" newName

            do!
                match Catalog.findTable newName state.Catalog with
                | Some other when not (Catalog.eqName other.Name defn.Name) ->
                    err (sprintf "テーブル %s は既に存在します" newName |> DbError.alreadyExists)
                | _ -> ret ()

            let oldName = defn.Name
            let storage = Catalog.tableStorage defn

            let nextDefn =
                { defn with
                    Name = newName
                    StorageName = Some storage
                    ForeignKeys =
                        defn.ForeignKeys
                        |> List.map (fun fk ->
                            if Catalog.eqName fk.ParentTable oldName then
                                { fk with ParentTable = newName }
                            else
                                fk)
                }

            let nextIndexes =
                Catalog.indexesOf oldName state.Catalog
                |> List.map (fun idx ->
                    let renamed =
                        if Catalog.isReservedIndexName idx.IndexName then
                            match implicitOrdinal idx.IndexName with
                            | Some ordinal -> Catalog.implicitIndexName newName ordinal
                            | None -> idx.IndexName
                        else
                            idx.IndexName

                    { idx with
                        IndexName = renamed
                        TableName = newName
                        StorageName = Some(Catalog.indexStorage idx)
                    })

            let referencing =
                state.Catalog.Tables
                |> List.filter (fun t -> not (Catalog.eqName t.Name oldName))
                |> List.choose (fun t ->
                    let fks =
                        t.ForeignKeys
                        |> List.map (fun fk ->
                            if Catalog.eqName fk.ParentTable oldName then
                                { fk with ParentTable = newName }
                            else
                                fk)

                    if fks = t.ForeignKeys then
                        None
                    else
                        Some { t with ForeignKeys = fks })

            let stats =
                (Catalog.renameStatsTable oldName newName state.Catalog).Stats
                |> List.filter (fun s -> Catalog.eqName s.Table newName)

            let nextCatalog =
                state.Catalog
                |> Catalog.removeTable oldName
                |> Catalog.addTable nextDefn
                |> fun c -> nextIndexes |> List.fold (fun c i -> Catalog.addIndex i c) c
                |> fun c -> referencing |> List.fold (fun c t -> Catalog.addTable t c) c
                |> fun c -> stats |> List.fold (fun c s -> Catalog.addStats s c) c

            return! ExecState.saved nextCatalog state
        }

    /// 索引名を変更する（索引エントリは物理 keyspace ごとそのまま）。
    let private alterRenameIndex (a: AlterIndex) (state: ExecState) =
        match Catalog.findIndex a.Name state.Catalog with
        | None -> err (sprintf "索引 %s が存在しません" a.Name |> DbError.notFound)
        | Some defn when Catalog.isReservedIndexName defn.IndexName ->
            err (DbError.constraintViolation (sprintf "索引 %s は UNIQUE 制約用のため名前を変更できません" defn.IndexName))
        | Some defn ->
            result {
                do! Keyspace.validateName "索引" a.NewName

                do!
                    if Catalog.isReservedIndexName a.NewName then
                        err (DbError.name (sprintf "索引名 %s は予約されています" a.NewName))
                    else
                        ret ()

                do!
                    match Catalog.findIndex a.NewName state.Catalog with
                    | Some other when not (Catalog.eqName other.IndexName defn.IndexName) ->
                        err (sprintf "索引 %s は既に存在します" a.NewName |> DbError.alreadyExists)
                    | _ -> ret ()

                let next =
                    { defn with
                        IndexName = a.NewName
                        StorageName = Some(Catalog.indexStorage defn)
                    }

                let nextCatalog =
                    state.Catalog
                    |> Catalog.removeIndex defn.IndexName
                    |> Catalog.addIndex next
                    |> Catalog.renameStatsIndex defn.IndexName a.NewName

                return! ExecState.saved nextCatalog state
            }

    /// `ALTER INDEX ... RENAME TO`。
    let alterIndex (a: AlterIndex) (state: ExecState) =
        alterRenameIndex a |> ExecState.exclusiveDdl state

    /// `ALTER TABLE`。
    /// <remarks>
    /// 行の書き換え（列の追加・削除）とカタログ更新を **1つの transaction** で commit する。
    /// 途中で失敗しても何も変わらない（行とカタログがずれた状態を残さない）。
    /// そのため 1 transaction のバッファ上限（256MiB）を超えるテーブルは `CapacityError` になる。
    /// 主キーは LSM のキーなので、主キー列の追加・削除は許可しない。
    /// </remarks>
    let private alterTableCore (a: AlterTable) (state: ExecState) =
        match Catalog.findTable a.Table state.Catalog with
        | None -> err (sprintf "テーブル %s が存在しません" a.Table |> DbError.notFound)
        | Some defn ->
            result {
                let! schema = Catalog.toSchema defn

                let withIndexes =
                    { schema with
                        Indexes = Catalog.indexSchemasOf defn.Name state.Catalog
                    }

                do!
                    match a.Action with
                    | AlterTableAction.RenameColumn _
                    | AlterTableAction.RenameTable _
                    | AlterTableAction.SetDefault _
                    | AlterTableAction.DropDefault _
                    | AlterTableAction.SetNotNull _
                    | AlterTableAction.DropNotNull _ -> ret ()
                    | _ when alterEstimateExceedsLimit (Catalog.findStats a.Table state.Catalog) ->
                        err (alterCapacityError a.Table)
                    | _ -> ret ()

                match a.Action with
                | AlterTableAction.AddColumn col -> return! alterAddColumn state defn schema withIndexes col
                | AlterTableAction.DropColumn name -> return! alterDropColumn state defn schema withIndexes name
                | AlterTableAction.RenameColumn(oldName, newName) ->
                    return! alterRenameColumn state defn schema oldName newName
                | AlterTableAction.SetDefault(name, value) -> return! alterSetDefault state defn schema name value
                | AlterTableAction.DropDefault name -> return! alterDropDefault state defn schema name
                | AlterTableAction.SetNotNull name -> return! alterSetNotNull state defn schema name
                | AlterTableAction.DropNotNull name -> return! alterDropNotNull state defn schema name
                | AlterTableAction.RenameTable newName -> return! alterRenameTable state defn newName
            }

    /// ALTER TABLE（ADD / DROP / RENAME COLUMN）。
    /// カタログと行を 1 transaction で更新する。
    let alterTable (a: AlterTable) (state: ExecState) =
        alterTableCore a |> ExecState.exclusiveDdl state
