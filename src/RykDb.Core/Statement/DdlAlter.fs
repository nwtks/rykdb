// ===========================================================================
// DdlAlter — ALTER TABLE / ALTER INDEX。
// ===========================================================================

namespace RykDb.Core

module internal DdlAlter =
    /// ALTERの行書き換えが1transactionの上限を超える見込みか。
    /// 統計（ANALYZE）があるときだけ判定する。
    let private alterEstimateExceedsLimit =
        function
        | Some s when s.RowCount > 0L && s.RowBytes > 0.0 ->
            float s.RowCount * s.RowBytes >= float Transaction.DefaultLimitBytes
        | _ -> false

    /// ALTERの上限超過メッセージ。
    let private alterCapacityError (tableName: string) =
        sprintf
            "ALTER TABLEは全行を1つのtransactionで書き換えます。テーブル%sは上限（%dMiB）を超える見込みです（ANALYZEの統計による見積り）"
            tableName
            (Transaction.DefaultLimitBytes / (1024L * 1024L))
        |> DbError.capacity

    /// ALTERで行数を合わせるときの、想定外の列数のエラー。
    let private widthError (schema: TableSchema) (row: Row) (expected: int) =
        sprintf "テーブル%sの行の列数が想定外です（%d列、期待%d列）" schema.Name row.Length expected
        |> DbError.corruption
        |> err

    /// keyspaceの走査を畳み込んでtransactionに積む。
    [<TailCall>]
    let rec private rewriteSpaceLoop
        (cancel: System.Threading.CancellationToken)
        (space: string)
        (transform: Row -> Result<Row option, DbError>)
        (txn: Transaction)
        (scan: SstScan)
        =
        if cancel.IsCancellationRequested then
            err (DbError.cancelled "ALTER TABLEはキャンセルされました")
        else
            match SstScan.next scan with
            | Ok None -> ret txn
            | Ok(Some(e, rest)) ->
                match SstEntry.value e with
                | None -> rewriteSpaceLoop cancel space transform txn rest
                | Some row ->
                    match transform row with
                    | Ok None -> rewriteSpaceLoop cancel space transform txn rest
                    | Ok(Some next) ->
                        match Transaction.put space (SstEntry.key e) next txn |> Transaction.checkLimit with
                        | Ok txn2 -> rewriteSpaceLoop cancel space transform txn2 rest
                        | Error e -> err e
                    | Error e -> err e
            | Error e -> err e

    /// keyspaceの全行を変換してtransactionに積む。
    /// `transform` がNoneを返した行は書き換えない（対象外・変換済み）。
    let private rewriteSpace
        (cancel: System.Threading.CancellationToken)
        (space: string)
        (transform: Row -> Result<Row option, DbError>)
        (txn: Transaction)
        (store: RowStore)
        =
        RowStore.scan space [||] 0 store
        >>= SstScan.withScan (rewriteSpaceLoop cancel space transform txn)

    /// テーブルkeyspaceの行変換器を作る。
    let private rewriteTableOf (cancel: System.Threading.CancellationToken) (schema: TableSchema) =
        rewriteSpace cancel schema.Storage

    /// 上限超過エラーにALTER用の説明を足す。
    let private alterCapacityOf (e: DbError) =
        if e.Kind = ErrorKind.CapacityError then
            { e with
                Message =
                    sprintf
                        "ALTER TABLEは全行を1つのtransactionで書き換えます（上限%dMiB）。%s"
                        (Transaction.DefaultLimitBytes / (1024L * 1024L))
                        e.Message
            }
        else
            e

    /// commit後の状態を作る。
    let private committedStateOf (catalog: Catalog) (store: RowStore) (mgr: TransactionManager) (state: ExecState) =
        { state with
            Committed =
                { state.Committed with
                    Store = store
                    Manager = mgr
                    Catalog = catalog
                }
        }

    /// 行の書き換えとカタログ更新を1 transactionでcommitする。
    let private commitRewrite
        (catalog: Catalog)
        (build: Transaction -> Result<Transaction, DbError>)
        (state: ExecState)
        =
        result {
            let! mgr, txn = TransactionManager.beginTxnChecked state.Manager
            let! txn2 = build txn

            let! store, mgr2 =
                RowStore.commitToStoreWith
                    state.DeferDurability
                    state.Root
                    state.ActiveRegistration
                    mgr
                    txn2
                    state.Store
                |> Result.mapError alterCapacityOf

            return committedStateOf catalog store mgr2 state
        }

    /// 条件が真なら指定のエラーを返す。
    let private rejectIfWith (error: unit -> DbError) (condition: bool) =
        if condition then err (error ()) else ret ()

    /// 条件が真なら制約違反エラーを返す。
    let private rejectIf (message: string) (condition: bool) =
        rejectIfWith (fun () -> DbError.constraintViolation message) condition

    /// ADD COLUMNで指定できない制約を拒否する。
    let private validateAddedColumnFlags (col: ColumnDefinition) =
        result {
            do! rejectIf "ALTER TABLE ... ADD COLUMNでPRIMARY KEYは指定できません" col.Constraint.PrimaryKey

            do!
                rejectIf
                    "ALTER TABLE ... ADD COLUMNでREFERENCESは指定できません（テーブルを作り直してください）"
                    col.Constraint.References.IsSome

            do! rejectIf "ALTER TABLE ... ADD COLUMNでUNIQUEは指定できません（CREATE UNIQUE INDEXを使ってください）" col.Constraint.Unique
            do! rejectIf "ALTER TABLE ... ADD COLUMNでCHECKは指定できません（テーブルを作り直してください）" col.Constraint.Check.IsSome

            do!
                rejectIf
                    "ALTER TABLE ... ADD COLUMNでIDENTITYは指定できません（CREATE TABLEで指定してください）"
                    col.Constraint.Identity.IsSome
        }

    /// ADD COLUMNの制約を検証する。
    let private validateAddedColumn (schema: TableSchema) (col: ColumnDefinition) =
        result {
            do! DdlDefault.validateColumnDefault col

            do!
                rejectIfWith
                    (fun () -> DbError.name (sprintf "列%sは既に存在します" col.Name))
                    (TableSchema.indexOf schema col.Name).IsSome

            do! validateAddedColumnFlags col

            do!
                rejectIf
                    (sprintf "NOT NULL列%sを追加するにはDEFAULTが必要です" col.Name)
                    (col.Constraint.NotNull && col.Constraint.Default.IsNone)
        }

    /// 列を追加するときの既存行の値。
    /// DEFAULTを評価して列の型へ強制する（無ければNULL）。
    let private addedColumnValue (col: ColumnDefinition) =
        match col.Constraint.Default with
        | Some d ->
            Eval.eval Schema.Empty [||] d
            >>= fun value -> SqlValue.coerce col.DataType value
        | None -> ret SqlValue.Null

    /// 行幅を検査して変換を適用する（想定外の幅はCorruptionError）。
    let private widthCheckedTransformOf
        (schema: TableSchema)
        (oldWidth: int)
        (newWidth: int)
        (transform: Row -> Row)
        (row: Row)
        =
        if row.Length = newWidth then ret None
        elif row.Length = oldWidth then ret (Some(transform row))
        else widthError schema row oldWidth

    /// 列追加時に既存行へ既定値を付ける。
    let private addColumnTransform (schema: TableSchema) (oldWidth: int) (newWidth: int) (pad: SqlValue) =
        widthCheckedTransformOf schema oldWidth newWidth (fun row -> Array.append row [| pad |])

    /// 行を書き換えてカタログと統計をtransactionへ記録する。
    let private rewriteAndRecord
        (tableName: string)
        (schema: TableSchema)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        rewriteTableOf state.Cancel schema transform txn state.Store
        |> Result.map (fun txn -> txn |> Catalog.putTableInTxn nextDefn |> Catalog.removeStatsInTxn tableName)

    /// 行書き換えtransactionを組み立てる（ADD / DROP COLUMNで共有）。
    let private rewriteBuildOf
        (tableName: string)
        (withIndexes: TableSchema)
        (columns: ColumnDefinition list)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        let nextSchema = { withIndexes with Columns = columns }
        rewriteAndRecord tableName nextSchema nextDefn transform state txn

    /// 列追加の行書き換えtransactionを組み立てる。
    let private addColumnBuild
        (tableName: string)
        (withIndexes: TableSchema)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        rewriteBuildOf tableName withIndexes nextDefn.Columns nextDefn transform state txn

    /// 列を追加し、既存行へ既定値を付ける。
    let private alterAddColumn
        (defn: TableDefinition)
        (schema: TableSchema)
        (withIndexes: TableSchema)
        (col: ColumnDefinition)
        (state: ExecState)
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
            let build = addColumnBuild defn.Name withIndexes nextDefn transform state
            return! commitRewrite (Catalog.addTable nextDefn (Catalog.removeStats defn.Name state.Catalog)) build state
        }

    /// 削除する列が外部キーで使われていないことを検査する。
    let private validateDropColumnForeignKeys (defn: TableDefinition) (name: string) (state: ExecState) =
        result {
            do!
                rejectIf
                    (sprintf "列%sは外部キーで使われているため削除できません" name)
                    (defn.ForeignKeys
                     |> List.exists (fun fk -> fk.Columns |> List.exists (SqlName.equal name)))

            do!
                rejectIf
                    (sprintf "列%sは外部キーの参照先になっているため削除できません" name)
                    (state.Catalog.Tables
                     |> List.exists (fun t ->
                         t.ForeignKeys
                         |> List.exists (fun fk ->
                             SqlName.equal fk.ParentTable defn.Name
                             && fk.ParentColumns |> List.exists (SqlName.equal name))))
        }

    /// 削除する列が索引で使われていないことを検査する。
    let private validateDropColumnIndex (withIndexes: TableSchema) (name: string) =
        match
            withIndexes.Indexes
            |> List.tryFind (fun idx -> idx.Columns |> List.exists (SqlName.equal name))
        with
        | Some idx when Catalog.isReservedIndexName idx.Name ->
            err (DbError.constraintViolation (sprintf "列%sはUNIQUE制約で使われているため削除できません" name))
        | Some idx -> err (DbError.constraintViolation (sprintf "列%sは索引%sで使われているため削除できません" name idx.Name))
        | None -> ret ()

    /// DROP COLUMNの制約を検証する。
    let private validateDropColumn
        (defn: TableDefinition)
        (schema: TableSchema)
        (withIndexes: TableSchema)
        (pos: int)
        (name: string)
        (state: ExecState)
        =
        result {
            do! rejectIf (sprintf "主キー列%sは削除できません（主キーはLSMのキーに使われています）" name) (schema.PrimaryKey |> List.contains pos)
            do! validateDropColumnForeignKeys defn name state
            do! validateDropColumnIndex withIndexes name
        }

    /// 列削除時に既存行から1列を除く。
    let private dropColumnTransform (schema: TableSchema) (oldWidth: int) (newWidth: int) (pos: int) =
        widthCheckedTransformOf schema oldWidth newWidth (fun row ->
            Array.init newWidth (fun i -> row.[if i < pos then i else i + 1]))

    /// 列削除の行書き換えtransactionを組み立てる。
    let private dropColumnBuild
        (tableName: string)
        (withIndexes: TableSchema)
        (newColumns: ColumnDefinition list)
        (nextDefn: TableDefinition)
        (transform: Row -> Result<Row option, DbError>)
        (state: ExecState)
        (txn: Transaction)
        =
        rewriteBuildOf tableName withIndexes newColumns nextDefn transform state txn

    /// 列を削除し、既存行から値を取り除く。
    let private alterDropColumn
        (defn: TableDefinition)
        (schema: TableSchema)
        (withIndexes: TableSchema)
        (name: string)
        (state: ExecState)
        =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            do! validateDropColumn defn schema withIndexes pos name state
            let oldWidth = schema.Columns.Length
            let newWidth = oldWidth - 1

            let newColumns =
                schema.Columns
                |> List.indexed
                |> List.choose (fun (i, c) -> if i = pos then None else Some c)

            let nextDefn = { defn with Columns = newColumns }
            let transform = dropColumnTransform schema oldWidth newWidth pos

            let build =
                dropColumnBuild defn.Name withIndexes newColumns nextDefn transform state

            return! commitRewrite (Catalog.addTable nextDefn (Catalog.removeStats defn.Name state.Catalog)) build state
        }

    /// 他テーブルのFK定義を書き換える（変更が無ければ除外）。
    let private referencingTablesOf
        (selfName: string)
        (rewrite: ForeignKeyDefinition -> ForeignKeyDefinition)
        (catalog: Catalog)
        =
        catalog.Tables
        |> List.filter (fun t -> not (SqlName.equal t.Name selfName))
        |> List.choose (fun t ->
            let fks = t.ForeignKeys |> List.map rewrite

            if fks = t.ForeignKeys then
                None
            else
                Some { t with ForeignKeys = fks })

    /// 列名の変更を、その列を参照する子テーブルの外部キーへ伝播させる。
    let private renameReferencingTables (tableName: string) (rename: string -> string) (catalog: Catalog) =
        referencingTablesOf
            tableName
            (fun fk ->
                if SqlName.equal fk.ParentTable tableName then
                    { fk with
                        ParentColumns = fk.ParentColumns |> List.map rename
                    }
                else
                    fk)
            catalog

    /// 列名の変更を1列へ適用する。
    let private renameColumn (oldName: string) (newName: string) (column: string) =
        if SqlName.equal column oldName then newName else column

    /// 外部キー定義の列名を変更する（参照先が自テーブルの場合だけ親側も変える）。
    let private renameForeignKeyLocal (selfName: string) (rename: string -> string) (fk: ForeignKeyDefinition) =
        { fk with
            Columns = fk.Columns |> List.map rename
            ParentColumns =
                if SqlName.equal fk.ParentTable selfName then
                    fk.ParentColumns |> List.map rename
                else
                    fk.ParentColumns
        }

    /// 列名を変更し、主キー・外部キー・索引定義を追随させる。
    /// 列名の変更に合わせて定義と索引を書き換える。
    let private renamedColumnParts
        (defn: TableDefinition)
        (schema: TableSchema)
        (pos: int)
        (oldName: string)
        (newName: string)
        (state: ExecState)
        =
        let rename = renameColumn oldName newName
        let renameLocal = renameForeignKeyLocal defn.Name rename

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

        nextDefn, nextIndexes

    /// カタログ/transactionへ索引と参照テーブルを順に畳み込む。
    let private foldIndexesAndTablesOf
        (addIndex: IndexDefinition -> 'c -> 'c)
        (addTable: TableDefinition -> 'c -> 'c)
        (initial: 'c)
        (indexes: IndexDefinition list)
        (tables: TableDefinition list)
        =
        tables
        |> List.fold (fun acc t -> addTable t acc) (indexes |> List.fold (fun acc i -> addIndex i acc) initial)

    /// 列名変更のtransactionを組み立てる。
    let private renameColumnBuild
        (selfName: string)
        (nextDefn: TableDefinition)
        (nextIndexes: IndexDefinition list)
        (referencing: TableDefinition list)
        (txn: Transaction)
        =
        foldIndexesAndTablesOf
            Catalog.putIndexInTxn
            Catalog.putTableInTxn
            (txn |> Catalog.putTableInTxn nextDefn |> Catalog.removeStatsInTxn selfName)
            nextIndexes
            referencing
        |> ret

    /// 列名変更後のカタログを組み直す。
    let private catalogAfterColumnRename
        (defn: TableDefinition)
        (oldName: string)
        (newName: string)
        (nextDefn: TableDefinition)
        (nextIndexes: IndexDefinition list)
        (referencing: TableDefinition list)
        (state: ExecState)
        =
        foldIndexesAndTablesOf
            Catalog.addIndex
            Catalog.addTable
            (Catalog.addTable nextDefn (Catalog.renameStatsColumn oldName newName defn.Name state.Catalog))
            nextIndexes
            referencing

    /// 新しい列名が別の列と衝突するか。
    let private duplicateColumnNameOf (schema: TableSchema) (pos: int) (newName: string) =
        schema.Columns
        |> List.indexed
        |> List.exists (fun (i, c) -> i <> pos && SqlName.equal c.Name newName)

    /// 列名を変更する（行は書き換えない）。
    let private alterRenameColumn
        (defn: TableDefinition)
        (schema: TableSchema)
        (oldName: string)
        (newName: string)
        (state: ExecState)
        =
        result {
            let! pos = TableSchema.requireIndexOf schema oldName

            do!
                rejectIfWith
                    (fun () -> DbError.name (sprintf "列%sは既に存在します" newName))
                    (duplicateColumnNameOf schema pos newName)

            let nextDefn, nextIndexes = renamedColumnParts defn schema pos oldName newName state

            let referencing =
                renameReferencingTables defn.Name (renameColumn oldName newName) state.Catalog

            let nextCatalog =
                catalogAfterColumnRename defn oldName newName nextDefn nextIndexes referencing state

            let build = renameColumnBuild defn.Name nextDefn nextIndexes referencing
            return! commitRewrite nextCatalog build state
        }

    /// 列定義を名前で置き換える。
    let private mapColumnDefinition (name: string) (f: ColumnDefinition -> ColumnDefinition) (defn: TableDefinition) =
        { defn with
            Columns = defn.Columns |> List.map (fun c -> if SqlName.equal c.Name name then f c else c)
        }

    /// 列の制約だけをカタログで更新する（行は書き換えない）。
    let private saveColumnDefinition (next: TableDefinition) (state: ExecState) =
        ExecState.saved (Catalog.addTable next state.Catalog) state

    /// 列の制約だけを差し替えたテーブル定義を作る。
    let private columnWithConstraintOf name update (defn: TableDefinition) =
        mapColumnDefinition
            name
            (fun c ->
                { c with
                    Constraint = update c.Constraint
                })
            defn

    /// `ALTER [COLUMN] 列SET DEFAULT式`。
    let private alterSetDefault
        (defn: TableDefinition)
        (schema: TableSchema)
        (name: string)
        (value: Expr)
        (state: ExecState)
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

            do! DdlDefault.validateColumnDefault next
            return! saveColumnDefinition (mapColumnDefinition name (fun _ -> next) defn) state
        }

    /// `ALTER [COLUMN] 列DROP DEFAULT`。
    let private alterDropDefault (defn: TableDefinition) (schema: TableSchema) (name: string) (state: ExecState) =
        result {
            let! _ = TableSchema.requireIndexOf schema name
            let next = columnWithConstraintOf name (fun c -> { c with Default = None }) defn
            return! saveColumnDefinition next state
        }

    /// 走査で位置 `pos` の列値がNULLの行を見つけたらエラーにする。
    [<TailCall>]
    let rec private checkNoNullRows
        (cancel: System.Threading.CancellationToken)
        (pos: int)
        (name: string)
        (scan: SstScan)
        =
        if cancel.IsCancellationRequested then
            err (DbError.cancelled "ALTER TABLEはキャンセルされました")
        else
            match SstScan.next scan with
            | Ok None -> ret ()
            | Ok(Some(e, rest)) ->
                match SstEntry.value e with
                | Some row when row.Length > pos && SqlValue.isNull row.[pos] ->
                    sprintf "列%sにNULLの行があるためNOT NULLにできません" name
                    |> DbError.constraintViolation
                    |> err
                | _ -> checkNoNullRows cancel pos name rest
            | Error e -> err e

    /// 既存行の列位置 `pos` にNULLが無いことを確かめる（その列だけを復号する）。
    let private checkNoNulls (schema: TableSchema) (pos: int) (name: string) (state: ExecState) =
        let mask = Array.init schema.Columns.Length (fun i -> i = pos)

        RowStore.scanAtRawMasked schema.Storage [||] 0 mask None None state.Store
        >>= SstScan.withScan (checkNoNullRows state.Cancel pos name)

    /// `ALTER [COLUMN] 列SET NOT NULL`（既存行のNULLとNULLを返すDEFAULTを拒否する）。
    let private alterSetNotNull (defn: TableDefinition) (schema: TableSchema) (name: string) (state: ExecState) =
        result {
            let! pos = TableSchema.requireIndexOf schema name
            let col = schema.Columns.[pos]

            let next =
                { col with
                    Constraint = { col.Constraint with NotNull = true }
                }

            do! DdlDefault.validateDefaultValue next

            do!
                if col.Constraint.NotNull then
                    ret ()
                else
                    checkNoNulls schema pos name state

            return! saveColumnDefinition (columnWithConstraintOf name (fun c -> { c with NotNull = true }) defn) state
        }

    /// `ALTER [COLUMN] 列DROP NOT NULL`（主キー列は拒否する）。
    let private alterDropNotNull (defn: TableDefinition) (schema: TableSchema) (name: string) (state: ExecState) =
        result {
            let! pos = TableSchema.requireIndexOf schema name

            do!
                if schema.PrimaryKey |> List.contains pos then
                    err (DbError.constraintViolation (sprintf "主キー列%sのNOT NULLは外せません" name))
                else
                    ret ()

            let next = columnWithConstraintOf name (fun c -> { c with NotNull = false }) defn
            return! saveColumnDefinition next state
        }

    /// 暗黙UNIQUE索引の連番（名前の末尾）を取り出す。
    let private implicitOrdinal (indexName: string) =
        let i = indexName.LastIndexOf '_'

        if i < 0 then
            None
        else
            match System.Int32.TryParse(indexName.Substring(i + 1)) with
            | true, n -> Some n
            | _ -> None

    /// テーブル名の変更に合わせて定義を書き換える（自己参照FKと物理名を含む）。
    let private renamedTableDefinition (oldName: string) (newName: string) (storage: string) (defn: TableDefinition) =
        { defn with
            Name = newName
            StorageName = Some storage
            ForeignKeys =
                defn.ForeignKeys
                |> List.map (fun fk ->
                    if SqlName.equal fk.ParentTable oldName then
                        { fk with ParentTable = newName }
                    else
                        fk)
        }

    /// テーブル名の変更に合わせて索引名を書き換える（暗黙UNIQUE索引は連番を振り直す）。
    let private renamedIndexes (oldName: string) (newName: string) (state: ExecState) =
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

    /// 改名したテーブルを参照している他のテーブルのFK定義を書き換える。
    let private renamedReferencingTables (oldName: string) (newName: string) (state: ExecState) =
        referencingTablesOf
            oldName
            (fun fk ->
                if SqlName.equal fk.ParentTable oldName then
                    { fk with ParentTable = newName }
                else
                    fk)
            state.Catalog

    /// 改名に合わせてカタログを組み直す（定義・索引・参照FK・統計）。
    let private catalogAfterRename
        (oldName: string)
        (newName: string)
        (nextDefn: TableDefinition)
        (nextIndexes: IndexDefinition list)
        (referencing: TableDefinition list)
        (state: ExecState)
        =
        let stats =
            (Catalog.renameStatsTable oldName newName state.Catalog).Stats
            |> List.filter (fun s -> SqlName.equal s.Table newName)

        state.Catalog
        |> Catalog.removeTable oldName
        |> Catalog.addTable nextDefn
        |> fun c -> nextIndexes |> List.fold (fun c i -> Catalog.addIndex i c) c
        |> fun c -> referencing |> List.fold (fun c t -> Catalog.addTable t c) c
        |> fun c -> stats |> List.fold (fun c s -> Catalog.addStats s c) c

    /// テーブル名を変更する。
    /// 行と索引エントリは物理keyspaceごとそのまま使い、カタログの名前だけを変える。
    /// 暗黙UNIQUE索引は新しいテーブル名の連番へ改名する（旧名の再作成と衝突させない）。
    let private alterRenameTable (defn: TableDefinition) (newName: string) (state: ExecState) =
        result {
            do! Keyspace.validateName "テーブル" newName

            do!
                match Catalog.findTable newName state.Catalog with
                | Some other when not (SqlName.equal other.Name defn.Name) ->
                    err (sprintf "テーブル%sは既に存在します" newName |> DbError.alreadyExists)
                | _ -> ret ()

            let oldName = defn.Name

            let nextDefn =
                renamedTableDefinition oldName newName (Catalog.tableStorage defn) defn

            let nextIndexes = renamedIndexes oldName newName state
            let referencing = renamedReferencingTables oldName newName state
            return! ExecState.saved (catalogAfterRename oldName newName nextDefn nextIndexes referencing state) state
        }

    /// 行書き換えを伴う操作が上限を見込んで超えるならエラーにする。
    let private checkAlterEstimate (a: AlterTable) (state: ExecState) =
        match a.Action with
        | AlterTableAction.RenameColumn _
        | AlterTableAction.RenameTable _
        | AlterTableAction.SetDefault _
        | AlterTableAction.DropDefault _
        | AlterTableAction.SetNotNull _
        | AlterTableAction.DropNotNull _ -> ret ()
        | _ when alterEstimateExceedsLimit (Catalog.findStats a.Table state.Catalog) -> err (alterCapacityError a.Table)
        | _ -> ret ()

    /// `ALTER TABLE`。
    /// <remarks>
    /// 行の書き換え（列の追加・削除）とカタログ更新を 1つのtransaction でcommitする。
    /// 途中で失敗しても何も変わらない（行とカタログがずれた状態を残さない）。
    /// そのため1 transactionのバッファ上限（256MiB）を超えるテーブルは `CapacityError` になる。
    /// 主キーはLSMのキーなので、主キー列の追加・削除は許可しない。
    /// </remarks>
    let private alterTableCore (a: AlterTable) (state: ExecState) =
        match Catalog.findTable a.Table state.Catalog with
        | None -> err (sprintf "テーブル%sが存在しません" a.Table |> DbError.notFound)
        | Some defn ->
            result {
                let! schema = Catalog.toSchema defn

                let withIndexes =
                    { schema with
                        Indexes = Catalog.indexSchemasOf defn.Name state.Catalog
                    }

                do! checkAlterEstimate a state

                match a.Action with
                | AlterTableAction.AddColumn col -> return! alterAddColumn defn schema withIndexes col state
                | AlterTableAction.DropColumn name -> return! alterDropColumn defn schema withIndexes name state
                | AlterTableAction.RenameColumn(oldName, newName) ->
                    return! alterRenameColumn defn schema oldName newName state
                | AlterTableAction.SetDefault(name, value) -> return! alterSetDefault defn schema name value state
                | AlterTableAction.DropDefault name -> return! alterDropDefault defn schema name state
                | AlterTableAction.SetNotNull name -> return! alterSetNotNull defn schema name state
                | AlterTableAction.DropNotNull name -> return! alterDropNotNull defn schema name state
                | AlterTableAction.RenameTable newName -> return! alterRenameTable defn newName state
            }

    /// ALTER TABLE（ADD / DROP / RENAME COLUMN）。
    /// カタログと行を1 transactionで更新する。
    let alterTable (a: AlterTable) (state: ExecState) =
        alterTableCore a |> ExecState.exclusiveDdl state

    /// 索引改名の名前検査。
    let private validateIndexRename (defn: IndexDefinition) (newName: string) (state: ExecState) =
        result {
            do! Keyspace.validateName "索引" newName

            do!
                rejectIfWith
                    (fun () -> DbError.name (sprintf "索引名%sは予約されています" newName))
                    (Catalog.isReservedIndexName newName)

            do!
                match Catalog.findIndex newName state.Catalog with
                | Some other when not (SqlName.equal other.IndexName defn.IndexName) ->
                    err (sprintf "索引%sは既に存在します" newName |> DbError.alreadyExists)
                | _ -> ret ()
        }

    /// 改名後の索引カタログ。
    let private indexAfterRename (defn: IndexDefinition) (newName: string) (state: ExecState) =
        let next =
            { defn with
                IndexName = newName
                StorageName = Some(Catalog.indexStorage defn)
            }

        state.Catalog
        |> Catalog.removeIndex defn.IndexName
        |> Catalog.addIndex next
        |> Catalog.renameStatsIndex defn.IndexName newName

    /// 索引名を変更する（索引エントリは物理keyspaceごとそのまま）。
    let private alterRenameIndex (a: AlterIndex) (state: ExecState) =
        match Catalog.findIndex a.Name state.Catalog with
        | None -> err (sprintf "索引%sが存在しません" a.Name |> DbError.notFound)
        | Some defn when Catalog.isReservedIndexName defn.IndexName ->
            err (DbError.constraintViolation (sprintf "索引%sはUNIQUE制約用のため名前を変更できません" defn.IndexName))
        | Some defn ->
            result {
                do! validateIndexRename defn a.NewName state
                return! ExecState.saved (indexAfterRename defn a.NewName state) state
            }

    /// `ALTER INDEX ... RENAME TO`。
    let alterIndex (a: AlterIndex) (state: ExecState) =
        alterRenameIndex a |> ExecState.exclusiveDdl state
