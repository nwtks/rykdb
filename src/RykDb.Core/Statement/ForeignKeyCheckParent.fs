// ===========================================================================
// ForeignKeyCheckParent — 親DELETE時のRESTRICT検査と子行収集。
// 依存: Catalog / DbError / ForeignKeyCheckScan / ForeignKeyShared / KeyBuilder / Op / RowAccess / RowPrimary / SqlValue / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal ForeignKeyCheckParent =
    /// 親DELETEを子索引のprefix lookupで検査する上限行数。
    /// これを超えたら子の全走査1回へ切り替える
    /// （索引が使えてもlookupの本数が子の行数に近づくと負けるため）。
    [<Literal>]
    let private MaxParentLookups = 16

    /// 子テーブルの実行用スキーマを準備する。
    let private childSchemaOf (catalog: Catalog) (childDefn: TableDefinition) =
        result {
            let! s = Catalog.toTableSchema childDefn

            return
                { s with
                    Indexes = Catalog.indexSchemasOf childDefn.Name catalog
                }
        }

    /// 子の全走査で使うmaskを作る。
    let private scanMaskOf (child: TableSchema) (childPositions: int list) =
        let mask = Array.create child.Columns.Length false

        for p in childPositions @ child.PrimaryKey do
            if p >= 0 && p < mask.Length then
                mask.[p] <- true

        mask

    /// 1つの参照関係から親DELETEの検査を準備する。
    let private parentDeleteCheckOf
        (catalog: Catalog)
        (schema: TableSchema)
        (childDefn: TableDefinition)
        (fk: ForeignKeyDefinition)
        =
        result {
            let! child = childSchemaOf catalog childDefn

            let! parentPositions =
                fk.ParentColumns |> List.map (TableSchema.requireIndexOf schema) |> all

            let! childPositions =
                fk.Columns |> List.map (TableSchema.requireIndexOf child) |> all

            let index =
                child.Indexes
                |> List.tryFind (fun idx ->
                    ForeignKeyShared.sameNames (idx.Columns |> List.truncate fk.Columns.Length) fk.Columns)

            return
                {
                    Child = child
                    ParentColumns = fk.ParentColumns
                    ParentPositions = parentPositions
                    Index = index
                    PrimaryKeyMatches = ForeignKeyShared.sameNames (ForeignKeyShared.primaryKeyNames child) fk.Columns
                    ProbeMask = Array.create child.Columns.Length false
                    ScanMask = scanMaskOf child childPositions
                    ChildPositions = childPositions
                    Action = fk.OnDelete
                }
        }

    /// 親を参照している子の検査を準備する。
    /// 削除行ごとにカタログを引き直さないよう、文の実行前に1回だけ呼ぶ。
    let prepareParentDeleteChecks (catalog: Catalog) (schema: TableSchema) =
        Catalog.referencingForeignKeys schema.Name catalog
        |> List.map (fun (childDefn, fk) -> parentDeleteCheckOf catalog schema childDefn fk)
        |> all

    /// 子テーブルの全列を読むマスク。
    let private fullMaskOf (child: TableSchema) = Array.create child.Columns.Length true

    /// 親キー集合に一致する子行を先頭から集める再帰本体。
    [<TailCall>]
    let rec private collectChildRowsLoop (check: ParentDeleteCheck) (keys: Set<byte array>) (acc: Row list) (cur: Op) =
        match Op.next cur with
        | OpStep.OpRow(row, next) ->
            match ForeignKeyCheckScan.childKeyInSet check keys row with
            | DbOk true -> collectChildRowsLoop check keys (row :: acc) next
            | DbOk false -> collectChildRowsLoop check keys acc next
            | DbErr e -> err e
        | OpStep.OpDone -> ret (List.rev acc)
        | OpStep.OpError e -> err e

    /// 親キー集合に一致する子行を全走査で集める（txnの書き込みを含む）。
    let collectReferencingChildren
        (store: RowStore)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (check: ParentDeleteCheck)
        (parentRows: Row list)
        =
        result {
            let! keys = ForeignKeyCheckScan.parentKeySet check parentRows

            if Set.isEmpty keys then
                return []
            else
                let! op =
                    RowPrimary.scanByPrimaryKeyWithTxnMask
                        store
                        check.Child
                        -1
                        (fullMaskOf check.Child)
                        visible
                        (Some scope)
                        txn

                return! collectChildRowsLoop check keys [] op
        }

    /// 1行ずつlookupする方が安いか。
    let private canLookup (check: ParentDeleteCheck) (rowCount: int) =
        (check.Index.IsSome || check.PrimaryKeyMatches) && rowCount <= MaxParentLookups

    /// 親1行分の子参照に対する読み取り範囲を記録する。
    let private addRestrictReadRangeOfRow (check: ParentDeleteCheck) (row: Row) (current: Transaction) =
        result {
            let! values = ForeignKeyShared.valuesAt check.ParentPositions row

            if values |> Array.exists SqlValue.isNull then
                return current
            else
                match check.Index with
                | Some idx ->
                    let! prefix = KeyBuilder.ofValues values

                    return
                        Transaction.addReadRange
                            {
                                Keyspace = RowAccess.indexSpace idx
                                Lower = KeyBound.Inclusive prefix
                                Upper = KeyBound.Exclusive(KeyBuilder.equalityPrefixUpper prefix)
                            }
                            current
                | None when check.PrimaryKeyMatches ->
                    let! key = KeyBuilder.ofValues values

                    return
                        Transaction.addReadRange
                            {
                                Keyspace = check.Child.Storage
                                Lower = KeyBound.Inclusive key
                                Upper = KeyBound.Inclusive key
                            }
                            current
                | None ->
                    return
                        Transaction.addReadRange
                            {
                                Keyspace = check.Child.Storage
                                Lower = KeyBound.Unbounded
                                Upper = KeyBound.Unbounded
                            }
                            current
        }

    /// 親DELETEの検査経路に合わせて読む子の範囲を記録する。
    /// lookupは索引prefixまたは主キー点の範囲、全走査は子テーブル（または索引）全体。
    let private addRestrictReadRanges (txn: Transaction) (check: ParentDeleteCheck) (rows: Row list) =
        if List.isEmpty rows then
            ret txn
        else if canLookup check rows.Length then
            rows
            |> List.fold
                (fun acc row ->
                    result {
                        let! current = acc
                        return! addRestrictReadRangeOfRow check row current
                    })
                (ret txn)
        else
            let space =
                match check.Index with
                | Some idx -> RowAccess.indexSpace idx
                | None -> check.Child.Storage

            ret (
                Transaction.addReadRange
                    {
                        Keyspace = space
                        Lower = KeyBound.Unbounded
                        Upper = KeyBound.Unbounded
                    }
                    txn
            )

    /// 親行の削除を拒否するエラー（参照している子行がある）。
    let private parentDeleteViolation (schema: TableSchema) (check: ParentDeleteCheck) =
        sprintf
            "外部キー制約に違反: テーブル%sの行が%s(%s)を参照しています"
            check.Child.Name
            schema.Name
            (System.String.Join(", ", check.ParentColumns))
        |> DbError.constraintViolation

    /// 親1行を1つの外部キー定義で検査する（RESTRICT）。
    /// 参照している子行があれば `ConstraintViolation`。
    let private checkParentDeleteOne
        (store: RowStore)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (schema: TableSchema)
        (check: ParentDeleteCheck)
        (row: Row)
        =
        result {
            let! values = ForeignKeyShared.valuesAt check.ParentPositions row

            if values |> Array.exists SqlValue.isNull then
                return ()
            else
                let! exists = ForeignKeyCheckScan.childRowExists store check values visible scope txn

                if exists then
                    return! parentDeleteViolation schema check |> err
                else
                    return ()
        }

    /// 親行を削除してよいか（RESTRICT）。
    /// `checks` は `prepareParentDeleteChecks` の結果（文単位で1回だけ用意する）。
    let private checkParentDelete
        (store: RowStore)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (schema: TableSchema)
        (checks: ParentDeleteCheck list)
        (row: Row)
        =
        result {
            let! _ =
                checks
                |> List.map (fun check -> checkParentDeleteOne store visible scope txn schema check row)
                |> all

            return ()
        }

    /// 親行ごとに子を索引 / 主キーで引いて検査する（少行のとき）。
    let private checkParentDeleteByLookup
        (store: RowStore)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (schema: TableSchema)
        (check: ParentDeleteCheck)
        (rows: Row list)
        =
        result {
            let! _ =
                rows
                |> List.map (fun row -> checkParentDeleteOne store visible scope txn schema check row)
                |> all

            return ()
        }

    /// 親キーを集合にして子を1回だけ走査し、参照している行があるか調べる。
    let private checkParentDeleteByScan
        (store: RowStore)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (schema: TableSchema)
        (check: ParentDeleteCheck)
        (rows: Row list)
        =
        result {
            let! keys = ForeignKeyCheckScan.parentKeySet check rows

            if Set.isEmpty keys then
                return ()
            else
                let! op = ForeignKeyCheckScan.childScanOpOf store check visible scope txn

                let! found =
                    ForeignKeyCheckScan.anyRow (ForeignKeyCheckScan.childKeyInSet check keys) op

                if found then
                    return! parentDeleteViolation schema check |> err
                else
                    return ()
        }

    /// 1つの参照関係について複数行の親DELETEを検査する。
    let private checkParentDeleteForCheck
        (store: RowStore)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (schema: TableSchema)
        (check: ParentDeleteCheck)
        (rows: Row list)
        =
        if canLookup check rows.Length then
            checkParentDeleteByLookup store visible scope txn schema check rows
        else
            checkParentDeleteByScan store visible scope txn schema check rows

    /// 複数行の親DELETEを各参照関係について検査する。
    let private checkParentDeletesByRows
        (store: RowStore)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (schema: TableSchema)
        (checks: ParentDeleteCheck list)
        (rows: Row list)
        =
        result {
            let! _ =
                checks
                |> List.map (checkParentDeleteForCheck store visible scope txn schema)
                |> List.map (fun check -> check rows)
                |> all

            return ()
        }

    /// RESTRICT / NO ACTIONの子参照を検査する（参照を残していればエラー）。
    /// 検査で読んだ子の範囲を `ReadRanges` に記録したtxnを返す。
    /// 子を索引（または主キー）で引ける場合、行数が `MaxParentLookups` 以下なら
    /// 1行ずつlookup（prefix + LIMIT 1）する方が子全体を読むより安い。
    let checkRestrictParentDeletes
        (store: RowStore)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (schema: TableSchema)
        (checks: ParentDeleteCheck list)
        (rows: Row list)
        =
        result {
            let! txnWithRanges =
                checks
                |> List.fold
                    (fun acc check ->
                        result {
                            let! current = acc
                            return! addRestrictReadRanges current check rows
                        })
                    (ret txn)

            match rows with
            | [ row ] -> do! checkParentDelete store visible scope txnWithRanges schema checks row
            | rows -> do! checkParentDeletesByRows store visible scope txnWithRanges schema checks rows

            return txnWithRanges
        }
