// ===========================================================================
// ForeignKey — 外部キー（REFERENCES）の定義の解決と参照整合性検査。
//
//  ・参照先は親テーブルの主キーだけ（列の型も一致させる）。
//  ・子の外部キー列にNULLを含む行は参照しない（MATCH SIMPLE。SQLの既定）。
//  ・ON DELETEの参照アクション: NO ACTION / RESTRICT / CASCADE / SET NULL。
//      - 子のINSERT / UPDATEは親行の存在を要求する。
//        検査は「行を書いた後」のtransaction状態で行う（この行自身を親にできる）。
//      - 親のDELETEは、RESTRICT / NO ACTIONなら参照している子行があるとConstraintViolation。
//        CASCADEは参照する子行を削除し、その子を参照する孫にも再帰的に適用する。
//        SET NULLは参照する子行の外部キー列をNULLにする（列制約は検証する）。
//    親の主キーはUPDATEできない（`RowDml.updateRow` が拒否する）ので、
//    ON UPDATEは現在動作しない（構文とカタログには保存する）。
// ===========================================================================

namespace RykDb.Core

/// 子行の外部キー検査の準備結果。
/// 文単位で1回だけ準備し、行ごとに使い回す
/// （親スキーマ・列位置・maskを行ごとに作り直さない）。
type internal ChildCheck =
    {
        /// 外部キー定義（列名・親テーブル）。
        Definition: ForeignKeyDefinition
        /// 子行から外部キーの値を取り出す位置。
        ChildPositions: int list
        /// 親テーブルの実行用スキーマ。
        Parent: TableSchema
        /// 存在確認だけに使うmask（全列false）。
        ProbeMask: bool array
    }

/// 親行の削除を止める子側の参照検査。
/// 文単位で1回だけ準備し、削除行ごとに使い回す
/// （子スキーマ・列位置・maskを行ごとに作り直さない）。
type internal ParentDeleteCheck =
    {
        /// 子テーブル（索引を載せた実行用スキーマ）。
        Child: TableSchema
        /// 子が参照している親の列名（エラーメッセージ用）。
        ParentColumns: string list
        /// 親行から参照値を取り出す位置。
        ParentPositions: int list
        /// 外部キーの列が前置になっている索引（あれば）。
        Index: IndexSchema option
        /// 外部キーの列が子の主キーと同順か。
        PrimaryKeyMatches: bool
        /// 存在確認だけに使うmask（全列false）。
        ProbeMask: bool array
        /// 子の全走査で使うmask（外部キー列 + 主キー）。
        ScanMask: bool array
        /// 子行から外部キーの値を取り出す位置。
        ChildPositions: int list
        /// 親行の削除時の参照アクション。
        Action: ReferentialAction
    }

module internal ForeignKey =
    /// 親DELETEを子索引のprefix lookupで検査する上限行数。
    /// これを超えたら子の全走査1回へ切り替える
    /// （索引が使えてもlookupの本数が子の行数に近づくと負けるため）。
    [<Literal>]
    let private MaxParentLookups = 16

    /// 外部キー列が空でないことを検証する。
    let private checkForeignKeyColumnsNotEmpty (columns: string list) =
        if List.isEmpty columns then
            err (DbError.constraintViolation "FOREIGN KEYの列が空です")
        else
            ret ()

    /// 外部キー列に重複がないことを検証する。
    let private checkForeignKeyColumnsUnique (columns: string list) =
        match SqlName.duplicate columns with
        | Some name -> err (DbError.name (sprintf "FOREIGN KEYの列%sが重複しています" name))
        | None -> ret ()

    /// 子の外部キー列の指定（空・重複）を検証する。
    let private checkForeignKeyColumns (columns: string list) =
        checkForeignKeyColumnsNotEmpty columns
        >>= fun () -> checkForeignKeyColumnsUnique columns

    /// 列名1つを列定義へ解決する。
    let private columnOf (columns: ColumnDefinition list) (name: string) =
        match columns |> List.tryFind (fun col -> SqlName.equal col.Name name) with
        | Some col -> ret col
        | None -> err (DbError.name (sprintf "列%sが定義されていません" name))

    /// 列名のリストを列定義へ解決する（上から順）。
    let private columnsOf (columns: ColumnDefinition list) (names: string list) =
        names |> List.map (columnOf columns) |> all

    /// 参照先テーブルのスキーマを解決する（自テーブルならそのまま）。
    let private resolveParentSchema (catalog: Catalog) (schema: TableSchema) (r: ForeignKeyRef) =
        if SqlName.equal r.ParentTable schema.Name then
            ret schema
        else
            match Catalog.findTable r.ParentTable catalog with
            | Some defn -> Catalog.toSchema defn
            | None -> err (DbError.name (sprintf "参照先テーブル%sが存在しません" r.ParentTable))

    /// 参照先の列が主キーと同順でないときのエラー。
    let private parentKeyMismatchOf (parent: TableSchema) (names: string list) (parentKey: string list) =
        sprintf
            "参照先の列（%s）はテーブル%sの主キー（%s）と同順で指定してください"
            (System.String.Join(", ", names))
            parent.Name
            (System.String.Join(", ", parentKey))
        |> DbError.constraintViolation

    /// 主キー列名（キーの符号化順 = 列の定義順）。
    let private primaryKeyNames (schema: TableSchema) =
        TableSchema.primaryKeyColumns schema |> List.ofArray

    /// 大文字小文字を無視した列名リストの一致。
    let private sameNames (a: string list) (b: string list) =
        a.Length = b.Length && List.forall2 SqlName.equal a b

    /// 参照先の列名を解決する（省略時は親の主キー。指定時も主キーと同順を要求）。
    let private resolveParentKey (parent: TableSchema) (r: ForeignKeyRef) =
        let parentKey = primaryKeyNames parent

        match r.ParentColumns with
        | None -> ret parentKey
        | Some names when sameNames names parentKey -> ret parentKey
        | Some names -> err (parentKeyMismatchOf parent names parentKey)

    /// 子の列数と参照先の主キー列数の一致を検証する。
    let private checkForeignKeyArity (columns: string list) (resolvedKey: string list) =
        if columns.Length = resolvedKey.Length then
            ret ()
        else
            sprintf "FOREIGN KEYの列数(%d)と参照先の主キー列数(%d)が一致しません" columns.Length resolvedKey.Length
            |> DbError.constraintViolation
            |> err

    /// 子と親の列型1組を検証する。
    let private checkForeignKeyTypeOne (parentName: string) (childCol: ColumnDefinition) (parentCol: ColumnDefinition) =
        if childCol.DataType = parentCol.DataType then
            ret ()
        else
            sprintf
                "外部キーの列%sの型%sが参照先%s.%sの型%sと一致しません"
                childCol.Name
                (DataType.toSqlName childCol.DataType)
                parentName
                parentCol.Name
                (DataType.toSqlName parentCol.DataType)
            |> DbError.typeError
            |> err

    /// 子と親の列型の一致を検証する。
    let private checkForeignKeyTypes
        (parentName: string)
        (childColumns: ColumnDefinition list)
        (parentColumns: ColumnDefinition list)
        =
        List.zip childColumns parentColumns
        |> List.map (fun (childCol, parentCol) -> checkForeignKeyTypeOne parentName childCol parentCol)
        |> all
        |> Result.map ignore

    /// 検証済みの値から保存形の外部キー定義を作る。
    let private foreignKeyDefinitionOf (columns: string list) (r: ForeignKeyRef) (resolvedKey: string list) =
        {
            Columns = columns
            ParentTable = r.ParentTable
            ParentColumns = resolvedKey
            OnDelete = r.OnDelete
            OnUpdate = r.OnUpdate
        }

    /// 1つの外部キー定義を検証して保存形へ解決する。
    let private resolveOne
        (catalog: Catalog)
        (schema: TableSchema)
        (c: CreateTable)
        (columns: string list, r: ForeignKeyRef)
        =
        result {
            do! checkForeignKeyColumns columns
            let! childColumns = columnsOf c.Columns columns
            let! parent = resolveParentSchema catalog schema r
            let! resolvedKey = resolveParentKey parent r
            do! checkForeignKeyArity columns resolvedKey
            let! parentColumns = columnsOf parent.Columns resolvedKey
            do! checkForeignKeyTypes parent.Name childColumns parentColumns
            return foreignKeyDefinitionOf columns r resolvedKey
        }

    /// 列についてのREFERENCESを集める。
    let private columnForeignKeysOf (c: CreateTable) =
        c.Columns
        |> List.choose (fun col -> col.Constraint.References |> Option.map (fun r -> [ col.Name ], r))

    /// テーブル制約のFOREIGN KEYを集める。
    let private tableForeignKeysOf (c: CreateTable) =
        c.Constraints
        |> List.choose (function
            | TableConstraint.ForeignKey(columns, r) -> Some(columns, r)
            | _ -> None)

    /// `CREATE TABLE` の外部キーを検証し、カタログへ保存する形にする。
    /// 参照先の列は省略時には親の主キーへ解決し、指定時も主キーと同順であることを要求する。
    let resolveCreatedTable (catalog: Catalog) (schema: TableSchema) (c: CreateTable) =
        columnForeignKeysOf c @ tableForeignKeysOf c
        |> List.map (resolveOne catalog schema c)
        |> all

    /// 参照先テーブルのschemaを引く。
    let private parentSchemaOf (catalog: Catalog) (table: string) =
        match Catalog.findTable table catalog with
        | Some defn -> Catalog.toSchema defn
        | None -> err (DbError.name (sprintf "参照先テーブル%sが存在しません" table))

    /// 1つの外部キー定義から子行の検査を準備する。
    let private childCheckOf (catalog: Catalog) (schema: TableSchema) (fk: ForeignKeyDefinition) =
        result {
            let! childPositions =
                fk.Columns |> List.map (TableSchema.requireIndexOf schema) |> all

            let! parent = parentSchemaOf catalog fk.ParentTable

            return
                {
                    Definition = fk
                    ChildPositions = childPositions
                    Parent = parent
                    ProbeMask = Array.create parent.Columns.Length false
                }
        }

    /// 子行（INSERT / UPDATE）の外部キー検査を準備する。
    /// カタログに無い（単体テストの）スキーマは検査なし。
    /// 親テーブルや列が欠けたカタログは、行を読む前に `NameError` にする（fail fast）。
    let prepareChildChecks (catalog: Catalog) (schema: TableSchema) =
        match Catalog.findTable schema.Name catalog with
        | None -> ret []
        | Some defn -> defn.ForeignKeys |> List.map (childCheckOf catalog schema) |> all

    /// 復号されていない列があるか。
    let private hasUnloaded =
        Array.exists (function
            | SqlValue.Unloaded -> true
            | _ -> false)

    /// 列位置のリストから行の値を取り出す。
    /// 列マスクで復号されていない列があればInternalError（呼び出し側のmask漏れ）。
    let private valuesAt (positions: int list) (row: Row) =
        let values = positions |> List.map (fun i -> row.[i]) |> List.toArray

        if hasUnloaded values then
            err (DbError.internalError "外部キーの列が復号されていません")
        else
            ret values

    /// 子行の外部キー違反エラー。
    let private childViolationOf (schema: TableSchema) (fk: ForeignKeyDefinition) =
        sprintf
            "外部キー制約に違反: %s(%s)が参照する%s(%s)の行がありません"
            schema.Name
            (System.String.Join(", ", fk.Columns))
            fk.ParentTable
            (System.String.Join(", ", fk.ParentColumns))
        |> DbError.constraintViolation

    /// 準備済みの検査1つで子行を検査し、読んだ親キーをtxnへ記録する。
    let private checkChildOne
        (store: RowStore)
        (visible: uint64 option)
        (txn: Transaction)
        (schema: TableSchema)
        (check: ChildCheck)
        (row: Row)
        =
        result {
            let! values = valuesAt check.ChildPositions row

            if values |> Array.exists SqlValue.isNull then
                return txn
            else
                let! key = KeyBuilder.ofValues values

                let! found =
                    RowDml.getByPrimaryKeyBytesWithTxnMask store check.Parent key check.ProbeMask visible txn

                if found.IsSome then
                    return Transaction.addReadDependency check.Parent.Storage key txn
                else
                    return! childViolationOf schema check.Definition |> err
        }

    /// 準備済みの検査で1行を検査する。
    /// 外部キー列にNULLを含む行は参照しない（MATCH SIMPLE）。
    /// 返り値のtransactionには、読んだ親キーが `ReadDependencies` として積まれる。
    let checkChildRow
        (store: RowStore)
        (visible: uint64 option)
        (txn: Transaction)
        (schema: TableSchema)
        (checks: ChildCheck list)
        (row: Row)
        =
        checks
        |> List.fold
            (fun acc check -> acc >>= fun current -> checkChildOne store visible current schema check row)
            (ret txn)

    /// 子テーブルの実行用スキーマを準備する。
    let private childSchemaOf (catalog: Catalog) (childDefn: TableDefinition) =
        Catalog.toSchema childDefn
        |> Result.map (fun s ->
            { s with
                Indexes = Catalog.indexSchemasOf childDefn.Name catalog
            })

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
                |> List.tryFind (fun idx -> sameNames (idx.Columns |> List.truncate fk.Columns.Length) fk.Columns)

            return
                {
                    Child = child
                    ParentColumns = fk.ParentColumns
                    ParentPositions = parentPositions
                    Index = index
                    PrimaryKeyMatches = sameNames (primaryKeyNames child) fk.Columns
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

    /// NULLを含まない親キーだけを残す。
    let private nonNullKeys = List.filter (Array.exists SqlValue.isNull >> not)

    /// 親キー（NULLを含む行は対象外）を集合にする。
    let private parentKeySet (check: ParentDeleteCheck) (rows: Row list) =
        rows
        |> List.map (valuesAt check.ParentPositions)
        |> all
        |> Result.map nonNullKeys
        >>= (List.map KeyBuilder.ofValues >> all)
        |> Result.map Set.ofList

    /// 子を1回だけ走査するOpを作る。
    let private childScanOpOf
        (store: RowStore)
        (check: ParentDeleteCheck)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        =
        match check.Index with
        | Some idx ->
            RowDml.scanByIndexPrefixWithTxnMask store check.Child idx [||] 0 check.ScanMask visible (Some scope) txn
        | None -> RowDml.scanByPrimaryKeyWithTxnMask store check.Child 0 check.ScanMask visible (Some scope) txn

    /// 子行のキーが削除対象の親キー集合に含まれるか。
    let private childKeyInSet (check: ParentDeleteCheck) (keys: Set<byte array>) (row: Row) =
        match valuesAt check.ChildPositions row with
        | Error e -> DbErr e
        | Ok values ->
            match KeyBuilder.ofValues values with
            | Error e -> DbErr e
            | Ok key -> DbOk(Set.contains key keys)

    /// 1行の一致判定を結果へ変換する（Some trueで打ち切り）。
    let private anyRowStep (matches: Row -> DbResult<bool>) (row: Row) =
        match matches row with
        | DbErr e -> Error e
        | DbOk true -> Ok(Some true)
        | DbOk false -> Ok None

    /// Opの行を先頭から調べ、`matches` が真になった時点で打ち切る。
    /// Opはone-shotなので途中で捨てた走査はScopeのDisposeAllで閉じる。
    [<TailCall>]
    let rec private anyRow (matches: Row -> DbResult<bool>) (current: Op) =
        match Op.next current with
        | OpStep.OpError e -> Error e
        | OpStep.OpDone -> Ok false
        | OpStep.OpRow(row, next) ->
            match anyRowStep matches row with
            | Error e -> Error e
            | Ok(Some _) -> Ok true
            | Ok None -> anyRow matches next

    /// 子を索引prefixで1行だけ引く。
    let private childRowExistsByIndex
        (store: RowStore)
        (check: ParentDeleteCheck)
        (values: SqlValue array)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        (idx: IndexSchema)
        =
        RowDml.scanByIndexPrefixWithTxnMask store check.Child idx values 1 check.ProbeMask visible (Some scope) txn
        >>= anyRow (fun _ -> DbOk true)

    /// 子を主キー範囲で1行だけ引く。
    let private childRowExistsByPrimaryKey
        (store: RowStore)
        (check: ParentDeleteCheck)
        (values: SqlValue array)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        =
        RowDml.scanByPrimaryKeyRangeWithTxnMask
            store
            check.Child
            values
            (Some values)
            1
            check.ProbeMask
            visible
            (Some scope)
            txn
        >>= anyRow (fun _ -> DbOk true)

    /// 2つの値がSQLの等値か。
    let private sameValue (a: SqlValue) (b: SqlValue) =
        match SqlValueCompare.compareValuesV a b with
        | DbOk 0 -> true
        | _ -> false

    /// 指定位置の値が一致する行か。
    let private rowMatches (positions: int list) (values: SqlValue array) (row: Row) =
        positions
        |> List.mapi (fun i p -> sameValue row.[p] values.[i])
        |> List.forall id

    /// 子を全走査して外部キー列の一致を探す。
    let private childRowExistsByScan
        (store: RowStore)
        (check: ParentDeleteCheck)
        (values: SqlValue array)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        =
        RowDml.scanByPrimaryKeyWithTxnMask store check.Child 0 check.ScanMask visible (Some scope) txn
        >>= anyRow (fun row -> DbOk(rowMatches check.ChildPositions values row))

    /// 子テーブルに、外部キー列が `values` と一致する行があるか。
    let private childRowExists
        (store: RowStore)
        (check: ParentDeleteCheck)
        (values: SqlValue array)
        (visible: uint64 option)
        (scope: ScanScope)
        (txn: Transaction)
        =
        match check.Index with
        | Some idx -> childRowExistsByIndex store check values visible scope txn idx
        | None ->
            if check.PrimaryKeyMatches then
                childRowExistsByPrimaryKey store check values visible scope txn
            else
                childRowExistsByScan store check values visible scope txn

    /// 親行の削除を拒否するエラー（参照している子行がある）。
    let private parentDeleteViolation (schema: TableSchema) (check: ParentDeleteCheck) =
        sprintf
            "外部キー制約に違反: テーブル%sの行が%s(%s)を参照しています"
            check.Child.Name
            schema.Name
            (System.String.Join(", ", check.ParentColumns))
        |> DbError.constraintViolation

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
            let! keys = parentKeySet check rows

            if Set.isEmpty keys then
                return ()
            else
                let! op = childScanOpOf store check visible scope txn
                let! found = anyRow (childKeyInSet check keys) op

                if found then
                    return! parentDeleteViolation schema check |> err
                else
                    return ()
        }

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
            let! values = valuesAt check.ParentPositions row

            if values |> Array.exists SqlValue.isNull then
                return ()
            else
                let! exists = childRowExists store check values visible scope txn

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
        checks
        |> List.map (fun check -> checkParentDeleteOne store visible scope txn schema check row)
        |> all
        |> Result.map ignore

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
        rows
        |> List.map (fun row -> checkParentDeleteOne store visible scope txn schema check row)
        |> all
        |> Result.map ignore

    /// 1行ずつlookupする方が安いか。
    let private canLookup (check: ParentDeleteCheck) (rowCount: int) =
        (check.Index.IsSome || check.PrimaryKeyMatches) && rowCount <= MaxParentLookups

    /// 親DELETEの検査経路に合わせて読む子の範囲を記録する。
    /// lookupは索引prefixまたは主キー点の範囲、全走査は子テーブル（または索引）全体。
    let private addRestrictReadRanges (txn: Transaction) (check: ParentDeleteCheck) (rows: Row list) =
        if List.isEmpty rows then
            ret txn
        else if canLookup check rows.Length then
            rows
            |> List.fold
                (fun acc row ->
                    acc
                    >>= fun current ->
                        valuesAt check.ParentPositions row
                        >>= fun values ->
                            if values |> Array.exists SqlValue.isNull then
                                ret current
                            else
                                match check.Index with
                                | Some idx ->
                                    KeyBuilder.ofValues values
                                    |> Result.map (fun prefix ->
                                        Transaction.addReadRange
                                            {
                                                Keyspace = RowDml.indexSpace idx
                                                Lower = KeyBound.Inclusive prefix
                                                Upper = KeyBound.Exclusive(KeyBuilder.equalityPrefixUpper prefix)
                                            }
                                            current)
                                | None when check.PrimaryKeyMatches ->
                                    KeyBuilder.ofValues values
                                    |> Result.map (fun key ->
                                        Transaction.addReadRange
                                            {
                                                Keyspace = check.Child.Storage
                                                Lower = KeyBound.Inclusive key
                                                Upper = KeyBound.Inclusive key
                                            }
                                            current)
                                | None ->
                                    ret (
                                        Transaction.addReadRange
                                            {
                                                Keyspace = check.Child.Storage
                                                Lower = KeyBound.Unbounded
                                                Upper = KeyBound.Unbounded
                                            }
                                            current
                                    ))
                (ret txn)
        else
            let space =
                match check.Index with
                | Some idx -> RowDml.indexSpace idx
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

    /// 子テーブルの全列を読むマスク。
    let private fullMaskOf (child: TableSchema) = Array.create child.Columns.Length true

    /// 親キー集合に一致する子行を先頭から集める再帰本体。
    [<TailCall>]
    let rec private collectChildRowsLoop (check: ParentDeleteCheck) (keys: Set<byte array>) (acc: Row list) (cur: Op) =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret (List.rev acc)
        | OpStep.OpRow(row, next) ->
            match childKeyInSet check keys row with
            | DbErr e -> err e
            | DbOk true -> collectChildRowsLoop check keys (row :: acc) next
            | DbOk false -> collectChildRowsLoop check keys acc next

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
            let! keys = parentKeySet check parentRows

            if Set.isEmpty keys then
                return []
            else
                let! op =
                    RowDml.scanByPrimaryKeyWithTxnMask
                        store
                        check.Child
                        -1
                        (fullMaskOf check.Child)
                        visible
                        (Some scope)
                        txn

                return! collectChildRowsLoop check keys [] op
        }

    /// RESTRICT / NO ACTIONの子参照を検査する（参照を残していればエラー）。
    /// 検査で読んだ子テーブルのkeyspaceを `ReadScopes` に記録したtxnを返す。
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
        checks
        |> List.fold (fun acc check -> acc >>= fun current -> addRestrictReadRanges current check rows) (ret txn)
        >>= fun txnWithRanges ->
            match rows with
            | [ row ] -> checkParentDelete store visible scope txnWithRanges schema checks row
            | rows ->
                checks
                |> List.map (checkParentDeleteForCheck store visible scope txnWithRanges schema)
                |> List.map (fun check -> check rows)
                |> all
                |> Result.map ignore
            |> Result.map (fun () -> txnWithRanges)
