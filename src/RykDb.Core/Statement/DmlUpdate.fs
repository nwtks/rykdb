// ===========================================================================
// DmlUpdate — UPDATEの準備・適用と公開入口。
// 依存: Catalog / DbError / DmlUpdateRows / DmlUpdateUnique / DmlWriteGuards / EvalPrepare / Expr / ForeignKeyCheckChild / Op / RowAccess / RowKey / Schema / SqlName / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

module internal DmlUpdate =
    /// 代入列の重複を検査する。
    let private checkDuplicateTargets (assignments: (string * Expr) list) =
        match assignments |> List.map fst |> SqlName.duplicate with
        | Some name -> sprintf "UPDATEの列%sが重複しています" name |> DbError.name |> err
        | None -> OkUnit

    /// 代入列を列位置へ解決する。
    let private resolveTargetPositions (schema: TableSchema) (assignments: (string * Expr) list) =
        assignments
        |> List.map (fun (name, _) -> TableSchema.requireIndexOf schema name)
        |> all

    /// UPDATEの代入列を解決する（重複と未知列を検査）。
    let private updateTargets (schema: TableSchema) (assignments: (string * Expr) list) =
        result {
            do! checkDuplicateTargets assignments
            return! resolveTargetPositions schema assignments
        }

    /// UPDATEの代入式とWHEREの型を検査する
    /// （WHEREが修飾済みなら比較型の検査はそこで済んでいる）。
    let private checkUpdateTypes
        (targetSchema: Schema)
        (assignExprs: Expr list)
        (where: Expr option)
        (qualifiedWhere: Expr option)
        =
        match qualifiedWhere with
        | Some _ -> OkUnit
        | None ->
            assignExprs @ Option.toList where
            |> foldOk (fun () e -> EvalPrepare.checkComparableTypes targetSchema e) ()

    /// 索引が更新対象列を含むか。
    let private indexTouchesTargets (schema: TableSchema) (targetSet: Set<int>) (idx: IndexSchema) =
        idx.Unique
        && idx.Columns
           |> List.exists (fun name ->
               match TableSchema.indexOf schema name with
               | Some i -> Set.contains i targetSet
               | None -> false)

    /// 更新対象の列を含むUNIQUE索引の、文開始時のスロット。
    let private uniqueSlotsForTargets (schema: TableSchema) (targets: int list) (ctx: ExecContext) =
        let targetSet = Set.ofList targets

        schema.Indexes
        |> List.filter (indexTouchesTargets schema targetSet)
        |> DmlWriteGuards.baseSlotsOf ctx

    /// UPDATEの検査と準備（対象位置・式・型・UNIQUEスロット）。
    let private prepareUpdate
        (schema: TableSchema)
        (assignments: (string * Expr) list)
        (where: Expr option)
        (evalWhere: Expr option)
        (qualifiedWhere: Expr option)
        (ctx: ExecContext)
        =
        result {
            let targetSchema = DmlWriteGuards.targetSchemaOf schema
            let assignExprs = List.map snd assignments

            let resolve =
                EvalPrepare.prepare targetSchema (assignExprs @ Option.toList evalWhere)

            let! targets = updateTargets schema assignments
            do! EvalPrepare.checkPrepared resolve
            do! checkUpdateTypes targetSchema assignExprs where qualifiedWhere
            let uniqueSlots = uniqueSlotsForTargets schema targets ctx
            return assignExprs, resolve, targets, uniqueSlots
        }

    /// 更新前後で主キーが同じか。
    let private primaryKeyEqualOf (schema: TableSchema) (oldRow: Row) (newRow: Row) =
        Array.forall2 (=) (TableSchema.primaryKeyOf schema oldRow) (TableSchema.primaryKeyOf schema newRow)

    /// 主キー列が更新前後で同じか検査する。
    let private ensureSamePrimaryKey (schema: TableSchema) (oldRow: Row) (newRow: Row) =
        if primaryKeyEqualOf schema oldRow newRow then
            OkUnit
        else
            sprintf "テーブル%sの主キー列は更新できません（DELETE + INSERTを使ってください）" schema.Name
            |> DbError.constraintViolation
            |> err

    /// 準備済み索引アクセスで走査済みの行を更新する（ホットパス用）。
    let private updateRowPrepared
        (txn: Transaction)
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (oldRow: Row)
        (newRow: Row)
        =
        result {
            do! TableSchema.validateRow schema newRow
            do! ensureSamePrimaryKey schema oldRow newRow
            let! key = RowKey.primary schema newRow
            let afterMain = Transaction.put (RowAccess.tableSpace schema) key newRow txn
            return! DmlWriteGuards.applyAndCheckOf afterMain accesses (Some oldRow) (Some newRow)
        }

    /// 1行を更新し、子の外部キーを検査する。
    let private applyOneUpdate
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (ctx: ExecContext)
        (current: Transaction)
        (oldRow: Row, newRow: Row)
        =
        result {
            let checksExprs =
                Catalog.findTable schema.Name ctx.Catalog
                |> Option.map (fun defn -> defn.Checks)
                |> Option.defaultValue []

            do! DmlWriteGuards.checkConstraints checksExprs (Schema.ofTable schema.Name None schema) newRow
            let! next = updateRowPrepared current schema accesses oldRow newRow
            return! ForeignKeyCheckChild.checkChildRow ctx.Store ctx.Visible next schema checks newRow
        }

    /// 収集した更新をtransactionへ適用する（行ごとに外部キーを検査する）。
    let private applyUpdates
        (schema: TableSchema)
        (accesses: IndexAccess list)
        (checks: ChildCheck list)
        (updates: (Row * Row) list)
        (txn: Transaction)
        (ctx: ExecContext)
        =
        updates |> foldOk (applyOneUpdate schema accesses checks ctx) txn

    /// 収集した更新を検査して適用する。
    let private validateAndApplyUpdates
        (schema: TableSchema)
        (uniqueSlots: Map<string, (byte array * Row option) list>)
        (targets: int list)
        (updates: (Row * Row) list)
        (ctx: ExecContext)
        =
        result {
            do! DmlUpdateUnique.validateUniqueUpdates schema uniqueSlots targets updates ctx
            let! accesses = RowAccess.prepareIndexAccess schema
            let! checks = ForeignKeyCheckChild.prepareChildChecks ctx.Catalog schema
            let! txn2 = applyUpdates schema accesses checks updates ctx.Txn ctx
            return txn2
        }

    /// 収集・検査・適用して影響行数を返す。
    let private finishUpdate
        (schema: TableSchema)
        (assignExprs: Expr list)
        (resolve: Prepared)
        (evalWhere: Expr option)
        (targets: int list)
        (uniqueSlots: Map<string, (byte array * Row option) list>)
        (ctx: ExecContext)
        (scan: Mask -> Result<Op, DbError>)
        =
        result {
            let! updates =
                DmlUpdateRows.collectUpdates schema resolve assignExprs evalWhere targets ctx scan

            let! txn2 = validateAndApplyUpdates schema uniqueSlots targets updates ctx
            return txn2, List.length updates
        }

    /// UPDATE。
    /// assignmentsの右辺は現在行で評価する。
    /// 検索キーは更新前の行の主キー。
    /// 主キー列の変更は `RowDml.updateRow` がConstraintViolationで拒否する
    /// （DELETE + INSERTを使う）。
    /// `scan` は候補行を開く関数（列マスクを受ける）。
    /// WHEREは行ごとに再評価するので、候補が広めでも正しさは変わらない。
    let updateWith
        (schema: TableSchema)
        (assignments: (string * Expr) list)
        (where: Expr option)
        (evalWhere: Expr option)
        (qualifiedWhere: Expr option)
        (ctx: ExecContext)
        (scan: Mask -> Result<Op, DbError>)
        =
        result {
            let! assignExprs, resolve, targets, uniqueSlots =
                prepareUpdate schema assignments where evalWhere qualifiedWhere ctx

            return! finishUpdate schema assignExprs resolve evalWhere targets uniqueSlots ctx scan
        }
