// ===========================================================================
// EngineSelect — 実行文脈の構築とストリーミングSELECT・計画準備。
// 依存: Catalog / DbError / ExecContext / LoadedRow / Op / Plan / Snapshot / SqlValue / StatementResult / TransactionManager
// ===========================================================================

namespace RykDb.Core

module internal EngineSelect =
    /// キャンセル・decorrelate・transactionを反映した実行文脈を作る。
    let private baseContextOf
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (txn: Transaction)
        (state: ExecState)
        =
        ExecContext.create state.Store (Snapshot.toVisible txn.Snapshot)
        |> ExecContext.withTransaction txn
        |> ExecContext.withCatalog state.Catalog
        |> ExecContext.withDecorrelate decorrelate
        |> ExecContext.withCancel cancel

    /// 予算とScopeを反映した文脈を作る。
    let private budgetContextOf (budget: MemoryBudget) (ctx: ExecContext) =
        ExecContext.withBudget { budget with Scope = Some ctx.Scope } ctx

    /// カタログ・transaction・予算を反映した基本文脈を作る（テーブルスキーマはまだ登録しない）。
    /// 計画キャッシュが命中したときはスキーマ再構築を省き、キャッシュ済みの文脈を使える。
    let contextBaseOf
        (budget: MemoryBudget)
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (txn: Transaction)
        (state: ExecState)
        =
        baseContextOf cancel decorrelate txn state |> budgetContextOf budget

    /// テーブルのschemaを実行文脈へ登録する。
    let private addTable (state: ExecState) (ctx: ExecContext) (t: TableDefinition) =
        result {
            let! schema = Catalog.toTableSchema t

            let withIndexes =
                { schema with
                    Indexes = Catalog.indexSchemasOf t.Name state.Catalog
                }

            return ExecContext.withSchema t.Name withIndexes ctx
        }

    /// 確定カタログの全テーブルを実行文脈へ登録する。
    let withTableSchemas (ctx: ExecContext) (state: ExecState) =
        state.Catalog.Tables |> foldOk (addTable state) ctx

    /// 確定カタログの全テーブルを登録した実行文脈を作る。
    let contextOf
        (budget: MemoryBudget)
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (txn: Transaction)
        (state: ExecState)
        =
        let ctx = contextBaseOf budget cancel decorrelate txn state
        withTableSchemas ctx state

    /// 自前で作ったsnapshot登録だけを解除する。
    let unregisterIfOwned (registration: ActiveRegistration) (owns: bool) (state: ExecState) =
        if owns then
            state.Store.Runtime.Unregister registration

    /// バッチ登録を再利用するか、文専用の登録を作る。
    let selectRegistration (txn: Transaction) (state: ExecState) =
        function
        | Some r -> r, false
        | None -> state.Store.Runtime.Register(state.Root, txn.Snapshot.SeqNo, ActiveRegistrationKind.Statement), true

    /// 開始transactionと登録を反映した実行状態を作る。
    let selectStartState (mgr: TransactionManager) (registration: ActiveRegistration) (state: ExecState) =
        { state with
            Committed = { state.Committed with Manager = mgr }
            Registration = Some registration
        }

    /// 走査のScopeと自前登録を解放する。
    let private cleanupSelectRun (registration: ActiveRegistration) (owns: bool) (ctx: ExecContext) (state: ExecState) =
        ctx.Scope.DisposeAll()
        unregisterIfOwned registration owns state

    /// 計画結果からストリーミングSELECTのハンドルを作る。
    let private selectRunResult
        (registration: ActiveRegistration)
        (owns: bool)
        (columns: string array)
        (op: Op)
        (ctx: ExecContext)
        (state: ExecState)
        =
        ret
            {
                Columns = columns
                Op = op
                Scope = ctx.Scope
                Cleanup = fun () -> cleanupSelectRun registration owns ctx state
            }

    /// ストリーミングSELECTを開く（読み取りはDDLの排他を取らない）。
    /// registrationは呼び出し側が既に持っているバッチの登録（Noneなら自分で作る）。
    let private openSelectRun
        (budget: MemoryBudget)
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (startState: ExecState)
        (txn: Transaction)
        (registration: ActiveRegistration)
        (ownsRegistration: bool)
        (stmt: SelectStatement)
        (state: ExecState)
        =
        match contextOf budget cancel decorrelate txn startState with
        | Ok ctx ->
            match Plan.runSelect stmt ctx with
            | Ok(columns, op) -> selectRunResult registration ownsRegistration columns op ctx state
            | Error e ->
                cleanupSelectRun registration ownsRegistration ctx state
                err e
        | Error e ->
            unregisterIfOwned registration ownsRegistration state
            err e

    /// 登録と開始状態を用意してSELECTを開き、失敗時は登録を解放する。
    let private openSelectAfterBegin
        (budget: MemoryBudget)
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (stmt: SelectStatement)
        (existing: ActiveRegistration option)
        (state: ExecState)
        (mgr: TransactionManager)
        (txn: Transaction)
        =
        let registration, owns = selectRegistration txn state existing
        let startState = selectStartState mgr registration state

        try
            openSelectRun budget cancel decorrelate startState txn registration owns stmt state
        with _ ->
            unregisterIfOwned registration owns state
            reraise ()

    /// SELECTをmaterializeせずにストリーミング用のOpとして開く。
    /// 呼び出し側は返された `Cleanup` を必ず呼び、snapshot登録と走査を解放する。
    /// `existing` にバッチの登録を渡すと、文ごとの重複登録を作らない（解放もしない）。
    let openSelect
        (budget: MemoryBudget)
        (cancel: System.Threading.CancellationToken)
        (decorrelate: bool)
        (stmt: SelectStatement)
        (existing: ActiveRegistration option)
        (state: ExecState)
        =
        result {
            if state.Active.IsSome then
                return! DbError.internalError "transaction中のSELECTはRowReaderで開けません" |> err
            else
                let! mgr, txn = TransactionManager.beginTxnChecked state.Manager
                return! openSelectAfterBegin budget cancel decorrelate stmt existing state mgr txn
        }

    /// 結果行を境界用にコピーし、復号済みであることを検査して配列へ入れる。
    [<TailCall>]
    let rec private copyCheckedRowsInto (rows: Row array) (checkedRows: LoadedRow array) (i: int) =
        if i >= rows.Length then
            ret checkedRows
        else
            let copied = Row.copyRow rows.[i]

            match LoadedRow.tryCreate copied with
            | ValueSome loaded ->
                checkedRows.[i] <- loaded
                copyCheckedRowsInto rows checkedRows (i + 1)
            | ValueNone ->
                match LoadedRow.create copied with
                | Ok loaded ->
                    checkedRows.[i] <- loaded
                    copyCheckedRowsInto rows checkedRows (i + 1)
                | Error e -> err e

    /// Opの結果を上限付きで材料化し、出力境界の行を作る。
    let materializeSelect (limits: ResultLimits) (columns: string array) (op: Op) (state: ExecState) =
        result {
            let! rows = Op.toArrayLimited limits.MaxRows limits.MaxBytes op

            let! checkedRows =
                copyCheckedRowsInto rows (Array.zeroCreate<LoadedRow> rows.Length) 0

            return state, StatementResult.create rows.Length columns checkedRows
        }

    let private runWithContext (limits: ResultLimits) (stmt: SelectStatement) (state: ExecState) (ctx: ExecContext) =
        try
            result {
                let! columns, op = Plan.runSelect stmt ctx
                return! materializeSelect limits columns op state
            }
        finally
            ctx.Scope.DisposeAll()

    /// SELECTを実行して結果をmaterializeする。
    let runSelect (limits: ResultLimits) (stmt: SelectStatement) (txn: Transaction) (state: ExecState) =
        result {
            let! ctx = contextOf limits.Budget limits.Cancel limits.Decorrelate txn state
            return! runWithContext limits stmt state ctx
        }
