// ===========================================================================
// SessionExec — 文の実行入口とトランザクション操作（BEGIN / COMMIT / ROLLBACK / Close）。
// 依存: DatabaseHost / HostTypes / SessionExecExclusive / SessionExecRead / SessionHelpers / SessionTypes
// ===========================================================================

namespace RykDb.Core

module internal SessionExec =
    /// 解析済みの文を実行する
    /// （ゲート＝closed / durabilityを確認した後）。
    let private executeStatements
        (usePlanCache: bool)
        (baseLimits: ResultLimits)
        (statements: Statement list)
        (runtime: SessionRuntime)
        =
        try
            if SessionHelpers.isReadOnlyBatch statements then
                SessionExecRead.runRead usePlanCache baseLimits statements runtime
            else
                SessionExecExclusive.runExclusive usePlanCache baseLimits statements runtime
        with ex ->
            DbError.internalError ex.Message |> err

    /// 解析済みの文を実行する
    /// （ゲート＝closed / durabilityを確認した後）。
    let execute (baseLimits: ResultLimits) (sql: string) (parameters: SqlValue array) (runtime: SessionRuntime) =
        result {
            if SessionHelpers.isClosed runtime then
                return! SessionHelpers.closedError () |> err
            else
                do! SessionHelpers.validateParameters parameters

                let parameters =
                    if parameters.Length = 0 then
                        parameters
                    else
                        Row.copyRow parameters

                let! statements = SessionHelpers.parseStatementsFor parameters sql runtime

                match runtime.Host.DurabilityFailure with
                | Some e when not (List.forall SessionHelpers.isClosingStatement statements) -> return! err e
                | _ -> return! executeStatements true baseLimits statements runtime
        }

    /// 名前付きパラメータ（`:name`）付きで文を実行する。
    let executeNamed (baseLimits: ResultLimits) (sql: string) (named: Map<string, SqlValue>) (runtime: SessionRuntime) =
        result {
            if SessionHelpers.isClosed runtime then
                return! SessionHelpers.closedError () |> err
            else
                let! named = SessionHelpers.prepareNamedParameters named
                let! statements = SessionHelpers.parseStatementsForNamed named sql runtime

                match runtime.Host.DurabilityFailure with
                | Some e when not (List.forall SessionHelpers.isClosingStatement statements) -> return! err e
                | _ -> return! executeStatements true baseLimits statements runtime
        }

    /// トランザクションを始める。
    /// 読み取り専用かどうかと分離レベルを指定する。
    let beginTransaction (readOnly: bool) (isolation: IsolationLevel) (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            result {
                let! state = SessionHelpers.currentLocal runtime
                let! next = runtime.Host.Begin(state, readOnly, isolation)
                return SessionHelpers.setLocalTxn runtime next
            })

    /// COMMIT。
    let commit (runtime: SessionRuntime) =
        result {
            do!
                lock runtime.WriteGate (fun () ->
                    result {
                        let! state = SessionHelpers.currentLocal runtime
                        let! outcome, _ = runtime.Host.Commit state
                        return! SessionHelpers.applyCommitOutcome runtime outcome
                    })

            SessionExecExclusive.autoAnalyzeIfNeeded runtime.Limits runtime
            return ()
        }

    /// ROLLBACK。
    let rollback (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            result {
                let! state = SessionHelpers.currentLocal runtime

                match runtime.Host.Rollback state with
                | Ok(next, _) ->
                    SessionHelpers.setLocalTxn runtime next
                    return ()
                | Error e ->
                    if state.ReadOnly then
                        SessionHelpers.setLocalTxn runtime TxnState.None

                    return! err e
            })

    /// transactionを開始し、競合時にbodyを再試行する。
    [<TailCall>]
    let rec withTransactionRetry
        (attempt: int)
        (isolation: IsolationLevel)
        (maxRetries: int)
        (body: unit -> Result<'T, DbError>)
        (runtime: SessionRuntime)
        =
        match beginTransaction false isolation runtime with
        | Ok() ->
            match body () with
            | Ok value ->
                match commit runtime with
                | Ok() -> ret value
                | Error e ->
                    rollback runtime |> ignore

                    if e.Kind = ErrorKind.ConflictError && attempt < maxRetries then
                        SessionHelpers.backoffForRetry attempt
                        withTransactionRetry (attempt + 1) isolation maxRetries body runtime
                    else
                        err e
            | Error e ->
                rollback runtime |> ignore

                if e.Kind = ErrorKind.ConflictError && attempt < maxRetries then
                    SessionHelpers.backoffForRetry attempt
                    withTransactionRetry (attempt + 1) isolation maxRetries body runtime
                else
                    err e
        | Error e -> err e

    /// このセッションを閉じる。
    let close (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            match SessionHelpers.captureForClose runtime with
            | Some state ->
                SessionHelpers.drainReaders runtime

                let rollback =
                    if TxnState.inTransaction state then
                        match runtime.Host.Rollback state with
                        | Ok _ -> OkUnit
                        | Error _ when runtime.Host.IsClosed -> OkUnit
                        | Error e -> err e
                    else
                        OkUnit

                state.Lease |> Option.iter _.Release()
                let closeResult = if runtime.OwnsHost then runtime.Host.Close() else OkUnit
                SessionHelpers.closeOutcome rollback closeResult
            | None -> OkUnit)

    /// 解析済みの1文を実行する
    /// （テスト・ベンチ用。`Execute` と同じゲートを通る）。
    let internal executeStatement (stmt: Statement) (runtime: SessionRuntime) =
        if SessionHelpers.isClosed runtime then
            SessionHelpers.closedError () |> err
        else
            match runtime.Host.DurabilityFailure with
            | Some e when not (SessionHelpers.isClosingStatement stmt) -> err e
            | _ -> executeStatements false runtime.Limits [ stmt ] runtime
