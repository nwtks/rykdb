// ===========================================================================
// SessionExec — 文の実行入口とトランザクション操作（BEGIN / COMMIT / ROLLBACK / Close）。
// 依存: DatabaseHost / HostTypes / SessionExecExclusive / SessionExecRead / SessionHelpers / SessionTypes
// ===========================================================================

namespace RykDb.Core

module internal SessionExec =
    /// 解析済みの文を実行する（ゲート＝closed / durabilityを確認した後）。
    /// <remarks>
    /// 想定外の例外がゲート（`WriteGate` / `Readers` / lease）を跨いで呼び出し側へ漏れると、
    /// `Close` が永久に待つなど後続の操作が壊れる。
    /// `Session` の境界で `InternalError` に変換し、例外を送らない契約にする。
    /// </remarks>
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

    /// 解析済みの文を実行する（ゲート＝closed / durabilityを確認した後）。
    /// <remarks>
    /// fsync失敗後もtransactionを閉じるROLLBACKだけは受け付ける。
    /// 残したままだと接続がtransactionを閉じられず、切断するまで回収できない。
    /// ROLLBACKはWALを書かないので安全に通せる。
    /// それ以外の文は従来どおり同じエラーで失敗する。
    /// </remarks>
    let execute (baseLimits: ResultLimits) (sql: string) (parameters: SqlValue array) (runtime: SessionRuntime) =
        if SessionHelpers.isClosed runtime then
            SessionHelpers.closedError () |> err
        else
            SessionHelpers.validateParameters parameters
            >>= fun () ->
                let parameters =
                    if parameters.Length = 0 then
                        parameters
                    else
                        Row.copyRow parameters

                SessionHelpers.parseStatementsFor parameters sql runtime
                >>= fun statements ->
                    match runtime.Host.DurabilityFailure with
                    | Some e when not (List.forall SessionHelpers.isClosingStatement statements) -> err e
                    | _ -> executeStatements true baseLimits statements runtime

    /// 名前付きパラメータ（`:name`）付きで文を実行する。
    let executeNamed (baseLimits: ResultLimits) (sql: string) (named: Map<string, SqlValue>) (runtime: SessionRuntime) =
        if SessionHelpers.isClosed runtime then
            SessionHelpers.closedError () |> err
        else
            SessionHelpers.prepareNamedParameters named
            >>= fun named ->
                SessionHelpers.parseStatementsForNamed named sql runtime
                >>= fun statements ->
                    match runtime.Host.DurabilityFailure with
                    | Some e when not (List.forall SessionHelpers.isClosingStatement statements) -> err e
                    | _ -> executeStatements true baseLimits statements runtime

    /// トランザクションを始める（読み取り専用かどうかと分離レベルを指定する）。
    let beginTransaction (readOnly: bool) (isolation: IsolationLevel) (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            SessionHelpers.currentLocal runtime
            >>= fun state ->
                runtime.Host.Begin(state, readOnly, isolation)
                |> Result.map (SessionHelpers.setLocalTxn runtime))

    /// COMMIT。
    /// <remarks>
    /// write-write競合で失敗した場合、hostがtransactionをabortする。
    /// 接続はtransaction外へ戻り、`ConflictError` が返る
    /// （同じsnapshotのまま再COMMITしても永久に競合するため）。
    /// </remarks>
    let commit (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            SessionHelpers.currentLocal runtime
            >>= fun state ->
                runtime.Host.Commit state
                >>= fun (outcome, _) -> SessionHelpers.applyCommitOutcome runtime outcome)
        >>= fun () ->
            SessionExecExclusive.autoAnalyzeIfNeeded runtime.Limits runtime
            OkUnit

    /// ROLLBACK。
    /// <remarks>
    /// transactionが無い場合は何もしない（自動rollback済みでも後始末を失敗させない）。
    /// DBが閉じている場合でも、読み取り専用transactionは接続ローカルを閉じてからエラーを返す。
    /// </remarks>
    let rollback (runtime: SessionRuntime) =
        lock runtime.WriteGate (fun () ->
            SessionHelpers.currentLocal runtime
            >>= fun state ->
                match runtime.Host.Rollback state with
                | Ok(next, _) ->
                    SessionHelpers.setLocalTxn runtime next
                    OkUnit
                | Error e ->
                    if state.ReadOnly then
                        SessionHelpers.setLocalTxn runtime TxnState.None

                    err e)

    /// transactionを開始し、競合時にbodyを再試行する（末尾再帰）。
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
    /// <remarks>
    /// 進行中のtransactionはrollbackしてから閉じる。
    /// 実行中の読み取りがある場合は、それらが完了するまで待つ。
    /// 二重Closeは安全。Close後の呼び出しはエラーになる。
    /// `Session.OpenWith` で開いたセッション（ホストを所有）はDB全体を閉じる。
    /// `SessionPool.CreateSession` で作ったセッションは、自分のtransactionをrollbackするだけで、
    /// DBは `SessionPool.Close` まで開いたままになる。
    /// </remarks>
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

    /// 解析済みの1文を実行する（テスト・ベンチ用。`Execute` と同じゲートを通る）。
    let internal executeStatement (stmt: Statement) (runtime: SessionRuntime) =
        if SessionHelpers.isClosed runtime then
            SessionHelpers.closedError () |> err
        else
            match runtime.Host.DurabilityFailure with
            | Some e when not (SessionHelpers.isClosingStatement stmt) -> err e
            | _ -> executeStatements false runtime.Limits [ stmt ] runtime
