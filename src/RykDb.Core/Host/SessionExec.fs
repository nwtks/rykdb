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
    let executeStatements
        (runtime: SessionRuntime)
        (baseLimits: ResultLimits)
        (usePlanCache: bool)
        (statements: Statement list)
        =
        try
            if SessionHelpers.isReadOnlyBatch statements then
                SessionExecRead.runRead runtime baseLimits usePlanCache statements
            else
                SessionExecExclusive.runExclusive runtime baseLimits usePlanCache statements
        with ex ->
            err (DbError.internalError ex.Message)

    /// 解析済みの文を実行する（ゲート＝closed / durabilityを確認した後）。
    /// <remarks>
    /// fsync失敗後もtransactionを閉じるROLLBACKだけは受け付ける。
    /// 残したままだと接続がtransactionを閉じられず、切断するまで回収できない。
    /// ROLLBACKはWALを書かないので安全に通せる。
    /// それ以外の文は従来どおり同じエラーで失敗する。
    /// </remarks>
    let execute (runtime: SessionRuntime) (baseLimits: ResultLimits) (sql: string) (parameters: SqlValue array) =
        if SessionHelpers.isClosed runtime then
            err (SessionHelpers.closedError ())
        else
            SessionHelpers.validateParameters parameters
            >>= fun () ->
                let parameters =
                    if parameters.Length = 0 then
                        parameters
                    else
                        Row.copyRow parameters

                SessionHelpers.parseStatementsFor runtime parameters sql
                >>= fun statements ->
                    match runtime.Host.DurabilityFailure with
                    | Some e when not (List.forall SessionHelpers.isClosingStatement statements) -> err e
                    | _ -> executeStatements runtime baseLimits true statements

    /// 名前付きパラメータ（`:name`）付きで文を実行する。
    let executeNamed (runtime: SessionRuntime) (baseLimits: ResultLimits) (sql: string) (named: Map<string, SqlValue>) =
        if SessionHelpers.isClosed runtime then
            err (SessionHelpers.closedError ())
        else
            SessionHelpers.parseStatementsForNamed runtime named sql
            >>= fun statements ->
                match runtime.Host.DurabilityFailure with
                | Some e when not (List.forall SessionHelpers.isClosingStatement statements) -> err e
                | _ -> executeStatements runtime baseLimits true statements

    /// トランザクションを始める（読み取り専用かどうかと分離レベルを指定する）。
    let beginTransaction (runtime: SessionRuntime) (readOnly: bool) (isolation: IsolationLevel) =
        lock runtime.WriteGate (fun () ->
            SessionHelpers.currentLocal runtime
            >>= fun state ->
                runtime.Host.Begin(state, readOnly, isolation)
                |> Result.map (fun next ->
                    SessionHelpers.setLocalTxn runtime next
                    ()))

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
            SessionExecExclusive.autoAnalyzeIfNeeded runtime runtime.Limits
            ret ()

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
                    ret ()
                | Error e ->
                    if state.ReadOnly then
                        SessionHelpers.setLocalTxn runtime TxnState.None

                    err e)

    /// transactionを開始し、競合時にbodyを再試行する（末尾再帰）。
    [<TailCall>]
    let rec withTransactionRetry
        (runtime: SessionRuntime)
        (isolation: IsolationLevel)
        (maxRetries: int)
        (attempt: int)
        (body: unit -> Result<'T, DbError>)
        =
        match beginTransaction runtime false isolation with
        | Ok() ->
            match body () with
            | Ok value ->
                match commit runtime with
                | Ok() -> ret value
                | Error e ->
                    rollback runtime |> ignore

                    if e.Kind = ErrorKind.ConflictError && attempt < maxRetries then
                        SessionHelpers.backoffForRetry attempt
                        withTransactionRetry runtime isolation maxRetries (attempt + 1) body
                    else
                        err e
            | Error e ->
                rollback runtime |> ignore

                if e.Kind = ErrorKind.ConflictError && attempt < maxRetries then
                    SessionHelpers.backoffForRetry attempt
                    withTransactionRetry runtime isolation maxRetries (attempt + 1) body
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
            | None -> ret ()
            | Some state ->
                SessionHelpers.drainReaders runtime

                let rollback =
                    if TxnState.inTransaction state then
                        match runtime.Host.Rollback state with
                        | Ok _ -> ret ()
                        | Error _ when runtime.Host.IsClosed -> ret ()
                        | Error e -> err e
                    else
                        ret ()

                state.Lease |> Option.iter _.Release()
                let closeResult = if runtime.OwnsHost then runtime.Host.Close() else ret ()
                SessionHelpers.closeOutcome rollback closeResult)

    /// 解析済みの1文を実行する（テスト・ベンチ用。`Execute` と同じゲートを通る）。
    let executeStatement (runtime: SessionRuntime) (stmt: Statement) =
        if SessionHelpers.isClosed runtime then
            err (SessionHelpers.closedError ())
        else
            match runtime.Host.DurabilityFailure with
            | Some e when not (SessionHelpers.isClosingStatement stmt) -> err e
            | _ -> executeStatements runtime runtime.Limits false [ stmt ] |> Result.map fst
