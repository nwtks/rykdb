// ===========================================================================
// TransactionSavepoint — SAVEPOINTの保存・ロールバック・解放。
// 依存: DbError / SqlName / TransactionTypes
// ===========================================================================

namespace RykDb.Core

module internal TransactionSavepoint =
    /// SAVEPOINT時点の状態を作る。
    let private savepointStateOf (txn: TransactionState) =
        {
            Buffers = txn.Buffers
            ApproxBytes = txn.ApproxBytes
            Reservations = txn.Reservations
            AdvisoryKeys = txn.AdvisoryKeys
            ReadDependencies = txn.ReadDependencies
            ReadRanges = txn.ReadRanges
        }

    /// SAVEPOINTを積む（同名は新しい方が優先される）。
    let savepoint (name: string) (txn: TransactionState) =
        { txn with
            Savepoints = (name, savepointStateOf txn) :: txn.Savepoints
        }

    /// 名前でsavepointの位置を探す（新しい順）。
    let private findSavepoint (name: string) (txn: TransactionState) =
        txn.Savepoints
        |> List.tryFindIndex (fun (candidate, _) -> SqlName.equal candidate name)

    /// セーブポイント名が存在しないエラー。
    let private missingSavepointError (name: string) =
        sprintf "セーブポイント '%s' が存在しません" name |> DbError.name |> err

    /// SAVEPOINTまでロールバックする。
    /// バッファ・予約・外部キー依存を戻し、より新しいsavepointを捨てる。
    /// 読み取り足跡（SERIALIZABLE）は観測済みなので戻さない。
    let rollbackTo (name: string) (txn: TransactionState) =
        match findSavepoint name txn with
        | Some index ->
            let _, state = txn.Savepoints.[index]

            ret
                { txn with
                    Buffers = state.Buffers
                    ApproxBytes = state.ApproxBytes
                    Reservations = state.Reservations
                    AdvisoryKeys = state.AdvisoryKeys
                    ReadDependencies = state.ReadDependencies
                    ReadRanges = state.ReadRanges
                    Savepoints = List.skip index txn.Savepoints
                }
        | None -> missingSavepointError name

    /// SAVEPOINTを解放する（そのsavepointと後から作ったものを捨てる）。
    let releaseSavepoint (name: string) (txn: TransactionState) =
        match findSavepoint name txn with
        | Some index ->
            ret
                { txn with
                    Savepoints = List.skip (index + 1) txn.Savepoints
                }
        | None -> missingSavepointError name
