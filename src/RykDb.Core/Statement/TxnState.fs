// ===========================================================================
// TxnState — 確定状態と接続ローカルのtransaction状態。
// 依存: Catalog
// ===========================================================================

namespace RykDb.Core

/// 確定済み（commit済み）のDB状態。
/// <remarks>
/// 接続ローカルのtransactionを持たない。
/// 「確定状態にtransactionが載っている」状態を型で作れないようにするため、
/// transactionは `TxnState`、実行時の合成は `ExecState` に分ける。
/// </remarks>
type internal Committed =
    {
        Root: string
        Store: RowStore
        Catalog: Catalog
        Manager: TransactionManager
        /// WALのfsyncをSessionのグループコミットに任せるか。
        DeferDurability: bool
    }

/// 接続ローカルのtransaction状態。
/// <remarks>
/// 確定状態（`Committed`）は `DatabaseHost` が共有し、ここには接続だけが持つ transactionを置く。
///`Snapshot.SeqNo` はBEGIN時に固定されるので、実行のたびに最新のStoreへ載せ替えても
/// 可視性（repeatable read）は変わらない。
/// </remarks>
type internal TxnState =
    {
        /// BEGIN時点のカタログ。transaction中はDDLが拒否されるので変化しない。
        CatalogAtBegin: Catalog
        /// 明示transaction。
        Active: Transaction option
        /// 未commitの変更を積んだtransaction。
        Pending: Transaction option
        /// 進行中transactionのActiveSnapshot登録のリース。
        /// 接続（`Session`）がCloseされずにGCされた場合も、
        /// 最後のリースが回収された時点で登録が外れる（`RegistrationLease`）。
        Lease: RegistrationLease option
        /// COMMIT前のDMLが触った行数と行数増減（小文字のテーブル名 -> (変更行数, 行数増減)）。
        /// 接続ローカルに置くので、明示transactionでも文を跨いで残る。
        /// COMMITで統計の `Changes` / `RowCount` に畳み込み、ROLLBACKで捨てる。
        StatsDeltas: Map<string, int64 * int64>
        /// 読み取り専用のtransaction（`BEGIN READ ONLY`）。
        /// 書き込み・DDLを拒否し、`TransactionManager.Active` にも入らない。
        ReadOnly: bool
    }

module internal TxnState =
    /// transactionを持たない状態。
    let None: TxnState =
        {
            CatalogAtBegin = Catalog.Empty
            Active = None
            Pending = None
            Lease = None
            StatsDeltas = Map.empty
            ReadOnly = false
        }

    /// transaction中か。
    let inTransaction (state: TxnState) = state.Active.IsSome

    /// 現在のtransaction（未commitの変更を含む）。
    let currentTxn (state: TxnState) =
        match state.Pending with
        | Some pending -> Some pending
        | None -> state.Active
