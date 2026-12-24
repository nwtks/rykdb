// ===========================================================================
// DdlAlter — ALTER TABLE / ALTER INDEX の振り分け。
// 依存: Catalog / DbError / DdlAlterColumn / DdlAlterRename / ExecState
// ===========================================================================

namespace RykDb.Core

module internal DdlAlter =
    open DdlAlterColumn
    open DdlAlterRename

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
                let! schema = Catalog.toTableSchema defn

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

    /// `ALTER INDEX ... RENAME TO`。
    let alterIndex (a: AlterIndex) (state: ExecState) =
        alterRenameIndex a |> ExecState.exclusiveDdl state
