// ===========================================================================
// DdlAlter — ALTER TABLE / ALTER INDEX の振り分け。
// 依存: Catalog / DbError / DdlAlterColumn / DdlAlterRename / ExecState
// ===========================================================================

namespace RykDb.Core

module internal DdlAlter =
    /// `ALTER TABLE`。
    let private alterTableCore (a: AlterTable) (state: ExecState) =
        match Catalog.findTable a.Table state.Catalog with
        | Some defn ->
            result {
                let! schema = Catalog.toTableSchema defn

                let withIndexes =
                    { schema with
                        Indexes = Catalog.indexSchemasOf defn.Name state.Catalog
                    }

                do! DdlAlterShared.checkAlterEstimate a state

                match a.Action with
                | AlterTableAction.AddColumn col ->
                    return! DdlAlterColumn.alterAddColumn defn schema withIndexes col state
                | AlterTableAction.DropColumn name ->
                    return! DdlAlterColumn.alterDropColumn defn schema withIndexes name state
                | AlterTableAction.RenameColumn(oldName, newName) ->
                    return! DdlAlterRename.alterRenameColumn defn schema oldName newName state
                | AlterTableAction.SetDefault(name, value) ->
                    return! DdlAlterConstraint.alterSetDefault defn schema name value state
                | AlterTableAction.DropDefault name ->
                    return! DdlAlterConstraint.alterDropDefault defn schema name state
                | AlterTableAction.SetNotNull name -> return! DdlAlterConstraint.alterSetNotNull defn schema name state
                | AlterTableAction.DropNotNull name ->
                    return! DdlAlterConstraint.alterDropNotNull defn schema name state
                | AlterTableAction.RenameTable newName -> return! DdlAlterRename.alterRenameTable defn newName state
            }
        | None -> sprintf "テーブル%sが存在しません" a.Table |> DbError.notFound |> err

    /// ALTER TABLE（ADD / DROP / RENAME COLUMN）。
    /// カタログと行を1 transactionで更新する。
    let alterTable (a: AlterTable) (state: ExecState) =
        alterTableCore a |> ExecState.exclusiveDdl state

    /// `ALTER INDEX ... RENAME TO`。
    let alterIndex (a: AlterIndex) (state: ExecState) =
        DdlAlterRename.alterRenameIndex a |> ExecState.exclusiveDdl state
