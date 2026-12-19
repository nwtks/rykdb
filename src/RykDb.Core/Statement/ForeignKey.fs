// ===========================================================================
// ForeignKey — 外部キー定義解決と参照整合性検査の公開窓口。
// 依存: ForeignKeyCheck / ForeignKeyDef
// ===========================================================================

namespace RykDb.Core

module internal ForeignKey =
    let resolveCreatedTable = ForeignKeyDef.resolveCreatedTable
    let prepareChildChecks = ForeignKeyCheck.prepareChildChecks
    let checkChildRow = ForeignKeyCheck.checkChildRow
    let prepareParentDeleteChecks = ForeignKeyCheck.prepareParentDeleteChecks
    let collectReferencingChildren = ForeignKeyCheck.collectReferencingChildren
    let checkRestrictParentDeletes = ForeignKeyCheck.checkRestrictParentDeletes
