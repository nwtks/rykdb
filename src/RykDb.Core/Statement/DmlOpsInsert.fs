// ===========================================================================
// DmlOpsInsert — INSERT / INSERT ... SELECTの公開窓口。
// 依存: InsertConflict
// ===========================================================================

namespace RykDb.Core

module internal DmlOpsInsert =
    let insertWithConflict = InsertConflict.insertWithConflict
    let insertSelectWithConflict = InsertConflict.insertSelectWithConflict
