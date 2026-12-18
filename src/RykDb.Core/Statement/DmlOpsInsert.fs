// ===========================================================================
// DmlOpsInsert — INSERT / INSERT ... SELECTの公開窓口。
// ===========================================================================

namespace RykDb.Core

module internal DmlOpsInsert =
    let insertWithConflict = InsertConflict.insertWithConflict
    let insertSelectWithConflict = InsertConflict.insertSelectWithConflict
