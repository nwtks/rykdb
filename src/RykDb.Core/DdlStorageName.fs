// ===========================================================================
// DdlStorageName — 物理 keyspace 名の割当。
// ===========================================================================

namespace RykDb.Core

module internal DdlStorageName =
    /// 物理 keyspace 名が既に使われているか（RENAME で論理名から切り離されたものも含む）。
    let private storageInUse (catalog: Catalog) (space: string) =
        catalog.Tables |> List.exists (fun t -> Catalog.tableStorage t = space)
        || catalog.Indexes |> List.exists (fun i -> Catalog.indexStorage i = space)

    /// 使われていない物理 keyspace 名を割り当てる。
    /// RENAME で旧名を空けたあと、同じ論理名を作り直すと派生名が衝突するため、`#2` 以降を付ける。
    let uniqueStorage (baseName: string) (catalog: Catalog) =
        if not (storageInUse catalog baseName) then
            baseName
        else
            Seq.initInfinite (fun i -> sprintf "%s#%d" baseName (i + 2))
            |> Seq.find (fun space -> not (storageInUse catalog space))
