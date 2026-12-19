// ===========================================================================
// DdlStorageName — 物理keyspace名の割当。
// 依存: Catalog
// ===========================================================================

namespace RykDb.Core

module internal DdlStorageName =
    /// 物理keyspace名が既に使われているか（RENAMEで論理名から切り離されたものも含む）。
    let private storageInUse (catalog: Catalog) (space: string) =
        catalog.Tables |> List.exists (fun t -> Catalog.tableStorage t = space)
        || catalog.Indexes |> List.exists (fun i -> Catalog.indexStorage i = space)

    /// 使われていない物理keyspace名を割り当てる。
    /// RENAMEで旧名を空けたあと、同じ論理名を作り直すと派生名が衝突するため、`#2` 以降を付ける。
    let uniqueStorage (baseName: string) (catalog: Catalog) =
        if not (storageInUse catalog baseName) then
            baseName
        else
            Seq.initInfinite (fun i -> sprintf "%s#%d" baseName (i + 2))
            |> Seq.find (fun space -> not (storageInUse catalog space))
