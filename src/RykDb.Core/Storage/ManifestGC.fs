// ===========================================================================
// ManifestGC — 古いMANIFESTと、そのMANIFESTだけが参照するSSTableのガベージ回収。
// 依存: FileMetaData / ManifestCodec / Version / VersionEdit
// ===========================================================================

namespace RykDb.Core

module internal ManifestGC =
    /// デコードした編集をVersionへ順に適用する。
    let private applyAll = List.fold VersionEdit.apply Version.Empty

    /// 1つのMANIFESTが参照するファイル番号。
    let private fileNumbersOfManifest (dir: string) (manifestNumber: ManifestNumber) =
        match ManifestCodec.readAll dir manifestNumber with
        | Ok(edits, _, _) -> applyAll edits |> Version.allFiles |> List.map _.FileNumber |> Set.ofList
        | Error _ -> Set.empty

    /// 残っているMANIFESTが参照するファイル番号の和集合。
    /// まだ削除していないcompaction入力を孤児として退避しないために使う。
    let referencedFileNumbers (dir: string) =
        ManifestCodec.manifestNumbersOf dir
        |> List.fold (fun acc manifestNumber -> Set.union acc (fileNumbersOfManifest dir manifestNumber)) Set.empty

    /// 1つのMANIFESTから番号と参照ファイル集合の組を作る（読めなければNone）。
    let private decodeEntryOf (dir: string) (manifestNumber: ManifestNumber) =
        match ManifestCodec.readAll dir manifestNumber with
        | Ok(edits, _, _) ->
            let files =
                applyAll edits |> Version.allFiles |> List.map _.FileNumber |> Set.ofList

            Some(manifestNumber, files)
        | Error _ -> None

    /// 全MANIFESTを読み、番号ごとの参照ファイル集合を集める（読めない番号で打ち切る）。
    [<TailCall>]
    let rec private decodeAll (dir: string) (acc: (ManifestNumber * Set<FileNumber>) list) =
        function
        | [] -> Some(List.rev acc)
        | manifestNumber :: rest ->
            match decodeEntryOf dir manifestNumber with
            | Some entry -> decodeAll dir (entry :: acc) rest
            | None -> None

    /// 保持するMANIFEST番号。
    let private keptSetOf (sorted: ManifestNumber list) (keepCount: int) (activeManifestNumber: ManifestNumber) =
        sorted
        |> List.indexed
        |> List.filter (fun (index, manifestNumber) -> index < keepCount || manifestNumber = activeManifestNumber)
        |> List.map snd
        |> Set.ofList

    /// 述語に合うMANIFESTが参照するファイル集合の和を返す。
    let private filesOf (predicate: 'a * Set<'b> -> bool) (entries: ('a * Set<'b>) list) =
        entries
        |> List.filter predicate
        |> List.fold (fun acc (_, files) -> Set.union acc files) Set.empty

    /// 存在すればファイルを削除する。
    let private deleteIfExists (path: string) =
        protect (fun () ->
            if System.IO.File.Exists path then
                System.IO.File.Delete path)
        |> ignore

    /// 古いMANIFESTを削除する。
    let private deleteManifests
        (dir: string)
        (keptSet: Set<ManifestNumber>)
        (entries: (ManifestNumber * Set<FileNumber>) list)
        =
        entries
        |> List.map fst
        |> List.filter (fun manifestNumber -> not (Set.contains manifestNumber keptSet))
        |> List.iter (fun manifestNumber -> deleteIfExists (ManifestCodec.manifestPath dir manifestNumber))

    /// 保持中のMANIFESTから参照されないSSTableを削除する。
    let private deleteSsts (dir: string) (droppedFiles: Set<FileNumber>) (keptFiles: Set<FileNumber>) =
        Set.difference droppedFiles keptFiles
        |> Set.iter (fun fileNumber -> deleteIfExists (FileMetaData.path dir fileNumber))

    /// 古いMANIFESTと、そのMANIFESTだけが参照しているSSTableを削除する。
    /// [activeManifestNumber] は必ず保持する。
    /// どのMANIFESTか読めないときは、ファイルを消さずに何もしない。
    /// どのMANIFESTからも参照されないSSTable（真の孤児）は削除せず、
    /// 呼び出し側の検疫（`.orphans/`）に任せる。
    let collectGarbageWithSync
        (dir: string)
        (activeManifestNumber: ManifestNumber)
        (keepCount: int)
        (sync: IStorageSync)
        =
        let sorted = ManifestCodec.manifestNumbersOf dir

        match decodeAll dir [] sorted with
        | None -> ()
        | Some entries ->
            let keptSet = keptSetOf sorted keepCount activeManifestNumber

            let keptFiles =
                filesOf (fun (manifestNumber, _) -> Set.contains manifestNumber keptSet) entries

            let droppedFiles =
                filesOf (fun (manifestNumber, _) -> not (Set.contains manifestNumber keptSet)) entries

            deleteManifests dir keptSet entries
            deleteSsts dir droppedFiles keptFiles
            sync.SyncDirectory dir |> ignore
