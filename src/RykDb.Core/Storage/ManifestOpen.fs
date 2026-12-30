// ===========================================================================
// ManifestOpen — MANIFESTのオープン・復旧候補の選択・SSTable存在検証。
// 依存: DbError / FileMetaData / ManifestCodec / ManifestSnapshot / Version / VersionEdit
// ===========================================================================

namespace RykDb.Core

module internal ManifestOpen =
    /// 編集履歴を先頭から適用し、各時点のVersionを履歴として積む。
    [<TailCall>]
    let rec private applyHistoryLoop (current: Version) (acc: Version list) =
        function
        | [] -> List.rev (current :: acc)
        | edit :: rest -> applyHistoryLoop (VersionEdit.apply current edit) (current :: acc) rest

    /// 編集を先頭から適用し、各編集後のVersionを履歴として返す。
    /// 参照SSTableが欠けた最後の編集を巻き戻すために使う。
    let private applyHistory = applyHistoryLoop Version.Empty []

    /// ファイル追加・削除を含む編集があるか。
    let private hasFileEditsOf =
        List.exists (fun edit -> not (List.isEmpty edit.AddedFiles) || not (List.isEmpty edit.DeletedFiles))

    /// 条件を満たす最後のVersionとその位置を探す。
    [<TailCall>]
    let rec private lastValidVersionLoop (index: int) (best: (int * Version) option) (isValid: Version -> bool) =
        function
        | [] -> best
        | version :: rest ->
            let best = if isValid version then Some(index, version) else best
            lastValidVersionLoop (index + 1) best isValid rest

    /// 履歴のうち、条件を満たす最後のVersionとその位置を返す。
    let private lastValidVersion = lastValidVersionLoop 0 None

    /// 空のVersionを採用してよいか。
    let private acceptableEmpty (hasSsts: bool) (hasContent: bool) (hasFileEdits: bool) =
        not hasFileEdits && (not hasContent || not hasSsts)

    /// 復旧候補のVersionが採用できるか（空履歴の扱いを含む）。
    let private acceptable
        (isValid: Version -> bool)
        (hasSsts: bool)
        (hasContent: bool)
        (hasFileEdits: bool)
        (version: Version)
        =
        isValid version
        && (not (List.isEmpty (Version.allFiles version))
            || acceptableEmpty hasSsts hasContent hasFileEdits)

    /// 編集履歴から採用可能な最後のVersionと履歴長を求める。
    let private candidateVersionOf
        (isValid: Version -> bool)
        (hasSsts: bool)
        (hasContent: bool)
        (edits: VersionEdit list)
        =
        let history = applyHistory edits
        let hasFileEdits = hasFileEditsOf edits
        lastValidVersion (acceptable isValid hasSsts hasContent hasFileEdits) history, history.Length

    /// 途中行や欠けた編集を巻き戻したVersionを新しいMANIFESTへ保存する。
    let private recoveredCandidateOf
        (dir: string)
        (manifestNumber: ManifestNumber)
        (version: Version)
        (sync: IStorageSync)
        =
        result {
            let! nextNumber = ManifestSnapshot.nextManifestNumber dir manifestNumber
            let! _ = ManifestSnapshot.writeSnapshot dir nextNumber version sync
            let! _ = ManifestCodec.writeCurrentSlotsBoth dir nextNumber sync
            return version, nextNumber
        }

    /// MANIFEST候補を順に読み、採用できるVersionを返す。
    [<TailCall>]
    let rec private tryCandidates
        (dir: string)
        (isValid: Version -> bool)
        (hasSsts: bool)
        (sync: IStorageSync)
        (lastError: DbError option)
        =
        function
        | [] ->
            lastError
            |> Option.defaultValue (DbError.corruption "有効なMANIFESTが見つかりません")
            |> err
        | (manifestNumber, _) :: rest ->
            match ManifestCodec.readAll dir manifestNumber with
            | Ok(edits, truncated, hasContent) ->
                let best, historyLength = candidateVersionOf isValid hasSsts hasContent edits

                match best with
                | Some(index, version) when not truncated && index = historyLength - 1 -> ret (version, manifestNumber)
                | Some(_, version) -> recoveredCandidateOf dir manifestNumber version sync
                | None -> tryCandidates dir isValid hasSsts sync lastError rest
            | Error e -> tryCandidates dir isValid hasSsts sync (Some e) rest

    /// CURRENT候補を優先し、失敗したらMANIFEST候補で復旧する。
    let private openWithCandidates
        (dir: string)
        (isValid: Version -> bool)
        (hasSsts: bool)
        (candidates: (ManifestNumber * string) list)
        (fallback: (ManifestNumber * string) list)
        (sync: IStorageSync)
        =
        match candidates with
        | [] ->
            if List.isEmpty fallback then
                if hasSsts then
                    DbError.corruption "CURRENTが無いのにSSTableが残っています（データ損失の恐れ）" |> err
                else
                    ManifestSnapshot.createInitialManifest dir sync
            else
                tryCandidates dir isValid hasSsts sync None fallback
        | _ ->
            match tryCandidates dir isValid hasSsts sync None candidates with
            | Ok found -> ret found
            | Error e when not (List.isEmpty fallback) -> tryCandidates dir isValid hasSsts sync (Some e) fallback
            | Error e -> err e

    /// 参照するSSTableの存在を検証して開く（クラッシュ復旧用）。
    /// [isValid] は「参照するSSTableがすべて存在するか」の判定。
    /// MANIFESTの編集履歴を先頭から適用し、条件を満たす最後のVersionを選ぶ。
    /// 現在のVersionが壊れていれば、そのVersionを新しいMANIFESTにスナップショットして復旧する。
    let private openOrCreateWith (dir: string) (isValid: Version -> bool) (sync: IStorageSync) =
        result {
            let! _ = ManifestSnapshot.ensureDirectory dir
            let! hasSsts = ManifestSnapshot.hasSstFiles dir

            return!
                openWithCandidates
                    dir
                    isValid
                    hasSsts
                    (ManifestCodec.readCurrentCandidates dir)
                    (ManifestCodec.readManifestCandidates dir)
                    sync
        }

    /// Versionが参照するSSTableがすべて存在するか。
    let private filesPresent (dir: string) (version: Version) =
        Version.allFiles version
        |> List.forall (fun f -> System.IO.File.Exists(FileMetaData.path dir f.FileNumber))

    /// Versionが参照するSSTableのうち欠けているもの。
    let private missingFilesOf (dir: string) (version: Version) =
        Version.allFiles version
        |> List.filter (fun f -> not (System.IO.File.Exists(FileMetaData.path dir f.FileNumber)))

    /// MANIFESTが参照するSSTableがすべて存在するか確認する。
    let private ensureFilesPresent (dir: string) (version: Version) =
        let missing = missingFilesOf dir version

        if List.isEmpty missing then
            OkUnit
        else
            let names =
                missing
                |> List.map (fun f -> FileMetaData.path dir f.FileNumber)
                |> String.concat ", "

            sprintf "MANIFESTが参照するSSTableが見つかりません: %s" names |> DbError.corruption |> err

    /// MANIFESTを検証付きで開く（新規なら作る）。
    /// 参照SSTableがすべて存在するVersionだけを採用し、欠けたVersionは履歴を遡って復旧する。
    /// MANIFESTを開く経路をここへ集約し、外側のモジュールから直接触らせない。
    let openVerifiedWithSync (dir: string) (sync: IStorageSync) =
        result {
            let! version, manifestNumber = openOrCreateWith dir (filesPresent dir) sync
            do! ensureFilesPresent dir version
            return version, manifestNumber
        }
