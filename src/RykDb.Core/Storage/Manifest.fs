// ===========================================================================
// Manifest — MANIFESTの追記・ロールバック・ガベージ回収。
// 依存: DbError / FileMetaData / ManifestCodec / Version / VersionEdit
// ===========================================================================

namespace RykDb.Core

/// MANIFESTへの反映結果。
[<RequireQualifiedAccess>]
type internal ManifestApplyResult =
    | Applied of version: Version * manifestNumber: ManifestNumber
    /// 追記前の内容が保たれている。出力ファイルを削除してよい。
    | NotApplied of error: DbError
    /// 追記がDiskに残ったか判別できない。出力を消してはいけない
    /// （再オープン時にMANIFESTが参照している可能性がある）。
    | Unknown of error: DbError

module internal Manifest =
    /// ディレクトリを作る（既にあれば何もしない）。
    let private ensureDirectory (dir: string) =
        protect (fun () ->
            if not (System.IO.Directory.Exists dir) then
                System.IO.Directory.CreateDirectory dir |> ignore)

    /// SSTableファイルが残っているか。
    let private hasSstFiles (dir: string) =
        protect (fun () -> System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension).Length > 0)

    /// 既存の最大番号より1つ大きいmanifest番号を返す。
    let private nextManifestNumber (dir: string) (current: ManifestNumber) =
        protect (fun () ->
            ManifestCodec.manifestNumbersOf dir
            |> List.fold max current
            |> (+) 1L<manifestNo>)

    /// 空のMANIFESTファイルを作る。
    let private createEmptyManifestFile (dir: string) (manifestNumber: ManifestNumber) (sync: IStorageSync) =
        protect (fun () ->
            use fs =
                new System.IO.FileStream(
                    ManifestCodec.manifestPath dir manifestNumber,
                    System.IO.FileMode.Create,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.Read
                )

            fs.Flush true)
        >>= fun () -> sync.SyncDirectory dir

    /// 空のMANIFESTとCURRENTスロットを作る。
    let private createInitialManifest (dir: string) (sync: IStorageSync) =
        result {
            let manifestNumber = 1L<manifestNo>
            do! createEmptyManifestFile dir manifestNumber sync
            do! ManifestCodec.writeCurrentSlotsBoth dir manifestNumber sync
            return Version.Empty, manifestNumber
        }

    /// スナップショットのレコード本体。
    let private snapshotDataOf (version: Version) =
        {
            AddedFiles = Version.allFiles version
            DeletedFiles = []
        }
        |> ManifestCodec.encodeEdit
        |> System.Text.Encoding.UTF8.GetBytes

    /// Version全体を新しいmanifestに書き出す（スナップショット）。
    let private writeSnapshot (dir: string) (manifestNumber: ManifestNumber) (version: Version) (sync: IStorageSync) =
        protect (fun () ->
            let data = snapshotDataOf version

            use fs =
                new System.IO.FileStream(
                    ManifestCodec.manifestPath dir manifestNumber,
                    System.IO.FileMode.Create,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.Read
                )

            fs.Write(data, 0, data.Length)
            fs.Flush true)
        >>= fun () -> sync.SyncDirectory dir

    /// 新しいディレクトリに単一のスナップショットMANIFESTとCURRENTを作る（バックアップ用）。
    let writeSnapshotDatabase (dir: string) (version: Version) (sync: IStorageSync) =
        result {
            let manifestNumber = 1L<manifestNo>
            do! writeSnapshot dir manifestNumber version sync
            do! ManifestCodec.writeCurrentSlotsBoth dir manifestNumber sync
            return manifestNumber
        }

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
            let! nextNumber = nextManifestNumber dir manifestNumber
            let! _ = writeSnapshot dir nextNumber version sync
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
                    createInitialManifest dir sync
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
            let! _ = ensureDirectory dir
            let! hasSsts = hasSstFiles dir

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
            ret ()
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

    /// 末尾の改行まで遡って、完全な行の終端位置を返す。
    [<TailCall>]
    let rec private lastNewline (fs: System.IO.FileStream) (pos: int64) =
        if pos <= 0L then
            0L
        else
            fs.Position <- pos - 1L

            if fs.ReadByte() = int '\n' then
                pos
            else
                lastNewline fs (pos - 1L)

    /// 完全な行の終端までを追記前の長さとする。
    let private completeLengthOf (fs: System.IO.FileStream) =
        if fs.Length = 0L then
            0L
        else
            fs.Position <- fs.Length - 1L

            if fs.ReadByte() = int '\n' then
                fs.Length
            else
                lastNewline fs (fs.Length - 1L)

    /// 追記前の有効な長さを求め、必要なら途中の行を切り詰める。
    let private readOldLength (path: string) =
        use fs =
            new System.IO.FileStream(
                path,
                System.IO.FileMode.Open,
                System.IO.FileAccess.ReadWrite,
                System.IO.FileShare.Read
            )

        let oldLength = completeLengthOf fs

        if fs.Length <> oldLength then
            fs.SetLength oldLength
            fs.Flush true

        oldLength

    /// 追記前の長さを求める（ファイルが無ければエラー）。
    let private oldLengthOf (path: string) (manifestNumber: ManifestNumber) =
        protect (fun () -> System.IO.File.Exists path)
        >>= fun exists ->
            if exists then
                protect (fun () -> readOldLength path)
            else
                sprintf "MANIFESTが見つかりません: %s" (ManifestCodec.fileName manifestNumber)
                |> DbError.corruption
                |> err

    /// レコードを末尾へ追記してfsyncする。
    let private writeAppend (path: string) (oldLength: int64) (data: byte array) =
        protect (fun () ->
            use fs =
                new System.IO.FileStream(
                    path,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.Read
                )

            fs.Position <- oldLength
            fs.Write(data, 0, data.Length)
            fs.Flush true)

    /// ファイルの末尾が指定行か。
    let private endsWithLineOf (path: string) (expectedLine: string) =
        System.IO.File.ReadAllLines path |> Array.tryLast = Some expectedLine

    /// 追記前の長さと内容から、レコードが実際に書き込まれたかを判定する。
    let private recordWasWritten (path: string) (oldLength: int64) (data: byte array) (expectedLine: string) =
        protect (fun () ->
            System.IO.FileInfo(path).Length = oldLength + int64 data.Length
            && endsWithLineOf path expectedLine)
        |> Result.defaultValue false

    /// ファイルを追記前の長さまで切り詰める。
    let private rollback (path: string) (oldLength: int64) =
        protect (fun () ->
            use fs =
                new System.IO.FileStream(
                    path,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.ReadWrite,
                    System.IO.FileShare.Read
                )

            fs.SetLength oldLength
            fs.Flush true)

    /// 追記の失敗種別。
    type private AppendFailure =
        /// 追記前の内容が保たれている。
        | AppendRejected of DbError
        /// 追記前の長さへ戻すことにも失敗し、レコードの有無を保証できない。
        | AppendUncertain of DbError

    /// 追記の成否を判定し、失敗ならロールバックする。
    let private appendResultOf (path: string) (oldLength: int64) (data: byte array) (expectedLine: string) =
        match writeAppend path oldLength data with
        | Ok() -> Ok(oldLength + int64 data.Length)
        | Error _ when recordWasWritten path oldLength data expectedLine -> Ok(oldLength + int64 data.Length)
        | Error e ->
            match rollback path oldLength with
            | Ok() -> Error(AppendRejected e)
            | Error _ -> Error(AppendUncertain e)

    /// MANIFESTに1レコード追記する。
    /// <remarks>
    /// 末尾が改行で終わっていなければ、前回の書き込みが途中で失敗したとみなして
    /// 最後の完全な行まで切り詰めてから追記する。
    /// 書き込み中に失敗した場合は、追記前の長さまで戻す。
    /// それにも失敗した場合だけ `AppendUncertain` を返す。
    /// </remarks>
    let private append (dir: string) (manifestNumber: ManifestNumber) (edit: VersionEdit) =
        let path = ManifestCodec.manifestPath dir manifestNumber

        match oldLengthOf path manifestNumber with
        | Ok oldLength ->
            let text = ManifestCodec.encodeEdit edit
            let data = System.Text.Encoding.UTF8.GetBytes text
            appendResultOf path oldLength data (text.TrimEnd '\n')
        | Error e -> Error(AppendRejected e)

    /// 追加ファイルを考慮した次ファイル番号。
    let private bumpedNextFileNumberOf (version: Version) (edit: VersionEdit) (next: Version) =
        let highestAdded =
            edit.AddedFiles
            |> List.fold (fun acc f -> max acc f.FileNumber) version.NextFileNumber

        max (highestAdded + 1L) next.NextFileNumber

    /// 追加ファイル番号を反映したVersionを作る。
    let private bumpedVersionOf (version: Version) (edit: VersionEdit) =
        let next = VersionEdit.apply version edit

        { next with
            NextFileNumber = bumpedNextFileNumberOf version edit next
        }

    /// レコードのバイト長。
    let private recordLengthOf (edit: VersionEdit) =
        edit
        |> ManifestCodec.encodeEdit
        |> System.Text.Encoding.UTF8.GetByteCount
        |> int64

    /// MANIFESTの現在のサイズ（無ければ0）。
    let private manifestSizeOf (path: string) =
        protect (fun () ->
            if System.IO.File.Exists path then
                System.IO.FileInfo(path).Length
            else
                0L)

    /// 上書きするCURRENTスロット（古い方、同値ならA）。
    let private currentSlotTargetOf a b =
        match a, b with
        | Some x, Some y ->
            if x <= y then
                ManifestCodec.CurrentSlotA
            else
                ManifestCodec.CurrentSlotB
        | Some _, None -> ManifestCodec.CurrentSlotB
        | None, Some _ -> ManifestCodec.CurrentSlotA
        | None, None -> ManifestCodec.CurrentSlotA

    /// CURRENTのA/Bスロットを更新する。
    /// 現在の有効なスロットのうち古い方（同値ならA）を上書きする。
    /// renameを使わないので、CURRENTの耐久性がrenameに依存しない。
    let private writeCurrentSlots (dir: string) (manifestNumber: ManifestNumber) (sync: IStorageSync) =
        let a = ManifestCodec.readCurrentSlot dir ManifestCodec.CurrentSlotA
        let b = ManifestCodec.readCurrentSlot dir ManifestCodec.CurrentSlotB
        ManifestCodec.writeCurrentSlot dir (currentSlotTargetOf a b) manifestNumber sync

    /// ローテーション先のmanifest番号を返す。
    let private rotatedNumberOf (dir: string) (manifestNumber: ManifestNumber) (bumped: Version) (sync: IStorageSync) =
        result {
            let! nextNumber = nextManifestNumber dir manifestNumber
            do! writeSnapshot dir nextNumber bumped sync
            do! writeCurrentSlots dir nextNumber sync
            return nextNumber
        }

    /// 新しいMANIFESTへスナップショットを書き、CURRENTを切り替える。
    let private rotateAndApply (dir: string) (manifestNumber: ManifestNumber) (bumped: Version) (sync: IStorageSync) =
        match rotatedNumberOf dir manifestNumber bumped sync with
        | Ok nextNumber -> ManifestApplyResult.Applied(bumped, nextNumber)
        | Error e -> ManifestApplyResult.NotApplied e

    /// 追記結果を反映結果へ変換する。
    let private appendOutcomeOf (dir: string) (manifestNumber: ManifestNumber) (bumped: Version) (edit: VersionEdit) =
        match append dir manifestNumber edit with
        | Ok _ -> ManifestApplyResult.Applied(bumped, manifestNumber)
        | Error(AppendRejected e) -> ManifestApplyResult.NotApplied e
        | Error(AppendUncertain e) -> ManifestApplyResult.Unknown e

    /// .VersionEditを反映し、結果を「反映済み / 未反映 / 不明」で返す。
    /// <remarks>
    /// ローテーションが必要な場合は、追記ではなく新しいMANIFESTへVersion全体を書いてCURRENTを切り替える。
    /// CURRENTの切り替えに失敗した場合は旧MANIFESTがそのまま残る。
    /// </remarks>
    let logAndApplyWithSync
        (dir: string)
        (manifestNumber: ManifestNumber)
        (version: Version)
        (edit: VersionEdit)
        (sync: IStorageSync)
        =
        let bumped = bumpedVersionOf version edit
        let recordLength = recordLengthOf edit
        let path = ManifestCodec.manifestPath dir manifestNumber

        match manifestSizeOf path with
        | Ok size when size + recordLength > ManifestCodec.MaxManifestBytes ->
            rotateAndApply dir manifestNumber bumped sync
        | Ok _ -> appendOutcomeOf dir manifestNumber bumped edit
        | Error e -> ManifestApplyResult.NotApplied e
