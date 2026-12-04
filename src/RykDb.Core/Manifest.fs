// ===========================================================================
// Manifest — MANIFESTの追記・ロールバック・ガベージ回収。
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
    /// manifestがこれを超えたら、現在のVersion全体を新しいmanifestへ書き直す。
    [<Literal>]
    let private MaxManifestBytes = 4L * 1024L * 1024L

    /// manifestファイル名の接頭辞。
    [<Literal>]
    let private ManifestPrefix = "MANIFEST-"

    /// MANIFESTのファイル名。
    let private fileName (manifestNumber: ManifestNumber) =
        sprintf "%s%06d" ManifestPrefix manifestNumber

    /// MANIFESTのパス。
    let private manifestPath (dir: string) (manifestNumber: ManifestNumber) =
        System.IO.Path.Combine(dir, fileName manifestNumber)

    /// CURRENTのAスロット。
    [<Literal>]
    let private CurrentSlotA = "CURRENT.A"

    /// CURRENTのBスロット。
    [<Literal>]
    let private CurrentSlotB = "CURRENT.B"

    /// SSTableファイルが残っているか。
    let private hasSstFiles (dir: string) =
        protect (fun () -> System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension).Length > 0)

    /// manifestのファイル名から番号を取り出す。
    let private parseManifestNumber (path: string) =
        let name = System.IO.Path.GetFileName path

        if name.StartsWith(ManifestPrefix, System.StringComparison.Ordinal) then
            match System.Int64.TryParse(name.Substring ManifestPrefix.Length) with
            | true, value -> Some(LanguagePrimitives.Int64WithMeasure<manifestNo> value)
            | _ -> None
        else
            None

    /// CURRENTスロットを読み、内容が正しければmanifest番号を返す。
    /// 壊れたスロットは無視する（もう一方のスロットで復旧する）。
    let private readCurrentSlot (dir: string) (slot: string) =
        protect (fun () ->
            let p = System.IO.Path.Combine(dir, slot)

            if not (System.IO.File.Exists p) then
                None
            else
                let text = System.IO.File.ReadAllText(p).Trim()
                let parts = text.Split([| ' ' |], System.StringSplitOptions.RemoveEmptyEntries)

                if parts.Length <> 2 then
                    None
                else
                    match
                        System.Int64.TryParse(
                            parts.[1],
                            System.Globalization.NumberStyles.HexNumber,
                            System.Globalization.CultureInfo.InvariantCulture
                        )
                    with
                    | false, _ -> None
                    | true, checksum ->
                        let name = parts.[0]

                        if Hashing.checksum (System.Text.Encoding.UTF8.GetBytes name) <> uint32 checksum then
                            None
                        else
                            parseManifestNumber name)
        |> Result.defaultValue None

    /// CURRENTの候補（A/Bスロット）を新しい順に返す。
    /// MANIFESTファイルは、これらが両方失われたときの最終手段としてだけ使う。
    let private readCurrentCandidates (dir: string) =
        [ CurrentSlotA; CurrentSlotB ]
        |> List.choose (fun slot -> readCurrentSlot dir slot |> Option.map (fun mn -> mn, slot))
        |> List.distinctBy fst
        |> List.sortByDescending fst

    /// ディスク上のMANIFESTを新しい順に返す（CURRENTが失われたときの最終手段）。
    let private readManifestCandidates (dir: string) =
        match protect (fun () -> System.IO.Directory.GetFiles(dir, ManifestPrefix + "*")) with
        | Ok files ->
            files
            |> Array.toList
            |> List.choose parseManifestNumber
            |> List.distinct
            |> List.sortDescending
            |> List.map (fun manifestNumber -> manifestNumber, "MANIFEST")
        | Error _ -> []

    /// CURRENTスロットの内容を符号化する（manifest名 + CRC）。
    let private encodeCurrentSlot (manifestNumber: ManifestNumber) =
        let name = fileName manifestNumber
        let checksum = Hashing.checksum (System.Text.Encoding.UTF8.GetBytes name)
        sprintf "%s %08X\n" name checksum

    /// CURRENTスロットを書いてfsyncする。
    let private writeCurrentSlot (dir: string) (slot: string) (manifestNumber: ManifestNumber) =
        protect (fun () ->
            let data = System.Text.Encoding.UTF8.GetBytes(encodeCurrentSlot manifestNumber)

            use fs =
                new System.IO.FileStream(
                    System.IO.Path.Combine(dir, slot),
                    System.IO.FileMode.Create,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.None
                )

            fs.Write(data, 0, data.Length)
            fs.Flush true)

    /// 初期化で両方のスロットを同じmanifest番号にする。
    let private writeCurrentSlotsBoth (dir: string) (manifestNumber: ManifestNumber) =
        writeCurrentSlot dir CurrentSlotA manifestNumber
        >>= fun () -> writeCurrentSlot dir CurrentSlotB manifestNumber

    /// manifestファイルの行を読む。
    let private read (dir: string) (manifestNumber: ManifestNumber) =
        let path = manifestPath dir manifestNumber

        if System.IO.File.Exists path then
            ret (System.IO.File.ReadAllLines path |> Array.toList)
        else
            sprintf "有効な manifest が見つかりません: %s" (fileName manifestNumber)
            |> DbError.corruption
            |> err

    /// base64の1行からVersionEditを復元する（チェックサム検証付き）。
    let private decodeEdit (line: string) =
        try
            let frame = System.Convert.FromBase64String line

            if frame.Length < 4 then
                err (DbError.corruption "manifest のレコードが短すぎます")
            else
                let payload = Array.sub frame 4 (frame.Length - 4)

                if Hashing.checksum payload <> Bytes.readLE32 frame 0 then
                    err (DbError.corruption "manifest のレコードのチェックサム不一致")
                else
                    VersionEdit.decode payload
        with
        | :? System.FormatException as e -> err (sprintf "manifest の base64 が不正: %s" e.Message |> DbError.corruption)
        | e -> err (sprintf "manifest のレコードが不正: %s" e.Message |> DbError.corruption)

    /// manifestの行を順にデコードし、末尾の途中行を検出する。
    [<TailCall>]
    let rec private decodeLines (acc: VersionEdit list) =
        function
        | [] -> ret (List.rev acc, false)
        | line: string :: rest ->
            if line.Trim() = "" then
                decodeLines acc rest
            else
                match decodeEdit line with
                | Ok edits -> decodeLines (List.rev edits @ acc) rest
                | Error _ when rest |> List.forall (fun l -> l.Trim() = "") -> ret (List.rev acc, true)
                | Error e -> err e

    /// manifestを保護して読み、デコード結果と末尾の状態を返す。
    let private readAll (dir: string) (manifestNumber: ManifestNumber) =
        match protect (fun () -> read dir manifestNumber) with
        | Ok(Ok lines) ->
            let hasContent = lines |> List.exists (fun line -> line.Trim() <> "")

            decodeLines [] lines
            |> Result.map (fun (edits, truncated) -> edits, truncated, hasContent)
        | Ok(Error e)
        | Error e -> err e

    /// 編集履歴を先頭から適用し、各時点のVersionを履歴として積む。
    [<TailCall>]
    let rec private applyHistoryLoop (current: Version) (acc: Version list) =
        function
        | [] -> List.rev (current :: acc)
        | edit :: rest -> applyHistoryLoop (VersionEdit.apply current edit) (current :: acc) rest

    /// 編集を先頭から適用し、各編集後のVersionを履歴として返す。
    /// 参照SSTableが欠けた最後の編集を巻き戻すために使う。
    let private applyHistory (edits: VersionEdit list) = applyHistoryLoop Version.Empty [] edits

    /// 条件を満たす最後のVersionとその位置を探す。
    [<TailCall>]
    let rec private lastValidVersionLoop (isValid: Version -> bool) (index: int) (best: (int * Version) option) =
        function
        | [] -> best
        | version :: rest ->
            let best = if isValid version then Some(index, version) else best
            lastValidVersionLoop isValid (index + 1) best rest

    /// 履歴のうち、条件を満たす最後のVersionとその位置を返す。
    let private lastValidVersion (isValid: Version -> bool) (history: Version list) =
        lastValidVersionLoop isValid 0 None history

    /// 復旧候補のVersionが採用できるか（空履歴の扱いを含む）。
    let private acceptable
        (isValid: Version -> bool)
        (hasSsts: bool)
        (hasContent: bool)
        (hasFileEdits: bool)
        (version: Version)
        =
        isValid version
        && (not (List.isEmpty (Version.allFiles version)) || not hasFileEdits)
        && (not (List.isEmpty (Version.allFiles version)) || not hasContent || not hasSsts)

    /// 既存の最大番号より1つ大きいmanifest番号を返す。
    let private nextManifestNumber (dir: string) (current: ManifestNumber) =
        protect (fun () ->
            System.IO.Directory.GetFiles(dir, ManifestPrefix + "*")
            |> Array.choose parseManifestNumber
            |> Array.fold max current
            |> (+) 1L<manifestNo>)

    /// MANIFESTの1レコード。
    /// [checksum:u32LE][VersionEdit本体] のフレームをbase64にして1行にする。
    /// checksumは本体全体のCRC32C（途中の完全な行の破損を検出する）。
    let private encodeEdit (edit: VersionEdit) =
        let payload = VersionEdit.encode edit

        let frame =
            Writer.build [ Writer.uint32LE (Hashing.checksum payload); Writer.writeBytes payload ]

        System.Convert.ToBase64String frame + "\n"

    /// Version全体を新しいmanifestに書き出す（スナップショット）。
    let private writeSnapshot (dir: string) (manifestNumber: ManifestNumber) (version: Version) =
        protect (fun () ->
            let data =
                {
                    AddedFiles = Version.allFiles version
                    DeletedFiles = []
                }
                |> encodeEdit
                |> System.Text.Encoding.UTF8.GetBytes

            use fs =
                new System.IO.FileStream(
                    manifestPath dir manifestNumber,
                    System.IO.FileMode.Create,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.Read
                )

            fs.Write(data, 0, data.Length)
            fs.Flush true)

    /// MANIFEST候補を順に読み、採用できるVersionを返す。
    [<TailCall>]
    let rec private tryCandidates (dir: string) (isValid: Version -> bool) (hasSsts: bool) (lastError: DbError option) =
        function
        | [] ->
            lastError
            |> Option.defaultValue (DbError.corruption "有効な MANIFEST が見つかりません")
            |> err
        | (manifestNumber, _) :: rest ->
            match readAll dir manifestNumber with
            | Error e -> tryCandidates dir isValid hasSsts (Some e) rest
            | Ok(edits, truncated, hasContent) ->
                let history = applyHistory edits

                let hasFileEdits =
                    edits
                    |> List.exists (fun edit ->
                        not (List.isEmpty edit.AddedFiles) || not (List.isEmpty edit.DeletedFiles))

                match lastValidVersion (acceptable isValid hasSsts hasContent hasFileEdits) history with
                | None -> tryCandidates dir isValid hasSsts lastError rest
                | Some(index, version) ->
                    if not truncated && index = history.Length - 1 then
                        ret (version, manifestNumber)
                    else
                        result {
                            let! nextNumber = nextManifestNumber dir manifestNumber
                            let! _ = writeSnapshot dir nextNumber version
                            let! _ = writeCurrentSlotsBoth dir nextNumber
                            return version, nextNumber
                        }

    /// ディレクトリを作る（既にあれば何もしない）。
    let ensureDirectory (dir: string) =
        protect (fun () ->
            if not (System.IO.Directory.Exists dir) then
                System.IO.Directory.CreateDirectory dir |> ignore)

    /// データベースを開く本体。
    /// [isValid] は「参照するSSTableがすべて存在するか」の判定。
    /// MANIFESTの編集履歴を先頭から適用し、条件を満たす最後のVersionを選ぶ。
    /// 現在のVersionが壊れていれば、そのVersionを新しいMANIFESTにスナップショットして復旧する。
    let private openOrCreateCore (dir: string) (isValid: Version -> bool) =
        result {
            let! _ = ensureDirectory dir
            let! hasSsts = hasSstFiles dir
            let candidates = readCurrentCandidates dir
            let fallback = readManifestCandidates dir

            match candidates with
            | [] ->
                if List.isEmpty fallback then
                    if hasSsts then
                        return! err (DbError.corruption "CURRENT が無いのに SSTable が残っています（データ損失の恐れ）")
                    else
                        let manifestNumber = 1L<manifestNo>

                        do!
                            protect (fun () ->
                                use fs =
                                    new System.IO.FileStream(
                                        manifestPath dir manifestNumber,
                                        System.IO.FileMode.Create,
                                        System.IO.FileAccess.Write,
                                        System.IO.FileShare.Read
                                    )

                                fs.Flush true)

                        do! writeCurrentSlotsBoth dir manifestNumber
                        return Version.Empty, manifestNumber
                else
                    return! tryCandidates dir isValid hasSsts None fallback
            | _ ->
                match tryCandidates dir isValid hasSsts None candidates with
                | Ok found -> return found
                | Error e when not (List.isEmpty fallback) ->
                    return! tryCandidates dir isValid hasSsts (Some e) fallback
                | Error e -> return! err e
        }

    /// データベースを開く（新規なら作成する）。
    /// 返り値は (Version, 有効なmanifest番号)。
    let openOrCreate (dir: string) = openOrCreateCore dir (fun _ -> true)

    /// 参照するSSTableの存在を検証して開く（クラッシュ復旧用）。
    let openOrCreateWith (dir: string) (isValid: Version -> bool) = openOrCreateCore dir isValid

    /// デコードした編集をVersionへ順に適用する。
    let private applyAll = List.fold VersionEdit.apply Version.Empty

    /// 残っているMANIFESTが参照するファイル番号の和集合。
    /// まだ削除していないcompaction入力を孤児として退避しないために使う。
    let referencedFileNumbers (dir: string) =
        let manifests =
            match protect (fun () -> System.IO.Directory.GetFiles(dir, ManifestPrefix + "*")) with
            | Ok files -> files |> Array.toList |> List.choose parseManifestNumber
            | Error _ -> []

        manifests
        |> List.fold
            (fun acc manifestNumber ->
                match readAll dir manifestNumber with
                | Ok(edits, _, _) ->
                    let version = applyAll edits

                    Version.allFiles version
                    |> List.fold (fun set f -> Set.add f.FileNumber set) acc
                | Error _ -> acc)
            Set.empty

    /// 全MANIFESTを読み、番号ごとの参照ファイル集合を集める（読めない番号で打ち切る）。
    [<TailCall>]
    let rec private decodeAll (dir: string) (acc: (ManifestNumber * Set<FileNumber>) list) =
        function
        | [] -> Some(List.rev acc)
        | manifestNumber :: rest ->
            match readAll dir manifestNumber with
            | Error _ -> None
            | Ok(edits, _, _) ->
                let version = applyAll edits
                let files = Version.allFiles version |> List.map _.FileNumber |> Set.ofList
                decodeAll dir ((manifestNumber, files) :: acc) rest

    /// 述語に合うMANIFESTが参照するファイル集合の和を返す。
    let private filesOf (predicate: 'a * Set<'b> -> bool) =
        List.filter predicate
        >> List.fold (fun acc (_, files) -> Set.union acc files) Set.empty

    /// 古いMANIFESTと、そのMANIFESTだけが参照しているSSTableを削除する。
    /// [activeManifestNumber] は必ず保持する。
    /// どのMANIFESTか読めないときは、ファイルを消さずに何もしない。
    /// どのMANIFESTからも参照されないSSTable（真の孤児）は削除せず、
    /// 呼び出し側の検疫（`.orphans/`）に任せる。
    let collectGarbage (dir: string) (activeManifestNumber: ManifestNumber) (keepCount: int) =
        let sorted =
            match protect (fun () -> System.IO.Directory.GetFiles(dir, ManifestPrefix + "*")) with
            | Ok files -> files |> Array.toList |> List.choose parseManifestNumber
            | Error _ -> []
            |> List.sortDescending

        match decodeAll dir [] sorted with
        | None -> ()
        | Some entries ->
            let keptSet =
                sorted
                |> List.indexed
                |> List.filter (fun (index, manifestNumber) ->
                    index < keepCount || manifestNumber = activeManifestNumber)
                |> List.map snd
                |> Set.ofList

            let keptFiles =
                filesOf (fun (manifestNumber, _) -> Set.contains manifestNumber keptSet) entries

            let droppedFiles =
                filesOf (fun (manifestNumber, _) -> not (Set.contains manifestNumber keptSet)) entries

            entries
            |> List.map fst
            |> List.filter (fun manifestNumber -> not (Set.contains manifestNumber keptSet))
            |> List.iter (fun manifestNumber ->
                protect (fun () ->
                    let path = manifestPath dir manifestNumber

                    if System.IO.File.Exists path then
                        System.IO.File.Delete path)
                |> ignore)

            Set.difference droppedFiles keptFiles
            |> Set.iter (fun fileNumber ->
                protect (fun () ->
                    let path = FileMetaData.path dir fileNumber

                    if System.IO.File.Exists path then
                        System.IO.File.Delete path)
                |> ignore)

    /// CURRENTのA/Bスロットを更新する。
    /// 現在の有効なスロットのうち古い方（同値ならA）を上書きする。
    /// renameを使わないので、CURRENTの耐久性がrenameに依存しない。
    let private writeCurrentSlots (dir: string) (manifestNumber: ManifestNumber) =
        let a = readCurrentSlot dir CurrentSlotA
        let b = readCurrentSlot dir CurrentSlotB

        let target =
            match a, b with
            | Some x, Some y -> if x <= y then CurrentSlotA else CurrentSlotB
            | Some _, None -> CurrentSlotB
            | None, Some _ -> CurrentSlotA
            | None, None -> CurrentSlotA

        writeCurrentSlot dir target manifestNumber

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

    /// 追記前の有効な長さを求め、必要なら途中の行を切り詰める。
    let private readOldLength (path: string) =
        use fs =
            new System.IO.FileStream(
                path,
                System.IO.FileMode.Open,
                System.IO.FileAccess.ReadWrite,
                System.IO.FileShare.Read
            )

        let oldLength =
            if fs.Length = 0L then
                0L
            else
                fs.Position <- fs.Length - 1L

                if fs.ReadByte() = int '\n' then
                    fs.Length
                else
                    lastNewline fs (fs.Length - 1L)

        if fs.Length <> oldLength then
            fs.SetLength oldLength
            fs.Flush true

        oldLength

    /// 追記前の長さと内容から、レコードが実際に書き込まれたかを判定する。
    let private recordWasWritten (path: string) (oldLength: int64) (data: byte array) (expectedLine: string) =
        match
            protect (fun () ->
                System.IO.FileInfo(path).Length = oldLength + int64 data.Length
                && System.IO.File.ReadAllLines path |> Array.tryLast = Some expectedLine)
        with
        | Ok written -> written
        | Error _ -> false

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

    /// MANIFESTに1レコード追記する。
    /// <remarks>
    /// 末尾が改行で終わっていなければ、前回の書き込みが途中で失敗したとみなして
    /// 最後の完全な行まで切り詰めてから追記する。
    /// 書き込み中に失敗した場合は、追記前の長さまで戻す。
    /// それにも失敗した場合だけ `AppendUncertain` を返す。
    /// </remarks>
    let private append (dir: string) (manifestNumber: ManifestNumber) (edit: VersionEdit) =
        let path = manifestPath dir manifestNumber

        let oldLength =
            protect (fun () -> System.IO.File.Exists path)
            >>= fun exists ->
                if exists then
                    protect (fun () -> readOldLength path)
                else
                    sprintf "MANIFEST が見つかりません: %s" (fileName manifestNumber)
                    |> DbError.corruption
                    |> err

        match oldLength with
        | Error e -> Error(AppendRejected e)
        | Ok oldLength ->
            let text = encodeEdit edit
            let data = System.Text.Encoding.UTF8.GetBytes text
            let expectedLine = text.TrimEnd '\n'

            match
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
            with
            | Ok() -> Ok(oldLength + int64 data.Length)
            | Error _ when recordWasWritten path oldLength data expectedLine -> Ok(oldLength + int64 data.Length)
            | Error e ->
                match rollback path oldLength with
                | Ok() -> Error(AppendRejected e)
                | Error _ -> Error(AppendUncertain e)

    /// .VersionEditを反映し、結果を「反映済み / 未反映 / 不明」で返す。
    /// <remarks>
    /// ローテーションが必要な場合は、追記ではなく新しいMANIFESTへVersion全体を書いてCURRENTを切り替える。
    /// CURRENTの切り替えに失敗した場合は旧MANIFESTがそのまま残る。
    /// </remarks>
    let logAndApplyWithOutcome (dir: string) (manifestNumber: ManifestNumber) (version: Version) (edit: VersionEdit) =
        let seed = version.NextFileNumber

        let highestAdded =
            edit.AddedFiles |> List.fold (fun acc f -> max acc f.FileNumber) seed

        let used = highestAdded + 1L
        let next = VersionEdit.apply version edit
        let current = next.NextFileNumber

        let bumped =
            if used > current then
                { next with NextFileNumber = used }
            else
                next

        let recordLength =
            encodeEdit edit |> System.Text.Encoding.UTF8.GetByteCount |> int64

        let path = manifestPath dir manifestNumber

        match
            protect (fun () ->
                if System.IO.File.Exists path then
                    System.IO.FileInfo(path).Length
                else
                    0L)
        with
        | Error e -> ManifestApplyResult.NotApplied e
        | Ok size when size + recordLength > MaxManifestBytes ->
            match nextManifestNumber dir manifestNumber with
            | Error e -> ManifestApplyResult.NotApplied e
            | Ok nextNumber ->
                match writeSnapshot dir nextNumber bumped with
                | Error e -> ManifestApplyResult.NotApplied e
                | Ok() ->
                    match writeCurrentSlots dir nextNumber with
                    | Error e -> ManifestApplyResult.NotApplied e
                    | Ok() -> ManifestApplyResult.Applied(bumped, nextNumber)
        | Ok _ ->
            match append dir manifestNumber edit with
            | Ok _ -> ManifestApplyResult.Applied(bumped, manifestNumber)
            | Error(AppendRejected e) -> ManifestApplyResult.NotApplied e
            | Error(AppendUncertain e) -> ManifestApplyResult.Unknown e

    /// .VersionEditを反映する。
    /// <remarks>
    /// 戻り値の `Ok` は「MANIFESTに反映済み」、`Error` は「反映されていないか不明」を表す。
    /// 不明と未反映を区別する必要がある呼び出し側は `logAndApplyWithOutcome` を使う。
    /// </remarks>
    let logAndApply (dir: string) (manifestNumber: ManifestNumber) (version: Version) (edit: VersionEdit) =
        match logAndApplyWithOutcome dir manifestNumber version edit with
        | ManifestApplyResult.Applied(version, manifestNumber) -> Ok(version, manifestNumber)
        | ManifestApplyResult.NotApplied e
        | ManifestApplyResult.Unknown e -> Error e
