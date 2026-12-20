// ===========================================================================
// ManifestCodec — MANIFESTレコードとCURRENTスロットの符号化・読み書き。
// 依存: Bytes / DbError / FileNames / Hashing / VersionEdit / Writer
// ===========================================================================

namespace RykDb.Core

module internal ManifestCodec =
    /// manifestがこれを超えたら、現在のVersion全体を新しいmanifestへ書き直す。
    [<Literal>]
    let MaxManifestBytes = 4L * 1024L * 1024L

    /// manifestファイル名の接頭辞。
    [<Literal>]
    let private ManifestPrefix = "MANIFEST-"

    /// CURRENTのAスロット。
    [<Literal>]
    let CurrentSlotA = "CURRENT.A"

    /// CURRENTのBスロット。
    [<Literal>]
    let CurrentSlotB = "CURRENT.B"

    /// MANIFESTのファイル名。
    let fileName (manifestNumber: ManifestNumber) =
        ManifestPrefix + FileNames.numbered (int64 manifestNumber)

    /// MANIFESTのパス。
    let manifestPath (dir: string) (manifestNumber: ManifestNumber) =
        System.IO.Path.Combine(dir, fileName manifestNumber)

    /// manifestのファイル名から番号を取り出す。
    let private parseManifestNumber (path: string) =
        let name = System.IO.Path.GetFileName path

        if name.StartsWith(ManifestPrefix, System.StringComparison.Ordinal) then
            match System.Int64.TryParse(name.Substring ManifestPrefix.Length) with
            | true, value -> Some(LanguagePrimitives.Int64WithMeasure<manifestNo> value)
            | _ -> None
        else
            None

    /// CURRENTスロットの内容を符号化する（manifest名 + CRC）。
    let private encodeCurrentSlot (manifestNumber: ManifestNumber) =
        let name = fileName manifestNumber
        let checksum = Hashing.checksum (System.Text.Encoding.UTF8.GetBytes name)
        sprintf "%s %08X\n" name checksum

    /// CURRENTスロットを書いてfsyncし、ディレクトリも同期する。
    let writeCurrentSlot (dir: string) (slot: string) (manifestNumber: ManifestNumber) (sync: IStorageSync) =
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
        >>= fun () -> sync.SyncDirectory dir

    /// 初期化で両方のスロットを同じmanifest番号にする。
    let writeCurrentSlotsBoth (dir: string) (manifestNumber: ManifestNumber) (sync: IStorageSync) =
        writeCurrentSlot dir CurrentSlotA manifestNumber sync
        >>= fun () -> writeCurrentSlot dir CurrentSlotB manifestNumber sync

    /// base64フレームからペイロードを取り出す（長さとチェックサムを検証）。
    let private payloadOfFrame (frame: byte array) =
        if frame.Length < 4 then
            DbError.corruption "manifestのレコードが短すぎます" |> err
        else
            let payload = Array.sub frame 4 (frame.Length - 4)

            if Hashing.checksum payload <> Bytes.readLE32 frame 0 then
                DbError.corruption "manifestのレコードのチェックサム不一致" |> err
            else
                ret payload

    /// base64の1行からVersionEditを復元する（チェックサム検証付き）。
    let private decodeEdit (line: string) =
        try
            System.Convert.FromBase64String line |> payloadOfFrame >>= VersionEdit.decode
        with
        | :? System.FormatException as e -> sprintf "manifestのbase64が不正: %s" e.Message |> DbError.corruption |> err
        | e -> sprintf "manifestのレコードが不正: %s" e.Message |> DbError.corruption |> err

    /// 空行（空白だけの行）か。
    let private isBlankLine (line: string) = line.Trim() = ""

    /// 残りがすべて空行か。
    let private onlyBlankLinesAfter = List.forall isBlankLine

    /// manifestの行を順にデコードし、末尾の途中行を検出する。
    [<TailCall>]
    let rec private decodeLines (acc: VersionEdit list) =
        function
        | [] -> ret (List.rev acc, false)
        | line: string :: rest ->
            if isBlankLine line then
                decodeLines acc rest
            else
                match decodeEdit line with
                | Ok edits -> decodeLines (List.rev edits @ acc) rest
                | Error _ when onlyBlankLinesAfter rest -> ret (List.rev acc, true)
                | Error e -> err e

    /// 空でない行があるか。
    let private hasContentOf = List.exists (not << isBlankLine)

    /// manifestファイルの行を読む。
    let private read (dir: string) (manifestNumber: ManifestNumber) =
        let path = manifestPath dir manifestNumber

        if System.IO.File.Exists path then
            ret (System.IO.File.ReadAllLines path |> Array.toList)
        else
            sprintf "有効なmanifestが見つかりません: %s" (fileName manifestNumber)
            |> DbError.corruption
            |> err

    /// manifestを保護して読み、デコード結果と末尾の状態を返す。
    let readAll (dir: string) (manifestNumber: ManifestNumber) =
        protect (fun () -> read dir manifestNumber)
        >>= id
        >>= function
            | lines ->
                decodeLines [] lines
                |> Result.map (fun (edits, truncated) -> edits, truncated, hasContentOf lines)

    /// MANIFESTの1レコード。
    /// [checksum:u32LE][VersionEdit本体] のフレームをbase64にして1行にする。
    /// checksumは本体全体のCRC32C（途中の完全な行の破損を検出する）。
    let encodeEdit (edit: VersionEdit) =
        let payload = VersionEdit.encode edit

        let frame =
            Writer.build [ Writer.uint32LE (Hashing.checksum payload); Writer.writeBytes payload ]

        System.Convert.ToBase64String frame + "\n"

    /// ディスク上のMANIFEST番号を新しい順に返す。
    let manifestNumbersOf (dir: string) =
        match protect (fun () -> System.IO.Directory.GetFiles(dir, ManifestPrefix + "*")) with
        | Ok files ->
            files
            |> Array.toList
            |> List.choose parseManifestNumber
            |> List.distinct
            |> List.sortDescending
        | Error _ -> []

    /// CURRENTスロットのチェックサムを読む。
    let private slotChecksumOf (text: string) =
        match
            System.Int64.TryParse(
                text,
                System.Globalization.NumberStyles.HexNumber,
                System.Globalization.CultureInfo.InvariantCulture
            )
        with
        | true, checksum -> Some(uint32 checksum)
        | false, _ -> None

    /// 名前とチェックサムが一致すればmanifest番号を返す。
    let private checkedManifestNumberOf (name: string) (checksum: uint32) =
        if Hashing.checksum (System.Text.Encoding.UTF8.GetBytes name) <> checksum then
            None
        else
            parseManifestNumber name

    /// CURRENTスロットの本文からmanifest番号を取り出す（不正ならNone）。
    let private parseCurrentSlotText (text: string) =
        let parts = text.Split([| ' ' |], System.StringSplitOptions.RemoveEmptyEntries)

        if parts.Length <> 2 then
            None
        else
            slotChecksumOf parts.[1] |> Option.bind (checkedManifestNumberOf parts.[0])

    /// CURRENTスロットを読み、内容が正しければmanifest番号を返す。
    /// 壊れたスロットは無視する（もう一方のスロットで復旧する）。
    let readCurrentSlot (dir: string) (slot: string) =
        protect (fun () ->
            let p = System.IO.Path.Combine(dir, slot)

            if System.IO.File.Exists p then
                parseCurrentSlotText (System.IO.File.ReadAllText(p).Trim())
            else
                None)
        |> Result.defaultValue None

    /// CURRENTの候補（A/Bスロット）を新しい順に返す。
    /// MANIFESTファイルは、これらが両方失われたときの最終手段としてだけ使う。
    let readCurrentCandidates (dir: string) =
        [ CurrentSlotA; CurrentSlotB ]
        |> List.choose (fun slot -> readCurrentSlot dir slot |> Option.map (fun mn -> mn, slot))
        |> List.distinctBy fst
        |> List.sortByDescending fst

    /// ディスク上のMANIFESTを新しい順に返す（CURRENTが失われたときの最終手段）。
    let readManifestCandidates (dir: string) =
        manifestNumbersOf dir
        |> List.map (fun manifestNumber -> manifestNumber, "MANIFEST")
