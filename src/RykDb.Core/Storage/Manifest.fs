// ===========================================================================
// Manifest — MANIFESTの追記・ロールバック・ローテーション。
// 依存: DbError / ManifestCodec / ManifestSnapshot / Version / VersionEdit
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

    /// ローテーション先のmanifest番号を返す。
    let private rotatedNumberOf (dir: string) (manifestNumber: ManifestNumber) (bumped: Version) (sync: IStorageSync) =
        result {
            let! nextNumber = ManifestSnapshot.nextManifestNumber dir manifestNumber
            do! ManifestSnapshot.writeSnapshot dir nextNumber bumped sync
            do! ManifestSnapshot.writeCurrentSlots dir nextNumber sync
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
