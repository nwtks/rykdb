// ===========================================================================
// ManifestSnapshot — MANIFESTファイルの新規作成・スナップショット書き出し・CURRENT切り替え。
// 依存: ManifestCodec / FileMetaData / Version / VersionEdit
// ===========================================================================

namespace RykDb.Core

module internal ManifestSnapshot =
    /// ディレクトリを作る（既にあれば何もしない）。
    let ensureDirectory (dir: string) =
        protect (fun () ->
            if not (System.IO.Directory.Exists dir) then
                System.IO.Directory.CreateDirectory dir |> ignore)

    /// SSTableファイルが残っているか。
    let hasSstFiles (dir: string) =
        protect (fun () -> System.IO.Directory.GetFiles(dir, "*" + FileMetaData.SstExtension).Length > 0)

    /// 既存の最大番号より1つ大きいmanifest番号を返す。
    let nextManifestNumber (dir: string) (current: ManifestNumber) =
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
    let createInitialManifest (dir: string) (sync: IStorageSync) =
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
    let writeSnapshot (dir: string) (manifestNumber: ManifestNumber) (version: Version) (sync: IStorageSync) =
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
    let writeCurrentSlots (dir: string) (manifestNumber: ManifestNumber) (sync: IStorageSync) =
        let a = ManifestCodec.readCurrentSlot dir ManifestCodec.CurrentSlotA
        let b = ManifestCodec.readCurrentSlot dir ManifestCodec.CurrentSlotB
        ManifestCodec.writeCurrentSlot dir (currentSlotTargetOf a b) manifestNumber sync
