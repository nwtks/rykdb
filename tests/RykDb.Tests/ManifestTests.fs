// ===========================================================================
// Manifest.fs（MANIFEST追記・ロールバック・ローテーション）
// ===========================================================================

module RykDb.ManifestTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// openVerifiedWithSync が参照SSTableの存在を要求するため、追加ファイルのダミーを作る。
let private touchFiles (dir: string) (edit: VersionEdit) =
    edit.AddedFiles
    |> List.iter (fun f ->
        let path = FileMetaData.path dir f.FileNumber

        if not (System.IO.File.Exists path) then
            System.IO.File.WriteAllBytes(path, [| 0uy |]))

/// logAndApplyして新しいVersionを返す（失敗はテストを落とす）。
let private applyEdit (dir: string) (manifestNumber: ManifestNumber) (version: Version) (edit: VersionEdit) =
    match Manifest.logAndApplyWithSync dir manifestNumber version edit (BclStorageSync.Instance :> IStorageSync) with
    | ManifestApplyResult.Applied(next, _) ->
        touchFiles dir edit
        next
    | ManifestApplyResult.NotApplied e
    | ManifestApplyResult.Unknown e ->
        Assert.Fail(DbError.toDisplayString e)
        version

[<Fact>]
let ``Manifest: 変更を反映して再オープンしても復元できる`` () =
    withDir "manifest-reopen" (fun dir ->
        let v0, manifestNumber =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let v1 = applyEdit dir manifestNumber v0 (VersionEdit.addFile (fmd 1L 0 100 199))
        let v2 = applyEdit dir manifestNumber v1 (VersionEdit.addFile (fmd 2L 1 100 199))

        let v3 =
            applyEdit
                dir
                manifestNumber
                v2
                {
                    AddedFiles = []
                    DeletedFiles = [ fmd 1L 0 100 199 ]
                }
        // v2はまだL0にfile1がある。v3で削除されている
        Assert.Equal<int array>([| 1; 1; 0; 0; 0; 0; 0 |], levelCounts v2)
        Assert.Equal<int array>([| 0; 1; 0; 0; 0; 0; 0 |], levelCounts v3)

        // 再オープンで同じVersionに戻る
        let reopened, manifestNumber2 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<ManifestNumber>(manifestNumber, manifestNumber2)
        Assert.Equal<int array>([| 0; 1; 0; 0; 0; 0; 0 |], levelCounts reopened)
        // 復元されたファイルの番号とキー範囲も一致する
        let restored = (Version.filesAt 1 reopened).[0]
        Assert.Equal(2L, restored.FileNumber)

        Assert.Equal<string>(
            System.Text.Encoding.UTF8.GetString (fmd 2L 1 100 199).Smallest,
            System.Text.Encoding.UTF8.GetString restored.Smallest
        ))

[<Fact>]
let ``Manifest: 末尾の書きかけを修復した後に追記できる`` () =
    withDir "manifest-repair-tail" (fun dir ->
        let v0, mn0 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let _ = applyEdit dir mn0 v0 (VersionEdit.addFile (fmd 1L 0 100 199))
        System.IO.File.AppendAllText(System.IO.Path.Combine(dir, "MANIFEST-000001"), "!!!not-base64!!!\n")

        // 末尾の書きかけを検出したら、復元できたVersionを新しいMANIFESTに移す。
        let v1, mn1 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.NotEqual<ManifestNumber>(mn0, mn1)
        Assert.Equal<int>(1, Version.allFiles v1 |> List.length)

        // 修復後のMANIFESTに追記しても、次の再オープンで両方の編集が残る。
        let _ = applyEdit dir mn1 v1 (VersionEdit.addFile (fmd 2L 0 200 299))

        let v2, _ =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<int array>([| 2; 0; 0; 0; 0; 0; 0 |], levelCounts v2))

[<Fact>]
let ``Manifest: ローテーション失敗時は旧MANIFESTに編集を残さない`` () =
    withDir "manifest-rotation-failure" (fun dir ->
        let v0, mn0 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let big = Array.create (5 * 1024 * 1024) 1uy

        let file =
            { FileMetaData.Zero with
                FileNumber = 1L
                Level = 0
                Smallest = big
                Largest = big
                EntryCount = 1L
                Size = 1L
                MaxSeqNo = 1UL
                ReadInfo = None
            }

        // 次のmanifest番号をディレクトリで塞ぎ、スナップショット書き込みを失敗させる。
        System.IO.Directory.CreateDirectory(System.IO.Path.Combine(dir, "MANIFEST-000002"))
        |> ignore

        match
            Manifest.logAndApplyWithSync
                dir
                mn0
                v0
                (VersionEdit.addFile file)
                (BclStorageSync.Instance :> IStorageSync)
        with
        | ManifestApplyResult.NotApplied _ -> ()
        | other -> failActual "ローテーション失敗は NotApplied であるべき" other

        // NotAppliedは「編集が反映されていない」ことを意味する。旧MANIFESTはそのまま開ける。
        let v1, mn1 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<ManifestNumber>(mn0, mn1)
        Assert.Empty(Version.allFiles v1)

        System.IO.Directory.Delete(System.IO.Path.Combine(dir, "MANIFEST-000002"))

        let mn2 =
            match
                Manifest.logAndApplyWithSync
                    dir
                    mn1
                    v1
                    (VersionEdit.addFile file)
                    (BclStorageSync.Instance :> IStorageSync)
            with
            | ManifestApplyResult.Applied(_, mn2) -> mn2
            | _ -> failwith "unexpected"

        Assert.NotEqual<ManifestNumber>(mn1, mn2)

        touchFiles dir (VersionEdit.addFile file)

        let v3, _ =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<int>(1, Version.allFiles v3 |> List.length))

[<Fact>]
let ``Manifest.logAndApplyWithSync: 通常の追記はAppliedを返す`` () =
    withDir "manifest-outcome-applied" (fun dir ->
        let v0, mn0 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        match
            Manifest.logAndApplyWithSync
                dir
                mn0
                v0
                (VersionEdit.addFile (fmd 1L 0 100 199))
                (BclStorageSync.Instance :> IStorageSync)
        with
        | ManifestApplyResult.Applied(v1, mn1) ->
            Assert.Equal<ManifestNumber>(mn0, mn1)
            Assert.Equal<int>(1, Version.allFiles v1 |> List.length)
        | other -> failActual "通常の追記は Applied であるべき" other)

[<Fact>]
let ``Manifest.logAndApplyWithSync: 追記を戻せない場合はUnknown`` () =
    if not (System.OperatingSystem.IsLinux()) then
        ()
    else
        withDir "manifest-unknown" (fun dir ->
            let v0, mn0 =
                ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

            let path = System.IO.Path.Combine(dir, "MANIFEST-000001")
            System.IO.File.Delete path
            System.IO.File.CreateSymbolicLink(path, "/dev/full") |> ignore

            match
                Manifest.logAndApplyWithSync
                    dir
                    mn0
                    v0
                    (VersionEdit.addFile (fmd 1L 0 100 199))
                    (BclStorageSync.Instance :> IStorageSync)
            with
            | ManifestApplyResult.Unknown _ -> ()
            | other -> failActual "追記もロールバックも失敗したら Unknown であるべき" other)

[<Fact>]
let ``Manifest: NextFileNumberは追加したファイル番号より必ず大きくなる`` () =
    withDir "manifest-next" (fun dir ->
        let v0, mn =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal(1L, v0.NextFileNumber)

        let v1 = applyEdit dir mn v0 (VersionEdit.addFile (fmd 5L 0 0 9))
        Assert.Equal(6L, v1.NextFileNumber)

        // 小さい番号の追加で巻き戻らない（次のflushが既存SSTableを上書きしないため）
        let v2 = applyEdit dir mn v1 (VersionEdit.addFile (fmd 2L 2 0 9))
        Assert.True(v2.NextFileNumber >= v1.NextFileNumber, sprintf "NextFileNumber が巻き戻った: %d" v2.NextFileNumber)

        // 大きい番号を追加したらその次まで進む
        let v3 = applyEdit dir mn v2 (VersionEdit.addFile (fmd 9L 3 0 9))
        Assert.Equal(10L, v3.NextFileNumber))

[<Fact>]
let ``Manifest: 大きくなったmanifestはスナップショットへローテーションする`` () =
    withDir "manifest-rotate" (fun dir ->
        let v0, mn0 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        // 1レコードで4MiBを超える編集を作る。
        let big = Array.create (5 * 1024 * 1024) 1uy

        let file =
            { FileMetaData.Zero with
                FileNumber = 1L
                Level = 0
                Smallest = big
                Largest = big
                EntryCount = 1L
                Size = 1L
                MaxSeqNo = 1UL
                ReadInfo = None
            }

        let mn1 =
            match
                Manifest.logAndApplyWithSync
                    dir
                    mn0
                    v0
                    (VersionEdit.addFile file)
                    (BclStorageSync.Instance :> IStorageSync)
            with
            | ManifestApplyResult.Applied(_, mn1) -> mn1
            | _ -> failwith "unexpected"

        Assert.NotEqual<ManifestNumber>(mn0, mn1)

        // 新しいmanifestをCURRENTが指し、Version全体が復元できる。
        touchFiles dir (VersionEdit.addFile file)

        let v2, mn2 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<ManifestNumber>(mn1, mn2)
        Assert.Equal<int>(1, Version.allFiles v2 |> List.length))

[<Fact>]
let ``Manifest: NextFileNumberがInt64.MaxValueのとき負に回り込まない`` () =
    withDir "manifest-next-max" (fun dir ->
        let _, mn =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let v =
            { Version.Empty with
                NextFileNumber = System.Int64.MaxValue
            }
        // used = MaxValue + 1は負になるため、据え置き（else側）になる
        let next = applyEdit dir mn v (VersionEdit.addFile (fmd 1L 0 0 9))
        Assert.Equal<int64>(System.Int64.MaxValue, next.NextFileNumber))

[<Fact>]
let ``Manifest: ランダムなVersionEditを追記して再オープンしても同じファイル集合`` () =
    withDir "manifest-roundtrip-random" (fun dir ->
        let v0, mn0 =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let random = System.Random 20261115
        let mutable v = v0
        let mutable mn = mn0
        let mutable expected = []

        for _ in 1..50 do
            let lo = random.Next 1000
            let f = fmd v.NextFileNumber (random.Next Levels.Count) lo (lo + random.Next 100)
            v <- applyEdit dir mn v (VersionEdit.addFile f)
            expected <- f :: expected

        let v2, _ =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let numbersOf (files: FileMetaData list) =
            files |> List.map _.FileNumber |> List.sort

        Assert.Equal<int64 list>(numbersOf expected, numbersOf (Version.allFiles v2)))

[<Fact>]
let ``Manifest: 改行なしの書きかけ末尾へ追記すると完全な行まで切り詰める`` () =
    withDir "manifest-torn-append" (fun dir ->
        let v0, mn =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let v1 = applyEdit dir mn v0 (VersionEdit.addFile (fmd 1L 0 100 199))
        let path = System.IO.Path.Combine(dir, "MANIFEST-000001")
        // 書き込みが途中で切れた末尾（改行なし）を模擬する。
        System.IO.File.AppendAllText(path, "PARTIAL-WRITE-WITHOUT-NEWLINE")

        // appendは不完全な末尾を切り詰めてから追記する。
        let v2 = applyEdit dir mn v1 (VersionEdit.addFile (fmd 2L 0 200 299))
        Assert.Equal<int array>([| 2; 0; 0; 0; 0; 0; 0 |], levelCounts v2)
        let text = System.IO.File.ReadAllText path
        Assert.DoesNotContain("PARTIAL-WRITE-WITHOUT-NEWLINE", text)

        let reopened, _ =
            ok (ManifestOpen.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<int array>([| 2; 0; 0; 0; 0; 0; 0 |], levelCounts reopened))
