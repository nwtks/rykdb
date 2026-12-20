// ===========================================================================
// Manifest.fs（MANIFEST追記・復旧・ガベージ回収）
// ===========================================================================

// ===========================================================================
// VersionSet.fs（レベル構成・VersionEdit）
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

/// CURRENT.A / CURRENT.Bスロットを書く（テスト用）。
let private writeCurrentSlot (dir: string) (slot: string) (manifestNumber: ManifestNumber) =
    let name = sprintf "MANIFEST-%06d" manifestNumber
    let checksum = Hashing.checksum (System.Text.Encoding.UTF8.GetBytes name)

    System.IO.File.WriteAllText(System.IO.Path.Combine(dir, slot), sprintf "%s %08X\n" name checksum)

[<Fact>]
let ``Manifest: 新規作成はMANIFEST番号1と空のVersionを返す`` () =
    withDir "manifest-new" (fun dir ->
        let version, manifestNumber =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<ManifestNumber>(1L<manifestNo>, manifestNumber)
        Assert.Equal<int array>([| 0; 0; 0; 0; 0; 0; 0 |], levelCounts version))

[<Fact>]
let ``Manifest: 変更を反映して再オープンしても復元できる`` () =
    withDir "manifest-reopen" (fun dir ->
        let v0, manifestNumber =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
let ``Manifest: 同じCURRENTをもう一度開いても状態は変わらない`` () =
    withDir "manifest-idempotent" (fun dir ->
        let v0, mn0 =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Empty(Version.allFiles v0)

        // 2回目のopenOrCreateは新しいmanifestを作らず同じ番号を指す
        let v1, mn1 =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal(mn0, mn1)
        Assert.Empty(Version.allFiles v1)
        Assert.Equal<int array>(levelCounts v0, levelCounts v1))

[<Fact>]
let ``Manifest: 末尾の書きかけレコードは読み飛ばす`` () =
    withDir "manifest-bad-record" (fun dir ->
        let v0, mn =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let _ = applyEdit dir mn v0 (VersionEdit.addFile (fmd 1L 0 100 199))
        // 末尾に不正なbase64を追記する（クラッシュで書きかけになった追記を模擬）
        System.IO.File.AppendAllText(System.IO.Path.Combine(dir, "MANIFEST-000001"), "!!!not-base64!!!\n")

        // 末尾だけなので読み飛ばし、1件目までの状態が残る
        let reopened, _ =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<int array>([| 1; 0; 0; 0; 0; 0; 0 |], levelCounts reopened))

[<Fact>]
let ``Manifest: 末尾の書きかけを修復した後に追記できる`` () =
    withDir "manifest-repair-tail" (fun dir ->
        let v0, mn0 =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let _ = applyEdit dir mn0 v0 (VersionEdit.addFile (fmd 1L 0 100 199))
        System.IO.File.AppendAllText(System.IO.Path.Combine(dir, "MANIFEST-000001"), "!!!not-base64!!!\n")

        // 末尾の書きかけを検出したら、復元できたVersionを新しいMANIFESTに移す。
        let v1, mn1 =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.NotEqual<ManifestNumber>(mn0, mn1)
        Assert.Equal<int>(1, Version.allFiles v1 |> List.length)

        // 修復後のMANIFESTに追記しても、次の再オープンで両方の編集が残る。
        let _ = applyEdit dir mn1 v1 (VersionEdit.addFile (fmd 2L 0 200 299))

        let v2, _ =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<int array>([| 2; 0; 0; 0; 0; 0; 0 |], levelCounts v2))

[<Fact>]
let ``Manifest: ローテーション失敗時は旧MANIFESTに編集を残さない`` () =
    withDir "manifest-rotation-failure" (fun dir ->
        let v0, mn0 =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<int>(1, Version.allFiles v3 |> List.length))

[<Fact>]
let ``Manifest.logAndApplyWithSync: 通常の追記はAppliedを返す`` () =
    withDir "manifest-outcome-applied" (fun dir ->
        let v0, mn0 =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
                ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
let ``Manifest: 途中の壊れたレコードはCorruptionError`` () =
    withDir "manifest-mid-corrupt" (fun dir ->
        let v0, mn =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let _ = applyEdit dir mn v0 (VersionEdit.addFile (fmd 1L 0 100 199))
        let _ = applyEdit dir mn v0 (VersionEdit.addFile (fmd 2L 0 100 199))

        // 有効な2行の間に壊れた行を挿入する（bit rotを模擬）
        let path = System.IO.Path.Combine(dir, "MANIFEST-000001")
        let lines = System.IO.File.ReadAllLines path
        System.IO.File.WriteAllLines(path, Array.append [| lines.[0]; "!!!not-base64!!!" |] lines.[1..])

        expectErrorKind
            ErrorKind.CorruptionError
            "途中の破損は黙って捨てない"
            (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync)))

[<Fact>]
let ``Manifest: 途中のレコードのチェックサム不一致はCorruptionError`` () =
    withDir "manifest-mid-checksum" (fun dir ->
        let v0, mn =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let _ = applyEdit dir mn v0 (VersionEdit.addFile (fmd 1L 0 100 199))
        let _ = applyEdit dir mn v0 (VersionEdit.addFile (fmd 2L 0 100 199))

        // base64としては正しいまま中身を1バイト壊す（bit rotを模擬）。
        // チェックサムが無いとVersionEditとして偶然デコードされ得る破損。
        let path = System.IO.Path.Combine(dir, "MANIFEST-000001")
        let lines = System.IO.File.ReadAllLines path
        let bytes = System.Convert.FromBase64String lines.[0]
        bytes.[bytes.Length - 1] <- bytes.[bytes.Length - 1] ^^^ 0xFFuy
        lines.[0] <- System.Convert.ToBase64String bytes
        System.IO.File.WriteAllLines(path, lines)

        expectErrorKind
            ErrorKind.CorruptionError
            "チェックサムで途中の破損を検出する"
            (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync)))

[<Fact>]
let ``Manifest: 空行は読み飛ばす`` () =
    withDir "manifest-blank-line" (fun dir ->
        let v0, mn =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let _ = applyEdit dir mn v0 (VersionEdit.addFile (fmd 1L 0 100 199))
        // 末尾に空行を挟んでも再オープンできる
        System.IO.File.AppendAllText(System.IO.Path.Combine(dir, "MANIFEST-000001"), "\n")

        let reopened, _ =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<int array>([| 1; 0; 0; 0; 0; 0; 0 |], levelCounts reopened))

[<Fact>]
let ``Manifest: CURRENTが指すMANIFESTが無ければCorruptionError`` () =
    withDir "manifest-missing" (fun dir ->
        ensureDirectory dir
        writeCurrentSlot dir "CURRENT.A" 7L<manifestNo>

        // 空のVersionで開くとSSTableが孤児になるので、開かずにエラーにする
        expectErrorKind
            ErrorKind.CorruptionError
            "manifest の欠落はエラーになる"
            (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync)))

[<Fact>]
let ``Manifest: CURRENTが無いのにSSTableがあればCorruptionError`` () =
    withDir "manifest-no-current" (fun dir ->
        ensureDirectory dir
        System.IO.File.WriteAllBytes(System.IO.Path.Combine(dir, "000001.sst"), [| 1uy |])

        expectErrorKind
            ErrorKind.CorruptionError
            "SSTable を孤児にしないため開かない"
            (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync)))

[<Fact>]
let ``Manifest: 中身があるのにVersionが空ならCorruptionError`` () =
    withDir "manifest-empty-version" (fun dir ->
        ensureDirectory dir
        writeCurrentSlot dir "CURRENT.A" 1L<manifestNo>
        // "AAAA" は4バイトで、チェックサムフレームとしてもVersionEditとしても不正
        System.IO.File.WriteAllText(System.IO.Path.Combine(dir, "MANIFEST-000001"), "AAAA\n")
        System.IO.File.WriteAllBytes(System.IO.Path.Combine(dir, "000002.sst"), [| 1uy |])

        expectErrorKind
            ErrorKind.CorruptionError
            "SSTable があるのに空の Version はエラー"
            (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync)))

[<Fact>]
let ``Manifest: NextFileNumberは追加したファイル番号より必ず大きくなる`` () =
    withDir "manifest-next" (fun dir ->
        let v0, mn =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<ManifestNumber>(mn1, mn2)
        Assert.Equal<int>(1, Version.allFiles v2 |> List.length))

[<Fact>]
let ``Manifest: NextFileNumberがInt64.MaxValueのとき負に回り込まない`` () =
    withDir "manifest-next-max" (fun dir ->
        let _, mn =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let numbersOf (files: FileMetaData list) =
            files |> List.map _.FileNumber |> List.sort

        Assert.Equal<int64 list>(numbersOf expected, numbersOf (Version.allFiles v2)))

[<Fact>]
let ``Manifest: 改行なしの書きかけ末尾へ追記すると完全な行まで切り詰める`` () =
    withDir "manifest-torn-append" (fun dir ->
        let v0, mn =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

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
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        Assert.Equal<int array>([| 2; 0; 0; 0; 0; 0; 0 |], levelCounts reopened))

[<Fact>]
let ``Manifest: collectGarbageは保持数を超えたMANIFESTと未参照SSTableだけを削除する`` () =
    withDir "manifest-gc" (fun dir ->
        let v0, m1 =
            ok (Manifest.openVerifiedWithSync dir (BclStorageSync.Instance :> IStorageSync))

        let f10 = fmd 10L 0 1 2
        let f11 = fmd 11L 0 3 4
        let f12 = fmd 12L 0 5 6

        for num in [ 10L; 11L; 12L; 13L ] do
            System.IO.File.WriteAllBytes(FileMetaData.path dir num, [| 0uy |])

        let forceRotation (manifestNumber: ManifestNumber) =
            let path = System.IO.Path.Combine(dir, sprintf "MANIFEST-%06d" manifestNumber)

            System.IO.File.AppendAllText(path, System.String('\n', 4 * 1024 * 1024))

        let applyTracked (mn: ManifestNumber) (v: Version) (edit: VersionEdit) =
            match Manifest.logAndApplyWithSync dir mn v edit (BclStorageSync.Instance :> IStorageSync) with
            | ManifestApplyResult.Applied(next, nextMn) ->
                touchFiles dir edit
                next, nextMn
            | ManifestApplyResult.NotApplied e
            | ManifestApplyResult.Unknown e ->
                Assert.Fail(DbError.toDisplayString e)
                v, mn

        let v1, m1' = applyTracked m1 v0 (VersionEdit.addFile f10)
        Assert.Equal<ManifestNumber>(m1, m1')
        forceRotation m1
        let v2, m2 = applyTracked m1 v1 (VersionEdit.addFile f11)
        Assert.NotEqual<ManifestNumber>(m1, m2)
        forceRotation m2
        let v3, m3 = applyTracked m2 v2 (VersionEdit.addFile f12)
        forceRotation m3

        let v4, m4 =
            applyTracked
                m3
                v3
                {
                    AddedFiles = []
                    DeletedFiles = [ f10 ]
                }

        forceRotation m4

        let _, m5 =
            applyTracked
                m4
                v4
                {
                    AddedFiles = []
                    DeletedFiles = [ f12 ]
                }

        // 保持数を2にすると、新しいm5・m4だけが残る。
        Manifest.collectGarbageWithSync dir m5 2 (BclStorageSync.Instance :> IStorageSync)

        let manifestExists (n: ManifestNumber) =
            System.IO.File.Exists(System.IO.Path.Combine(dir, sprintf "MANIFEST-%06d" n))

        Assert.False(manifestExists m1)
        Assert.False(manifestExists m2)
        Assert.False(manifestExists m3)
        Assert.True(manifestExists m4)
        Assert.True(manifestExists m5)

        // f10はどの保持MANIFESTからも参照されないので削除する。
        Assert.False(System.IO.File.Exists(FileMetaData.path dir 10L))
        // f11は含まれる。
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 11L))
        // f12は古いm4から参照されるので残す。
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 12L))
        // f13はどのMANIFESTからも参照されない真の孤児なので触らない。
        Assert.True(System.IO.File.Exists(FileMetaData.path dir 13L)))
