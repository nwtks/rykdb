// ===========================================================================
// RowReader.fsのテスト（ストリーミングSELECT・snapshot・リソース解放）
// ===========================================================================

module RykDb.RowReaderTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private withDiskSession (tag: string) (f: Session -> unit) =
    withDir tag (fun dir ->
        let session = ok (Session.OpenWith dir)

        try
            f session
        finally
            session.Close() |> ignore)

let private withDiskSessionOptions options (tag: string) (f: Session -> unit) =
    withDir tag (fun dir ->
        let session = ok (Session.OpenWith(dir, options))

        try
            f session
        finally
            session.Close() |> ignore)

/// ブロックして待つ処理は専用スレッドで動かす。
/// スレッドプールが他のテストで飽和していても開始が遅れない。
let private startDedicated (f: unit -> 'T) =
    System.Threading.Tasks.Task.Factory.StartNew(f, System.Threading.Tasks.TaskCreationOptions.LongRunning)

let private drainReader (reader: RowReader) =
    let rec loop acc =
        match ok (reader.TryRead()) with
        | None -> List.rev acc
        | Some row -> loop (row :: acc)

    loop []

[<Fact>]
let ``RowReader: 単一SELECTを1行ずつ読める`` () =
    withDiskSession "session-reader-basic" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 'a'), (2, 'b'), (3, 'c')")
        |> ignore

        match ok (session.TryOpenReader "SELECT id, v FROM t ORDER BY id") with
        | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            Assert.Equal<string array>([| "id"; "v" |], reader.Columns)

            let rows = drainReader reader
            Assert.Equal<int>(3, rows.Length)
            Assert.Equal<int64>(1L, asInt rows.[0].[0])
            Assert.Equal("a", asText rows.[0].[1])
            Assert.Equal<int64>(3L, asInt rows.[2].[0])

            // 終端後は再度読んでもNone。
            match ok (reader.TryRead()) with
            | None -> ()
            | Some _ -> Assert.Fail "終端後の TryRead が行を返しました")

[<Fact>]
let ``RowReader: 対象外のSQLはOk Noneを返す`` () =
    withDiskSession "session-reader-none" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        let empty = ok (session.TryOpenReader "")
        Assert.True(Option.isNone empty)

        let multiple = ok (session.TryOpenReader "SELECT 1; SELECT 2")
        Assert.True(Option.isNone multiple)

        let write = ok (session.TryOpenReader "INSERT INTO t VALUES (1)")
        Assert.True(Option.isNone write)
        expectErrorKind ErrorKind.SyntaxError "構文エラーは返す" (session.TryOpenReader "SELECT")

        ok (session.Begin())
        let inTransaction = ok (session.TryOpenReader "SELECT 1")
        Assert.True(Option.isNone inTransaction)
        ok (session.Rollback()))

[<Fact>]
let ``RowReader: SessionOptionsの結果上限を適用しない`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 1L
            MaxResultBytes = 1L
        }

    withDiskSessionOptions options "session-reader-no-limit" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1), (2), (3)") |> ignore

        match ok (session.TryOpenReader "SELECT id FROM t ORDER BY id") with
        | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            let rows = drainReader reader
            Assert.Equal<int>(3, rows.Length)

        // 通常のExecuteには上限が効く。
        expectErrorKind ErrorKind.CapacityError "Execute には上限が効く" (session.Execute "SELECT id FROM t"))

[<Fact>]
let ``RowReader: SessionOptionsのスピル先と作業上限を使う`` () =
    withDir "session-reader-spill" (fun dir ->
        let spillDir = System.IO.Path.Combine(dir, "spill")
        System.IO.Directory.CreateDirectory spillDir |> ignore

        let options =
            { SessionOptions.Default with
                WorkMemBytes = 1L
                SortBufferBytes = 1L
                SpillDirectory = Some spillDir
            }

        let session = ok (Session.OpenWith(dir, options))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1,10),(2,20),(3,10),(4,30),(5,20)")
            |> ignore

            match ok (session.TryOpenReader "SELECT DISTINCT v FROM t ORDER BY v") with
            | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
            | Some reader ->
                // 演算子の構築時に退避が起きるので、指定したディレクトリに一時ファイルができる。
                Assert.NotEmpty(System.IO.Directory.GetFiles spillDir)
                use reader = reader
                let rows = drainReader reader
                Assert.Equal<int>(3, rows.Length)

            // 読み切ると一時ファイルは消える。
            Assert.Empty(System.IO.Directory.GetFiles spillDir)
        finally
            session.Close() |> ignore)

[<Fact>]
let ``RowReader: LIMITで早期終了しても一時ファイルが残らない`` () =
    withDir "session-reader-early-exit" (fun dir ->
        let spillDir = System.IO.Path.Combine(dir, "spill")
        System.IO.Directory.CreateDirectory spillDir |> ignore

        let options =
            { SessionOptions.Default with
                WorkMemBytes = 1L
                SortBufferBytes = 1L
                SpillDirectory = Some spillDir
            }

        let session = ok (Session.OpenWith(dir, options))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1,10),(2,20),(3,10),(4,30),(5,20)")
            |> ignore

            match ok (session.TryOpenReader "SELECT DISTINCT v FROM t ORDER BY v LIMIT 1") with
            | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
            | Some reader ->
                use reader = reader

                match ok (reader.TryRead()) with
                | Some _ -> ()
                | None -> Assert.Fail "先頭行が返りませんでした"

            // DisposeでScanScopeが閉じられ、退避ファイルも消える。
            Assert.Empty(System.IO.Directory.GetFiles spillDir)
        finally
            session.Close() |> ignore)

[<Fact>]
let ``RowReader: 読み取り中にcommitしても開始時snapshotを見る`` () =
    withDiskSession "session-reader-snapshot" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1), (2)") |> ignore

        match ok (session.TryOpenReader "SELECT id FROM t ORDER BY id") with
        | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader

            match ok (reader.TryRead()) with
            | Some row -> Assert.Equal<int64>(1L, asInt row.[0])
            | None -> Assert.Fail "1行目が読めませんでした"

            ok (session.Execute "INSERT INTO t VALUES (3)") |> ignore

            let rest = drainReader reader
            Assert.Equal<int>(1, rest.Length)
            Assert.Equal<int64>(2L, asInt rest.[0].[0])

        // 読み終わった後はnew snapshotで3が見える。
        let after = ok (session.Execute "SELECT COUNT(*) FROM t")
        Assert.Equal<int64>(3L, asInt after.Rows.[0].[0]))

[<Fact>]
let ``RowReader: DisposeするとCloseが待たずに完了できる`` () =
    withDir "session-reader-close" (fun dir ->
        let session = ok (Session.OpenWith dir)
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1), (2)") |> ignore

        match ok (session.TryOpenReader "SELECT id FROM t ORDER BY id") with
        | None -> Assert.Fail "単一 SELECT が RowReader になりませんでした"
        | Some reader ->
            let closing = startDedicated (fun () -> session.Close())
            System.Threading.Thread.Sleep 200
            Assert.False(closing.IsCompleted, "Close が開いている RowReader を待っていません")

            (reader :> System.IDisposable).Dispose()
            Assert.True(closing.Wait 10000, "RowReader の Dispose 後に Close が完了しません")
            expectErrorKind ErrorKind.InternalError "Dispose 後の TryRead" (reader.TryRead()))

[<Fact>]
let ``RowReader: パラメータ付きSELECTをストリーミングできる`` () =
    withDiskSession "session-reader-params" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 'a'), (2, 'b'), (3, 'a')")
        |> ignore

        match ok (session.TryOpenReader("SELECT id FROM t WHERE v = ? ORDER BY id", [| SqlValue.Text "a" |])) with
        | None -> Assert.Fail "パラメータ付き SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            let rows = drainReader reader
            Assert.Equal<int>(2, rows.Length)
            Assert.Equal<int64>(1L, asInt rows.[0].[0])
            Assert.Equal<int64>(3L, asInt rows.[1].[0]))

[<Fact>]
let ``RowReader: パラメータのBLOBを後から書き換えても結果は変わらない`` () =
    withDiskSession "session-reader-param-copy" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, b BLOB)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1, X'01'), (2, X'02')") |> ignore

        let key = [| 1uy |]

        match ok (session.TryOpenReader("SELECT id FROM t WHERE b = ? ORDER BY id", [| SqlValue.Blob key |])) with
        | None -> Assert.Fail "パラメータ付き SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            // 読み始める前に呼び出し側の配列を書き換える。
            key.[0] <- 2uy
            let rows = drainReader reader
            Assert.Equal<int>(1, rows.Length)
            Assert.Equal<int64>(1L, asInt rows.[0].[0]))

[<Fact>]
let ``RowReader: 名前付きパラメータ付きSELECTをストリーミングできる`` () =
    withDiskSession "session-reader-named-params" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

        ok (session.Execute "INSERT INTO t VALUES (1, 'a'), (2, 'b'), (3, 'a')")
        |> ignore

        match
            ok (
                session.TryOpenReader(
                    "SELECT id FROM t WHERE v = :v ORDER BY id",
                    Map.ofList [ ("v", SqlValue.Text "a") ]
                )
            )
        with
        | None -> Assert.Fail "名前付きパラメータ付き SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            let rows = drainReader reader
            Assert.Equal<int>(2, rows.Length)
            Assert.Equal<int64>(1L, asInt rows.[0].[0])
            Assert.Equal<int64>(3L, asInt rows.[1].[0])

        expectErrorKind
            ErrorKind.SyntaxError
            "未指定の名前付きパラメータ"
            (session.TryOpenReader("SELECT id FROM t WHERE v = :missing", Map.empty))

        expectErrorKind
            ErrorKind.TypeError
            "Unloaded"
            (session.TryOpenReader("SELECT :v", Map.ofList [ ("v", SqlValue.Unloaded) ]))

        let write =
            ok (
                session.TryOpenReader(
                    "INSERT INTO t VALUES (:id, :v)",
                    Map.ofList [ ("id", SqlValue.Int 4L); ("v", SqlValue.Text "c") ]
                )
            )

        Assert.True(Option.isNone write))

[<Fact>]
let ``RowReader: 名前付きパラメータのBLOBを後から書き換えても結果は変わらない`` () =
    withDiskSession "session-reader-named-param-copy" (fun session ->
        ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, b BLOB)") |> ignore
        ok (session.Execute "INSERT INTO t VALUES (1, X'01'), (2, X'02')") |> ignore

        let key = [| 1uy |]

        match
            ok (
                session.TryOpenReader(
                    "SELECT id FROM t WHERE b = :b ORDER BY id",
                    Map.ofList [ ("b", SqlValue.Blob key) ]
                )
            )
        with
        | None -> Assert.Fail "名前付きパラメータ付き SELECT が RowReader になりませんでした"
        | Some reader ->
            use reader = reader
            // 読み始める前に呼び出し側の配列を書き換える。
            key.[0] <- 2uy
            let rows = drainReader reader
            Assert.Equal<int>(1, rows.Length)
            Assert.Equal<int64>(1L, asInt rows.[0].[0]))
