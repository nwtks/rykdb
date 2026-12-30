// ===========================================================================
// クエリのキャンセル（CancellationToken）
//   * 走査の行境界で確認し、キャンセル時は `Cancelled` を返す
//   * 部分結果を返さない（materialize経路・ストリーミング経路とも）
//   * 呼び出し単位のトークンは `SessionOptions.Cancel` より優先される
// ===========================================================================

module RykDb.CancellationTests

open System.Threading
open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// n行のテーブルtを作る（1文のINSERTでまとめて入れる）。
let private seed (db: Session) (n: int) =
    let values = [ for i in 1..n -> sprintf "(%d,%d)" i i ] |> String.concat ","

    db
    |> fun d -> exec d "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
    |> fun d -> exec d (sprintf "INSERT INTO t VALUES %s" values)

/// 1列目のINTEGERを数える。
let private countOf (db: Session) (sql: string) =
    let r = query db sql
    asInt r.Rows.[0].[0]

[<Fact>]
let ``キャンセル: キャンセル済みトークンのSELECTはCancelledを返し部分結果を返さない`` () =
    withSession "cancel-select"
    <| fun db0 ->
        let db = seed db0 5000
        use cts = new CancellationTokenSource()
        cts.Cancel()

        match db.Execute("SELECT COUNT(*) FROM t", cts.Token) with
        | Ok r -> Assert.Fail(sprintf "キャンセルされずに完了しました: %A" r.Rows)
        | Error e -> Assert.Equal(ErrorKind.Cancelled, e.Kind)

        // 呼び出し単位のトークンなので、セッション既定には影響しない
        Assert.Equal<int64>(5000L, countOf db "SELECT COUNT(*) FROM t")

[<Fact>]
let ``キャンセル: 有効なトークンは結果を変えない`` () =
    withSession "cancel-ok"
    <| fun db0 ->
        let db = seed db0 5000
        use cts = new CancellationTokenSource()

        match db.Execute("SELECT COUNT(*) FROM t", cts.Token) with
        | Error e -> Assert.Fail(sprintf "キャンセルされました: %s" (DbError.toDisplayString e))
        | Ok r -> Assert.Equal<int64>(5000L, asInt r.Rows.[0].[0])

[<Fact>]
let ``キャンセル: ストリーミング読み取りは残りの読み取りがCancelledになる`` () =
    withSession "cancel-reader"
    <| fun db0 ->
        let db = seed db0 20000
        use cts = new CancellationTokenSource()

        match ok (db.TryOpenReader("SELECT id FROM t", cts.Token)) with
        | None -> Assert.Fail "SELECTなのにRowReaderが開けませんでした"
        | Some reader ->
            use reader = reader

            for i in 1..10 do
                match reader.TryRead() with
                | Ok(Some _) -> ()
                | _ -> Assert.Fail(sprintf "%d行目の読み取りに失敗しました" i)

            cts.Cancel()
            let mutable cancelled = false

            for _ in 1..20000 do
                if not cancelled then
                    match reader.TryRead() with
                    | Ok(Some _) -> ()
                    | Ok None -> Assert.Fail "キャンセル前に終端しました"
                    | Error e ->
                        Assert.Equal(ErrorKind.Cancelled, e.Kind)
                        cancelled <- true

            Assert.True(cancelled, "キャンセルが反映されませんでした")

        // エラー後もセッションは使える（走査の資源は解放済み）
        Assert.Equal<int64>(20000L, countOf db "SELECT COUNT(*) FROM t")

[<Fact>]
let ``キャンセル: EXPLAIN ANALYZEもキャンセルできる`` () =
    withSession "cancel-explain-analyze"
    <| fun db0 ->
        let db = seed db0 5000
        use cts = new CancellationTokenSource()
        cts.Cancel()

        match db.Execute("EXPLAIN ANALYZE SELECT COUNT(*) FROM t", cts.Token) with
        | Ok _ -> Assert.Fail "キャンセルされずに完了しました"
        | Error e -> Assert.Equal(ErrorKind.Cancelled, e.Kind)

[<Fact>]
let ``キャンセル: UPDATEの候補走査を中断しても行は書き換わらない`` () =
    withSession "cancel-update"
    <| fun db0 ->
        let db = seed db0 5000
        use cts = new CancellationTokenSource()
        cts.Cancel()

        match db.Execute("UPDATE t SET v = -1", cts.Token) with
        | Ok r -> Assert.Fail(sprintf "キャンセルされずに %d 行更新しました" r.RowsAffected)
        | Error e -> Assert.Equal(ErrorKind.Cancelled, e.Kind)

        Assert.Equal<int64>(0L, countOf db "SELECT COUNT(*) FROM t WHERE v = -1")

[<Fact>]
let ``キャンセル: 名前付きパラメータのSELECTもキャンセルできる`` () =
    withSession "cancel-named-param"
    <| fun db0 ->
        let db = seed db0 5000
        use cts = new CancellationTokenSource()
        cts.Cancel()

        match
            db.Execute("SELECT COUNT(*) FROM t WHERE v > :min", Map.ofList [ ("min", SqlValue.Int 0L) ], cts.Token)
        with
        | Ok _ -> Assert.Fail "キャンセルされずに完了しました"
        | Error e -> Assert.Equal(ErrorKind.Cancelled, e.Kind)

[<Fact>]
let ``キャンセル: SessionOptionsのトークンはSELECTにも効く`` () =
    withDir "cancel-options"
    <| fun dir ->
        // 既定トークンなしで作ってデータを入れ、閉じる
        let s1 = ok (Session.OpenWithSync(dir, SessionOptions.Default))
        let s1 = seed s1 5000
        ok (s1.Close()) |> ignore

        use cts = new CancellationTokenSource()
        cts.Cancel()

        let options =
            { SessionOptions.Default with
                Cancel = cts.Token
            }

        let s2 = ok (Session.OpenWithSync(dir, options))

        match s2.Execute "SELECT COUNT(*) FROM t" with
        | Ok _ -> Assert.Fail "キャンセルされずに完了しました"
        | Error e -> Assert.Equal(ErrorKind.Cancelled, e.Kind)

        ok (s2.Close()) |> ignore

[<Fact>]
let ``キャンセル: キャンセル済みトークンでも構文エラーは構文エラーになる`` () =
    withSession "cancel-syntax"
    <| fun db0 ->
        let db = seed db0 10
        use cts = new CancellationTokenSource()
        cts.Cancel()

        match db.Execute("SELECT FROM", cts.Token) with
        | Ok _ -> Assert.Fail "構文エラーになりませんでした"
        | Error e -> Assert.Equal(ErrorKind.SyntaxError, e.Kind)

[<Fact>]
let ``Op.cancellable: 間隔ごとに確認し、キャンセル済みならCancelledを返す`` () =
    use cts = new CancellationTokenSource()

    let rows = [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |]; [| SqlValue.Int 3L |] |]
    // キャンセルされていなければ全行返す
    let all =
        ok (
            Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (Op.cancellable cts.Token 2 (Op.ofArray rows))
        )

    Assert.Equal<int>(3, all.Length)

    cts.Cancel()

    // 間隔2なら1行返した後の確認でCancelledになる
    match Op.next (Op.cancellable cts.Token 2 (Op.ofArray rows)) with
    | OpStep.OpRow(_, _) -> ()
    | _ -> Assert.Fail "1行目が返りませんでした"

    match Op.next (Op.cancellable cts.Token 1 (Op.ofArray rows)) with
    | OpStep.OpError e -> Assert.Equal(ErrorKind.Cancelled, e.Kind)
    | _ -> Assert.Fail "Cancelledになりませんでした"

    // キャンセルできないトークンは元のOpをそのまま返す
    let same = Op.cancellable CancellationToken.None 1 (Op.ofArray rows)
    Assert.Equal<int>(3, (ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue same)).Length)

[<Fact>]
let ``キャンセル: キャンセル済みトークンのDDLはCancelledを返す`` () =
    withSession "cancel-ddl" (fun db ->
        ok (db.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)") |> ignore

        ok (db.Execute "INSERT INTO t VALUES (1, 10), (2, 20)") |> ignore
        use cts = new CancellationTokenSource()
        cts.Cancel()

        match db.Execute("CREATE INDEX ix ON t (v)", cts.Token) with
        | Ok _ -> Assert.Fail "CREATE INDEXがキャンセルされずに完了しました"
        | Error e -> Assert.Equal(ErrorKind.Cancelled, e.Kind)

        match db.Execute("ALTER TABLE t ADD COLUMN c INTEGER", cts.Token) with
        | Ok _ -> Assert.Fail "ALTER TABLEがキャンセルされずに完了しました"
        | Error e -> Assert.Equal(ErrorKind.Cancelled, e.Kind)

        // キャンセル後も通常のDDLは続けられる。
        ok (db.Execute "CREATE INDEX ix ON t (v)") |> ignore
        ok (db.Execute "ALTER TABLE t ADD COLUMN c INTEGER") |> ignore)
