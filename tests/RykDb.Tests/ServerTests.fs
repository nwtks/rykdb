// ===========================================================================
// Server.fs / Client.fsのテスト（loopback TCP）
// ===========================================================================

module RykDb.ServerTests

open System.IO
open System.Net
open System.Net.Sockets
open System.Threading
open System.Threading.Tasks
open Xunit
open RykDb.Core
open RykDb.Server
open RykDb.Client
open RykDb.TestHelpers

/// テスト用にサーバを起動して1接続を処理し、確実に止める。
/// 停止は「クライアントを閉じる → 停止要請 → タスク完了を待つ → flush/削除」の順。
/// 完了を待たずにCloseすると、サーバがDBを触っている間に削除して落ちる。
let private withServer (f: RykDbClient -> unit) =
    let dir = newDir "tcp"
    // 接続ごとに独立したSessionを発行するプール。1つのサーバがこれを共有する。
    let session: SessionPool = ok (SessionPool.OpenWith dir)
    // port 0 = OSが空いているポートを割り当てる。
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    let cts = new CancellationTokenSource()
    let finished = new ManualResetEventSlim false

    Task.Run(fun () ->
        try
            serve session listener cts.Token (fun _ -> ())
        finally
            finished.Set())
    |> ignore

    let client = new RykDbClient("127.0.0.1", port)

    try
        f client
    finally
        // 1) 接続を閉じる（サーバの `ReadLine` を解放する）
        client.Close()
        // 2) 停止を要請する
        cts.Cancel()

        // 3) サーバが完全に停止するまで待つ
        if not (finished.Wait 10000) then
            Assert.Fail "サーバが 10 秒以内に停止しませんでした"

        cts.Dispose()
        // 4) flushしてからディレクトリを消す
        session.Close() |> ignore

        if Directory.Exists dir then
            try
                Directory.Delete(dir, true)
            with _ ->
                ()

        // タスクはDisposeしない（実行中のtaskのDisposeは危険）。

let private okRows (r: Reply) =
    match r with
    | Rows(cols, rows) -> cols, rows
    | Affected _ -> [], []
    | Streamed(cols, _) -> cols, []
    | Failure m ->
        Assert.Fail(sprintf "サーバがエラーを返しました: %s" m)
        [], []
    | FailureWithCode(_, _, m) ->
        Assert.Fail(sprintf "サーバがエラーを返しました: %s" m)
        [], []
    | Halt ->
        Assert.Fail "サーバが HALT を返しました"
        [], []

/// 1接続だけ受けて、行ごとにrespondの応答を返す偽サーバでテストする。
let private withFakeServer (respond: string -> string option) (f: int -> unit) =
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port

    let task =
        Task.Run(fun () ->
            use c = listener.AcceptTcpClient()
            use stream = c.GetStream()
            use r = new StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)
            use w = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
            w.AutoFlush <- true

            let mutable line = r.ReadLine()

            while not (isNull line) do
                match respond line with
                | Some resp -> w.WriteLine resp
                | None -> ()

                line <- r.ReadLine())

    try
        f port
    finally
        listener.Stop()
        task.Wait 5000 |> ignore

/// 複数接続のテスト用: サーバを起動し、割り当てられたポートを渡す。
let private withTestServerOptions (options: SessionOptions) (tag: string) (f: int -> unit) =
    let dir = newDir tag
    let session: SessionPool = ok (SessionPool.OpenWith(dir, options))
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    let cts = new CancellationTokenSource()
    let finished = new ManualResetEventSlim false

    // acceptでブロックするので専用スレッドで動かす（他のテストのプール飽和に影響されない）。
    Task.Factory.StartNew(
        (fun () ->
            try
                serve session listener cts.Token (fun _ -> ())
            finally
                finished.Set()),
        TaskCreationOptions.LongRunning
    )
    |> ignore

    try
        f port
    finally
        cts.Cancel()

        if not (finished.Wait 10000) then
            Assert.Fail "サーバが 10 秒以内に停止しませんでした"

        cts.Dispose()
        session.Close() |> ignore

        if Directory.Exists dir then
            try
                Directory.Delete(dir, true)
            with _ ->
                ()

let private withTestServer (tag: string) (f: int -> unit) =
    withTestServerOptions SessionOptions.Default tag f

[<Fact>]
let ``Server: loopbackでSQLが通る`` () =
    withServer (fun client ->
        let cols, _ =
            okRows (client.Send "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT)")

        Assert.Equal<string list>([], cols)

        match client.Send "INSERT INTO t VALUES (1, 'a'), (2, 'b')" with
        | Affected 2 -> ()
        | other -> failActual "INSERT の影響行数が一致しません" other

        let cols, rows = okRows (client.Send "SELECT id, name FROM t ORDER BY id")
        Assert.Equal<string list>([ "id"; "name" ], cols)
        Assert.Equal<string list>([ "1,'a'"; "2,'b'" ], rows)

        // 集約も通る
        let _, rows = okRows (client.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "2" ], rows)

        // エラーはERRで返る（HALTしない）
        match client.Send "SELECT * FROM nope" with
        | FailureWithCode(_, _, m) -> Assert.Contains("nope", m)
        | Failure m -> Assert.Contains("nope", m)
        | other -> failActual "ERR を期待しましたが" other

        // ping
        let cols, _ = okRows (client.Send ".ping")
        Assert.Equal<string list>([ "pong" ], cols)

        // 終了
        Assert.True(
            match client.Send ".exit" with
            | Halt -> true
            | _ -> false
        ))

[<Fact>]
let ``Server: 0行のSELECTでも列名を返す`` () =
    withServer (fun client ->
        okRows (client.Send "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT)")
        |> ignore

        let cols, rows = okRows (client.Send "SELECT id, name FROM t WHERE id = 999")
        Assert.Equal<string list>([ "id"; "name" ], cols)
        Assert.Empty rows)

[<Fact>]
let ``Server: カンマを含む列名も正しく返す`` () =
    withServer (fun client ->
        okRows (client.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        okRows (client.Send "INSERT INTO t VALUES (1)") |> ignore
        let cols, rows = okRows (client.Send "SELECT id AS \"a,b\" FROM t")
        Assert.Equal<string list>([ "a,b" ], cols)
        Assert.Equal<string list>([ "1" ], rows))

[<Fact>]
let ``Server: ライブラリAPIと同じ結果が返る`` () =
    // 同じスクリプトを2経路で流して結果を突き合わせる。
    let script =
        [
            "CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER)"
            "INSERT INTO t VALUES (1, 10), (2, 20), (3, 10), (4, 30)"
            "SELECT id, g FROM t ORDER BY id"
            "SELECT g, COUNT(*) FROM t GROUP BY g ORDER BY g"
            "SELECT COUNT(*), MIN(g), MAX(g), SUM(g) FROM t"
            "SELECT DISTINCT g FROM t ORDER BY g"
        ]

    // --- ライブラリAPI ---
    withDir "cmp-lib" (fun dir ->
        let rec run
            (session: Session)
            (rest: string list)
            (acc: (string list * string list) list)
            : (string list * string list) list =
            match rest with
            | [] -> List.rev acc
            | sql :: tail ->
                let r = ok (session.Execute sql)
                run session tail ((r.Columns |> Array.toList, rowText r) :: acc)

        let session = ok (Session.OpenWith dir)
        let libResults = run session script []
        ok (session.Close())

        // --- Server ---
        withServer (fun client ->
            let tcpResults =
                script
                |> List.map (fun sql ->
                    let cols, rows = okRows (client.Send sql)
                    cols, rows)

            Assert.Equal<int>(script.Length, libResults.Length)

            // 差異があればここで落ちる。
            List.zip libResults tcpResults
            |> List.iteri (fun i ((lc, lr), (tc, tr)) ->
                if lc <> tc || lr <> tr then
                    Assert.Fail(
                        sprintf
                            "i=%d で結果が一致しませんでした\n  SQL: %s\n  ライブラリ: %A / %A\n  TCP: %A / %A"
                            i
                            script.[i]
                            lc
                            lr
                            tc
                            tr
                    ))

            Assert.Equal<int>(script.Length, tcpResults.Length)))

[<Fact>]
let ``Server: .tablesはテーブル名を返す`` () =
    withServer (fun client ->
        // テーブルが無いときは空
        Assert.Equal<string list>([], fst (okRows (client.Send ".tables")))

        okRows (client.Send "CREATE TABLE zzz (id INTEGER PRIMARY KEY)") |> ignore
        let cols, rows = okRows (client.Send ".tables")
        Assert.Equal<string list>([ "tables" ], cols)
        // 行はSqlLiteral表記（文字列は引用符つき）で返る
        Assert.Contains("'zzz'", rows))

[<Fact>]
let ``Server: 空行は空応答になり、切断後も接続を受け付ける`` () =
    let dir = newDir "tcp-raw"
    let session: SessionPool = ok (SessionPool.OpenWith dir)
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    let cts = new CancellationTokenSource()
    let finished = new ManualResetEventSlim false

    Task.Run(fun () ->
        try
            serve session listener cts.Token (fun _ -> ())
        finally
            finished.Set())
    |> ignore

    try
        // 空行 → 有効な空結果応答
        use raw = new TcpClient("127.0.0.1", port)
        let stream = raw.GetStream()
        use writer = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
        use reader = new StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)
        writer.AutoFlush <- true

        writer.WriteLine ""
        Assert.Equal<string>("OK 0", reader.ReadLine())

        writer.WriteLine ".ping"
        Assert.Equal<string>("OK 0\tpong", reader.ReadLine())

        // .exitを送らずに切断する（サーバのEOF経路）
        raw.Dispose()

        // サーバは止まらず、次の接続を受け付ける
        use raw2 = new TcpClient("127.0.0.1", port)
        let stream2 = raw2.GetStream()
        use writer2 = new StreamWriter(stream2, System.Text.Encoding.UTF8, 1024, true)

        use reader2 =
            new StreamReader(stream2, System.Text.Encoding.UTF8, false, 1024, true)

        writer2.AutoFlush <- true

        writer2.WriteLine ".exit"
        Assert.Equal<string>("HALT", reader2.ReadLine())
    finally
        cts.Cancel()
        finished.Wait 10000 |> ignore
        cts.Dispose()
        session.Close() |> ignore

        if Directory.Exists dir then
            try
                Directory.Delete(dir, true)
            with _ ->
                ()

[<Fact>]
let ``Server: 突然の切断（RST）でもサーバは生き続ける`` () =
    let dir = newDir "tcp-rst"
    let session: SessionPool = ok (SessionPool.OpenWith dir)
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    let cts = new CancellationTokenSource()
    let finished = new ManualResetEventSlim false

    Task.Run(fun () ->
        try
            serve session listener cts.Token (fun _ -> ())
        finally
            finished.Set())
    |> ignore

    try
        // まとめて送ってから読まずにRSTで切る → サーバの応答書き込みが失敗する
        let raw = new TcpClient("127.0.0.1", port)
        let stream = raw.GetStream()
        use writer = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
        writer.AutoFlush <- true

        for _ in 1..200 do
            writer.WriteLine ".ping"

        raw.Client.LingerState <- new LingerOption(true, 0)
        raw.Close()
        Thread.Sleep 300

        // サーバは止まらず、次の接続を受け付ける
        use raw2 = new TcpClient("127.0.0.1", port)
        let stream2 = raw2.GetStream()
        use writer2 = new StreamWriter(stream2, System.Text.Encoding.UTF8, 1024, true)

        use reader2 =
            new StreamReader(stream2, System.Text.Encoding.UTF8, false, 1024, true)

        writer2.AutoFlush <- true

        writer2.WriteLine ".ping"
        Assert.Equal<string>("OK 0\tpong", reader2.ReadLine())
    finally
        cts.Cancel()
        finished.Wait 10000 |> ignore
        cts.Dispose()
        session.Close() |> ignore

        if Directory.Exists dir then
            try
                Directory.Delete(dir, true)
            with _ ->
                ()

[<Fact>]
let ``Server: Clientを二度閉じても落ちない`` () =
    withServer (fun client ->
        client.Close()
        // 2回目は送信に失敗するが握りつぶす
        client.Close()
        // IDisposable経由も同じ経路
        (client :> System.IDisposable).Dispose())

[<Fact>]
let ``Client: 不正な短いOKはFailure`` () =
    withFakeServer (fun _ -> Some "OK") (fun port ->
        use c = new RykDbClient("127.0.0.1", port)

        match c.Send "x" with
        | Failure _ -> ()
        | other -> failActual "Failure ではない" other)

[<Fact>]
let ``Client: 不正な件数はFailure`` () =
    withFakeServer (fun _ -> Some "OK abc\tcol") (fun port ->
        use c = new RykDbClient("127.0.0.1", port)

        match c.Send "x" with
        | Failure _ -> ()
        | other -> failActual "Failure ではない" other)

[<Fact>]
let ``Client: 応答の列と行を読む`` () =
    withFakeServer (fun _ -> Some "OK 2\tc1,c2\n1,2\n3,4") (fun port ->
        // IDisposable経由のCloseもここで通る
        use c = new RykDbClient("127.0.0.1", port)

        match c.Send "x" with
        | Rows([ "c1"; "c2" ], [ "1,2"; "3,4" ]) -> ()
        | other -> failActual "行列が一致しない" other)

[<Fact>]
let ``Client: SendはSTREAMをRowsにmaterializeする`` () =
    withFakeServer (fun _ -> Some "STREAM\tc1,c2\n1,2\n3,4\nEND") (fun port ->
        use c = new RykDbClient("127.0.0.1", port)

        match c.Send "x" with
        | Rows([ "c1"; "c2" ], [ "1,2"; "3,4" ]) -> ()
        | other -> failActual "STREAM の materialize が一致しません" other)

[<Fact>]
let ``Client: 接続がRSTで切れたらHalt`` () =
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port

    let task =
        Task.Run(fun () ->
            use c = listener.AcceptTcpClient()
            // 要求を読まずに放置して受信バッファを残し、LINGER 0でRSTにする
            Thread.Sleep 200
            c.Client.LingerState <- new LingerOption(true, 0)
            c.Close())

    try
        use c = new RykDbClient("127.0.0.1", port)

        match c.Send "x" with
        | Halt -> ()
        | other -> failActual "Halt ではない" other
    finally
        listener.Stop()
        task.Wait 5000 |> ignore

[<Fact>]
let ``Server: TEXTの改行・CR・バックスラッシュが1行プロトコルを壊さない`` () =
    let dir = newDir "tcp-newline"
    let session: SessionPool = ok (SessionPool.OpenWith dir)

    // 事前データは1接続で入れて閉じる（DBはプールが保持したまま）。
    do
        let setup = ok (session.CreateSession())
        ok (setup.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

        ok (setup.Execute "INSERT INTO t VALUES (1, 'a\nb'), (2, 'c\rd'), (3, 'C:\\temp')")
        |> ignore

        ok (setup.Close())

    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    let cts = new CancellationTokenSource()
    let finished = new ManualResetEventSlim false

    Task.Run(fun () ->
        try
            serve session listener cts.Token (fun _ -> ())
        finally
            finished.Set())
    |> ignore

    try
        // 生の応答では改行が \nなどのエスケープとして1行に収まる。
        let raw = new TcpClient("127.0.0.1", port)

        try
            let stream = raw.GetStream()
            use writer = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
            use reader = new StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)
            writer.AutoFlush <- true

            writer.WriteLine "SELECT id, v FROM t ORDER BY id"
            Assert.Equal<string>("OK 3\tid,v", reader.ReadLine())
            Assert.Equal<string>("1,'a\\nb'", reader.ReadLine())
            Assert.Equal<string>("2,'c\\rd'", reader.ReadLine())
            Assert.Equal<string>("3,'C:\\\\temp'", reader.ReadLine())

            // 続けて別の応答がずれずに読める = 余分な行が混ざっていない。
            writer.WriteLine ".ping"
            Assert.Equal<string>("OK 0\tpong", reader.ReadLine())

            writer.WriteLine ".exit"
            Assert.Equal<string>("HALT", reader.ReadLine())
        finally
            raw.Dispose()

        // クライアントAPIはエスケープを戻すので、ライブラリと同じ値が見える。
        use client = new RykDbClient("127.0.0.1", port)
        let _, rows = okRows (client.Send "SELECT id, v FROM t ORDER BY id")
        Assert.Equal<string list>([ "1,'a\nb'"; "2,'c\rd'"; "3,'C:\\temp'" ], rows)
    finally
        cts.Cancel()
        finished.Wait 10000 |> ignore
        cts.Dispose()
        session.Close() |> ignore

        if Directory.Exists dir then
            try
                Directory.Delete(dir, true)
            with _ ->
                ()

[<Fact>]
let ``Server: 切断時にopen transactionはrollbackされる`` () =
    let dir = newDir "tcp-rollback"
    let session: SessionPool = ok (SessionPool.OpenWith dir)
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    let cts = new CancellationTokenSource()
    let finished = new ManualResetEventSlim false

    Task.Run(fun () ->
        try
            serve session listener cts.Token (fun _ -> ())
        finally
            finished.Set())
    |> ignore

    try
        // BEGINしてINSERTしたまま .exitもROLLBACKも送らずに切る。
        let raw = new TcpClient("127.0.0.1", port)

        try
            let stream = raw.GetStream()
            use writer = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
            use reader = new StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)
            writer.AutoFlush <- true

            writer.WriteLine "CREATE TABLE t (id INTEGER PRIMARY KEY)"
            Assert.Equal<string>("OK 0", reader.ReadLine())

            writer.WriteLine "BEGIN"
            Assert.Equal<string>("OK 0", reader.ReadLine())

            writer.WriteLine "INSERT INTO t VALUES (1)"
            Assert.Equal<string>("OK 1", reader.ReadLine())
        finally
            raw.Dispose()

        // 切断の検知とrollbackはサーバ側で非同期に進む。
        // その接続のrollbackが終わるまで、新規接続からは行が見えないままになる。
        use client = new RykDbClient("127.0.0.1", port)

        let rolledBack =
            SpinWait.SpinUntil(
                (fun () ->
                    let _, rows = okRows (client.Send "SELECT COUNT(*) FROM t")
                    rows = [ "0" ]),
                10000
            )

        Assert.True(rolledBack, "切断時の rollback が 10 秒以内に完了しませんでした")
    finally
        cts.Cancel()
        finished.Wait 10000 |> ignore
        cts.Dispose()
        session.Close() |> ignore

        if Directory.Exists dir then
            try
                Directory.Delete(dir, true)
            with _ ->
                ()

[<Fact>]
let ``Server: 接続中の接続があっても新しい接続を受け付ける`` () =
    withTestServer "tcp-concurrent-accept" (fun port ->
        // Aは接続したまま何も送らない。逐次acceptの実装ではBが処理されずここで止まる。
        use rawA = new TcpClient("127.0.0.1", port)
        rawA.ReceiveTimeout <- 10000
        let streamA = rawA.GetStream()

        use readerA =
            new StreamReader(streamA, System.Text.Encoding.UTF8, false, 1024, true)

        use writerA = new StreamWriter(streamA, System.Text.Encoding.UTF8, 1024, true)
        writerA.AutoFlush <- true

        // Aが接続中のままBが接続して応答を得る。
        use clientB = new RykDbClient("127.0.0.1", port)
        let cols, _ = okRows (clientB.Send ".ping")
        Assert.Equal<string list>([ "pong" ], cols)

        // Aもそのまま使える。
        writerA.WriteLine ".ping"
        Assert.Equal<string>("OK 0\tpong", readerA.ReadLine()))

[<Fact>]
let ``Server: 2接続から並行にSELECTできる`` () =
    withTestServer "tcp-parallel-select" (fun port ->
        use clientA = new RykDbClient("127.0.0.1", port)
        okRows (clientA.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        okRows (clientA.Send "INSERT INTO t VALUES (1), (2), (3)") |> ignore
        use clientB = new RykDbClient("127.0.0.1", port)

        let reads =
            [ clientA; clientB ]
            |> List.map (fun client ->
                Task.Run(fun () ->
                    for _ in 1..20 do
                        let _, rows = okRows (client.Send "SELECT COUNT(*) FROM t")
                        Assert.Equal<string list>([ "3" ], rows)))

        Task.WaitAll(List.toArray reads))

[<Fact>]
let ``Server: 他接続の切断はtransactionをrollbackしない`` () =
    withTestServer "tcp-txn-owner" (fun port ->
        use clientA = new RykDbClient("127.0.0.1", port)
        okRows (clientA.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        okRows (clientA.Send "BEGIN") |> ignore
        okRows (clientA.Send "INSERT INTO t VALUES (1)") |> ignore

        // Bは接続してすぐ切る（切断時に他接続のtransactionを巻き戻さない）。
        do
            use clientB = new RykDbClient("127.0.0.1", port)

            Assert.True(
                match clientB.Send ".exit" with
                | Halt -> true
                | _ -> false
            )

        // Aのtransactionは生きている。
        let _, rows = okRows (clientA.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "1" ], rows)

        okRows (clientA.Send "ROLLBACK") |> ignore
        let _, after = okRows (clientA.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "0" ], after))

[<Fact>]
let ``Server: 各接続のtransactionは独立している`` () =
    withTestServer "tcp-txn-isolated" (fun port ->
        use clientA = new RykDbClient("127.0.0.1", port)
        okRows (clientA.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        okRows (clientA.Send "BEGIN") |> ignore
        okRows (clientA.Send "INSERT INTO t VALUES (1)") |> ignore

        // Aの未commitの行はBからは見えない（接続ごとにtransactionが独立）。
        use clientB = new RykDbClient("127.0.0.1", port)
        let _, hidden = okRows (clientB.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "0" ], hidden)

        // A自身には見える（read-your-writes）。
        let _, own = okRows (clientA.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "1" ], own)

        // AがCOMMITするとBからも見える。
        okRows (clientA.Send "COMMIT") |> ignore
        let _, visible = okRows (clientB.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "1" ], visible))

[<Fact>]
let ``Server: 明示transactionは開始時のsnapshotを見る（repeatable read）`` () =
    withTestServer "tcp-txn-repeatable" (fun port ->
        use setup = new RykDbClient("127.0.0.1", port)
        okRows (setup.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        okRows (setup.Send "INSERT INTO t VALUES (1)") |> ignore

        use clientA = new RykDbClient("127.0.0.1", port)
        okRows (clientA.Send "BEGIN") |> ignore
        let _, before = okRows (clientA.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "1" ], before)

        // Aのtransaction中にBがcommitしても、Aは開始時のsnapshotを見る。
        use clientB = new RykDbClient("127.0.0.1", port)
        okRows (clientB.Send "INSERT INTO t VALUES (2)") |> ignore

        let _, after = okRows (clientA.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "1" ], after)

        okRows (clientA.Send "ROLLBACK") |> ignore

        // transactionの外では新しいsnapshotが見える。
        let _, fresh = okRows (clientA.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "2" ], fresh))

[<Fact>]
let ``Server: 他接続のtransaction中でも書き込みできる`` () =
    withTestServer "tcp-txn-concurrent-write" (fun port ->
        use clientA = new RykDbClient("127.0.0.1", port)
        okRows (clientA.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        okRows (clientA.Send "BEGIN") |> ignore
        okRows (clientA.Send "INSERT INTO t VALUES (1)") |> ignore

        // Aがtransactionを開いたままでも、Bの暗黙transactionはcommitできる。
        use clientB = new RykDbClient("127.0.0.1", port)
        okRows (clientB.Send "INSERT INTO t VALUES (2)") |> ignore

        // Aは自分の行だけを見る。
        let _, mine = okRows (clientA.Send "SELECT id FROM t ORDER BY id")
        Assert.Equal<string list>([ "1" ], mine)

        okRows (clientA.Send "COMMIT") |> ignore

        let _, all = okRows (clientA.Send "SELECT id FROM t ORDER BY id")
        Assert.Equal<string list>([ "1"; "2" ], all))

[<Fact>]
let ``Server: 接続間でwrite-write競合を検出する`` () =
    withTestServer "tcp-txn-conflict" (fun port ->
        use setup = new RykDbClient("127.0.0.1", port)

        okRows (setup.Send "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
        |> ignore

        okRows (setup.Send "INSERT INTO t VALUES (1, 10)") |> ignore

        use clientA = new RykDbClient("127.0.0.1", port)
        use clientB = new RykDbClient("127.0.0.1", port)
        okRows (clientA.Send "BEGIN") |> ignore
        okRows (clientB.Send "BEGIN") |> ignore
        okRows (clientA.Send "UPDATE t SET v = 11 WHERE id = 1") |> ignore
        okRows (clientB.Send "UPDATE t SET v = 12 WHERE id = 1") |> ignore

        // 先にcommitした方が勝ち、後からcommitした方はConflictError。
        okRows (clientA.Send "COMMIT") |> ignore

        match clientB.Send "COMMIT" with
        | FailureWithCode(_, _, m) -> Assert.Contains("競合", m)
        | Failure m -> Assert.Contains("競合", m)
        | other -> failActual "競合エラーを期待しましたが" other

        // 競合したCOMMITはtransactionを自動的にrollbackする。
        // 後始末のROLLBACKは何もしない（成功）。
        okRows (clientB.Send "ROLLBACK") |> ignore

        // 新しいtransactionからやり直せる。
        okRows (clientB.Send "BEGIN") |> ignore
        okRows (clientB.Send "UPDATE t SET v = 12 WHERE id = 1") |> ignore
        okRows (clientB.Send "COMMIT") |> ignore

        let _, rows = okRows (clientA.Send "SELECT v FROM t WHERE id = 1")
        Assert.Equal<string list>([ "12" ], rows))

[<Fact>]
let ``Server: transaction中のDDLは他接続でConflictErrorになる`` () =
    withTestServer "tcp-txn-ddl" (fun port ->
        use clientA = new RykDbClient("127.0.0.1", port)
        okRows (clientA.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        okRows (clientA.Send "BEGIN") |> ignore
        okRows (clientA.Send "INSERT INTO t VALUES (1)") |> ignore

        use clientB = new RykDbClient("127.0.0.1", port)

        match clientB.Send "CREATE INDEX ix ON t (id)" with
        | FailureWithCode(_, _, m) -> Assert.Contains("transaction", m)
        | Failure m -> Assert.Contains("transaction", m)
        | other -> failActual "ConflictError を期待しましたが" other

        okRows (clientA.Send "COMMIT") |> ignore

        // transactionが終わればDDLは通る。
        okRows (clientB.Send "CREATE INDEX ix ON t (id)") |> ignore)

[<Fact>]
let ``Server: 接続中でもserveは停止できる`` () =
    let dir = newDir "tcp-stop-active"
    let session: SessionPool = ok (SessionPool.OpenWith dir)
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    let cts = new CancellationTokenSource()
    let finished = new ManualResetEventSlim false

    Task.Run(fun () ->
        try
            serve session listener cts.Token (fun _ -> ())
        finally
            finished.Set())
    |> ignore

    try
        use raw = new TcpClient("127.0.0.1", port)
        raw.ReceiveTimeout <- 10000
        let stream = raw.GetStream()
        use writer = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
        writer.AutoFlush <- true
        writer.WriteLine ".ping"
        use reader = new StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)
        Assert.Equal<string>("OK 0\tpong", reader.ReadLine())

        // 接続を開いたまま停止を要求する。
        cts.Cancel()
        Assert.True(finished.Wait 10000, "接続中に serve が停止できませんでした")
    finally
        cts.Cancel()
        finished.Wait 5000 |> ignore
        cts.Dispose()
        session.Close() |> ignore

        if Directory.Exists dir then
            try
                Directory.Delete(dir, true)
            with _ ->
                ()

[<Fact>]
let ``Server: .streamはSTREAMヘッダ・行・ENDを返す`` () =
    withTestServer "tcp-stream-raw" (fun port ->
        use setup = new RykDbClient("127.0.0.1", port)
        okRows (setup.Send "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore
        okRows (setup.Send "INSERT INTO t VALUES (1, 'a'), (2, 'b')") |> ignore

        use raw = new TcpClient("127.0.0.1", port)
        raw.ReceiveTimeout <- 10000
        let stream = raw.GetStream()
        use writer = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
        use reader = new StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)
        writer.AutoFlush <- true

        writer.WriteLine ".stream SELECT id, v FROM t ORDER BY id"
        Assert.Equal<string>("STREAM\tid,v", reader.ReadLine())
        Assert.Equal<string>("1,'a'", reader.ReadLine())
        Assert.Equal<string>("2,'b'", reader.ReadLine())
        Assert.Equal<string>("END", reader.ReadLine())

        // 0行でもヘッダとENDを返す。
        writer.WriteLine ".stream SELECT id FROM t WHERE id = 999"
        Assert.Equal<string>("STREAM\tid", reader.ReadLine())
        Assert.Equal<string>("END", reader.ReadLine())

        // SELECT以外は通常のOKにフォールバックする。
        writer.WriteLine ".stream INSERT INTO t VALUES (3, 'c')"
        Assert.Equal<string>("OK 1", reader.ReadLine())

        // 列名もヘッダー用にエスケープする（クライアントはデコードする）。
        writer.WriteLine ".stream SELECT id AS \"a,b\" FROM t WHERE id = 1"
        Assert.Equal<string>("STREAM\ta%2Cb", reader.ReadLine())
        Assert.Equal<string>("1", reader.ReadLine())
        Assert.Equal<string>("END", reader.ReadLine())

        // SQLの無い .streamはERRを返し、接続は維持する。
        writer.WriteLine ".stream"
        let missingSqlError = reader.ReadLine()
        Assert.True(missingSqlError.StartsWith("ERR ", System.StringComparison.Ordinal), missingSqlError)

        // ストリーム後も同じ接続で次の要求を送れる。
        writer.WriteLine ".ping"
        Assert.Equal<string>("OK 0\tpong", reader.ReadLine()))

[<Fact>]
let ``Server: Client.SendStreamは行を蓄積せずに受け取る`` () =
    withServer (fun client ->
        okRows (client.Send "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore
        okRows (client.Send "INSERT INTO t VALUES (1, 'a'), (2, 'b')") |> ignore

        let rows = ResizeArray<string>()

        match client.SendStream("SELECT id, v FROM t ORDER BY id", rows.Add) with
        | Streamed([ "id"; "v" ], 2) -> ()
        | other -> failActual "STREAM の結果が一致しません" other

        Assert.Equal<string list>([ "1,'a'"; "2,'b'" ], List.ofSeq rows)

        // ストリーム後も同じ接続で次の要求を送れる。
        let _, counts = okRows (client.Send "SELECT COUNT(*) FROM t")
        Assert.Equal<string list>([ "2" ], counts)

        // 対象外はOKフォールバックとして読む。DMLはRowsAffectedを返す。
        let fallbackRows = ResizeArray<string>()

        match client.SendStream("INSERT INTO t VALUES (3, 'c')", fallbackRows.Add) with
        | Affected 1 -> ()
        | other -> failActual "OK フォールバックの結果が一致しません" other

        Assert.Empty fallbackRows)

[<Fact>]
let ``Client: SendStreamはSTREAM・OK・途中ERRを読む`` () =
    withFakeServer
        (fun line ->
            if line.StartsWith(".stream STREAM", System.StringComparison.Ordinal) then
                Some "STREAM\tc1,c2\n1,2\n3,4\nEND"
            elif line.StartsWith(".stream FALLBACK", System.StringComparison.Ordinal) then
                Some "OK 1\tc\n1"
            else
                Some "STREAM\tc\n1\nERR boom")
        (fun port ->
            use c = new RykDbClient("127.0.0.1", port)
            let rows = ResizeArray<string>()

            match c.SendStream("STREAM", rows.Add) with
            | Streamed([ "c1"; "c2" ], 2) -> ()
            | other -> failActual "STREAM の結果が一致しません" other

            Assert.Equal<string list>([ "1,2"; "3,4" ], List.ofSeq rows)

            let fallbackRows = ResizeArray<string>()

            match c.SendStream("FALLBACK", fallbackRows.Add) with
            | Streamed([ "c" ], 1) -> ()
            | other -> failActual "OK フォールバックの結果が一致しません" other

            Assert.Equal<string list>([ "1" ], List.ofSeq fallbackRows)

            let partialRows = ResizeArray<string>()

            match c.SendStream("ERROR", partialRows.Add) with
            | Failure m -> Assert.Equal("boom", m)
            | other -> failActual "途中の ERR が Failure ではありません" other

            Assert.Equal<string list>([ "1" ], List.ofSeq partialRows))

[<Fact>]
let ``Server: .streamはSessionOptionsの結果上限を適用しない`` () =
    let options =
        { SessionOptions.Default with
            MaxResultRows = 1L
            MaxResultBytes = 1L
        }

    withTestServerOptions options "tcp-stream-limit" (fun port ->
        use client = new RykDbClient("127.0.0.1", port)
        okRows (client.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore
        okRows (client.Send "INSERT INTO t VALUES (1), (2), (3)") |> ignore

        // 通常のSELECTは上限で失敗する。
        match client.Send "SELECT id FROM t ORDER BY id" with
        | FailureWithCode(_, _, m) -> Assert.Contains("上限", m)
        | Failure m -> Assert.Contains("上限", m)
        | other -> failActual "通常 SELECT が上限エラーになりません" other

        // .streamはmaterializeしないので3行すべて読める。
        let rows = ResizeArray<string>()

        match client.SendStream("SELECT id FROM t ORDER BY id", rows.Add) with
        | Streamed([ "id" ], 3) -> ()
        | other -> failActual "STREAM の結果が一致しません" other

        Assert.Equal<string list>([ "1"; "2"; "3" ], List.ofSeq rows))

[<Fact>]
let ``Server: STREAMの途中エラーはERRを返し接続を維持する`` () =
    withTestServer "tcp-stream-mid-error" (fun port ->
        use setup = new RykDbClient("127.0.0.1", port)
        okRows (setup.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        match setup.Send "INSERT INTO t VALUES (1), (2), (3)" with
        | Affected 3 -> ()
        | other -> failActual "INSERT の影響行数が一致しません" other

        use raw = new TcpClient("127.0.0.1", port)
        raw.ReceiveTimeout <- 10000
        let stream = raw.GetStream()
        use writer = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
        use reader = new StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)
        writer.AutoFlush <- true

        // 1行目は返り、2行目の評価で0除算になる。
        writer.WriteLine ".stream SELECT 1 / (id - 2) AS x FROM t ORDER BY id"
        Assert.Equal<string>("STREAM\tx", reader.ReadLine())
        Assert.Equal<string>("-1", reader.ReadLine())

        let errorLine = reader.ReadLine()
        Assert.True(errorLine.StartsWith("ERR ", System.StringComparison.Ordinal), errorLine)

        // エラー後も同じ接続で次の要求を送れる。
        writer.WriteLine ".ping"
        Assert.Equal<string>("OK 0\tpong", reader.ReadLine()))

[<Fact>]
let ``Server: STREAM中に切断してもサーバは次の接続を受け付ける`` () =
    withTestServer "tcp-stream-disconnect" (fun port ->
        use setup = new RykDbClient("127.0.0.1", port)
        okRows (setup.Send "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)") |> ignore

        let values =
            [ 1..2000 ]
            |> List.map (fun i -> sprintf "(%d, 'value-%d')" i i)
            |> String.concat ", "

        okRows (setup.Send("INSERT INTO t VALUES " + values)) |> ignore

        let raw = new TcpClient("127.0.0.1", port)
        let stream = raw.GetStream()
        use writer = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
        use reader = new StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)
        writer.AutoFlush <- true

        writer.WriteLine ".stream SELECT id FROM t ORDER BY id"
        Assert.Equal<string>("STREAM\tid", reader.ReadLine())
        Assert.Equal<string>("1", reader.ReadLine())

        // 読み切らずにRSTで切断する（サーバ側のSTREAM送信を失敗させる）。
        raw.Client.LingerState <- new LingerOption(true, 0)
        raw.Dispose()

        // サーバが前の接続を後始末しても、新しい接続は処理できる。
        use client = new RykDbClient("127.0.0.1", port)

        match client.Send ".ping" with
        | Rows([ "pong" ], []) -> ()
        | other -> failActual "ping が一致しません" other

        let rows = ResizeArray<string>()

        match client.SendStream("SELECT id FROM t WHERE id <= 3 ORDER BY id", rows.Add) with
        | Streamed([ "id" ], 3) -> ()
        | other -> failActual "再 STREAM の結果が一致しません" other

        Assert.Equal<string list>([ "1"; "2"; "3" ], List.ofSeq rows))

[<Fact>]
let ``Server: transaction中の .stream SELECTはOKにフォールバックする`` () =
    withTestServer "tcp-stream-transaction" (fun port ->
        use setup = new RykDbClient("127.0.0.1", port)
        okRows (setup.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        match setup.Send "INSERT INTO t VALUES (1), (2)" with
        | Affected 2 -> ()
        | other -> failActual "INSERT の影響行数が一致しません" other

        use raw = new TcpClient("127.0.0.1", port)
        raw.ReceiveTimeout <- 10000
        let stream = raw.GetStream()
        use writer = new StreamWriter(stream, System.Text.Encoding.UTF8, 1024, true)
        use reader = new StreamReader(stream, System.Text.Encoding.UTF8, false, 1024, true)
        writer.AutoFlush <- true

        writer.WriteLine "BEGIN"
        Assert.Equal<string>("OK 0", reader.ReadLine())

        writer.WriteLine ".stream SELECT id FROM t ORDER BY id"
        Assert.Equal<string>("OK 2\tid", reader.ReadLine())
        Assert.Equal<string>("1", reader.ReadLine())
        Assert.Equal<string>("2", reader.ReadLine())

        writer.WriteLine "COMMIT"
        Assert.Equal<string>("OK 0", reader.ReadLine())

        writer.WriteLine ".ping"
        Assert.Equal<string>("OK 0\tpong", reader.ReadLine()))

[<Fact>]
let ``Server: ERRはコード付きで返りClientがKindを復元する`` () =
    withServer (fun client ->
        match client.Send "SELECT * FROM nope" with
        | FailureWithCode(code, kind, message) ->
            Assert.Equal("RYKDB_NAME", code)
            Assert.Equal(ErrorKind.NameError, kind)
            Assert.Contains("nope", message)
        | other -> failActual "コード付きERRを期待しましたが" other)

[<Fact>]
let ``Server: .statsと.verifyと.connectionsを返す`` () =
    withServer (fun client ->
        okRows (client.Send "CREATE TABLE t (id INTEGER PRIMARY KEY)") |> ignore

        let _, statsRows = okRows (client.Send ".stats")
        Assert.Contains(statsRows, fun r -> r.Contains "captured=")
        Assert.Contains(statsRows, fun r -> r.Contains "levelFiles=")

        let _, verifyRows = okRows (client.Send ".verify")
        Assert.Contains(verifyRows, fun r -> r.Contains "files=")

        let _, connRows = okRows (client.Send ".connections")
        Assert.False(List.isEmpty connRows))

[<Fact>]
let ``Server: .disconnectで他接続を切断できる`` () =
    withTestServer "tcp-disconnect" (fun port ->
        use clientA = new RykDbClient("127.0.0.1", port)
        use clientB = new RykDbClient("127.0.0.1", port)

        match clientA.Send ".ping" with
        | Rows([ "pong" ], []) -> ()
        | other -> failActual "ping が一致しません" other

        match clientB.Send ".ping" with
        | Rows([ "pong" ], []) -> ()
        | other -> failActual "ping が一致しません" other

        let _, connRows = okRows (clientA.Send ".connections")
        Assert.Equal(2, connRows.Length)

        // 自分以外の接続（B）を切断する。IDは一覧の2行目。
        let targetId = connRows.[1].Trim()

        match clientA.Send(sprintf ".disconnect %s" targetId) with
        | Affected 1 -> ()
        | other -> failActual ".disconnect が成功しませんでした" other

        // Bは切断される（HALTまたは切断）。
        match clientB.Send ".ping" with
        | Halt -> ()
        | Failure _ -> ()
        | FailureWithCode _ -> ()
        | other -> failActual "切断された接続が応答しました" other)
