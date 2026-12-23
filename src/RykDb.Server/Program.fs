// ===========================================================================
// RykDb Server — エントリポイント
//
// 使い方:
//   dotnet run --project src/RykDb.Server -- [-pポート番号] [-aアドレス] [--max-connections N] [DBのディレクトリ]
//
// -aの既定値は127.0.0.1。0.0.0.0を指定すると全インターフェースで待ち受ける。
// プロトコルはProtocol.fs、サーバ本体はServer.fs、クライアントはClient.fsにある。
// テストはRykDb.Server.serveを直接呼べる。
// ===========================================================================

open RykDb.Core
open RykDb.Server

/// コマンドライン引数からポート・アドレス・接続上限・DBルートを取り出す。
let private parseArgs (argv: string array) =
    let mutable port = 7090
    let mutable address = System.Net.IPAddress.Loopback
    let mutable maxConnections = ServerOptions.Default.MaxConnections

    let mutable root =
        System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), "rykdb-data")

    let positional = ResizeArray<string>()
    let mutable i = 0
    let mutable err: string option = None

    while i < argv.Length && err.IsNone do
        let a = argv.[i]

        if (a = "-p" || a = "--port") && i + 1 < argv.Length then
            match System.Int32.TryParse argv.[i + 1] with
            | true, p ->
                port <- p
                i <- i + 2
            | _ -> err <- Some(sprintf "ポート番号が不正です: %s" argv.[i + 1])
        elif (a = "-a" || a = "--address") && i + 1 < argv.Length then
            match System.Net.IPAddress.TryParse argv.[i + 1] with
            | true, ip ->
                address <- ip
                i <- i + 2
            | _ -> err <- Some(sprintf "アドレスが不正です: %s" argv.[i + 1])
        elif a = "--max-connections" && i + 1 < argv.Length then
            match System.Int32.TryParse argv.[i + 1] with
            | true, n when n >= 0 ->
                maxConnections <- n
                i <- i + 2
            | _ -> err <- Some(sprintf "接続上限が不正です: %s" argv.[i + 1])
        elif
            a = "-p"
            || a = "--port"
            || a = "-a"
            || a = "--address"
            || a = "--max-connections"
        then
            err <- Some(sprintf "%s には値が必要です" a)
        else
            positional.Add a
            i <- i + 1

    if positional.Count > 0 then
        root <- positional.[0]

    match err with
    | Some e -> Error e
    | None -> Ok(port, address, maxConnections, root)

/// エントリポイント（サーバを起動し、停止まで待つ）。
[<EntryPoint>]
let main argv =
    match parseArgs argv with
    | Ok(port, address, maxConnections, root) ->
        match SessionPool.OpenWith root with
        | Error e ->
            eprintfn "DBを開けません: %s" (DbError.toDisplayString e)
            1
        | Ok pool ->
            let endpoint = System.Net.IPEndPoint(address, port)
            let listener = new System.Net.Sockets.TcpListener(endpoint)
            let mutable started = false

            try
                listener.Start()
                started <- true
            with ex ->
                eprintfn "待ち受けできません(%s): %s" (endpoint.ToString()) ex.Message

            if not started then
                listener.Stop()
                1
            else
                printfn "RykDb Server listening on %s" (endpoint.ToString())
                printfn "DB: %s" root
                printfn "Ctrl+C / SIGTERMで終了します。"
                System.Console.Out.Flush()

                use cts = new System.Threading.CancellationTokenSource()

                System.Console.CancelKeyPress
                |> Event.add (fun e ->
                    e.Cancel <- true
                    cts.Cancel())

                use _ =
                    System.Runtime.InteropServices.PosixSignalRegistration.Create(
                        System.Runtime.InteropServices.PosixSignal.SIGTERM,
                        fun ctx ->
                            ctx.Cancel <- true
                            cts.Cancel()
                    )

                try
                    serveWithOptions { MaxConnections = maxConnections } pool listener cts.Token (fun m ->
                        printfn "%s" m
                        System.Console.Out.Flush())
                finally
                    pool.Close() |> ignore

                printfn "停止しました。"
                0
    | Error e ->
        eprintfn "%s" e
        1
