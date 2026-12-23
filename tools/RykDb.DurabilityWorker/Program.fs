// ===========================================================================
// RykDb.DurabilityWorker — 耐久性テストが子プロセスとして起動するworker。
// 使い方: dotnet <worker.dll> <mode> [options]
// ===========================================================================

module RykDb.DurabilityWorker.Program

open RykDb.DurabilityWorker.Workload

[<EntryPoint>]
let main argv =
    if argv.Length = 0 then
        System.Console.Error.WriteLine
            "usage: RykDb.DurabilityWorker <commits|txn-hold|flush-workload|ddl-index|alter|recover-crash> [options]"

        2
    else
        try
            let rest = argv |> Array.skip 1

            match argv.[0] with
            | "commits" -> runCommits rest
            | "txn-hold" -> runTxnHold rest
            | "flush-workload" -> runFlushWorkload rest
            | "ddl-index" -> runDdlIndex rest
            | "alter" -> runAlter rest
            | "recover-crash" -> runRecoverCrash rest
            | other ->
                System.Console.Error.WriteLine(sprintf "unknown mode: %s" other)
                2
        with e ->
            System.Console.Error.WriteLine(sprintf "worker failed: %s" e.Message)
            2
