// ---------------------------------------------------------------------------
// 耐久性実証（SyncOrderTests / PowerLossTests / DurabilityTests / RecoveryCrashTests）の
// 共通ヘルパー。
// ---------------------------------------------------------------------------

module internal RykDb.DurabilitySupport

open System.IO
open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// IStorageSyncへの呼び出し種別。
[<RequireQualifiedAccess>]
type SyncEvent =
    | FileSync of path: string
    | DirSync of path: string

/// 同期呼び出しを記録するIStorageSync。
/// 実処理はinnerへ委譲する。reportsDirectorySyncはSupportsDirectorySyncの値
/// （BCLのディレクトリ同期はno-opだが、順序の観測では同期呼び出し自体を記録する）。
type RecordingSync(inner: IStorageSync, reportsDirectorySync: bool) =
    let events = ResizeArray<SyncEvent>()

    member _.Events: SyncEvent array = events.ToArray()
    member _.Clear() = events.Clear()

    interface IStorageSync with
        member _.SyncFile path =
            events.Add(SyncEvent.FileSync path)
            inner.SyncFile path

        member _.SyncDirectory path =
            events.Add(SyncEvent.DirSync path)
            inner.SyncDirectory path

        member _.SupportsDirectorySync = reportsDirectorySync

/// failAt番目（1始まり）の同期呼び出しでIoErrorを返すIStorageSync。
/// 実処理はinnerへ委譲する（failAtを過ぎた呼び出しは成功する）。
type FailingSync(inner: IStorageSync, failAt: int, reportsDirectorySync: bool) =
    let events = ResizeArray<SyncEvent>()
    let mutable calls = 0

    let record (event: SyncEvent) =
        calls <- calls + 1
        events.Add event
        calls = failAt

    member _.Events: SyncEvent array = events.ToArray()

    interface IStorageSync with
        member _.SyncFile path =
            if record (SyncEvent.FileSync path) then
                err (DbError.create ErrorKind.IoError (sprintf "注入した同期失敗（SyncFile %s）" (Path.GetFileName path)))
            else
                inner.SyncFile path

        member _.SyncDirectory path =
            if record (SyncEvent.DirSync path) then
                err (DbError.create ErrorKind.IoError "注入した同期失敗（SyncDirectory）")
            else
                inner.SyncDirectory path

        member _.SupportsDirectorySync = reportsDirectorySync

/// BCL同期を記録するバックエンド。ディレクトリ同期は実際にはno-opだが、
/// 順序検証のためSupportsDirectorySyncをtrueとして扱う。
let bclRecordingSync () =
    RecordingSync(BclStorageSync.Instance :> IStorageSync, true)

/// failAt番目で失敗するBCL同期バックエンド（順序・失敗伝播の検証用）。
let bclFailingSync (failAt: int) =
    FailingSync(BclStorageSync.Instance :> IStorageSync, failAt, true)

/// WALファイルへのSyncFileか。
let isWalSyncFile (event: SyncEvent) =
    match event with
    | SyncEvent.FileSync path -> path.EndsWith(".wal", System.StringComparison.Ordinal)
    | SyncEvent.DirSync _ -> false

/// ディレクトリ同期か。
let isDirSync (event: SyncEvent) =
    match event with
    | SyncEvent.DirSync _ -> true
    | SyncEvent.FileSync _ -> false

/// 失敗メッセージ用の同期イベント一覧（ファイルは名前だけ）。
let describeSyncEvents (events: SyncEvent array) =
    events
    |> Array.map (fun event ->
        match event with
        | SyncEvent.FileSync path -> "File:" + Path.GetFileName path
        | SyncEvent.DirSync _ -> "Dir")
    |> String.concat ", "

/// withDirの内側にテスト用のサブディレクトリを作る。
let subdir (root: string) (name: string) =
    let dir = Path.Combine(root, name)
    Directory.CreateDirectory dir |> ignore
    dir

/// 電源断モデルで使う耐力画像（ルートからの相対パス→内容）。
/// イベント列の先頭から任意個を適用して、その時点の耐久ファイル集合を取り出す。
module DurabilityImage =
    /// モデル上の同期イベント。
    type Event =
        /// SyncFile: ファイルの内容が耐久になった（新規ファイルのディレクトリエントリはまだ耐久でない）。
        | FileSynced of path: string * content: byte array
        /// SyncDirectory: その時点のディレクトリ全体（相対パス→内容）が耐久になった。
        | DirectorySynced of files: Map<string, byte array>

    /// 永続化されたファイル名と内容。
    type State =
        {
            Names: Set<string>
            Contents: Map<string, byte array>
        }

    /// 空の初期状態（新規DB）。
    let empty: State =
        {
            Names = Set.empty
            Contents = Map.empty
        }

    /// 開始時に存在するファイルをすべて耐久済みとして初期化する。
    let initial (files: Map<string, byte array>) : State =
        {
            Names = Set.ofSeq files.Keys
            Contents = files
        }

    /// 1イベントを適用する。
    let apply (state: State) (event: Event) : State =
        match event with
        | FileSynced(path, content) ->
            { state with
                Contents = Map.add path content state.Contents
            }
        | DirectorySynced files ->
            {
                Names = Set.ofSeq files.Keys
                Contents = files
            }

    /// 名前が耐久になったファイルだけを取り出す。
    let files (state: State) : Map<string, byte array> =
        state.Names
        |> Seq.choose (fun name -> state.Contents |> Map.tryFind name |> Option.map (fun content -> name, content))
        |> Map.ofSeq

    /// 先頭count個のイベントを適用した時点の耐久ファイル。
    let filesAfter (initialFiles: Map<string, byte array>) (events: Event list) (count: int) : Map<string, byte array> =
        events |> List.truncate count |> List.fold apply (initial initialFiles) |> files

    /// ディレクトリ全体（再帰）の相対パス→内容。
    /// `.rykdb.format` のように開いたまま（FileShare.None）のファイルは読めないので飛ばす。
    let private snapshotRoot (root: string) : Map<string, byte array> =
        if not (Directory.Exists root) then
            Map.empty
        else
            try
                Directory.GetFiles(root, "*", SearchOption.AllDirectories)
                |> Array.choose (fun path ->
                    try
                        let relative = Path.GetRelativePath(root, path)
                        Some(relative, File.ReadAllBytes path)
                    with _ ->
                        None)
                |> Map.ofArray
            with _ ->
                Map.empty

    /// 同期呼び出しを記録して耐久画像モデルのイベント列を作るIStorageSync。
    /// 実処理はinnerへ委譲する。SyncDirectoryはDBルート全体のスナップショットを記録する。
    type ModelSync(inner: IStorageSync, root: string) =
        let events = ResizeArray<Event>()

        member _.Events: Event list = events |> Seq.toList

        interface IStorageSync with
            member _.SyncFile path =
                let result = inner.SyncFile path

                match result with
                | Ok _ ->
                    try
                        let content = File.ReadAllBytes path
                        let relative = Path.GetRelativePath(root, path)
                        events.Add(FileSynced(relative, content))
                    with _ ->
                        ()
                | Error _ -> ()

                result

            member _.SyncDirectory path =
                let result = inner.SyncDirectory path

                match result with
                | Ok _ -> events.Add(DirectorySynced(snapshotRoot root))
                | Error _ -> ()

                result

            member _.SupportsDirectorySync = inner.SupportsDirectorySync

    /// 耐久ファイル集合を実ディレクトリへ書き出す。
    let materialize (targetDir: string) (files: Map<string, byte array>) =
        Directory.CreateDirectory targetDir |> ignore

        for KeyValue(relative, content) in files do
            let path = Path.Combine(targetDir, relative)
            let parent = Path.GetDirectoryName path

            if not (System.String.IsNullOrEmpty parent) then
                Directory.CreateDirectory parent |> ignore

            File.WriteAllBytes(path, content)

// ---------------------------------------------------------------------------
// 子プロセスworker（kill試験・復旧中再クラッシュ試験）
// ---------------------------------------------------------------------------

/// リポジトリルート（RykDb.slnxのあるディレクトリ）を探す。
let private repoRoot () =
    let rec up (dir: DirectoryInfo) =
        if isNull dir then
            failwith "リポジトリルート（RykDb.slnx）が見つかりません"
        elif File.Exists(Path.Combine(dir.FullName, "RykDb.slnx")) then
            dir.FullName
        else
            up dir.Parent

    up (DirectoryInfo System.AppContext.BaseDirectory)

/// テスト実行と同じ構成（Debug/Release）でビルドされたworkerのdllパス。
let workerDllPath () =
    let baseDir = Path.TrimEndingDirectorySeparator System.AppContext.BaseDirectory
    let config = Path.GetFileName(Path.GetDirectoryName baseDir)

    let path =
        Path.Combine(
            repoRoot (),
            "tools",
            "RykDb.DurabilityWorker",
            "bin",
            config,
            "net10.0",
            "RykDb.DurabilityWorker.dll"
        )

    if File.Exists path then
        path
    else
        failwithf "耐久性workerが見つかりません: %s（dotnet buildでソリューションをビルドしてください）" path

/// 子プロセスとして起動した耐久性worker。stdoutの行を非同期に読み、killと後始末を行う。
type WorkerProcess(args: string list) =
    let psi =
        let value = new System.Diagnostics.ProcessStartInfo()
        value.FileName <- "dotnet"
        value.UseShellExecute <- false
        value.RedirectStandardInput <- true
        value.RedirectStandardOutput <- true
        value.RedirectStandardError <- true
        value.ArgumentList.Add(workerDllPath ())
        args |> List.iter value.ArgumentList.Add
        value

    let proc = System.Diagnostics.Process.Start psi
    let lines = new System.Collections.Concurrent.BlockingCollection<string>()
    let stderrLines = ResizeArray<string>()

    let stderrText () =
        lock stderrLines (fun () -> stderrLines |> Seq.toList)

    do
        proc.OutputDataReceived.Add(fun (e: System.Diagnostics.DataReceivedEventArgs) ->
            if isNull e.Data then
                lines.CompleteAdding()
            else
                lines.Add e.Data)

        proc.ErrorDataReceived.Add(fun (e: System.Diagnostics.DataReceivedEventArgs) ->
            if not (isNull e.Data) then
                lock stderrLines (fun () -> stderrLines.Add e.Data))

        proc.BeginOutputReadLine()
        proc.BeginErrorReadLine()

    member _.Kill() =
        try
            if not proc.HasExited then
                proc.Kill true
                proc.WaitForExit 10000 |> ignore
                proc.WaitForExit()
        with _ ->
            ()

    /// 条件（これまでの受信行）を満たすまで読む。timeoutMsは全体の上限。
    member _.ReadUntil(predicate: string list -> bool, timeoutMs: int) : string list =
        let deadline = System.Environment.TickCount64 + int64 timeoutMs
        let received = ResizeArray<string>()
        let snapshot () = received |> Seq.toList

        let timeoutText reason =
            sprintf "%s。受信: %A / stderr: %A" reason (snapshot ()) (stderrText ())

        while not (predicate (snapshot ())) do
            let remaining = int (deadline - System.Environment.TickCount64)

            if remaining <= 0 then
                failwithf "%s" (timeoutText "worker の応答待ちがタイムアウトしました")

            let mutable line: string = null

            if lines.TryTake(&line, remaining) then
                received.Add line

                if line.StartsWith "ERR " then
                    failwithf "%s" (timeoutText ("worker がエラーを返しました: " + line))
            elif lines.IsCompleted then
                failwithf "%s" (timeoutText "worker が終了しました")
            else
                failwithf "%s" (timeoutText "worker の応答待ちがタイムアウトしました")

        snapshot ()

    /// プロセスの終了を待つ。終了したら出力ストリームの終端まで待つ。
    member _.WaitForExit(timeoutMs: int) : bool =
        let exited = proc.WaitForExit timeoutMs

        if exited then
            proc.WaitForExit()

        exited

    member _.ExitCode = proc.ExitCode
    member _.StderrLines = stderrText ()

    interface System.IDisposable with
        member _.Dispose() =
            try
                if not proc.HasExited then
                    proc.Kill true
                    proc.WaitForExit 5000 |> ignore
                    proc.WaitForExit()
            with _ ->
                ()

            proc.Dispose()

/// stdoutのACK行からtxn番号を取り出す（ACK flush等の非数値は無視）。
let parseAckTxns (lines: string list) : int64 list =
    lines
    |> List.choose (fun line ->
        if line.StartsWith("ACK ", System.StringComparison.Ordinal) then
            match System.Int64.TryParse(line.Substring 4) with
            | true, value -> Some value
            | _ -> None
        else
            None)

/// 検証用にbackgroundなしで開く。
let verifyOptions =
    { SessionOptions.Default with
        BackgroundFlush = false
        CompactionIntervalMs = 0
    }

/// ルート直下のSSTableファイル番号の最大値（CC-5の比較用）。
/// WALは`Wal.rotate`で独立に連番を進めるため対象にしない。
let maxSstFileNumber (dir: string) =
    Directory.GetFiles(dir, "*.sst")
    |> Array.choose (fun path ->
        match System.Int64.TryParse(System.IO.Path.GetFileNameWithoutExtension path) with
        | true, value -> Some value
        | _ -> None)
    |> Array.fold max 0L

let openForVerify (dir: string) =
    ok (Session.OpenWithSync(dir, verifyOptions))

/// テーブルtのtxn列ごとの行数。
let txnCounts (session: Session) : Map<int64, int64> =
    let result =
        ok (session.Execute "SELECT txn, COUNT(*) FROM t GROUP BY txn ORDER BY txn")

    result.Rows
    |> Array.map (fun row -> asInt row.[0], asInt row.[1])
    |> Map.ofArray

/// ACK済みのtxnがすべて見え、すべてのtxnがall-or-nothing（rowsPerTxn行）であることを確認する。
let assertCommittedTxns (session: Session) (acked: int64 seq) (rowsPerTxn: int64) =
    let counts = txnCounts session

    for txn in acked do
        match Map.tryFind txn counts with
        | Some count -> Assert.Equal<int64>(rowsPerTxn, count)
        | None -> Assert.Fail(sprintf "ACK 済み txn %d が見えません" txn)

    for entry in counts do
        Assert.Equal<int64>(rowsPerTxn, entry.Value)

/// txnが1行も見えないことを確認する（未COMMIT・ROLLBACK用）。
let assertTxnAbsent (session: Session) (txn: int64) =
    let result =
        ok (session.Execute(sprintf "SELECT COUNT(*) FROM t WHERE txn = %d" txn))

    Assert.Equal<int64>(0L, asInt result.Rows.[0].[0])

/// 索引があるなら、EXPLAINが索引を使い、サンプル値の等値検索が正しい行を返すことを確認する。
/// 索引が無ければ何もしない（索引作成前のクラッシュとして扱う）。
let assertIndexCompleteIfPresent (session: Session) (indexName: string) (rows: int) =
    let indexes = ok (session.Execute "SHOW INDEXES FROM t")
    let names = indexes.Rows |> Array.map (fun row -> asText row.[0]) |> Set.ofArray

    if Set.contains indexName names then
        let sample = 7 * (rows / 2)

        let plan =
            ok (session.Execute(sprintf "EXPLAIN SELECT id FROM t WHERE v = %d" sample))

        let usesIndex =
            plan.Rows
            |> Array.exists (fun row ->
                match row.[0] with
                | SqlValue.Text text -> text.Contains indexName
                | _ -> false)

        Assert.True(
            usesIndex,
            sprintf "索引 %s があるのに EXPLAIN が索引を使っていません: %A" indexName (plan.Rows |> Array.map (fun row -> row.[0]))
        )

        for i in [ 0; rows / 2; rows - 1 ] do
            let result = ok (session.Execute(sprintf "SELECT id FROM t WHERE v = %d" (7 * i)))

            let ids = result.Rows |> Array.map (fun row -> asInt row.[0]) |> Array.toList
            Assert.Equal<int64 list>([ int64 i ], ids)

/// ALTER TABLE ADD COLUMN note が原子的に適用されているかを確認する。
/// 列が無ければ未適用、あれば全行がDEFAULT値7であることを確認する。
let assertAlterAtomic (session: Session) (expectedRows: int) =
    match session.Execute "SELECT COUNT(*) FROM t WHERE note = 7" with
    | Ok result -> Assert.Equal<int64>(int64 expectedRows, asInt result.Rows.[0].[0])
    | Error e -> Assert.Equal<ErrorKind>(ErrorKind.NameError, e.Kind)
