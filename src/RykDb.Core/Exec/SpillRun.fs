// ===========================================================================
// SpillRun — run一時ファイルの入出力。
//
// runは [varint長][行の符号化] の連なりで、行は1件ずつ遅延読みする。
// 行の符号化は `ValueCodec.writeValuesSparse` を使うので、
// 列マスクで `SqlValue.Unloaded` のままの値も往復できる（一時ファイル専用）。
//
// 一時ファイルは読み終えた時点で削除する。
// 下流がLIMITなどで途中打ち切りすると一部が残るので、
// 次の退避の開始時に作成から24時間を超えたファイルを回収する。
// 実行中のrunは24時間を超えない前提で、作成時刻を使って残骸と区別する。
//
// 開いたファイルは `ScanScope` に登録する。
// 早期終了・エラーでも `Engine` の `Scope.DisposeAll()` が閉じる。
// 依存: Cursor / DbError / IoBuffer / ValueCodec / Writer
// ===========================================================================

namespace RykDb.Core

/// 一時ファイルの書き込み口。
[<Sealed>]
type internal Sink(stream: System.IO.Stream) =
    /// 書き込み先。
    member _.Stream = stream

    interface System.IDisposable with
        member _.Dispose() =
            protect (fun () -> stream.Dispose()) |> ignore

/// 一時ファイルの読み込み口。
[<Sealed>]
type internal Source(stream: System.IO.Stream) =
    /// 読み込み元。
    member _.Stream = stream

    interface System.IDisposable with
        member _.Dispose() =
            protect (fun () -> stream.Dispose()) |> ignore

/// runの読み込み状態（先頭1行を先読みしている）。
type internal RunState =
    {
        Path: string
        Src: Source
        Head: Row option
    }

/// runファイルの入出力。
module internal SpillRun =
    /// BufferedStreamのバッファサイズ（64 KiB）。
    [<Literal>]
    let BufferSize = IoBuffer.Bytes

    /// パーティションrun用のバッファサイズ（4 KiB）。
    /// パーティションは16本を同時に開くため、通常runより小さくして割当を抑える。
    [<Literal>]
    let PartitionBufferSize = 4 * 1024

    /// 一時ファイルのプレフィックス（掃除の対象をこれで見分ける）。
    [<Literal>]
    let private Prefix = "rykdb-sort-"

    /// 一時ファイルの拡張子。
    [<Literal>]
    let private RunExt = ".run"

    /// 一時ファイルの置き場所。
    let private directory =
        function
        | Some d -> d
        | None -> System.IO.Path.GetTempPath()

    /// 24時間を超えて残ったrunを回収する（途中打ち切りで放置された分）。
    /// 実行中のrunは24時間を超えない前提で、年齢で見分ける。
    /// 呼び出しはDBを開くときの1回だけ（クエリごとに列挙しない）。
    let sweepStale (dir: string option) =
        protect (fun () ->
            let dir = directory dir

            if System.IO.Directory.Exists dir then
                let cutoff = System.DateTime.UtcNow.AddHours -24.0

                System.IO.Directory.GetFiles(dir, Prefix + "*" + RunExt)
                |> Array.iter (fun p ->
                    let info = System.IO.FileInfo p
                    let lastTouch = max info.CreationTimeUtc info.LastWriteTimeUtc

                    if lastTouch < cutoff then
                        protect (fun () -> System.IO.File.Delete p) |> ignore))
        |> ignore

    /// 一時ファイルを消す（無ければ何もしない）。
    let unlink (path: string) =
        protect (fun () ->
            if System.IO.File.Exists path then
                System.IO.File.Delete path)
        |> ignore

    /// 残っている一時ファイルを全部消す（エラー経路の後始末）。
    let forget = List.iter unlink

    /// runファイルのパス。
    let runPath (dir: string option) (stamp: string) (serial: int) =
        System.IO.Path.Combine(directory dir, sprintf "%s%s-%d%s" Prefix stamp serial RunExt)

    /// 指定バッファサイズでrunの書き込み口を開く（既存ファイルは作り直す）。
    let openSinkWithBuffer (bufferSize: int) (path: string) =
        protect (fun () ->
            let fs =
                new System.IO.FileStream(
                    path,
                    System.IO.FileMode.Create,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.None,
                    1
                )

            new Sink(new System.IO.BufferedStream(fs, bufferSize) :> System.IO.Stream))

    /// runの書き込み口を開く（既存ファイルは作り直す）。
    let openSink = openSinkWithBuffer BufferSize

    /// 書き込み口を閉じる（後始末用。失敗は握る）。
    let closeSink (sink: Sink) = (sink :> System.IDisposable).Dispose()

    /// 書き込み口を閉じ、最終フラッシュの失敗もResultで返す。
    /// 成功経路では必ずこちらを使う
    /// （ディスクフル等でrunが切り詰められたまま成功扱いになるのを防ぐ）。
    let closeSinkResult (sink: Sink) =
        let flushError = protect (fun () -> sink.Stream.Flush())
        let disposeError = protect (fun () -> (sink :> System.IDisposable).Dispose())
        flushError >>= fun () -> disposeError >>= fun () -> ret ()

    /// 1行をrunへ書き出す。
    /// フレームをプール済みバッファへ直接符号化し、行ごとの配列・Writer連鎖を作らない。
    let writeRow (row: Row) (sink: Sink) =
        let payloadLength = ValueCodec.encodedValuesLength row
        let total = Writer.varintLength (uint64 payloadLength) + payloadLength
        let buffer = System.Buffers.ArrayPool<byte>.Shared.Rent(max 1 total)

        try
            let pos = Writer.writeVarintTo buffer 0 (uint64 payloadLength)
            let nextPos = ValueCodec.writeValuesSparseTo buffer pos row
            protect (fun () -> sink.Stream.Write(buffer, 0, nextPos))
        finally
            System.Buffers.ArrayPool<byte>.Shared.Return buffer

    /// 行をrunへ順に書き出す本体。
    [<TailCall>]
    let rec private writeAllRows (rows: Row array) (i: int) (sink: Sink) =
        if i >= rows.Length then
            ret ()
        else
            match writeRow rows.[i] sink with
            | Ok() -> writeAllRows rows (i + 1) sink
            | Error e -> err e

    /// 行を整列せずに1本のrunへ書き出す（順序は入力のまま）。
    let writeChunk (dir: string option) (stamp: string) (serial: int) (rows: Row array) =
        let path = runPath dir stamp serial

        let bufferSize =
            if rows.Length <= 1 then 512
            elif rows.Length <= 16 then PartitionBufferSize
            else BufferSize

        openSinkWithBuffer bufferSize path
        >>= fun sink ->
            match writeAllRows rows 0 sink with
            | Ok() ->
                match closeSinkResult sink with
                | Ok() -> ret path
                | Error e ->
                    unlink path
                    err e
            | Error e ->
                closeSink sink
                unlink path
                err e

    /// 整列した行の先頭だけをrunファイルへ書き出す。
    let writeRun
        (dir: string option)
        (stamp: string)
        (serial: int)
        (compareRows: Row -> Row -> int)
        (limit: int option)
        (rows: Row array)
        =
        let sorted = Array.sortWith compareRows rows

        let limited =
            match limit with
            | Some n when n <= 0 -> [||]
            | Some n when sorted.Length > n -> Array.sub sorted 0 n
            | _ -> sorted

        writeChunk dir stamp serial limited

    /// runのvarint長を読む本体。
    [<TailCall>]
    let rec private readRunVarint (shift: int) (acc: uint64) (s: System.IO.Stream) (lead: byte) =
        if shift > 63 then
            DbError.corruption "Spill: varintが長すぎます" |> err
        elif lead &&& 0x80uy <> 0uy then
            if shift >= 63 then
                DbError.corruption "Spill: varintが長すぎます" |> err
            else
                let next = s.ReadByte()

                if next < 0 then
                    DbError.corruption "Spill: runファイルが途中で終わりました" |> err
                else
                    readRunVarint (shift + 7) (acc ||| (uint64 (lead &&& 0x7Fuy) <<< shift)) s (byte next)
        elif shift = 63 && lead &&& 0x7Fuy > 1uy then
            DbError.corruption "Spill: varintが長すぎます" |> err
        else
            ret (acc ||| (uint64 (lead &&& 0x7Fuy) <<< shift))

    /// 先頭バイトを受け取ってvarint長を読む。
    let private readVarintFrom = readRunVarint 0 0UL

    /// ストリームからちょうどnバイト読む本体。
    [<TailCall>]
    let rec private fillRunBuffer (s: System.IO.Stream) (buffer: byte array) (n: int) (pos: int) =
        if pos >= n then
            ret ()
        else
            let got = s.Read(buffer, pos, n - pos)

            if got <= 0 then
                DbError.corruption "Spill: runファイルが途中で終わりました" |> err
            else
                fillRunBuffer s buffer n (pos + got)

    /// 行の長さが妥当か（Int32範囲内・ファイル残量内）。
    let private validRowLength (s: System.IO.Stream) (len: uint64) =
        len <= uint64 System.Int32.MaxValue
        && not (s.CanSeek && len > uint64 (max 0L (s.Length - s.Position)))

    /// 長さだけ読んで行の値を復号する。
    /// 読み込みバッファは毎回確保せずプールから借りる。
    let private decodeRowAt (s: System.IO.Stream) (len: uint64) =
        if not (validRowLength s len) then
            DbError.corruption "Spill: 行の長さが異常です" |> err
        else
            let n = int len
            let buffer = System.Buffers.ArrayPool<byte>.Shared.Rent(max 1 n)

            try
                match fillRunBuffer s buffer n 0 with
                | Ok() ->
                    match ValueCodec.readValuesSparse (Cursor.ofRange buffer 0 n) with
                    | Ok(values, _) -> ret (Some values)
                    | Error e -> err e
                | Error e -> err e
            finally
                System.Buffers.ArrayPool<byte>.Shared.Return buffer

    /// 1行読む。
    /// Noneは終端。
    let readRow (src: Source) =
        let s = src.Stream

        protect (fun () ->
            let first = s.ReadByte()

            if first < 0 then
                ret None
            else
                readVarintFrom s (byte first) >>= decodeRowAt s)
        >>= id

    /// 指定バッファサイズでrunファイルを開いて読み込み口を作る。
    let private openSourceWithBuffer (bufferSize: int) (path: string) =
        protect (fun () ->
            let actualBufferSize =
                try
                    let fileLength = System.IO.FileInfo(path).Length
                    int (max 256L (min (int64 bufferSize) fileLength))
                with _ ->
                    bufferSize

            let fs =
                new System.IO.FileStream(
                    path,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.Read,
                    System.IO.FileShare.Read,
                    1
                )

            new Source(new System.IO.BufferedStream(fs, actualBufferSize) :> System.IO.Stream))

    /// 読み込み口を閉じる。
    let closeSource (src: Source) = (src :> System.IDisposable).Dispose()

    /// runファイルを開いて先頭1行を読む。
    let openRun (path: string) =
        openSourceWithBuffer BufferSize path
        >>= fun src ->
            match readRow src with
            | Ok head -> ret { Path = path; Src = src; Head = head }
            | Error e ->
                closeSource src
                unlink path
                err e

    /// ScanScopeに登録してrunを開く。
    /// 早期終了（`DisposeAll`）で閉じて消す後始末を一緒に登録する。
    let openTracked (scope: ScanScope option) (path: string) =
        openRun path
        >>= fun st ->
            scope
            |> Option.iter (
                let cleanup =
                    { new System.IDisposable with
                        member _.Dispose() =
                            closeSource st.Src
                            unlink path
                    }

                _.Register(box st.Src, cleanup)
            )

            ret st

    /// runを閉じてファイルを消す（尽きた・破棄するとき）。
    /// ストリームを閉じずにファイルだけ消すとハンドルが洩れるので、必ず一緒に閉じる。
    let private closeRun (state: RunState) =
        closeSource state.Src
        unlink state.Path

    /// 通常終了: 登録を外してから閉じる（`deleteRun` なら消す）。
    let closeTracked (scope: ScanScope option) (deleteRun: bool) (st: RunState) =
        scope |> Option.iter _.Forget(box st.Src)
        if deleteRun then closeRun st else closeSource st.Src

    /// 1本のrunをScanScopeに登録する（早期終了・エラー時に削除する）。
    let registerRun (scope: ScanScope option) (path: string) =
        scope
        |> Option.iter (
            let cleanup =
                { new System.IDisposable with
                    member _.Dispose() = unlink path
                }

            _.Register(box path, cleanup)
        )

    /// runの登録を外す（削除は読み取り側が行う）。
    let forgetRun (scope: ScanScope option) (path: string) = scope |> Option.iter _.Forget(box path)
