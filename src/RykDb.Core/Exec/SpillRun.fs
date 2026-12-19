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
// 依存: Cursor / DbError / Hashing / IoBuffer / ValueCodec / Writer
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

/// runファイルの入出力と、キーによるパーティション振り分け。
module internal SpillRun =
    /// BufferedStreamのバッファサイズ（64 KiB）。
    [<Literal>]
    let BufferSize = IoBuffer.Bytes

    /// 一時ファイルのプレフィックス（掃除の対象をこれで見分ける）。
    [<Literal>]
    let private Prefix = "rykdb-sort-"

    /// 一時ファイルの拡張子。
    [<Literal>]
    let private RunExt = ".run"

    /// パーティション分割の本数。
    /// 同時に開くファイル数を固定するため、分割が足りないときは再分割する。
    [<Literal>]
    let Partitions = 16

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

    /// runの書き込み口を開く（既存ファイルは作り直す）。
    let openSink (path: string) =
        protect (fun () ->
            let fs =
                new System.IO.FileStream(
                    path,
                    System.IO.FileMode.Create,
                    System.IO.FileAccess.Write,
                    System.IO.FileShare.None
                )

            new Sink(new System.IO.BufferedStream(fs, BufferSize) :> System.IO.Stream))

    /// 書き込み口を閉じる（後始末用。失敗は握る）。
    let closeSink (sink: Sink) = (sink :> System.IDisposable).Dispose()

    /// 書き込み口を閉じ、最終フラッシュの失敗もResultで返す。
    /// 成功経路では必ずこちらを使う
    /// （ディスクフル等でrunが切り詰められたまま成功扱いになるのを防ぐ）。
    let closeSinkResult (sink: Sink) =
        let flushError = protect (fun () -> sink.Stream.Flush())
        let disposeError = protect (fun () -> (sink :> System.IDisposable).Dispose())

        match flushError with
        | Error e -> err e
        | Ok() ->
            match disposeError with
            | Error e -> err e
            | Ok() -> ret ()

    /// 複数の書き込み口を閉じる（後始末用。失敗は握る）。
    let private closeSinks = List.iter closeSink

    /// 複数の書き込み口を閉じ、最初の失敗を返す（成功経路用）。
    [<TailCall>]
    let rec private closeSinksResultLoop (i: int) (firstError: DbError option) (sinks: Sink array) =
        if i >= sinks.Length then
            match firstError with
            | Some e -> err e
            | None -> ret ()
        else
            match closeSinkResult sinks.[i] with
            | Ok() -> closeSinksResultLoop (i + 1) firstError sinks
            | Error e ->
                let next =
                    match firstError with
                    | Some _ -> firstError
                    | None -> Some e

                closeSinksResultLoop (i + 1) next sinks

    /// 全ての書き込み口を閉じ、最初のエラーだけを返す。
    let private closeSinksResult = closeSinksResultLoop 0 None

    /// 1行をフレーム（varint長 + 符号化）にする。
    /// 長さを先に求めて1回の `Writer` に書く
    /// （符号化した本文をもう一度コピーしない）。
    let private frameRow (row: Row) =
        let payloadLength = ValueCodec.encodedValuesLength row

        ValueCodec.writeValuesSparse row (Writer.varint (uint64 payloadLength) Writer.Empty)
        |> Result.map Writer.toArray

    /// 1行をrunへ書き出す。
    let writeRow (row: Row) (sink: Sink) =
        frameRow row
        >>= fun bytes -> protect (fun () -> sink.Stream.Write(bytes, 0, bytes.Length))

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

        openSink path
        >>= fun sink ->
            match writeAllRows rows 0 sink with
            | Error e ->
                closeSink sink
                unlink path
                err e
            | Ok() ->
                match closeSinkResult sink with
                | Ok() -> ret path
                | Error e ->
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
            err (DbError.corruption "Spill: varintが長すぎます")
        elif lead &&& 0x80uy <> 0uy then
            if shift >= 63 then
                err (DbError.corruption "Spill: varintが長すぎます")
            else
                let next = s.ReadByte()

                if next < 0 then
                    err (DbError.corruption "Spill: runファイルが途中で終わりました")
                else
                    readRunVarint (shift + 7) (acc ||| (uint64 (lead &&& 0x7Fuy) <<< shift)) s (byte next)
        elif shift = 63 && lead &&& 0x7Fuy > 1uy then
            err (DbError.corruption "Spill: varintが長すぎます")
        else
            ret (acc ||| (uint64 (lead &&& 0x7Fuy) <<< shift))

    /// 先頭バイトを受け取ってvarint長を読む。
    let private readVarintFrom = readRunVarint 0 0UL

    /// ストリームからちょうどnバイト読む本体。
    [<TailCall>]
    let rec private fillRunBuffer (s: System.IO.Stream) (buffer: byte array) (n: int) (pos: int) =
        if pos >= n then
            ret buffer
        else
            let got = s.Read(buffer, pos, n - pos)

            if got <= 0 then
                err (DbError.corruption "Spill: runファイルが途中で終わりました")
            else
                fillRunBuffer s buffer n (pos + got)

    /// ストリームからちょうどnバイト読む。
    let private readExactly (s: System.IO.Stream) (n: int) =
        let buffer = Array.zeroCreate<byte> n
        fillRunBuffer s buffer n 0

    /// 行の長さが妥当か（Int32範囲内・ファイル残量内）。
    let private validRowLength (s: System.IO.Stream) (len: uint64) =
        len <= uint64 System.Int32.MaxValue
        && not (s.CanSeek && len > uint64 (max 0L (s.Length - s.Position)))

    /// 長さだけ読んで行の値を復号する。
    let private decodeRowAt (s: System.IO.Stream) (len: uint64) =
        if not (validRowLength s len) then
            err (DbError.corruption "Spill: 行の長さが異常です")
        else
            readExactly s (int len)
            >>= (Cursor.create >> ValueCodec.readValuesSparse)
            >>= fun (values, _) -> ret (Some values)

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

    /// 読み込み口を閉じる。
    let closeSource (src: Source) = (src :> System.IDisposable).Dispose()

    /// runファイルを開いて読み込み口を作る。
    let private openSource (path: string) =
        protect (fun () ->
            let fs = System.IO.File.OpenRead path
            new Source(new System.IO.BufferedStream(fs, BufferSize) :> System.IO.Stream))

    /// runファイルを開いて先頭1行を読む。
    let openRun (path: string) =
        openSource path
        >>= fun src ->
            match readRow src with
            | Error e ->
                closeSource src
                unlink path
                err e
            | Ok head -> ret { Path = path; Src = src; Head = head }

    /// runを閉じてファイルを消す（尽きた・破棄するとき）。
    /// ストリームを閉じずにファイルだけ消すとハンドルが洩れるので、必ず一緒に閉じる。
    let private closeRun (state: RunState) =
        closeSource state.Src
        unlink state.Path

    /// ScanScopeに登録してrunを開く。
    /// 早期終了（`DisposeAll`）で閉じて消す後始末を一緒に登録する。
    let openTracked (scope: ScanScope option) (path: string) =
        openRun path
        >>= fun st ->
            match scope with
            | Some s ->
                let cleanup =
                    { new System.IDisposable with
                        member _.Dispose() =
                            closeSource st.Src
                            unlink path
                    }

                s.Register(box st.Src, cleanup)
            | None -> ()

            ret st

    /// 通常終了: 登録を外してから閉じる（`deleteRun` なら消す）。
    let closeTracked (scope: ScanScope option) (deleteRun: bool) (st: RunState) =
        match scope with
        | Some s -> s.Forget(box st.Src)
        | None -> ()

        if deleteRun then closeRun st else closeSource st.Src

    /// キーからパーティション番号を決める。
    let private partitionOf (count: int) (key: byte array) =
        if count <= 1 then
            0
        else
            int (Hashing.hashBytes key % uint64 count)

    /// 退避キーからパーティション番号を決める。
    /// 再分割では `salt` を混ぜて分け方を変える（同じキー分布で同じ分割に戻らないようにする）。
    /// 呼び出し側と再分割で同じ式を使うため、ここに一本化する。
    let partitionOfKey (salt: uint64) (key: byte array) =
        partitionOf Partitions (System.BitConverter.GetBytes(Hashing.hashBytes key ^^^ salt))

    /// N本のパーティションへ行を振り分けて書き出す。
    /// 書き込み口は構築時にすべて開く（本数は固定なのでfdは有界）。
    [<Sealed>]
    type internal PartitionWriter internal (sinks: Sink array, paths: string array) =
        let bytes = Array.zeroCreate<int64> sinks.Length

        /// パーティションのパスの並び。
        member _.Paths = paths

        /// 各パーティションへ書き出した行の管理メモリ概算バイト数。
        member _.BytesWritten = bytes

        /// 指定したパーティションへ1行追記する。
        member _.Write(index: int, row: Row) =
            if index < 0 || index >= sinks.Length then
                DbError.internalError "Spill: パーティション番号が範囲外です" |> err
            else
                writeRow row sinks.[index]
                |> Result.map (fun () ->
                    bytes.[index] <-
                        bytes.[index]
                        + int64 (ValueCodec.managedRowBytes row)
                        + ValueCodec.RowOverheadBytes)

        /// すべて閉じる（成功経路用。失敗はResultで返す）。
        member _.Close() = closeSinksResult sinks

        /// すべて閉じてファイルを消す。
        member _.Abandon() =
            sinks |> Array.iter closeSink
            paths |> Array.iter unlink

    /// パーティション書き込みの口を開くループ本体。
    [<TailCall>]
    let rec private openPartitionsLoop
        (dir: string option)
        (stamp: string)
        (serial: int)
        (count: int)
        (i: int)
        (sinks: Sink list)
        (paths: string list)
        =
        if i >= count then
            ret (PartitionWriter(Array.ofList (List.rev sinks), Array.ofList (List.rev paths)))
        else
            let path = runPath dir stamp (serial + i)

            match openSink path with
            | Error e ->
                closeSinks sinks
                forget paths
                err e
            | Ok sink -> openPartitionsLoop dir stamp serial count (i + 1) (sink :: sinks) (path :: paths)

    /// パーティション書き込みの口を開く。
    let openPartitions (dir: string option) (stamp: string) (serial: int) (count: int) =
        if count <= 0 then
            err (DbError.internalError "Spill: パーティション数が0以下です")
        else
            openPartitionsLoop dir stamp serial count 0 [] []

    /// runを先頭から畳む本体（ファイルは消さない）。
    [<TailCall>]
    let rec private foldRunKeepLoop (step: 's -> Row -> Result<'s, DbError>) (acc: 's) (st: RunState) =
        match st.Head with
        | None ->
            closeSource st.Src
            ret acc
        | Some row ->
            match step acc row with
            | Error e ->
                closeSource st.Src
                err e
            | Ok next ->
                match readRow st.Src with
                | Error e ->
                    closeSource st.Src
                    err e
                | Ok None ->
                    closeSource st.Src
                    ret next
                | Ok(Some head) -> foldRunKeepLoop step next { st with Head = Some head }

    /// 1本のrunを先頭から読み、行ごとに `step` を適用する。
    /// 終端・エラーで閉じるが、ファイルは消さない（分割し直すときに使う）。
    let private foldRunKeep (path: string) (init: 's) (step: 's -> Row -> Result<'s, DbError>) =
        openRun path >>= foldRunKeepLoop step init

    /// 行をキーから決めたパーティションへ書き出す。
    let private writeToPartition
        (writer: PartitionWriter)
        (keyOf: Row -> Result<byte array, DbError>)
        (salt: uint64)
        (row: Row)
        =
        keyOf row >>= fun key -> writer.Write(partitionOfKey salt key, row)

    /// 分割先の書き込み口を閉じ、出来上がったrunの(パス, バイト数)を返す。
    let private finishRepartition (writer: PartitionWriter) (path: string) =
        match writer.Close() with
        | Ok() ->
            unlink path

            writer.Paths
            |> Array.mapi (fun i p -> p, writer.BytesWritten.[i])
            |> Array.toList
            |> ret
        | Error e ->
            unlink path
            writer.Paths |> Array.iter unlink
            err e

    /// 1本のrunをN本のパーティションへ分割し直す。
    /// `salt` をキーに混ぜるので、同じキー分布でも分割のされ方が変わる
    /// （1本が上限に収まらないときの再分割で無限に同じ分け方へ戻らないようにする）。
    /// 元のrunは読み終えた時点で消す。
    let repartitionRun
        (dir: string option)
        (stamp: string)
        (serial: int)
        (count: int)
        (salt: uint64)
        (keyOf: Row -> Result<byte array, DbError>)
        (path: string)
        =
        match openPartitions dir stamp serial count with
        | Error e ->
            unlink path
            err e
        | Ok writer ->
            match foldRunKeep path () (fun () -> writeToPartition writer keyOf salt) with
            | Error e ->
                writer.Abandon()
                unlink path
                err e
            | Ok() -> finishRepartition writer path

    /// 1本のrunをScanScopeに登録する（早期終了・エラー時に削除する）。
    let registerRun (scope: ScanScope option) (path: string) =
        match scope with
        | Some s ->
            let cleanup =
                { new System.IDisposable with
                    member _.Dispose() = unlink path
                }

            s.Register(box path, cleanup)
        | None -> ()

    /// runの登録を外す（削除は読み取り側が行う）。
    let forgetRun (scope: ScanScope option) (path: string) =
        match scope with
        | Some s -> s.Forget(box path)
        | None -> ()
