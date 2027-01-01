// ===========================================================================
// SpillPartition — runのキーによるパーティション振り分けと再分割。
//
// 退避キーのハッシュで行を固定数のパーティションへ振り分ける。
// 1本のパーティションが上限に収まらないときは salt を変えて再分割する。
// 書き込みのないパーティションのrunファイルは作らない（読み側は存在しないrunを空として扱う）。
// 確定したパーティションのrunは、呼び出し側が1本ずつ処理して削除する。
// 依存: DbError / Hashing / SpillRun / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// N本のパーティションへ行を振り分けて書き出す。
/// 書き込み口はパーティションへ最初の行を書くときに開く。
/// 書き込みのないパーティションのrunファイルは作らない（小さい分割で空ファイルを量産しない）。
/// 同時に開く本数は `count` 以下なのでfdは有界。
[<Sealed>]
type internal PartitionWriter internal (dir: string option, stamp: string, serial: int, count: int) =
    let paths = Array.init count (fun i -> SpillRun.runPath dir stamp (serial + i))
    let sinks: Sink option array = Array.create count None
    let bytes = Array.zeroCreate<int64> count
    let counts = Array.zeroCreate<int> count

    let writeTo (index: int) (sink: Sink) (row: Row) =
        SpillRun.writeRow row sink
        >>= fun () ->
            bytes.[index] <-
                bytes.[index]
                + int64 (ValueCodec.managedRowBytes row)
                + ValueCodec.RowOverheadBytes

            counts.[index] <- counts.[index] + 1
            OkUnit

    let writeRow (index: int) (row: Row) =
        match sinks.[index] with
        | Some sink -> writeTo index sink row
        | None ->
            match SpillRun.openSinkWithBuffer SpillRun.PartitionBufferSize paths.[index] with
            | Ok sink ->
                sinks.[index] <- Some sink
                writeTo index sink row
            | Error e -> err e

    /// 開いている書き込み口を閉じ、最初の失敗を返す（成功経路用）。
    [<TailCall>]
    let rec closeSinksResultLoop (i: int) (firstError: DbError option) =
        if i >= sinks.Length then
            match firstError with
            | Some e -> err e
            | None -> OkUnit
        else
            match sinks.[i] with
            | Some sink ->
                match SpillRun.closeSinkResult sink with
                | Ok() -> closeSinksResultLoop (i + 1) firstError
                | Error e ->
                    let next =
                        match firstError with
                        | Some _ -> firstError
                        | None -> Some e

                    closeSinksResultLoop (i + 1) next
            | None -> closeSinksResultLoop (i + 1) firstError

    /// パーティションのパスの並び。
    /// 書き込みのないパーティションのパスはファイルとして存在しない（空として扱う）。
    member _.Paths = paths

    /// 各パーティションへ書き出した行の管理メモリ概算バイト数。
    member _.BytesWritten = bytes

    /// 各パーティションへ書き出した行数。
    member _.Counts = counts

    /// 指定したパーティションへ1行追記する。
    member _.Write(index: int, row: Row) =
        if index < 0 || index >= count then
            DbError.internalError "Spill: パーティション番号が範囲外です" |> err
        else
            writeRow index row

    /// すべて閉じる（成功経路用。失敗はResultで返す）。
    member _.Close() = closeSinksResultLoop 0 None

    /// すべて閉じてファイルを消す。
    member _.Abandon() =
        sinks |> Array.iter (Option.iter SpillRun.closeSink)
        paths |> Array.iter SpillRun.unlink

/// 退避キーによるパーティション振り分けと再分割。
module internal SpillPartition =
    /// パーティション分割の本数。
    /// 同時に開くファイル数を固定するため、分割が足りないときは再分割する。
    [<Literal>]
    let Partitions = 16

    /// 退避キーからパーティション番号を決める。
    /// 再分割では `salt` を混ぜて分け方を変える（同じキー分布で同じ分割に戻らないようにする）。
    /// 呼び出し側と再分割で同じ式を使うため、ここに一本化する。
    let partitionOfKey (salt: uint64) (key: byte array) =
        int (Hashing.hashUInt64LE (Hashing.hashBytes key ^^^ salt) % uint64 Partitions)

    /// パーティション書き込みの口を作る。
    /// ファイルはパーティションへ最初の行を書くときに開く（空のパーティションはファイルを作らない）。
    let openPartitions (dir: string option) (stamp: string) (serial: int) (count: int) =
        if count <= 0 then
            DbError.internalError "Spill: パーティション数が0以下です" |> err
        else
            ret (PartitionWriter(dir, stamp, serial, count))

    /// runを先頭から畳む本体（ファイルは消さない）。
    [<TailCall>]
    let rec private foldRunKeepLoop (step: 's -> Row -> Result<'s, DbError>) (acc: 's) (st: RunState) =
        match st.Head with
        | Some row ->
            match step acc row with
            | Ok next ->
                match SpillRun.readRow st.Src with
                | Ok(Some head) -> foldRunKeepLoop step next { st with Head = Some head }
                | Ok None ->
                    SpillRun.closeSource st.Src
                    ret next
                | Error e ->
                    SpillRun.closeSource st.Src
                    err e
            | Error e ->
                SpillRun.closeSource st.Src
                err e
        | None ->
            SpillRun.closeSource st.Src
            ret acc

    /// 1本のrunを先頭から読み、行ごとに `step` を適用する。
    /// 終端・エラーで閉じるが、ファイルは消さない（分割し直すときに使う）。
    /// 書き込みのないパーティションのrunは存在しないので、無いrunは空として扱う。
    let private foldRunKeep (path: string) (init: 's) (step: 's -> Row -> Result<'s, DbError>) =
        if System.IO.File.Exists path then
            SpillRun.openRun path >>= foldRunKeepLoop step init
        else
            ret init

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
            SpillRun.unlink path

            writer.Paths
            |> Array.mapi (fun i p -> p, writer.Counts.[i], writer.BytesWritten.[i])
            |> Array.toList
            |> ret
        | Error e ->
            SpillRun.unlink path
            writer.Paths |> Array.iter SpillRun.unlink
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
        | Ok writer ->
            match foldRunKeep path () (fun () -> writeToPartition writer keyOf salt) with
            | Ok() -> finishRepartition writer path
            | Error e ->
                writer.Abandon()
                SpillRun.unlink path
                err e
        | Error e ->
            SpillRun.unlink path
            err e

    /// `src` の各行に連番を振ってパーティションへ書き出す。
    /// 枠は `frame seq row` で作り、振り分けは `keyOf row` で決める。
    /// 返り値は次に使える連番。
    [<TailCall>]
    let rec fillPartitions
        (writer: PartitionWriter)
        (keyOf: Row -> Result<byte array, DbError>)
        (frame: int64 -> Row -> Row)
        (seq: int64)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e -> err e
        | OpStep.OpDone -> ret seq
        | OpStep.OpRow(row, nxt) ->
            match keyOf row with
            | Ok key ->
                match writer.Write(partitionOfKey 0UL key, frame seq row) with
                | Ok() -> fillPartitions writer keyOf frame (seq + 1L) nxt
                | Error e -> err e
            | Error e -> err e
